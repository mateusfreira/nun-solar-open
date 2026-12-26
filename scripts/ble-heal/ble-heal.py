#!/usr/bin/env python3
"""Bluetooth radio watchdog for nun-server: reloads the radio's driver when it goes deaf.

Why: on 2026-12-21 nun-server's Bluetooth chip (Intel LPSS UART, driver hci_uart) hung for 23 h.
BlueZ still said "discovering", but the chip sent no events at all, so the two XiaoXiang batteries
were "not advertising" and the 24 V card fell back to the charge controller's voltage guess.
`hciconfig hci0 reset` timed out; reloading the driver fixed it at once.

One check per run (a systemd timer runs it every few minutes, as root):
  1. Ask the NunSolar Bluetooth helper (127.0.0.1:8477/health) when it last looked for a battery
     and last heard one. Nobody reading, or a battery heard recently: nothing to do.
  2. Reads are going on and nothing has been heard for BLE_HEAL_SILENT_MIN minutes: is it the
     batteries or the radio? Scan for a few seconds and count the chip's HCI events. A working
     radio always hears something (phones, TVs nearby); a hung one counts zero. A missing or
     DOWN adapter counts as hung too.
  3. Hung: reload the driver (modprobe -r / modprobe), bring hci0 up, restart bluetoothd.
     The helper finds the new adapter by itself. Heals back off: 30 min, then doubling up to 6 h,
     and back to 30 min once a battery is heard again.

Environment (all optional):
  BLE_HEAL_HEALTH_URL   default http://127.0.0.1:8477/health
  BLE_HEAL_SILENT_MIN   default 10   minutes without a battery heard, while reads go on
  BLE_HEAL_MODULE       default hci_uart   kernel module to reload ("" = only restart bluetoothd)
  BLE_HEAL_ADAPTER      default hci0
  BLE_HEAL_STATE        default /var/lib/nunsolar-ble-heal/state.json
  BLE_HEAL_DRY_RUN      1 = say what it would do, change nothing
"""
import json, os, re, subprocess, sys, time, urllib.error, urllib.request

FIRST_WAIT_S = 30 * 60
LONGEST_WAIT_S = 6 * 3600
SCAN_S = 10


def log(msg):
    print(f"ble-heal: {msg}", flush=True)


# ── decisions (pure, unit-tested) ────────────────────────────────────────────

def battery_silence(activity, now_ms, silent_ms):
    """None when there is nothing to worry about, else how long (ms) reads have gone unheard."""
    if not activity:
        return None
    tried, heard, started = activity.get("triedAt"), activity.get("heardAt"), activity.get("startedAt")
    if started is None:
        started = now_ms
    if tried is None or now_ms - tried > silent_ms:
        return None  # nobody is reading batteries right now: nothing to judge by
    since = heard if heard is not None else started
    quiet = now_ms - since
    return quiet if quiet >= silent_ms else None


def hci_events(hciconfig_text):
    """The 'events:' counter of `hciconfig <adapter>`; None when the adapter is missing or DOWN."""
    if not hciconfig_text or "UP RUNNING" not in hciconfig_text:
        return None
    m = re.search(r"RX bytes:\d+ .*?events:(\d+)", hciconfig_text)
    return int(m.group(1)) if m else None


def radio_hung(before, after):
    """Hung = no adapter (or DOWN), or not a single HCI event while scanning."""
    return before is None or after is None or after <= before


def heal_allowed(state, now_s):
    last, wait = state.get("lastHealAt"), state.get("wait", FIRST_WAIT_S)
    return last is None or now_s - last >= wait


def after_heal(state, now_s):
    last = state.get("lastHealAt")
    wait = state.get("wait", FIRST_WAIT_S)
    return {"lastHealAt": now_s, "wait": FIRST_WAIT_S if last is None else min(LONGEST_WAIT_S, wait * 2)}


# ── the machine ──────────────────────────────────────────────────────────────

def run(cmd, timeout=30):
    try:
        p = subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
        return p.returncode, (p.stdout or "") + (p.stderr or "")
    except (subprocess.TimeoutExpired, FileNotFoundError) as e:
        return 1, str(e)


def fetch_activity(url):
    try:
        with urllib.request.urlopen(url, timeout=5) as r:
            body = r.read()
    except urllib.error.HTTPError as e:  # 503 = adapter not usable; the activity is still there
        body = e.read()
    except Exception as e:
        log(f"Bluetooth helper not reachable ({e}): nothing to judge by")
        return None
    try:
        return json.loads(body).get("activity")
    except Exception:
        return None


def load_state(path):
    try:
        with open(path) as f:
            return json.load(f)
    except Exception:
        return {}


def save_state(path, state):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    tmp = path + ".tmp"
    with open(tmp, "w") as f:
        json.dump(state, f)
    os.replace(tmp, path)


def heal(adapter, module, dry):
    steps = []
    if module:
        steps += [["modprobe", "-r", module], ["modprobe", module]]
    steps += [["hciconfig", adapter, "up"], ["systemctl", "restart", "bluetooth"]]
    for cmd in steps:
        if dry:
            log(f"(dry run) would run: {' '.join(cmd)}")
            continue
        if cmd[0] == "hciconfig":
            # The adapter comes back a moment after the module loads.
            for _ in range(10):
                code, out = run(cmd, 10)
                if code == 0:
                    break
                time.sleep(1)
        else:
            code, out = run(cmd, 60)
        log(f"{' '.join(cmd)} → {'ok' if code == 0 else 'failed: ' + out.strip()[:200]}")


def main():
    url = os.environ.get("BLE_HEAL_HEALTH_URL", "http://127.0.0.1:8477/health")
    silent_ms = int(float(os.environ.get("BLE_HEAL_SILENT_MIN", "10")) * 60_000)
    module = os.environ.get("BLE_HEAL_MODULE", "hci_uart")
    adapter = os.environ.get("BLE_HEAL_ADAPTER", "hci0")
    state_path = os.environ.get("BLE_HEAL_STATE", "/var/lib/nunsolar-ble-heal/state.json")
    dry = os.environ.get("BLE_HEAL_DRY_RUN") == "1"

    state = load_state(state_path)
    now_s = time.time()
    quiet = battery_silence(fetch_activity(url), now_s * 1000, silent_ms)
    if quiet is None:
        if state.get("lastHealAt") is not None and state.get("wait", FIRST_WAIT_S) != FIRST_WAIT_S:
            state["wait"] = FIRST_WAIT_S  # heard again: the back-off starts over
            save_state(state_path, state)
        return 0

    before = hci_events(run(["hciconfig", adapter], 10)[1])
    run(["bluetoothctl", "--timeout", str(SCAN_S), "scan", "on"], SCAN_S + 10)
    after = hci_events(run(["hciconfig", adapter], 10)[1])
    if not radio_hung(before, after):
        log(f"no battery heard for {quiet // 60000} min, but the radio works ({after - before} events in {SCAN_S} s): "
            "the batteries are out of range or held by the phone app")
        return 0
    if not heal_allowed(state, now_s):
        log(f"radio looks hung (events {before} → {after}); last heal too recent, waiting")
        return 0
    log(f"radio hung: no battery heard for {quiet // 60000} min and {('no adapter' if before is None or after is None else 'no HCI events')} "
        f"while scanning; reloading {module or 'bluetoothd'}")
    heal(adapter, module, dry)
    if not dry:
        save_state(state_path, after_heal(state, now_s))
    return 0


if __name__ == "__main__":
    sys.exit(main())
