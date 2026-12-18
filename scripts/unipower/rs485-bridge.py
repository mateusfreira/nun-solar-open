#!/usr/bin/env python3
"""Serial <-> TCP bridge for a USB-RS485 adapter (Modbus RTU over TCP), stdlib only.

Runs on the machine the adapter is plugged into (mac-server) so NunSolar on another
host can talk to the battery: every byte from the TCP client goes to the serial
port and every byte from the port goes back. One client at a time; a new client
replaces the old one. If the adapter is unplugged the bridge keeps retrying.

Self-healing: with RS485_HEAL_CMD set (e.g. a uhubctl power cycle of the adapter's hub
port), the bridge runs it when questions get no valid answer (a Modbus RTU frame from the
asked address with a good CRC: line noise does not count) for RS485_HEAL_AFTER seconds, or
the adapter has been missing that long. After a heal it waits RS485_HEAL_AFTER before the
next one, doubling each time up to RS485_HEAL_MAX, and starts over once the battery answers.

Env: RS485_PORT (default: first /dev/cu.usbserial-* or /dev/ttyUSB*), RS485_BAUD (9600),
     RS485_LISTEN (0.0.0.0), RS485_TCP_PORT (7020),
     RS485_HEAL_CMD (unset = never heal), RS485_HEAL_AFTER (300 s), RS485_HEAL_MAX (3600 s).
"""
import glob, os, select, shlex, socket, subprocess, sys, termios, time

BAUDS = {1200: termios.B1200, 2400: termios.B2400, 4800: termios.B4800, 9600: termios.B9600,
         19200: termios.B19200, 38400: termios.B38400, 57600: termios.B57600, 115200: termios.B115200}


def log(*a):
    print(time.strftime("%Y-%m-%d %H:%M:%S"), *a, flush=True)


def find_port():
    if os.environ.get("RS485_PORT"):
        return os.environ["RS485_PORT"]
    found = sorted(glob.glob("/dev/cu.usbserial-*") + glob.glob("/dev/ttyUSB*"))
    return found[0] if found else None


class Healer:
    """Decides when to power-cycle the adapter: silence (or no adapter) for `after` seconds.

    `asked()` when a question goes to the serial port, `answered()` when any byte comes
    back, `missing()` while there is no adapter. `due(now)` says whether to heal now.
    """

    def __init__(self, after=300.0, longest=3600.0):
        self.after = after
        self.longest = longest
        self.wait = after              # pause after a heal before the next one
        self.silent_since = None       # first unanswered question / adapter gone
        self.not_before = 0.0          # no heal before this time

    def asked(self, now):
        if self.silent_since is None:
            self.silent_since = now

    def answered(self):
        self.silent_since = None
        self.wait = self.after

    def missing(self, now):
        self.asked(now)

    def due(self, now):
        return (self.silent_since is not None and now - self.silent_since >= self.after
                and now >= self.not_before)

    def healed(self, now):
        self.silent_since = None
        self.not_before = now + self.wait
        self.wait = min(self.wait * 2, self.longest)


def crc16(data):
    crc = 0xFFFF
    for b in data:
        crc ^= b
        for _ in range(8):
            crc = (crc >> 1) ^ 0xA001 if crc & 1 else crc >> 1
    return crc


def valid_reply(question, received):
    """True if `received` holds a Modbus RTU reply to `question` with a good CRC.

    Read replies (fn 1-4) carry a byte count; exceptions (fn | 0x80) one code byte;
    write replies (fn 5, 6, 15, 16) echo 4 bytes. Noise around the frame is ignored.
    """
    if len(question) < 2:
        return False
    addr, fn = question[0], question[1]
    for i in range(len(received) - 4):
        if received[i] != addr or received[i + 1] not in (fn, fn | 0x80):
            continue
        if received[i + 1] & 0x80:
            body = 3
        elif fn in (1, 2, 3, 4):
            body = 3 + received[i + 2]
        else:
            body = 6
        frame = received[i:i + body + 2]
        if len(frame) == body + 2 and crc16(frame[:-2]) == frame[-2] | (frame[-1] << 8):
            return True
    return False


def run_heal(cmd):
    try:
        r = subprocess.run([os.path.expanduser(a) for a in shlex.split(cmd)],
                           capture_output=True, text=True, timeout=120)
        tail = (r.stdout + r.stderr).strip().splitlines()[-1:] or [""]
        log(f"heal: exit {r.returncode}", tail[0])
    except (OSError, subprocess.SubprocessError) as e:
        log("heal failed:", e)


def open_serial(path, baud):
    fd = os.open(path, os.O_RDWR | os.O_NOCTTY | os.O_NONBLOCK)
    attrs = termios.tcgetattr(fd)
    attrs[0] = 0                                                   # iflag: raw
    attrs[1] = 0                                                   # oflag: raw
    attrs[2] = termios.CS8 | termios.CREAD | termios.CLOCAL        # 8N1, no flow control
    attrs[3] = 0                                                   # lflag: raw
    attrs[4] = attrs[5] = BAUDS[baud]
    attrs[6][termios.VMIN] = 0
    attrs[6][termios.VTIME] = 0
    termios.tcsetattr(fd, termios.TCSANOW, attrs)
    termios.tcflush(fd, termios.TCIOFLUSH)
    return fd


def main():
    baud = int(os.environ.get("RS485_BAUD", "9600"))
    listen = os.environ.get("RS485_LISTEN", "0.0.0.0")
    tcp_port = int(os.environ.get("RS485_TCP_PORT", "7020"))
    srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    srv.bind((listen, tcp_port))
    srv.listen(4)
    log(f"listening on {listen}:{tcp_port}, {baud} baud")
    heal_cmd = os.environ.get("RS485_HEAL_CMD", "").strip()
    healer = Healer(float(os.environ.get("RS485_HEAL_AFTER", "300")),
                    float(os.environ.get("RS485_HEAL_MAX", "3600")))
    if heal_cmd:
        log(f"self-healing after {healer.after:.0f} s of silence:", heal_cmd)
    ser = None
    client = None
    question, received = b"", b""
    while True:
        now = time.monotonic()
        if heal_cmd and healer.due(now):
            log(f"no answer for {now - healer.silent_since:.0f} s: power-cycling the adapter")
            if ser is not None:
                os.close(ser)
                ser = None
            run_heal(heal_cmd)
            healer.healed(time.monotonic())
        if ser is None:
            path = find_port()
            try:
                if not path:
                    raise OSError("no USB serial adapter found")
                ser = open_serial(path, baud)
                log("serial open", path)
            except OSError as e:
                log("serial unavailable:", e)
                ser = None
                healer.missing(now)
        socks = [srv] + ([client] if client else []) + ([ser] if ser is not None else [])
        try:
            ready, _, _ = select.select(socks, [], [], 5 if ser is None else 1)
        except (OSError, ValueError):
            ready = []
        if srv in ready:
            conn, addr = srv.accept()
            conn.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
            if client:
                client.close()
            client = conn
            log("client", addr[0])
            if ser is None:
                client.close()  # nothing to talk to: let the caller see it at once
                client = None
                continue
            termios.tcflush(ser, termios.TCIFLUSH)
        if client and client in ready:
            try:
                data = client.recv(4096)
            except OSError:
                data = b""
            if not data:
                client.close()
                client = None
            elif ser is not None:
                try:
                    os.write(ser, data)
                    healer.asked(now)
                    question, received = data, b""
                except OSError as e:
                    log("serial write failed:", e)
                    os.close(ser)
                    ser = None
        if ser is not None and ser in ready:
            try:
                data = os.read(ser, 4096)
            except OSError as e:
                log("serial read failed:", e)
                os.close(ser)
                ser = None
                data = b""
            if ser is not None and not data:
                # readable but empty = the adapter went away (unplugged)
                log("serial closed by the device")
                os.close(ser)
                ser = None
            if data and question:
                received = (received + data)[-1024:]
                if valid_reply(question, received):
                    healer.answered()
                    question, received = b"", b""
            if data and client:
                try:
                    client.sendall(data)
                except OSError:
                    client.close()
                    client = None


if __name__ == "__main__":
    try:
        main()
    except KeyboardInterrupt:
        sys.exit(0)
