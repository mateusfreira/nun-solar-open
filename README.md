# NunSolar (open source)

*[Leia em português](README.pt-BR.md)*

> [!WARNING]
> **This project is vibe coded.** Most of the code was written with AI coding assistants and has not been reviewed line by line. It talks to real equipment: inverters, batteries, charge controllers and smart plugs. Read and check what it does before you use it on your installation, especially any automation that switches devices or changes battery or charger settings. You use it at your own risk (see the [MIT license](LICENSE)).
>
> For unusual installations or critical situations, you can reach out to the author about consultancy: [Mateus Freira](https://github.com/mateusfreira). This is a personal project, so availability isn't guaranteed; I'll gladly help when I can. For bugs and questions, please open an [issue](https://github.com/mateusfreira/nun-solar-open/issues).

A self-hosted dashboard for an off-grid or solar home:
- live energy flow and the batteries;
- your devices, with automation rules and alerts (Telegram, webhooks);
- cameras, live and with events;
- dashboards you can cast to a TV;
- safety: Tuya gas and smoke detectors (every alarm from their cloud event log, even a short one) and every temperature, with one-click Telegram alerts;
- payback: what your equipment cost, what the house has saved since, and when it pays for itself (from a Felicity inverter's history);
- an equipment library you can ask questions.

* **Frontend:** [Elm](https://elm-lang.org) (`frontend/`), plus a small JavaScript bridge.
* **Backend:** Rust (`backend/`): HTTP API (axum), SQLite storage, rule engine, device connectors.
* **Live updates:** [NunDB](https://github.com/mateusfreira/nun-db). The server writes every new reading and event to NunDB, and browsers watch those keys with a read-only user. On every start NunSolar creates what it needs in NunDB (database, a writer user and a read-only user, permissions), so there is nothing to set up by hand.

## Screenshots

*From the simulated demo home (`NUNSOLAR_DEMO=1`), no real data.*

![Energy flow: solar, inverters, batteries and EcoFlow, live](docs/screenshots/energy-flow.jpg)

| Central dashboard | Device map |
|:---:|:---:|
| ![Central dashboard: live numbers over an illustrated property](docs/screenshots/central-dashboard.jpg) | ![Device map: drag devices onto the house](docs/screenshots/device-map.jpg) |
| **TV dashboard** | **Off-grid planner** |
| ![TV dashboard: big numbers for a TV on the wall](docs/screenshots/tv-dashboard.jpg) | ![Off-grid planner: from your power bills to a full system](docs/screenshots/offgrid-planner.jpg) |

## Videos (in Portuguese)

| [![NunSolar: the app](docs/videos/app.jpg)](https://youtu.be/zjAc64WRm8k) | [![DevTools + AI: getting the inverter data](docs/videos/devtools.jpg)](https://youtu.be/xHCzgjEG6DQ) | [![Off-grid planner](docs/videos/offgrid-planner.jpg)](https://youtu.be/V0h2OcL7SMs) |
|:---:|:---:|:---:|
| **[Criei com IA o APP que controla minha CASA OFF-GRID](https://youtu.be/zjAc64WRm8k)**<br>The app: what it does and how I use it at home (Dec 8, 2026) | **[O vídeo que a Felicity Solar não quer que você veja](https://youtu.be/xHCzgjEG6DQ)**<br>For developers: how I got the inverter data with DevTools + AI (Dec 10, 2026) | **[Quanto custa deixar a CASA TODA off-grid?](https://youtu.be/V0h2OcL7SMs)**<br>The free, open-source off-grid planner ([try it](https://blog.freira.dev/nunsolar-site/offgrid/)) (Dec 15, 2026) |

## Quick start (Docker)

You need:
- **Docker with Compose** (Docker Desktop, OrbStack, or Docker Engine on Linux). Works on x86-64 and ARM (Apple Silicon, Raspberry Pi 4/5).
- **About 6 GB of free disk and 2 GB of RAM** for the first build, which compiles the Rust server and takes 5–15 minutes. The running app needs far less (under 100 MB of RAM).

```sh
git clone https://github.com/mateusfreira/nun-solar-open.git
cd nun-solar-open
docker compose up -d --build
```

Open <http://localhost:3001>. A new installation opens on **Getting started**. There you can connect your devices, or try a simulated home first; the demo never touches your real data.

This starts three containers:
- **nunsolar**, the app, on port 3001;
- **nun-db**, live updates, on port 3012;
- **go2rtc**, camera video, with no port of its own: the browser gets the video through NunSolar.

Useful commands:

```sh
docker compose logs -f nunsolar         # follow the app's log
docker compose ps                       # what is running
docker compose down                     # stop (your data stays)
git pull && docker compose up -d --build   # update to the latest version
```

Your data lives in the Docker volume `nunsolar-data` (the SQLite database). NunDB only relays live values and is set up again on every start, so there is nothing in it to back up. To back up, copy the database out: `docker compose cp nunsolar:/data/nunsolar.db ./nunsolar-backup.db`.

### Other ports

If port 3001 or 3012 is taken on your machine:

```sh
NUNSOLAR_PORT=8080 NUNDB_PORT=3013 docker compose up -d --build
```

### Opening NunSolar from another computer or a phone

The browser talks to two ports on the server: the app (3001) and NunDB (3012), which carries the live updates. Both must be reachable (check the server's firewall), and NunSolar must tell the browser where NunDB is:

```sh
NUNDB_PUBLIC_URL=ws://192.168.1.50:3012 docker compose up -d --build
```

Use your server's address in place of `192.168.1.50`. If NunDB can't be reached, pages still load and refresh every 30 seconds, but nothing moves live.

To reach it from outside your home, prefer a VPN such as [Tailscale](https://tailscale.com) over opening ports to the internet. NunSolar has no login of its own. If you do put it behind an HTTPS reverse proxy, proxy NunDB too and set `NUNDB_PUBLIC_URL=wss://…`, because a page served over HTTPS may not open a plain `ws://` connection.

### Try a simulated home

To run the whole server as a simulated home, with every device already added (for a demo or for development):

```sh
NUNSOLAR_DEMO=1 NUNSOLAR_DEMO_SEED=full docker compose up -d --build
```

Without `NUNSOLAR_DEMO_SEED=full` the simulated home starts empty, and you add the simulated devices on Getting started.

## Cameras

Intelbras cameras and any camera that speaks ONVIF/RTSP work out of the box with the bundled go2rtc:

1. On **Getting started** (or **Devices → Add**), choose **Intelbras / ONVIF camera**.
2. Enter the camera's IP address, user (usually `admin`) and password. **Search** can also find cameras on the network.
3. The camera appears on the **Cameras** page with a snapshot and a live player.

Things to know:
- **The camera must be reachable from the Docker host** on ports 80 (HTTP, snapshots) and 554 (RTSP, video).
- **On macOS** (Docker Desktop or OrbStack), allow the Docker app under **System Settings → Privacy & Security → Local Network**. Without it, containers cannot reach the cameras on your network.
- **Wrong passwords lock you out.** Intelbras and other Dahua-based cameras block a client for about 30 minutes after a few failed logins. If snapshots say "401" with the right password, wait, then try again.
- **Google Nest cameras** need a Google Device Access project (a one-time US$5 fee from Google). Enter its details under **Settings → Google Nest**, then use **Connect**.

## Optional: Bluetooth batteries (XiaoXiang / JBD)

Batteries whose BMS you read with the "XiaoXiang" phone app (JBD boards) are read over Bluetooth by a small helper container. **Linux hosts only**: the helper uses the host's BlueZ, and Docker Desktop and OrbStack on macOS or Windows have no Bluetooth to give it.

On the host, Bluetooth must be on (`systemctl is-active bluetooth`, `bluetoothctl power on`). Then add the second file:

```sh
docker compose -f docker-compose.yml -f docker-compose.bluetooth.yml up -d --build
```

Add the batteries on **Getting started → XiaoXiang batteries**: it scans for nearby batteries. The helper only **reads**: it cannot change a BMS setting or switch its outputs. A battery accepts one Bluetooth connection at a time, so close the phone app while NunSolar reads it.

Without the helper, those batteries show "This server has no Bluetooth helper".


### If the host's Bluetooth radio hangs

Some Bluetooth chips (Intel UART ones, driver `hci_uart`) can hang. BlueZ still says "discovering",
but nothing is heard, so every battery reads "not advertising". `scripts/ble-heal/` is a small host
watchdog (systemd timer, every 3 min). When the helper has been reading for 10 min without hearing a
battery, it scans and counts the chip's HCI events. If there are none, or the adapter is gone, it
reloads the driver and restarts bluetoothd, backing off from 30 min to 6 h between reloads.

```sh
sudo sh scripts/ble-heal/install.sh     # logs: journalctl -u nunsolar-ble-heal
```

Set `BLE_HEAL_MODULE` in the service file if your adapter uses another driver, or leave it empty to
only restart bluetoothd.

## Optional: a local AI model (Ollama)

These features use a language model:
- the Offgrid Library's **Ask**;
- the **camera counters** (e.g. counting eggs in a nest box).

They can use Claude (set your Anthropic API key in **Settings**) or a model that runs on your own machine. To add a local model, add the Ollama file to the same command:

```sh
docker compose -f docker-compose.yml -f docker-compose.ollama.yml up -d --build
```

This adds an [Ollama](https://ollama.com) container, downloads the model on the first start, and points NunSolar at it. **It needs about 8 GB more disk:** the Ollama image is several GB (it bundles GPU libraries), plus the model.

The default model is `qwen2.5vl:3b`, a small model that can also read images (about 3 GB to download, once). Choose another with:

```sh
OLLAMA_MODEL=qwen2.5:7b docker compose -f docker-compose.yml -f docker-compose.ollama.yml up -d
```

- **Speed:** small models run fine on a CPU, slowly: a camera count can take about a minute. With an NVIDIA GPU, uncomment the `deploy` block in `docker-compose.ollama.yml`.
- **Settings win:** values saved on the Settings page (`ollama_url`, `ollama_model`, …) take precedence over the environment.
- **Already have Ollama on another machine?** Skip this file and set its address in **Settings → Assistant & Library LLM** (e.g. `http://my-server:11434`).

You can combine the optional files: `-f docker-compose.yml -f docker-compose.bluetooth.yml -f docker-compose.ollama.yml`.

## Configuration

Every value has a default. With Docker, set them in the shell before `docker compose up`, or in a `.env` file next to `docker-compose.yml`. Without Docker, use environment variables or a `nunsolar.toml` file (copy `nunsolar.example.toml`; point to it with `NUNSOLAR_CONFIG`). Environment variables win over the file.

Device logins, alert settings and the like are set in the app (**Getting started**, **Devices**, **Settings**) and stored in the database.

| Variable | Default | What it is |
|---|---|---|
| `NUNSOLAR_PORT` | `3001` | Docker only: the port the app is published on |
| `NUNDB_PORT` | `3012` | Docker only: the port NunDB is published on |
| `PORT` | `3001` | HTTP port inside the container / without Docker |
| `DB_PATH` | `data/nunsolar.db` | SQLite database. Keep it on a local disk: over a network share (SMB/NFS) every query becomes slow |
| `TIMEZONE` | `America/Sao_Paulo` | Timezone for rules and charts |
| `NUNDB_URL` | `ws://127.0.0.1:3012` | NunDB, as the server reaches it |
| `NUNDB_PUBLIC_URL` | same as `NUNDB_URL` | NunDB, as browsers reach it |
| `NUNDB_ADMIN_USER` / `NUNDB_ADMIN_PASSWORD` | `nun` / `nun-pwd` | NunDB admin login (used at startup to create the database and users). **Change these.** |
| `NUNSOLAR_DEMO` | off | `1` = the whole server is a simulated home |
| `NUNSOLAR_DEMO_SEED` | empty | `full` = the simulated home starts with every device added |
| `NUNSOLAR_READ_ONLY` | off | `1` = look-only: no device polling, no rules, no device commands (for exploring a copy of a real home's database) |
| `GO2RTC_URL` | `http://127.0.0.1:1984` | go2rtc's API (camera video) |
| `JBD_BRIDGE_URL` | `http://127.0.0.1:8477` | The Bluetooth helper; empty = none |
| `OLLAMA_URL` / `OLLAMA_MODEL` | `http://localhost:11434` / `qwen2.5vl:3b` | Local AI model |
| `LLM_PROVIDER` | `claude` | `ollama` = Library and camera counters use the local model |
| `ANTHROPIC_API_KEY` | | Claude, for the Library and the counters |

## Supported devices

- **Solar and storage:** Felicity Solar inverters (local Modbus/Solarman or the FSolar cloud), EcoFlow power stations (EcoFlow developer API keys), SRNE charge controllers (SRNE cloud), XiaoXiang/JBD Bluetooth BMS.
- **Home:** Tuya smart plugs and sensors (local or cloud), TCL air conditioners (TCL Home cloud).
- **Cameras:** Intelbras / any ONVIF camera (through go2rtc), Google Nest cameras.
- **More:** Bambu Lab printers (local network), BYD cars (through a phone bridge).

Each one is added on **Getting started**, which asks for what that brand needs and explains where to find it.

## How collectors work

Each device gets its own **collector**: a small background task that reads that one device and turns what it reports into a batch of readings. Some collectors poll on an interval, some keep a connection open and receive pushes; both send batches the same way.

```text
  Your devices and clouds
  (inverter, EcoFlow, SRNE, Tuya, BMS, cameras…)
        │  poll on an interval (HTTP, Modbus, LAN protocols)
        │  or push (MQTT, ONVIF events, Pub/Sub)
        ▼
 ┌──────────────────────────────┐   one task per device; if it fails it is
 │  Collector  (one per device) │   restarted with a growing wait (30 s → 10 min),
 │  crates/collectors/<brand>   │   and its status shows why (Getting started,
 └──────────────┬───────────────┘   /api/system/status)
                │ ReadingBatch { deviceId, timestamp,
                │                readings: [ {metricName, value, unit} ] }
                ▼
 ┌──────────────────────────────┐
 │  Ingest  (App::on_reading)   │
 │  1. check the batch          │
 │  2. store it ───────────────────────►  SQLite  (history, charts, rules)
 │  3. publish it ─────────────────────►  NunDB   key  nunsolar.readings.<deviceId>
 │  4. mark device "last seen"  │                     │
 │  5. derived readings         │                     │ watched with a
 │     (e.g. battery bank       │                     │ read-only user
 │      estimate) → back to 1   │                     ▼
 └──────────────────────────────┘            Browser (Elm): pages update live
                                              (+ a 30 s poll as a safety net)

 ┌──────────────────────────────┐
 │  Rule engine (every 5 s)     │   reads the latest values from SQLite,
 │  WHEN … DO …                 │   decides which rules fire (cooldowns,
 └──────────────┬───────────────┘   conflicts), runs their actions
                │
                ├──► device command ──► connector ──► your device (e.g. switch a plug)
                ├──► Telegram / webhook
                └──► event ──► SQLite + NunDB  nunsolar.events.last ──► Events page

 Dashboard buttons take the same path: browser → /api/devices/<id>/command → connector → device.
```

- **Adding a device** (Getting started or Devices) starts its collector right away. Editing or deleting it restarts or stops the collector.
- **Demo mode:** every collector is a simulated one reading from the simulated home, so nothing real is contacted.
- **Read-only mode** (`NUNSOLAR_READ_ONLY=1`): no collector, rule engine or command runs.
- **New brands:** a new brand is one crate under `backend/crates/collectors/`, wired in `backend/crates/server/src/connectors.rs`.

## Troubleshooting

- **A device shows no data:** open **Getting started**; each brand shows its collector's status and the last error. `docker compose logs -f nunsolar` shows the same with more detail.
- **Pages load but nothing moves live:** the browser can't reach NunDB. Check `NUNDB_PUBLIC_URL` and that its port is open (see "Opening NunSolar from another computer").
- **The build stops with "no space left on device":** free disk space (`docker system prune` removes old images and build cache), then build again.
- **Cameras show no video:** check `docker compose ps` lists `go2rtc`, and that the Docker host can reach the camera (`ping <camera-ip>`). On macOS, see the **Local Network** permission above.

## Development

You need Rust (stable), Node.js 20+, and NunDB.

```sh
# NunDB (or: cargo install nun-db, then: NUN_USER=nun NUN_PWD=nun-pwd nun-db start)
docker run -d -p 3012:3012 -e NUN_USER=nun -e NUN_PWD=nun-pwd mateusfreira/nun-db

# Frontend
cd frontend && npm install --ignore-scripts && npm run build && cd ..

# Backend, as a simulated home
cd backend
NUNSOLAR_DEMO=1 NUNSOLAR_DEMO_SEED=full NUNSOLAR_FRONTEND_DIR=../frontend/dist DB_PATH=../data/demo.db cargo run
```

Open <http://localhost:3001>. For camera video in development, run go2rtc too (`docker run -d --network host alexxit/go2rtc:1.9.15` on Linux, or its [binary](https://github.com/AlexxIT/go2rtc/releases)).

### Layout
- `frontend/src/Main.elm`: the app shell.
- `frontend/src/Pages/*`: one module per page.
- `frontend/js/`: the browser bridge (NunDB, video players).
- `backend/crates/server`: the HTTP API, the collector manager and the demo.
- `backend/crates/collectors/*`: one crate per device connector (`jbd` also holds the Bluetooth helper, `jbd-bridge`).
- `backend/crates/{core,store,live,rules,demo}`: shared types, SQLite, NunDB live updates, the rule engine and the simulated home.

### Tests

```sh
cd backend && cargo test --workspace     # Rust (the NunDB integration test needs `nun-db` on PATH)
cd frontend && npx elm-test              # Elm
```

## Thanks

People whose suggestions made NunSolar better:
- **carlossimoescampos1**: asked what "100% off-grid" and the 3 days of battery mean in the off-grid planner, which now explains both.

## License

MIT
