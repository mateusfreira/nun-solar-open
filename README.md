# NunSolar (open source)

*[Leia em português](README.pt-BR.md)*

> [!WARNING]
> **This project is vibe coded.** Most of the code was written with AI coding assistants and has not been reviewed line by line. It talks to real equipment: inverters, batteries, charge controllers and smart plugs. Read and check what it does before you use it on your installation, especially any automation that switches devices or changes battery or charger settings. You use it at your own risk (see the [MIT license](LICENSE)).
>
> For unusual installations or critical situations, you can reach out to the author about consultancy: [Mateus Freira](https://github.com/mateusfreira). This is a personal project, so availability isn't guaranteed; I'll gladly help when I can. For bugs and questions, please open an [issue](https://github.com/mateusfreira/nun-solar-open/issues).

A self-hosted dashboard for an off-grid or solar home:
- live energy flow and the batteries;
- your devices, with automation rules and alerts;
- cameras;
- dashboards you can cast to a TV;
- an equipment library you can ask questions;
- an optional voice/chat assistant.

* **Frontend:** [Elm](https://elm-lang.org) (`frontend/`), plus a small JavaScript bridge.
* **Backend:** Rust (`backend/`): HTTP API (axum), SQLite storage, rule engine, device connectors.
* **Live updates:** [NunDB](https://github.com/mateusfreira/nun-db). The server writes every new reading and event to NunDB, and browsers watch those keys with a read-only user. On every start NunSolar creates what it needs in NunDB (database, a writer user and a read-only user, permissions), so there is nothing to set up by hand.

## Quick start (Docker)

You need Docker with Compose. One command starts NunDB and NunSolar:

```sh
docker compose up -d --build
```

Open <http://localhost:3001>. A new installation opens on **Getting started**. There you can connect your devices, or try a simulated home first; the demo never touches your real data.

To run a whole server as a simulated home (for a demo or for development):

```sh
NUNSOLAR_DEMO=1 docker compose up -d --build
```

Opening NunSolar from another computer? The browser connects to NunDB directly, so tell it where NunDB is:

```sh
NUNDB_PUBLIC_URL=ws://<this-machine>:3012 docker compose up -d --build
```

Stop with `docker compose down`. Your data stays in the Docker volumes `nunsolar-data` and `nundb-data`.

### Optional: a local AI model (Ollama)

These run on a language model:
- the Offgrid Library's **Ask**;
- the **camera counters** (e.g. counting eggs in a nest box);
- the **Freira assistant**.

They can use Claude (set your Anthropic API key in Settings) or a model that runs on your own machine. To add a local model, add the second file to the same command:

```sh
docker compose -f docker-compose.yml -f docker-compose.ollama.yml up -d --build
```

This adds an [Ollama](https://ollama.com) container, downloads the model on the first start (a few GB, once), and points NunSolar at it.

The default model is `qwen2.5vl:3b`, a small model that can also read images. Choose another with:

```sh
OLLAMA_MODEL=qwen2.5:7b docker compose -f docker-compose.yml -f docker-compose.ollama.yml up -d
```

- **Speed:** small models run fine on a CPU, slowly: a camera count can take about a minute. With an NVIDIA GPU, uncomment the `deploy` block in `docker-compose.ollama.yml`.
- **Settings win:** values saved on the Settings page (`ollama_url`, `ollama_model`, …) take precedence over the environment.
- **Already have Ollama on another machine?** Skip the overlay and set its address in Settings → Assistant (e.g. `http://my-server:11434`).

## Configuration

Every value has a default. Set them as environment variables, or in a `nunsolar.toml` file (copy `nunsolar.example.toml`; point to it with `NUNSOLAR_CONFIG`). Environment variables win over the file. Device credentials, alert settings and the like are set in the app (Settings, Devices) and stored in the database.

| Variable | Default | What it is |
|---|---|---|
| `PORT` | `3001` | HTTP port |
| `DB_PATH` | `data/nunsolar.db` | SQLite database. Keep it on a local disk: over a network share (SMB/NFS) every query becomes slow |
| `TIMEZONE` | `America/Sao_Paulo` | Timezone for rules and charts |
| `NUNDB_URL` | `ws://127.0.0.1:3012` | NunDB, as the server reaches it |
| `NUNDB_PUBLIC_URL` | same as `NUNDB_URL` | NunDB, as browsers reach it |
| `NUNDB_ADMIN_USER` / `NUNDB_ADMIN_PASSWORD` | `nun` / `nun-pwd` | NunDB admin login (used at startup to create the database and users). **Change these.** |
| `NUNSOLAR_DEMO` | off | `1` = the whole server is a simulated home |
| `NUNSOLAR_READ_ONLY` | off | `1` = look-only: no device polling, no rules, no device commands (for exploring a copy of a real home's database) |
| `OLLAMA_URL` / `OLLAMA_MODEL` | `http://localhost:11434` / `qwen2.5vl:3b` | Local AI model |
| `LLM_PROVIDER` | `claude` | `ollama` = Library and camera counters use the local model |
| `ANTHROPIC_API_KEY` | | Claude, for the Library, counters and assistant |

## Supported devices

- **Solar and storage:** Felicity Solar inverters (local Modbus/Solarman or the FSolar cloud), EcoFlow power stations, SRNE charge controllers, XiaoXiang/JBD Bluetooth BMS.
- **Home:** Tuya smart plugs and sensors (local or cloud), TCL air conditioners.
- **Cameras:** Intelbras / any ONVIF camera (through go2rtc), Google Nest cameras.
- **More:** Bambu Lab printers, BYD cars (through a phone bridge), Bluetooth label printers.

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

## Development

```sh
# NunDB (or: cargo install nun-db, then: NUN_USER=nun NUN_PWD=nun-pwd nun-db start)
docker run -d -p 3012:3012 -e NUN_USER=nun -e NUN_PWD=nun-pwd mateusfreira/nun-db

# Frontend
cd frontend && npm install && npm run build && cd ..

# Backend, as a simulated home
cd backend
NUNSOLAR_DEMO=1 NUNSOLAR_DEMO_SEED=full NUNSOLAR_FRONTEND_DIR=../frontend/dist DB_PATH=../data/demo.db cargo run
```

### Layout
- `frontend/src/Main.elm`: the app shell.
- `frontend/src/Pages/*`: one module per page.
- `frontend/js/`: the browser bridge (NunDB, video players, microphone).
- `backend/crates/server`: the HTTP API, the collector manager and the demo.
- `backend/crates/collectors/*`: one crate per device connector.
- `backend/crates/{core,store,live,rules,demo}`: shared types, SQLite, NunDB live updates, the rule engine and the simulated home.

### Tests

```sh
cd backend && cargo test --workspace     # Rust (the NunDB integration test needs `nun-db` on PATH)
cd frontend && npx elm-test              # Elm
```

## License

MIT
