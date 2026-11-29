# NunSolar (open source)

A self-hosted dashboard for an off-grid / solar home: live energy flow,
batteries, devices, automation rules, cameras, TV dashboards and an equipment
library.

* **Frontend:** [Elm](https://elm-lang.org) (`frontend/`), with a small JS bridge for live updates.
* **Backend:** Rust (`backend/`): axum HTTP API, SQLite storage, rule engine, device collectors.
* **Live updates:** [NunDB](https://github.com/mateusfreira/nun-db). The server writes each new reading
  and event to NunDB, and browsers watch those keys with a read-only user. On every start the server
  creates what it needs in NunDB (database, writer and read-only users, permissions).

## Quick start (Docker)

```sh
docker compose up --build
# open http://localhost:3001
```

Try it with a simulated home first: `NUNSOLAR_DEMO=1 docker compose up --build`.
A normal installation also has a demo under **Getting started**. It runs separately
from your real data.

## Development

```sh
# NunDB (or: cargo install nun-db)
docker run -p 3012:3012 -e NUN_USER=nun -e NUN_PWD=nun-pwd mateusfreira/nun-db

cd frontend && npm install && npm run build && cd ..
cd backend && NUNSOLAR_DEMO=1 NUNSOLAR_DEMO_SEED=full NUNSOLAR_FRONTEND_DIR=../frontend/dist DB_PATH=../data/demo.db cargo run
```

Configuration: copy `nunsolar.example.toml` to `nunsolar.toml`. Every value has a default,
and environment variables override the file.

## Tests

```sh
cd backend && cargo test --workspace     # Rust unit + NunDB integration tests (needs `nun-db` on PATH)
cd frontend && npx elm-test              # Elm unit tests
```

## Integrations

Felicity Solar inverters, EcoFlow power stations, SRNE charge controllers,
XiaoXiang/JBD Bluetooth BMS, Tuya plugs and sensors, TCL air conditioners,
Intelbras/ONVIF and Google Nest cameras, Bambu Lab printers and BYD cars (through a bridge).

## License

MIT
