# NunSolar: the Elm frontend and the Rust server in one small image.
#   docker build -t nunsolar .                 (the app, the default target)
#   docker build -t nunsolar-ble --target ble . (the Bluetooth helper, Linux hosts)

FROM node:20-bookworm-slim AS frontend
# Elm downloads its packages over HTTPS.
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates && rm -rf /var/lib/apt/lists/*
WORKDIR /src/frontend
COPY frontend/package.json frontend/package-lock.json* ./
# --ignore-scripts: nun-db's Node-only WebSocket add-ons are not needed in the browser bundle
# (and would need a C toolchain); Elm and esbuild ship ready-made binaries.
RUN npm install --ignore-scripts --no-audit --no-fund
COPY frontend/ ./
# Elm fetches packages from GitHub, which sometimes times out: what it already
# downloaded is kept, so a retry continues from there.
RUN for i in 1 2 3; do npm run build && exit 0; echo "build failed, retry $i"; sleep 5; done; exit 1

FROM rust:1-bookworm AS backend
WORKDIR /src/backend
COPY backend/ ./
# The build directory is removed in the same step, so it never stays in a layer.
RUN cargo build --release -p nunsolar-server --bin nunsolar \
 && install -m 0755 target/release/nunsolar /usr/local/bin/nunsolar \
 && rm -rf target

# ── Bluetooth helper (XiaoXiang / JBD batteries): only built with --target ble ──
FROM rust:1-bookworm AS ble-build
RUN apt-get update && apt-get install -y --no-install-recommends libdbus-1-dev pkg-config && rm -rf /var/lib/apt/lists/*
WORKDIR /src/backend
COPY backend/ ./
RUN cargo build --release -p nunsolar-jbd --features ble --bin jbd-bridge \
 && install -m 0755 target/release/jbd-bridge /usr/local/bin/jbd-bridge \
 && rm -rf target

FROM debian:bookworm-slim AS ble
RUN apt-get update && apt-get install -y --no-install-recommends libdbus-1-3 && rm -rf /var/lib/apt/lists/*
COPY --from=ble-build /usr/local/bin/jbd-bridge /usr/local/bin/jbd-bridge
ENV BLE_BRIDGE_LISTEN=127.0.0.1:8477
CMD ["jbd-bridge"]

# ── The app (default target) ──
FROM debian:bookworm-slim
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates poppler-utils && rm -rf /var/lib/apt/lists/*
WORKDIR /app
COPY --from=backend /usr/local/bin/nunsolar /usr/local/bin/nunsolar
COPY --from=frontend /src/frontend/dist /app/frontend/dist
ENV NUNSOLAR_FRONTEND_DIR=/app/frontend/dist DB_PATH=/data/nunsolar.db PORT=3001
EXPOSE 3001
CMD ["nunsolar"]
