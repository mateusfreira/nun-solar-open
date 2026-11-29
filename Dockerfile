FROM node:20-bookworm-slim AS frontend
WORKDIR /src/frontend
COPY frontend/package.json frontend/package-lock.json* ./
RUN npm install --no-audit --no-fund
COPY frontend/ ./
RUN npm run build

FROM rust:1-bookworm AS backend
WORKDIR /src/backend
COPY backend/ ./
RUN cargo build --release -p nunsolar-server

FROM debian:bookworm-slim
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates poppler-utils && rm -rf /var/lib/apt/lists/*
WORKDIR /app
COPY --from=backend /src/backend/target/release/nunsolar /usr/local/bin/nunsolar
COPY --from=frontend /src/frontend/dist /app/frontend/dist
ENV NUNSOLAR_FRONTEND_DIR=/app/frontend/dist DB_PATH=/data/nunsolar.db PORT=3001
EXPOSE 3001
CMD ["nunsolar"]
