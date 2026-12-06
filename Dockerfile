# Builds the backend and the frontend, then runs the backend serving both.
# Used by `make deploy` for Google Cloud Run, which passes the versions
# mise.toml pins (scripts/tool-version).
ARG GHC_VERSION
ARG NODE_VERSION

# --- Backend ---
FROM haskell:${GHC_VERSION}-bookworm AS backend
# zlib is frozen to link the system library, found through pkg-config
RUN apt-get update \
 && apt-get install -y --no-install-recommends pkg-config zlib1g-dev \
 && rm -rf /var/lib/apt/lists/*
WORKDIR /build
# The pinned versions in cabal.project.freeze keep it reproducible.
# Dependencies are built from the package description alone, so this layer
# is reused until they change. It has to be the library's: the executable's
# dependencies include the library, whose modules aren't copied yet.
COPY backend/tender.cabal backend/cabal.project backend/cabal.project.freeze ./
RUN cabal update && cabal build lib:tender --only-dependencies
COPY backend/ ./
RUN cabal build exe:tender \
 && cp "$(cabal list-bin exe:tender)" /build/tender-server

# --- Frontend ---
FROM node:${NODE_VERSION}-bookworm-slim AS frontend
# spago fetches the package set's registry index with git
RUN apt-get update \
 && apt-get install -y --no-install-recommends git ca-certificates \
 && rm -rf /var/lib/apt/lists/*
WORKDIR /build
COPY frontend/package.json frontend/package-lock.json ./
RUN npm ci
COPY frontend/ ./
RUN npx spago bundle \
 && npx parcel build assets/index.html --dist-dir dist --public-url / --no-source-maps \
 && cp assets/og.png dist/og.png

# --- Litestream, which keeps the database in Cloud Storage (deploy/start) ---
FROM debian:bookworm-slim AS litestream
ARG LITESTREAM_VERSION=0.5.19
ARG LITESTREAM_SHA256=35d6df14ea5462e442a56f819318a6fd305ae7d9f8a5d9b71b27662124c2ec87
ADD https://github.com/benbjohnson/litestream/releases/download/v${LITESTREAM_VERSION}/litestream-${LITESTREAM_VERSION}-linux-x86_64.tar.gz /tmp/litestream.tar.gz
RUN echo "${LITESTREAM_SHA256}  /tmp/litestream.tar.gz" | sha256sum -c - \
 && tar -xzf /tmp/litestream.tar.gz -C /usr/local/bin litestream

# --- Runtime ---
FROM debian:bookworm-slim
RUN apt-get update \
 && apt-get install -y --no-install-recommends ca-certificates libgmp10 netbase \
 && rm -rf /var/lib/apt/lists/*
COPY --from=backend /build/tender-server /app/tender-server
COPY --from=frontend /build/dist /app/frontend
COPY --from=litestream /usr/local/bin/litestream /usr/local/bin/litestream
COPY deploy/litestream.yml /app/litestream.yml
COPY deploy/start /app/start
# The database lives in /tmp, in memory on Cloud Run. When the revision sets
# TENDER_REPLICA, deploy/start keeps a copy in Cloud Storage with Litestream
# and restores it on startup. Cloud Run sets PORT.
ENV PORT=8080 \
    TENDER_LOG_FORMAT=json \
    TENDER_STATIC=/app/frontend \
    TENDER_DB=/tmp/tender.db
USER nobody
CMD ["/app/start"]
