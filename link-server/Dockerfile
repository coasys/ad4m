# The link server as a container image. Build from the repo root: the membrane check is the Rust
# code of `ad4m-identity-core`, built here as `@coasys/identity-wasm`.
#
#   docker build -f link-server/Dockerfile -t link-server .
#   docker run -p 3456:3456 -v link-server-data:/data link-server

# `@coasys/identity-wasm` (identity-wasm/pkg): `scripts/build.mjs` on the image's own one-member
# workspace, with the repo's lockfile. The crates inherit `[workspace.lints]`, so that workspace
# repeats the root Cargo.toml's lint table. WASM_BINDGEN_VERSION is the version Cargo.lock pins
# for the `wasm-bindgen` crate; the build script stops when the two differ.
FROM rust:1.96.1-bookworm AS wasm
ARG WASM_BINDGEN_VERSION=0.2.127
RUN rustup target add wasm32-unknown-unknown \
    && cargo install wasm-bindgen-cli --version "$WASM_BINDGEN_VERSION" --locked
COPY --from=node:22-slim /usr/local/bin/node /usr/local/bin/node
WORKDIR /src
COPY Cargo.lock ./
COPY ad4m-hash-chain ad4m-hash-chain
COPY ad4m-identity-core ad4m-identity-core
COPY identity-wasm/scripts identity-wasm/scripts
RUN printf '[workspace]\nresolver = "2"\nmembers = ["ad4m-identity-core"]\n\n[workspace.lints.rust]\nwarnings = "deny"\n' > Cargo.toml \
    && node identity-wasm/scripts/build.mjs

FROM node:22-slim AS build
# The server's path to the package, `../../identity-wasm/pkg` from src/ and dist/.
WORKDIR /app/link-server
# build-essential + python3: better-sqlite3 falls back to compiling its
# native addon from source when no prebuilt binary matches the image's
# platform/Node ABI.
RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential python3 \
    && rm -rf /var/lib/apt/lists/*
COPY link-server/package*.json ./
RUN npm ci
COPY --from=wasm /src/identity-wasm/pkg/ /app/identity-wasm/pkg/
COPY link-server/tsconfig.json ./
COPY link-server/src/ ./src/
COPY link-server/tests/ ./tests/
RUN npm run build

# The server's tests on the same package and Node. A plain build skips this stage;
# `docker build --target test` runs it, and the image workflow does before it publishes.
FROM build AS test
RUN npm test

# Strip devDependencies (typescript, tsx, @types/*) now that the build is
# done, so the compiled native addon ships without dragging the toolchain
# (or build-essential) into the runtime image.
FROM build AS runtime-deps
RUN npm prune --omit=dev

FROM node:22-slim
WORKDIR /app/link-server
COPY link-server/package*.json ./
COPY --from=runtime-deps /app/link-server/node_modules/ ./node_modules/
COPY --from=build /app/link-server/dist/ ./dist/
COPY --from=wasm /src/identity-wasm/pkg/identity.js /src/identity-wasm/pkg/identity_bg.wasm /app/identity-wasm/pkg/
RUN mkdir -p /data && chown -R node:node /data /app
EXPOSE 3456
VOLUME /data
# PORT, DATA_DIR, AUTO_ADMIT read from env vars
# (see src/index.ts parseArgs). Defaults: port 3456, data ./data.
ENV DATA_DIR=/data
USER node
HEALTHCHECK --interval=30s --timeout=5s --start-period=5s --retries=3 \
  CMD node -e "fetch('http://localhost:'+(process.env.PORT||3456)+'/health').then(r=>{if(!r.ok)throw r.status}).catch(()=>process.exit(1))"
CMD ["node", "dist/index.js"]
