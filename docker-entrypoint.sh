#!/bin/bash
set -e

# If running as root, fix bind-mount ownership and re-exec as ad4m user
if [ "$(id -u)" = "0" ]; then
    chown -R ad4m:ad4m /data
    exec gosu ad4m "$0" "$@"
fi

# The executor listens on 0.0.0.0 in this container. Without an admin credential,
# a caller with no token on a network listener is anonymous (#1059), so nothing in
# this script (agent setup, model registration, the WE frontend) could act as the
# operator. Fail here, before anything starts, instead of halfway through setup.
if [ -z "${ADMIN_CREDENTIAL:-}" ]; then
    echo "ERROR: ADMIN_CREDENTIAL is not set." >&2
    echo "       Set it to a long random secret and restart the container." >&2
    exit 1
fi

# ── First-run init ──────────────────────────────────────────────────────────
# Use the Docker seed (local bootstrap languages, no external dependencies)
# unless the operator supplies a custom seed via NETWORK_BOOTSTRAP_SEED.
SEED_FILE="${NETWORK_BOOTSTRAP_SEED:-/opt/ad4m/docker_seed.json}"

if [ ! -f /data/mainnet_seed.seed ]; then
    echo "Initializing AD4M data directory..."
    ad4m-executor init --data-path /data --network-bootstrap-seed "${SEED_FILE}"
fi

# Pre-populate language bundles on disk so the executor finds them
# without needing to fetch from any external language-language store.
# Runs on every boot but only copies bundles that don't already exist,
# so language upgrades in a new image get picked up while runtime state
# in existing language directories stays untouched.
if [ -d /opt/ad4m/bootstrap-languages ]; then
    seeded=0
    for lang_dir in /opt/ad4m/bootstrap-languages/*/; do
        lang_hash=$(basename "${lang_dir}")
        target="/data/ad4m/languages/${lang_hash}"
        if [ ! -f "${target}/bundle.js" ]; then
            mkdir -p "${target}"
            cp "${lang_dir}bundle.js" "${target}/bundle.js"
            seeded=$((seeded + 1))
        fi
    done
    [ "${seeded}" -gt 0 ] && echo "Pre-seeded ${seeded} bootstrap language bundle(s)."
fi

# The language-language serves the bootstrap languages' bundles and metadata
# from files: its shared mode (`storagePath`, see
# bootstrap-languages/local/language-language.js), pointed at a directory in
# its own storage directory. Every boot copies the bootstrap entries in again
# (so applyTemplateAndPublish finds them) and keeps the languages published at
# runtime, which live in the same directory. A `storagePath` the operator set
# in settings.json stays, and gets the entries; other settings stay too.
LL_SEED=/opt/ad4m/language-language-store
if [ -f "${LL_SEED}/address.txt" ]; then
    LL_ADDR=$(cat "${LL_SEED}/address.txt")
    LL_DIR="/data/ad4m/languages/${LL_ADDR}"
    LL_SETTINGS="${LL_DIR}/settings.json"
    LL_STORE="${LL_DIR}/store"
    mkdir -p "${LL_DIR}"
    if [ -f "${LL_SETTINGS}" ]; then
        if ! configured=$(jq -r '.storagePath | strings | select(. != "")' "${LL_SETTINGS}"); then
            echo "ERROR: ${LL_SETTINGS} is not a JSON object; fix or remove it" >&2
            exit 1
        fi
        if [ -n "${configured}" ]; then
            LL_STORE="${configured}"
        else
            jq --arg p "${LL_STORE}" '.storagePath = $p' "${LL_SETTINGS}" > "${LL_SETTINGS}.tmp"
            mv "${LL_SETTINGS}.tmp" "${LL_SETTINGS}"
        fi
    else
        jq -n --arg p "${LL_STORE}" '{storagePath: $p}' > "${LL_SETTINGS}"
    fi
    mkdir -p "${LL_STORE}"
    cp "${LL_SEED}"/meta-*.json "${LL_SEED}"/bundle-*.js "${LL_STORE}/"
    echo "Seeded the language-language store ${LL_STORE} for ${LL_ADDR}"
fi

# ── Build executor args ─────────────────────────────────────────────────────
# The executor reads the credential from the environment: a flag value would stay
# visible in its process arguments (`ps`) for as long as it runs.
export AD4M_ADMIN_CREDENTIAL="$ADMIN_CREDENTIAL"
EXTRA_ARGS=()

if [ "${ENABLE_MULTI_USER:-}" = "true" ]; then
    EXTRA_ARGS+=(--enable-multi-user true)
fi

if [ "${ENABLE_MCP:-}" = "true" ]; then
    EXTRA_ARGS+=(--enable-mcp true --mcp-port "${MCP_PORT:-3001}")
fi

# Only override holochain when explicitly set.
# Executor default: true (Holochain conductor starts).
# CLI flag renamed from --run-holochain to --connect-holochain in v2.9.5.
if [ "${RUN_HOLOCHAIN:-}" = "true" ]; then
    EXTRA_ARGS+=(--connect-holochain true)
elif [ "${RUN_HOLOCHAIN:-}" = "false" ]; then
    EXTRA_ARGS+=(--connect-holochain false)
fi

# ── Agent auto-generation + auto-unlock ─────────────────────────────────────
# On first boot, if AGENT_PASSPHRASE is set, auto-generate the agent.
# On subsequent boots (agent already initialised), auto-unlock with the same
# passphrase so multi-user signup/login (which requires the wallet's `main`
# secret key to sign JWTs) works without a manual `agent unlock` step.
# If AGENT_PASSPHRASE is not set and the agent is not yet initialised, the
# container fails fast so the operator knows they forgot to supply it.

AD4M_CLI_URL="http://localhost:12000"

run_ad4m_cli() {
    ad4m --executor-url "${AD4M_CLI_URL}" --admin-credential "${ADMIN_CREDENTIAL}" "$@"
}

wait_for_executor() {
    echo "Waiting for AD4M executor to be ready..."
    local attempt=0
    local max_attempts=120  # 2 minutes
    until curl -sf "http://localhost:12000/" >/dev/null 2>&1; do
        # The guard at the top already refuses an empty ADMIN_CREDENTIAL, so
        # this only sees credentialed starts: if the executor exits (bad
        # config, a value it rejects), fail with its exit code.
        if ! kill -0 "${EXECUTOR_PID}" 2>/dev/null; then
            wait "${EXECUTOR_PID}"
            exit $?
        fi
        attempt=$(( attempt + 1 ))
        if [ "${attempt}" -ge "${max_attempts}" ]; then
            echo "ERROR: AD4M executor did not become ready within 120 seconds." >&2
            exit 1
        fi
        sleep 1
    done
    echo "AD4M executor is ready."
}

# Extract a boolean flag from the CLI's agent status output.
# The CLI has a deserialization bug that wraps the raw JSON in an error
# message, so all fields land on ONE line. We must extract the boolean
# value anchored to the specific flag name, not just any true/false.
extract_agent_flag() {
    # $1 = raw output, $2 = flag name (e.g. isInitialized, isUnlocked)
    local cleaned flag_name="$2"
    # Strip ANSI escape codes
    cleaned=$(printf '%s' "$1" | sed $'s/\x1b\\[[0-9;]*m//g')

    # 1) JSON format: "flagName":true  or  "flagName": false
    local val
    val=$(printf '%s' "${cleaned}" \
        | grep -oE "\"${flag_name}\"[[:space:]]*:[[:space:]]*(true|false)" \
        | grep -oE '(true|false)' | head -1)
    if [ -n "${val}" ]; then
        echo "${val}"
        return
    fi

    # 2) snake_case CLI table:  is_unlocked: true  (+ known typo)
    local snake
    snake=$(printf '%s' "${flag_name}" | sed 's/\([A-Z]\)/_\L\1/g')
    local pattern="${snake}"
    # HACK: the CLI's status output has a known typo: "is_initiliazed"
    # (missing second 'i'). Match both correct and misspelled forms until
    # the CLI is fixed upstream. Track: https://github.com/coasys/ad4m/issues/XXX
    [ "${flag_name}" = "isInitialized" ] && pattern="${pattern}|is_initiliazed|initiliazed"

    val=$(printf '%s' "${cleaned}" \
        | grep -oE "(${pattern})[[:space:]]*:[[:space:]]*(true|false)" \
        | grep -oE '(true|false)' | head -1)
    echo "${val}"
}

maybe_setup_agent() {
    local status_output is_initialized is_unlocked
    status_output=$(run_ad4m_cli agent status 2>&1 || true)
    is_initialized=$(extract_agent_flag "${status_output}" isInitialized)
    is_unlocked=$(extract_agent_flag "${status_output}" isUnlocked)

    if [ -z "${is_initialized}" ]; then
        echo "WARNING: could not parse agent status. Raw output follows:" >&2
        echo "${status_output}" >&2
        return
    fi

    if [ "${is_initialized}" != "true" ]; then
        # Agent needs first-run generation.
        if [ -z "${AGENT_PASSPHRASE:-}" ]; then
            echo "ERROR: Agent is not initialised and AGENT_PASSPHRASE is not set." >&2
            echo "       Set the AGENT_PASSPHRASE environment variable and restart the container." >&2
            kill "${EXECUTOR_PID}" 2>/dev/null || true
            exit 1
        fi
        echo "Generating AD4M agent..."
        run_ad4m_cli agent generate --passphrase "${AGENT_PASSPHRASE}" 2>&1 || true
        local post_output post_initialized
        post_output=$(run_ad4m_cli agent status 2>&1 || true)
        post_initialized=$(extract_agent_flag "${post_output}" isInitialized)
        if [ "${post_initialized}" != "true" ]; then
            echo "ERROR: agent generate did not initialise the agent. Raw status:" >&2
            echo "${post_output}" >&2
            kill "${EXECUTOR_PID}" 2>/dev/null || true
            exit 1
        fi
        echo "AD4M agent generated."
        return
    fi

    # Agent is initialised. Unlock the wallet if a passphrase was provided
    # and it's not already unlocked.
    if [ "${is_unlocked}" = "true" ]; then
        echo "Agent already initialised and unlocked."
        return
    fi

    if [ -z "${AGENT_PASSPHRASE:-}" ]; then
        echo "WARNING: Agent is initialised but locked, and AGENT_PASSPHRASE is not set." >&2
        echo "         Set AGENT_PASSPHRASE to auto-unlock on boot, or run 'ad4m agent unlock' manually." >&2
        return
    fi

    echo "Unlocking AD4M agent..."
    local unlock_args=(agent unlock --passphrase "${AGENT_PASSPHRASE}")
    if [ "${RUN_HOLOCHAIN:-}" = "false" ]; then
        unlock_args+=(--holochain false)
    fi
    local unlock_output
    unlock_output=$(run_ad4m_cli "${unlock_args[@]}" 2>&1 || true)

    # The CLI has a deserialization bug that wraps the JSON response in
    # an error message. Check the actual isUnlocked field rather than
    # looking for "Agent unlocked" text output.
    local post_unlock post_unlocked
    post_unlock=$(run_ad4m_cli agent status 2>&1 || true)
    post_unlocked=$(extract_agent_flag "${post_unlock}" isUnlocked)
    if [ "${post_unlocked}" = "true" ]; then
        echo "AD4M agent unlocked."
    else
        echo "WARNING: agent unlock may have failed (isUnlocked=${post_unlocked:-<empty>}). Raw output:" >&2
        echo "${unlock_output}" >&2
    fi
}

# Rewrite the bootstrap languages' meta files in the language-language store so
# Expression.author (and data.author) is the container agent's DID.
# generate-seed.mjs hashes local bootstrap-language files (own deploy) and
# cannot know that DID at image build time. Runtime already trusts the local
# DID via get_trusted_agents(); the install path still requires
# language_author == that DID (or a seed trustedAgent). Empty author fails
# with AgentIsUntrusted. The language reads the files on every request, so the
# rewrite takes effect while the executor runs.
stamp_bootstrap_language_authors() {
    local did
    # LL_STORE: the store the seeding above chose (a configured storagePath, or the default).
    if [ -z "${LL_STORE:-}" ]; then
        return 0
    fi

    local status_output
    status_output=$(run_ad4m_cli agent status 2>&1 || true)
    did=$(printf '%s' "${status_output}" | sed $'s/\x1b\\[[0-9;]*m//g' | grep -oE 'did:key:z[A-Za-z0-9]+' | head -1)
    if [ -z "${did}" ]; then
        echo "ERROR: could not read agent DID; cannot stamp bootstrap language authors." >&2
        return 1
    fi

    # Only the bootstrap languages' meta: a language published at runtime
    # keeps the author that signed it.
    local seed_meta target
    for seed_meta in "${LL_SEED}"/meta-*.json; do
        target="${LL_STORE}/$(basename "${seed_meta}")"
        if ! jq -c --arg did "${did}" '.author = $did | .data.author = $did' \
            "${seed_meta}" > "${target}.tmp"; then
            echo "ERROR: jq failed to stamp ${target} with ${did}" >&2
            rm -f "${target}.tmp"
            return 1
        fi
        mv "${target}.tmp" "${target}"
    done
    echo "Stamped bootstrap language meta authors as ${did}"
}

# ── AI endpoints from the environment ─────────────────────────────────────────
# setup_ai_models and the AD4M_AI_* variables it reads: docker/ai-env.sh.
ws_rpc() {
    local msg_type="$1" params="$2" msg_id="${3:-1}"
    # Percent-encode the credential for the query string. Axum's Query
    # extractor decodes '+' as space (x-www-form-urlencoded), so a raw
    # credential containing '+' would fail the exact-match check.
    local encoded_token
    encoded_token=$(jq -rn --arg t "${ADMIN_CREDENTIAL}" '$t | @uri')
    printf '{"id":"%s","type":"%s","params":%s}\n' "${msg_id}" "${msg_type}" "${params}" \
        | websocat -n1 "ws://localhost:12000/api/v1/ws?token=${encoded_token}" 2>/dev/null
}

# shellcheck source=docker/ai-env.sh
. /usr/local/lib/ad4m/ai-env.sh

# ensure_storage_secret: the executor's storage secret on the data volume (docker/
# storage-secret.sh). Without one `ad4m-executor run` starts sealed and every call below
# would be refused `storage-sealed`.
# shellcheck source=docker/storage-secret.sh
. /usr/local/lib/ad4m/storage-secret.sh

# ── Global discovery space (create on first boot, inject URL into WE) ───
setup_global_space() {
    local we_dist="/opt/ad4m/we-dist"

    # Skip if WE not bundled
    if [ -f "${we_dist}/SKIPPED" ] || [ ! -f "${we_dist}/index.html" ]; then
        return
    fi

    local url_file="/data/global_space_url"
    local neighbourhood_url

    if [ -f "${url_file}" ]; then
        neighbourhood_url=$(cat "${url_file}")
        echo "Using existing global space: ${neighbourhood_url}"
    else
        echo "Creating global discovery space..."

        # Extract link language hash from the Docker seed
        local link_lang
        link_lang=$(grep -A1 'knownLinkLanguages' /opt/ad4m/docker_seed.json | grep -oE '(Qm|bafk)[A-Za-z0-9]+' | head -1 || true)

        if [ -z "${link_lang}" ]; then
            echo "WARNING: could not extract link language from docker_seed.json" >&2
            return
        fi

        # Create a perspective
        local perspective_output perspective_uuid
        perspective_output=$(run_ad4m_cli perspectives add "Global Space" 2>&1 || true)
        perspective_uuid=$(printf '%s' "${perspective_output}" | sed $'s/\x1b\\[[0-9;]*m//g' | grep -oE '[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}' | head -1)

        if [ -z "${perspective_uuid}" ]; then
            echo "WARNING: could not create perspective for global space. Raw output:" >&2
            echo "${perspective_output}" >&2
            return
        fi

        # Publish as neighbourhood using the Docker bootstrap link language
        local neighbourhood_output
        neighbourhood_output=$(run_ad4m_cli neighbourhoods create "${perspective_uuid}" "${link_lang}" 2>&1 || true)
        neighbourhood_url=$(printf '%s' "${neighbourhood_output}" | sed $'s/\x1b\\[[0-9;]*m//g' | grep -oE 'neighbourhood://[A-Za-z0-9]+' | head -1)

        if [ -z "${neighbourhood_url}" ]; then
            echo "WARNING: could not publish global space. Raw output:" >&2
            echo "${neighbourhood_output}" >&2
            return
        fi

        # Persist for subsequent boots
        echo "${neighbourhood_url}" > "${url_file}"
        echo "Global space created: ${neighbourhood_url}"
    fi

    # Inject hosting config into WE index.html (idempotent)
    if [ -n "${neighbourhood_url}" ]; then
        sed -i '/__WE_HOSTING_CONFIG/d' "${we_dist}/index.html"
        sed -i "s|</head>|<script>window.__WE_HOSTING_CONFIG={globalSpaceUrl:\"${neighbourhood_url}\"};</script></head>|" \
          "${we_dist}/index.html"
    fi
}

# ── Auto-auth: inject ad4m-connect credentials into WE so it skips interactive login ──
inject_we_auth() {
    local we_dist="/opt/ad4m/we-dist"

    if [ -f "${we_dist}/SKIPPED" ] || [ ! -f "${we_dist}/index.html" ]; then
        return
    fi

    # Remove previous injection (idempotent on restart — strip the tag, keep the rest of the line)
    sed -i 's|<script id="__AD4M_AUTO_AUTH">[^<]*</script>||g' "${we_dist}/index.html"

    # Two-stage escaping:
    #   1. JavaScript string literal: \ → \\  and  ' → \'
    #   2. sed replacement string:    \ → \\  and  & → \&  and  | → \|
    local safe_cred
    safe_cred=$(printf '%s' "${ADMIN_CREDENTIAL}" | sed "s/\\\\/\\\\\\\\/g; s/'/\\\\'/g" | sed 's/[\\&|]/\\&/g')

    sed -i "s|</head>|<script id=\"__AD4M_AUTO_AUTH\">localStorage.setItem('ad4m-token','${safe_cred}');localStorage.setItem('ad4m-url',window.location.origin);</script></head>|" \
      "${we_dist}/index.html"
    echo "Injected auto-auth credentials into WE frontend."
}

# ── WE reverse proxy (Caddy: static files + executor API on one origin) ───
WE_PID=""
start_we_server() {
    local we_dist="/opt/ad4m/we-dist"
    local we_port="${WE_PORT:-8080}"

    if [ -f "${we_dist}/SKIPPED" ] || [ ! -f "${we_dist}/index.html" ]; then
        echo "WE frontend not bundled — skipping reverse proxy."
        return
    fi

    local caddyfile="/tmp/Caddyfile"
    cat > "${caddyfile}" <<CADDYEOF
{
    admin off
}

:${we_port} {
    handle /health {
        reverse_proxy localhost:12000
    }

    handle /api/* {
        reverse_proxy localhost:12000
    }

    # Flux assets referenced as root-relative paths from inside the /apps/flux/ iframe
    handle /audio-processor.js {
        root * /opt/ad4m/flux-dist
        file_server
    }
    handle /icon.png {
        root * /opt/ad4m/flux-dist
        file_server
    }

    handle_path /apps/flux/* {
        root * /opt/ad4m/flux-dist
        try_files {path} /index.html
        file_server
        header -X-Frame-Options
    }

    handle {
        root * ${we_dist}
        try_files {path} /index.html
        file_server
    }
}
CADDYEOF

    echo "Starting Caddy reverse proxy on port ${we_port}..."
    caddy run --config "${caddyfile}" --adapter caddyfile &
    WE_PID=$!
    echo "WE frontend + API proxy serving at http://0.0.0.0:${we_port}/"
}

# ── Local AI shipped in the image (INCLUDE_MODELS=true) ──────────────────────
seed_local_ai /opt/ad4m/local-ai-state /opt/ad4m/local-ai /data/local-ai

# ── Storage secret: first start creates /data/storage-secret, later starts reuse it;
#    sealed data without it refuses to start (a new secret could not open it) ────────────
ensure_storage_secret /data

# ── Start executor in background, auto-generate agent, then wait ────────────
ad4m-executor run \
    --app-data-path /data \
    --localhost false \
    --run-dapp-server false \
    "${EXTRA_ARGS[@]}" \
    "$@" &

EXECUTOR_PID=$!

# Forward SIGTERM/SIGINT to all child processes so Docker can stop cleanly.
# Installed immediately after EXECUTOR_PID assignment so the executor receives
# graceful shutdown signals during readiness/bootstrap (PID 1 ignores
# untrapped SIGTERM).
cleanup() {
    kill -TERM "${EXECUTOR_PID}" 2>/dev/null
    [ -n "${WE_PID}" ] && kill -TERM "${WE_PID}" 2>/dev/null
}
trap cleanup TERM INT

wait_for_executor
maybe_setup_agent
stamp_bootstrap_language_authors
setup_ai_models || true
setup_global_space
inject_we_auth
start_we_server

# Wait for executor to exit; propagate its exit code.
wait "${EXECUTOR_PID}"
