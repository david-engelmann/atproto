#!/usr/bin/env bash
# Start the official @atproto/dev-env multi-PDS network for Spaces interop
# (test/test_space_live.ml): PLC + two PDSes that host spaces
# (bluesky-social/atproto#6031), seeded with alice/bob/carol on each and a
# lexicon authority publishing the com.example.group space type.
#
# No Postgres or Redis. Node >= 22.22.3 runs it on this machine; with
# SPACE_ENV_DOCKER=1 it runs in a node:24 container named
# atproto-space-env instead (run the OCaml tests in a container with
# --network container:atproto-space-env so localhost matches).
#
#   ./scripts/local-spaces.sh up | down | env | logs
#   eval "$(./scripts/local-spaces.sh env)"; dune exec -- test/test_space_live.exe
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DIR="${ROOT}/docker/space-env"
PID_FILE="${DIR}/space-env.pid"
LOG_FILE="${DIR}/space-env.log"
ENV_FILE="${DIR}/generated.env"
CONTAINER="${SPACE_ENV_CONTAINER:-atproto-space-env}"
NODE_IMAGE="${SPACE_ENV_NODE_IMAGE:-node:24-bookworm}"
INTROSPECT="http://localhost:2581/"
BIN="node_modules/@atproto/dev-env/dist/bin-multi-pds.js"

log() { printf '%s\n' "$*"; }
die() { printf 'local-spaces: %s\n' "$*" >&2; exit 1; }

docker_mode() { [[ "${SPACE_ENV_DOCKER:-0}" == "1" ]]; }

node_ok() {
  command -v node >/dev/null 2>&1 || return 1
  node -e '
    const [a, b] = process.versions.node.split(".").map(Number);
    process.exit(a > 24 || (a === 24 && b >= 11) || (a === 22 && b >= 22) ? 0 : 1);
  '
}

# Run a Node one-liner where the network is (host or container).
node_eval() {
  if docker_mode; then
    docker exec "${CONTAINER}" node -e "$1"
  else
    node -e "$1"
  fi
}

logs_text() {
  if docker_mode; then
    docker logs "${CONTAINER}" 2>&1 || true
  else
    cat "${LOG_FILE}" 2>/dev/null || true
  fi
}

running() {
  if docker_mode; then
    [[ "$(docker inspect -f '{{.State.Running}}' "${CONTAINER}" 2>/dev/null)" == "true" ]]
  else
    [[ -f "${PID_FILE}" ]] && kill -0 "$(cat "${PID_FILE}")" 2>/dev/null
  fi
}

start() {
  if docker_mode; then
    docker rm -f "${CONTAINER}" >/dev/null 2>&1 || true
    docker run -d --name "${CONTAINER}" \
      -v "${DIR}/package.json:/app/package.json:ro" \
      -v "${DIR}/package-lock.json:/app/package-lock.json:ro" \
      -v atproto-space-env-node:/app/node_modules \
      -w /app -e NODE_ENV=development "${NODE_IMAGE}" \
      sh -c "npm ci --no-fund --no-audit >/dev/null && exec node --enable-source-maps ${BIN} 2" \
      >/dev/null
    log "started ${CONTAINER} (${NODE_IMAGE})"
  else
    node_ok || die "Node.js ^22.22.3 or >= 24.11 is required (or SPACE_ENV_DOCKER=1)"
    # Reinstall unless this lockfile and this Node ABI installed
    # node_modules (native modules are built per ABI).
    local stamp="${DIR}/node_modules/.local-spaces-stamp" want
    want="$(cd "${DIR}" && node -p "process.versions.modules + ' ' + require('crypto').createHash('sha256').update(require('fs').readFileSync('package-lock.json')).digest('hex')")"
    if [[ "$(cat "${stamp}" 2>/dev/null)" != "${want}" ]]; then
      (cd "${DIR}" && npm ci --no-fund --no-audit)
      printf '%s\n' "${want}" > "${stamp}"
    fi
    : > "${LOG_FILE}"
    (
      cd "${DIR}"
      NODE_ENV=development nohup node --enable-source-maps "${BIN}" 2 \
        >> "${LOG_FILE}" 2>&1 &
      echo $! > "${PID_FILE}"
    )
    log "started @atproto/dev-env multi-PDS (pid $(cat "${PID_FILE}"))"
  fi
}

write_env() {
  node_eval "
    fetch('${INTROSPECT}').then(r => r.json()).then(j => {
      const [pds1, pds2] = j.pdses.map(p => p.url);
      console.log([
        'ATP_SPACE_LOCAL=1',
        'ATP_SPACE_PDS=' + pds1,
        'ATP_SPACE_PDS2=' + pds2,
        'PLC_ORIGIN=' + j.plc.url,
      ].join('\n'));
    }).catch(e => { console.error(e.message); process.exit(1); });
  " > "${ENV_FILE}"
}

cmd_up() {
  if running; then
    log "space network already running"
  else
    start
  fi
  local i
  for i in $(seq 1 150); do
    if logs_text | grep -q 'passwords: alice-pass'; then
      write_env || die "introspection server did not answer"
      log "space network ready; env in ${ENV_FILE}:"
      cat "${ENV_FILE}"
      return 0
    fi
    running || { logs_text | tail -n 60; die "dev-env exited before it was ready"; }
    sleep 2
  done
  logs_text | tail -n 60
  die "dev-env did not become ready"
}

cmd_down() {
  if docker_mode; then
    docker rm -f "${CONTAINER}" >/dev/null 2>&1 || true
  elif [[ -f "${PID_FILE}" ]]; then
    kill "$(cat "${PID_FILE}")" 2>/dev/null || true
    rm -f "${PID_FILE}"
  fi
  rm -f "${ENV_FILE}"
}

case "${1:-}" in
  up) cmd_up ;;
  down) cmd_down ;;
  env)
    [[ -f "${ENV_FILE}" ]] || die "no ${ENV_FILE}; run: $0 up"
    sed 's/^/export /' "${ENV_FILE}"
    printf 'export ATP_REQUIRE_SPACE_LOCAL=1\n'
    ;;
  logs) logs_text ;;
  *) die "usage: $0 up|down|env|logs" ;;
esac
