#!/usr/bin/env bash
set -euo pipefail
# Build + deploy Sabela Hub (and optionally the per-user sabela image) to the
# netcup VPS over SSH.
#
# Usage:
#   ./infra/vps/deploy-vps.sh                   # hub only; recycle stale notebooks
#   ./infra/vps/deploy-vps.sh --with-sabela     # also rebuild the per-user image
#   ./infra/vps/deploy-vps.sh --keep-sessions   # leave running notebooks alone
#   ./infra/vps/deploy-vps.sh --local-load      # stream image over SSH instead of pushing to a registry
#   ./infra/vps/deploy-vps.sh --remote-build    # rsync sources and build images directly on the VPS

HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(cd "$HERE/../.." && pwd)"
# shellcheck source=/dev/null
source "$HERE/.env"

: "${VPS_HOST:?set VPS_HOST in infra/vps/.env}"
: "${HUB_IMAGE:?set HUB_IMAGE in infra/vps/.env}"
: "${SABELA_IMAGE:?set SABELA_IMAGE in infra/vps/.env}"

# shellcheck disable=SC2206
SSH_OPTS=(${VPS_SSH_OPTS:-})
ssh_vps() { ssh "${SSH_OPTS[@]}" "$VPS_HOST" "$@"; }

WITH_SABELA=0
TEARDOWN=1
LOCAL_LOAD=0
REMOTE_BUILD=0
for arg in "$@"; do
  case "$arg" in
    --with-sabela)   WITH_SABELA=1 ;;
    --keep-sessions) TEARDOWN=0 ;;
    --local-load)    LOCAL_LOAD=1 ;;
    --remote-build)  REMOTE_BUILD=1 ;;
    *) echo "unknown option: $arg" >&2; exit 2 ;;
  esac
done

if [ "$REMOTE_BUILD" = 1 ]; then
  REMOTE_SRC="/var/tmp/sabela-build"
  echo "=== syncing sources to $VPS_HOST:$REMOTE_SRC ==="
  if command -v rsync >/dev/null 2>&1; then
    rsync -az --delete \
      -e "ssh ${VPS_SSH_OPTS:-}" \
      --exclude '.git/' \
      --exclude 'dist-newstyle/' \
      --exclude 'sabela-hub/dist-newstyle/' \
      --exclude 'data/' \
      --exclude 'eval-runs/' \
      --exclude '.scratch/' \
      --exclude 'infra/vps/.env' \
      --exclude 'examples/data/genz_social_media_usage_1M.csv' \
      "$ROOT/" "$VPS_HOST:$REMOTE_SRC/"
  else
    tar -czf - \
      --exclude='.git' \
      --exclude='dist-newstyle' \
      --exclude='sabela-hub/dist-newstyle' \
      --exclude='data' \
      --exclude='eval-runs' \
      --exclude='.scratch' \
      --exclude='infra/vps/.env' \
      --exclude='examples/data/genz_social_media_usage_1M.csv' \
      -C "$ROOT" . \
      | ssh_vps "rm -rf '$REMOTE_SRC' && mkdir -p '$REMOTE_SRC' && tar -xzf - -C '$REMOTE_SRC'"
  fi

  echo "=== building images on $VPS_HOST ==="
  ssh_vps \
    "HUB_IMAGE='$HUB_IMAGE' SABELA_IMAGE='$SABELA_IMAGE' WITH_SABELA='$WITH_SABELA' REMOTE_SRC='$REMOTE_SRC' bash -s" <<'BUILD'
set -euo pipefail
echo "--- build hub image ($HUB_IMAGE) ---"
docker build --platform linux/amd64 -f "$REMOTE_SRC/sabela-hub/Dockerfile" \
  -t "$HUB_IMAGE" "$REMOTE_SRC/sabela-hub"
if [ "$WITH_SABELA" = 1 ]; then
  echo "--- build sabela image ($SABELA_IMAGE) ---"
  docker build --platform linux/amd64 -t "$SABELA_IMAGE" "$REMOTE_SRC"
fi
BUILD
else
  echo "=== build hub image ($HUB_IMAGE) ==="
  docker build --platform linux/amd64 -f "$ROOT/sabela-hub/Dockerfile" \
    -t "$HUB_IMAGE" "$ROOT/sabela-hub"

  if [ "$LOCAL_LOAD" = 1 ]; then
    echo "=== streaming $HUB_IMAGE to $VPS_HOST ==="
    docker save "$HUB_IMAGE" | gzip | ssh_vps "gunzip | docker load"
  else
    echo "=== push $HUB_IMAGE ==="
    docker push "$HUB_IMAGE"
  fi

  if [ "$WITH_SABELA" = 1 ]; then
    echo "=== build sabela image ($SABELA_IMAGE) ==="
    docker build --platform linux/amd64 -t "$SABELA_IMAGE" "$ROOT"
    if [ "$LOCAL_LOAD" = 1 ]; then
      echo "=== streaming $SABELA_IMAGE to $VPS_HOST ==="
      docker save "$SABELA_IMAGE" | gzip | ssh_vps "gunzip | docker load"
    else
      echo "=== push $SABELA_IMAGE ==="
      docker push "$SABELA_IMAGE"
    fi
  fi
fi

echo "=== restart hub on $VPS_HOST ==="
ssh_vps \
  "HUB_IMAGE='$HUB_IMAGE' SABELA_IMAGE='$SABELA_IMAGE' WITH_SABELA='$WITH_SABELA' TEARDOWN='$TEARDOWN' LOCAL_LOAD='$LOCAL_LOAD' REMOTE_BUILD='$REMOTE_BUILD' bash -s" <<'REMOTE'
set -euo pipefail
if [ "$LOCAL_LOAD" = 0 ] && [ "$REMOTE_BUILD" = 0 ]; then
  docker pull "$HUB_IMAGE"
  [ "$WITH_SABELA" = 1 ] && docker pull "$SABELA_IMAGE"
fi

# Ensure internal guest network exists and sabela-hub joins both sabela-net and sabela-guest-net.
docker network inspect sabela-guest-net >/dev/null 2>&1 || docker network create --internal sabela-guest-net
if [ -f /usr/local/bin/sabela-hub-join-net ] && ! grep -q sabela-guest-net /usr/local/bin/sabela-hub-join-net; then
  cat > /usr/local/bin/sabela-hub-join-net <<'JOIN'
#!/bin/sh
for net in sabela-net sabela-guest-net; do
  ok=0
  for _ in $(seq 1 30); do
    docker network connect "$net" sabela-hub 2>/dev/null && { ok=1; break; }
    docker inspect --format '{{json .NetworkSettings.Networks}}' sabela-hub 2>/dev/null \
      | grep -q "\"$net\"" && { ok=1; break; }
    sleep 1
  done
  if [ "$ok" != 1 ]; then
    echo "sabela-hub failed to join $net" >&2
    exit 1
  fi
done
JOIN
  chmod +x /usr/local/bin/sabela-hub-join-net
fi

systemctl restart sabela-hub
for _ in $(seq 1 20); do
  curl -fsS http://127.0.0.1:8080/_hub/health >/dev/null 2>&1 && break
  sleep 1
done
systemctl is-active sabela-hub
curl -fsS http://127.0.0.1:8080/_hub/health && echo " (hub-ok)"

if [ "$TEARDOWN" = 1 ]; then
  echo "=== recycling stale notebook containers ==="
  S=$(docker image inspect "$SABELA_IMAGE" --format '{{.Id}}' 2>/dev/null || true)
  if [ -n "$S" ]; then
    for c in $(docker ps --filter name=sabela-user --format '{{.Names}}') \
             $(docker ps --filter name=sabela-guest --format '{{.Names}}'); do
      [ "$(docker inspect "$c" --format '{{.Image}}')" = "$S" ] || docker rm -f "$c"
    done
  fi
fi
REMOTE

echo "Done."
