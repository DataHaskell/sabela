#!/usr/bin/env bash
set -euo pipefail
# Operate the Sabela netcup VPS over SSH.
#
# Usage:
#   ./infra/vps/vps.sh status      # containers, disk, RAM, hub + Caddy health
#   ./infra/vps/vps.sh stop        # remove per-user / guest containers (keeps hub)
#   ./infra/vps/vps.sh restart     # restart sabela-hub
#   ./infra/vps/vps.sh logs [N]    # last N lines of sabela-hub logs (default 50)
#   ./infra/vps/vps.sh reseed      # build + rsync curated gallery & LYAH chapters
#   ./infra/vps/vps.sh reseed-users # sync examples/ into every /mnt/sabela/users/*/examples/
#   ./infra/vps/vps.sh build-tools # build Python venv + Lean 4/Mathlib into /mnt/sabela
#   ./infra/vps/vps.sh backup      # trigger an immediate restic backup

HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(cd "$HERE/../.." && pwd)"
# shellcheck source=/dev/null
source "$HERE/.env"

: "${VPS_HOST:?set VPS_HOST in infra/vps/.env}"
# shellcheck disable=SC2206
SSH_OPTS=(${VPS_SSH_OPTS:-})
ssh_vps() { ssh "${SSH_OPTS[@]}" "$VPS_HOST" "$@"; }
sync_dir() {
  local src="$1" dst="$2"
  shift 2
  if command -v rsync >/dev/null 2>&1; then
    rsync -az "$@" -e "ssh ${VPS_SSH_OPTS:-}" "$src/" "$VPS_HOST:$dst/"
  else
    tar -C "$src" "$@" -czf - . | ssh_vps "mkdir -p '$dst' && tar -C '$dst' -xzf -"
  fi
}

case "${1:-status}" in
  status)
    ssh_vps '
      echo "=== host ==="
      uptime
      free -h | sed -n "1,2p"
      df -h / /mnt/sabela | uniq
      echo "=== containers ==="
      docker ps --format "{{.Names}}\t{{.Status}}\t{{.Image}}"
      echo "=== services ==="
      printf "caddy: %s\n" "$(systemctl is-active caddy)"
      printf "sabela-hub: %s\n" "$(systemctl is-active sabela-hub)"
      curl -fsS http://127.0.0.1:8080/_hub/health && echo " (hub-ok)"
    '
    ;;
  stop)
    ssh_vps '
      ids=$(docker ps -q --filter name=sabela-user- --filter name=sabela-guest-)
      if [ -n "$ids" ]; then docker rm -f $ids && echo removed; else echo "no sandbox containers"; fi
    '
    ;;
  restart)
    ssh_vps 'systemctl restart sabela-hub && sleep 2 && systemctl is-active sabela-hub'
    ;;
  logs)
    ssh_vps "docker logs --tail ${2:-50} sabela-hub"
    ;;
  reseed)
    STAGE=$(mktemp -d)
    trap 'rm -rf "$STAGE"' EXIT
    echo "=== building sabela-hub seeder ==="
    (cd "$ROOT/sabela-hub" && cabal build -v0)
    HUB_BIN=$(cd "$ROOT/sabela-hub" && cabal list-bin sabela-hub)
    "$HUB_BIN" seed-gallery "$STAGE" "$ROOT"
    echo "=== syncing curated shares & gallery to $VPS_HOST ==="
    sync_dir "$STAGE/shares" "/mnt/sabela/shares"
    sync_dir "$STAGE/gallery" "/mnt/sabela/gallery"
    ssh_vps 'systemctl restart sabela-hub && sleep 2 && curl -fsS http://127.0.0.1:8080/_hub/health && echo " (reseeded + restarted)"'
    ;;
  reseed-users)
    echo "=== uploading examples/ once to $VPS_HOST ==="
    ssh_vps 'rm -rf /tmp/sabela-examples-stage && mkdir -p /tmp/sabela-examples-stage'
    sync_dir "$ROOT/examples" "/tmp/sabela-examples-stage" --exclude='.sabela_cell.py'
    echo "=== syncing examples/ into /mnt/sabela/users/*/examples and /mnt/sabela/guests/*/examples ==="
    ssh_vps '
      set -euo pipefail
      count=0
      for dir in /mnt/sabela/users/* /mnt/sabela/guests/*; do
        [ -d "$dir" ] || continue
        mkdir -p "$dir/examples"
        cp -a /tmp/sabela-examples-stage/. "$dir/examples/"
        count=$((count + 1))
      done
      rm -rf /tmp/sabela-examples-stage
      echo "Updated examples/ in $count workspace(s)."
    '
    ;;
  build-tools)
    echo "=== building Python venv + Lean 4 / Mathlib into /mnt/sabela on $VPS_HOST ==="
    docker build --platform linux/amd64 -f "$ROOT/infra/Dockerfile.efs-builder" \
      -t sabela-tools-builder "$ROOT"
    docker save sabela-tools-builder | gzip | ssh_vps "gunzip | docker load"
    ssh_vps 'docker run --rm -v /mnt/sabela:/mnt/efs sabela-tools-builder && docker rmi sabela-tools-builder'
    ;;
  backup)
    ssh_vps '/usr/local/bin/sabela-backup'
    ;;
  *)
    echo "usage: $0 {status|stop|restart|logs [N]|reseed|reseed-users|build-tools|backup}" >&2
    exit 1
    ;;
esac
