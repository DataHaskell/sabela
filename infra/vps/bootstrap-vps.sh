#!/usr/bin/env bash
set -euo pipefail
# Provision a fresh Debian 12 / Ubuntu 24.04 netcup VPS for Sabela Hub.
# Idempotent: safe to re-run after changing infra/vps/.env.
#
# Installs Docker, Caddy (auto Let's Encrypt TLS), UFW firewall (22/80/443),
# isolated sabela-control / sabela-net networks, docker-socket-proxy,
# /etc/sabela/hub.env, sabela-hub.service, daily Docker prune, and optional
# nightly restic backups of /mnt/sabela/{users,shares,gallery,allowlist}.
#
# Usage:
#   cp infra/vps/vps.env.example infra/vps/.env   # fill in values
#   ./infra/vps/bootstrap-vps.sh

HERE="$(cd "$(dirname "$0")" && pwd)"
# shellcheck source=/dev/null
source "$HERE/.env"

: "${VPS_HOST:?set VPS_HOST in infra/vps/.env}"
: "${SITE_DOMAIN:?set SITE_DOMAIN in infra/vps/.env}"
: "${HUB_IMAGE:?set HUB_IMAGE in infra/vps/.env}"
: "${SABELA_IMAGE:?set SABELA_IMAGE in infra/vps/.env}"
: "${GOOGLE_CLIENT_ID:?set GOOGLE_CLIENT_ID in infra/vps/.env}"
: "${GOOGLE_CLIENT_SECRET:?set GOOGLE_CLIENT_SECRET in infra/vps/.env}"

# shellcheck disable=SC2206
SSH_OPTS=(${VPS_SSH_OPTS:-})
ssh_vps() { ssh "${SSH_OPTS[@]}" "$VPS_HOST" "$@"; }

echo "=== [1/4] Rendering /etc/sabela/hub.env and /etc/caddy/Caddyfile ==="
HUB_ENV="$(mktemp)"
CADDYFILE="$(mktemp)"
BACKUP_ENV="$(mktemp)"
trap 'rm -f "$HUB_ENV" "$CADDYFILE" "$BACKUP_ENV"' EXIT

cat > "$HUB_ENV" <<EOF
HUB_PORT=8080
HUB_BACKEND_PORT=3000
HUB_IDLE_TIMEOUT_MIN=${HUB_IDLE_TIMEOUT_MIN:-30}
HUB_BACKEND=docker
DOCKER_HOST=tcp://docker-socket-proxy:2375
HUB_DOCKER_IMAGE=${SABELA_IMAGE}
HUB_DOCKER_NETWORK=sabela-net
HUB_DOCKER_DATA_ROOT=/mnt/sabela
HUB_DOCKER_MEMORY=${HUB_DOCKER_MEMORY:-6g}
HUB_DOCKER_CPUS=${HUB_DOCKER_CPUS:-2}
HUB_GHCI_CAPS=${HUB_GHCI_CAPS:-2}
HUB_GHCI_MAXHEAP=${HUB_GHCI_MAXHEAP:-4G}
HUB_GUEST_ENABLED=${HUB_GUEST_ENABLED:-1}
HUB_GUEST_NETWORK=${HUB_GUEST_NETWORK:-sabela-guest-net}
HUB_GUEST_POOL=${HUB_GUEST_POOL:-2}
HUB_GUEST_MAX=${HUB_GUEST_MAX:-8}
HUB_GUEST_PER_IP=${HUB_GUEST_PER_IP:-1}
HUB_GUEST_MEMORY=${HUB_GUEST_MEMORY:-2g}
HUB_GUEST_CPUS=${HUB_GUEST_CPUS:-1}
HUB_GUEST_GHCI_MAXHEAP=${HUB_GUEST_GHCI_MAXHEAP:-1536M}
GOOGLE_CLIENT_ID=${GOOGLE_CLIENT_ID}
GOOGLE_CLIENT_SECRET=${GOOGLE_CLIENT_SECRET}
GOOGLE_REDIRECT_URI=${GOOGLE_REDIRECT_URI:-https://${SITE_DOMAIN}/_hub/oauth/callback}
EOF
[ -n "${HUB_ALLOWLIST_FILE:-}" ]   && echo "HUB_ALLOWLIST_FILE=${HUB_ALLOWLIST_FILE}" >> "$HUB_ENV"
[ -n "${HUB_BOOTSTRAP_ADMIN:-}" ] && echo "HUB_BOOTSTRAP_ADMIN=${HUB_BOOTSTRAP_ADMIN}" >> "$HUB_ENV"
[ -n "${HUB_ADMIN_CONTACT:-}" ]   && echo "HUB_ADMIN_CONTACT=${HUB_ADMIN_CONTACT}" >> "$HUB_ENV"
[ -n "${SABELA_AI_TOKEN:-}" ]     && echo "SABELA_AI_TOKEN=${SABELA_AI_TOKEN}" >> "$HUB_ENV"
[ -n "${ANTHROPIC_API_KEY:-}" ]   && echo "ANTHROPIC_API_KEY=${ANTHROPIC_API_KEY}" >> "$HUB_ENV"

cat > "$CADDYFILE" <<EOF
${SITE_DOMAIN} {
    encode zstd gzip
    reverse_proxy 127.0.0.1:8080 {
        # Zero-delay streaming for SSE (/api/events)
        flush_interval -1
        transport http {
            read_timeout 300s
            write_timeout 300s
        }
    }
}
EOF

if [ -n "${RESTIC_REPOSITORY:-}" ]; then
  cat > "$BACKUP_ENV" <<EOF
RESTIC_REPOSITORY=${RESTIC_REPOSITORY}
RESTIC_PASSWORD=${RESTIC_PASSWORD:?set RESTIC_PASSWORD when RESTIC_REPOSITORY is set}
AWS_ACCESS_KEY_ID=${RESTIC_AWS_ACCESS_KEY_ID:-}
AWS_SECRET_ACCESS_KEY=${RESTIC_AWS_SECRET_ACCESS_KEY:-}
EOF
fi

echo "=== [2/4] Installing Docker, Caddy, UFW, and host config on $VPS_HOST ==="
ssh_vps "mkdir -p /etc/sabela /etc/caddy /mnt/sabela/users /mnt/sabela/shares /mnt/sabela/gallery"
scp "${SSH_OPTS[@]}" "$HUB_ENV" "$VPS_HOST:/etc/sabela/hub.env"
scp "${SSH_OPTS[@]}" "$CADDYFILE" "$VPS_HOST:/etc/caddy/Caddyfile"
if [ -s "$BACKUP_ENV" ]; then
  scp "${SSH_OPTS[@]}" "$BACKUP_ENV" "$VPS_HOST:/etc/sabela/restic.env"
fi

ssh_vps \
  "HUB_IMAGE='$HUB_IMAGE' SABELA_IMAGE='$SABELA_IMAGE' REGISTRY_HOST='${REGISTRY_HOST:-}' REGISTRY_USER='${REGISTRY_USER:-}' REGISTRY_TOKEN='${REGISTRY_TOKEN:-}' bash -s" <<'REMOTE'
set -euo pipefail
export DEBIAN_FRONTEND=noninteractive

chmod 600 /etc/sabela/hub.env
chmod 644 /etc/caddy/Caddyfile
[ -f /etc/sabela/restic.env ] && chmod 600 /etc/sabela/restic.env
touch /mnt/sabela/allowlist

apt-get update -qq
apt-get install -y -qq ca-certificates curl gnupg ufw rsync jq restic

# 1. Docker Engine (official apt repo if missing)
if ! command -v docker >/dev/null 2>&1; then
  install -m 0755 -d /etc/apt/keyrings
  . /etc/os-release
  curl -fsSL "https://download.docker.com/linux/${ID}/gpg" | gpg --dearmor -o /etc/apt/keyrings/docker.gpg
  chmod a+r /etc/apt/keyrings/docker.gpg
  echo "deb [arch=$(dpkg --print-architecture) signed-by=/etc/apt/keyrings/docker.gpg] https://download.docker.com/linux/${ID} ${VERSION_CODENAME} stable" \
    > /etc/apt/sources.list.d/docker.list
  apt-get update -qq
  apt-get install -y -qq docker-ce docker-ce-cli containerd.io
fi
systemctl enable --now docker

# 2. Caddy (auto Let's Encrypt HTTPS)
if ! command -v caddy >/dev/null 2>&1; then
  install -m 0755 -d /usr/share/keyrings
  curl -fsSL 'https://dl.cloudsmith.io/public/caddy/stable/gpg.key' | gpg --dearmor --yes -o /usr/share/keyrings/caddy-stable-archive-keyring.gpg
  curl -fsSL 'https://dl.cloudsmith.io/public/caddy/stable/debian.deb.txt' | tee /etc/apt/sources.list.d/caddy-stable.list >/dev/null
  apt-get update -qq
  apt-get install -y -qq -o Dpkg::Options::="--force-confold" caddy </dev/null
fi
systemctl enable --now caddy
systemctl reload caddy

# 3. UFW firewall (only SSH + HTTP/HTTPS; hub listens on 127.0.0.1:8080 only)
ufw default deny incoming >/dev/null
ufw default allow outgoing >/dev/null
ufw allow 22/tcp >/dev/null
ufw allow 80/tcp >/dev/null
ufw allow 443/tcp >/dev/null
ufw --force enable >/dev/null

# 4. Isolated Docker networks (sabela-control for hub <-> proxy, sabela-net for user containers,
#    --internal sabela-guest-net for offline guest containers reachable only by sabela-hub)
docker network inspect sabela-net >/dev/null 2>&1 || docker network create sabela-net
docker network inspect sabela-control >/dev/null 2>&1 || docker network create sabela-control
docker network inspect sabela-guest-net >/dev/null 2>&1 || docker network create --internal sabela-guest-net

# 5. Least-privilege docker-socket-proxy (control plane ONLY)
docker rm -f docker-socket-proxy 2>/dev/null || true
docker run -d --name docker-socket-proxy --restart always \
  --network sabela-control \
  -v /var/run/docker.sock:/var/run/docker.sock:ro \
  -e CONTAINERS=1 -e IMAGES=1 -e NETWORKS=1 -e INFO=1 -e POST=1 -e EXEC=0 \
  -e VOLUMES=0 -e BUILD=0 -e SWARM=0 -e SYSTEM=0 \
  tecnativa/docker-socket-proxy:latest >/dev/null

# 6. Multi-home helper for sabela-hub (user net + internal guest net)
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

# 7. systemd unit for sabela-hub (bound strictly to 127.0.0.1:8080)
cat > /etc/systemd/system/sabela-hub.service <<UNIT
[Unit]
Description=Sabela hub (front door + per-user container spawner)
After=docker.service network-online.target
Requires=docker.service
Wants=network-online.target

[Service]
Restart=always
RestartSec=5
TimeoutStartSec=0
ExecStartPre=-/usr/bin/docker rm -f sabela-hub
ExecStart=/usr/bin/docker run --rm --name sabela-hub \\
  --network sabela-control \\
  -p 127.0.0.1:8080:8080 \\
  -v /mnt/sabela:/mnt/sabela \\
  --env-file /etc/sabela/hub.env \\
  ${HUB_IMAGE}
ExecStartPost=/usr/local/bin/sabela-hub-join-net
ExecStop=/usr/bin/docker stop sabela-hub

[Install]
WantedBy=multi-user.target
UNIT

# 8. Daily Docker prune (keeps writable layers from reaped containers tidy)
cat > /etc/systemd/system/sabela-prune.service <<'PUNIT'
[Unit]
Description=Prune dangling Docker layers and stopped containers
[Service]
Type=oneshot
ExecStart=/usr/bin/docker system prune -f --filter "until=24h"
PUNIT
cat > /etc/systemd/system/sabela-prune.timer <<'PTIMER'
[Unit]
Description=Daily Docker prune
[Timer]
OnCalendar=daily
Persistent=true
[Install]
WantedBy=timers.target
PTIMER

# 9. Optional nightly restic backup of mutable user/gallery data
if [ -f /etc/sabela/restic.env ]; then
  cat > /usr/local/bin/sabela-backup <<'BSH'
#!/usr/bin/env bash
set -euo pipefail
set -a; source /etc/sabela/restic.env; set +a
restic snapshots >/dev/null 2>&1 || restic init
restic backup /mnt/sabela/users /mnt/sabela/shares /mnt/sabela/gallery /mnt/sabela/allowlist
restic forget --keep-daily 14 --keep-weekly 8 --keep-monthly 6 --prune
BSH
  chmod +x /usr/local/bin/sabela-backup
  cat > /etc/systemd/system/sabela-backup.service <<'BUNIT'
[Unit]
Description=Nightly restic backup of Sabela mutable data
[Service]
Type=oneshot
ExecStart=/usr/local/bin/sabela-backup
BUNIT
  cat > /etc/systemd/system/sabela-backup.timer <<'BTIMER'
[Unit]
Description=Nightly Sabela backup
[Timer]
OnCalendar=03:30
Persistent=true
[Install]
WantedBy=timers.target
BTIMER
  systemctl daemon-reload
  systemctl enable --now sabela-backup.timer
fi

# 10. Optional registry login + pre-pull images (if already published)
if [ -n "$REGISTRY_HOST" ] && [ -n "$REGISTRY_USER" ] && [ -n "$REGISTRY_TOKEN" ]; then
  printf '%s' "$REGISTRY_TOKEN" | docker login "$REGISTRY_HOST" -u "$REGISTRY_USER" --password-stdin
fi
docker pull "$HUB_IMAGE" || echo "  (note: $HUB_IMAGE not pulled yet; push via ./infra/vps/deploy-vps.sh --with-sabela)"
docker pull "$SABELA_IMAGE" || echo "  (note: $SABELA_IMAGE not pulled yet; push via ./infra/vps/deploy-vps.sh --with-sabela)"

systemctl daemon-reload
systemctl enable sabela-hub.service sabela-prune.timer
systemctl start sabela-prune.timer
if docker image inspect "$HUB_IMAGE" >/dev/null 2>&1; then
  systemctl restart sabela-hub.service
  for _ in $(seq 1 20); do
    curl -fsS http://127.0.0.1:8080/_hub/health >/dev/null 2>&1 && break
    sleep 1
  done
  curl -fsS http://127.0.0.1:8080/_hub/health && echo " (hub healthy)"
fi
REMOTE

echo "=== [3/4] Verifying network isolation (user net cannot reach socket-proxy) ==="
ssh_vps "SABELA_IMAGE='$SABELA_IMAGE' bash -s" <<'VERIFY'
set -euo pipefail
if ! docker image inspect "$SABELA_IMAGE" >/dev/null 2>&1; then
  echo "  (skipped until $SABELA_IMAGE is pulled)"
  exit 0
fi
PROXY_IP=$(docker inspect -f '{{(index .NetworkSettings.Networks "sabela-control").IPAddress}}' docker-socket-proxy)
if docker run --rm --memory 256m --cpus 0.5 --network sabela-net "$SABELA_IMAGE" getent hosts docker-socket-proxy >/dev/null 2>&1; then
  echo "ERROR: docker-socket-proxy resolvable from sabela-net!" >&2; exit 1
fi
if [ -n "$PROXY_IP" ] && docker run --rm --memory 256m --cpus 0.5 --network sabela-net "$SABELA_IMAGE" curl -fsS --max-time 3 "http://$PROXY_IP:2375/_ping" >/dev/null 2>&1; then
  echo "ERROR: docker-socket-proxy reachable by IP from sabela-net!" >&2; exit 1
fi
echo "  OK: docker-socket-proxy unreachable from sabela-net"
VERIFY

echo "=== [4/4] Bootstrap complete ==="
echo "Next steps (see infra/vps/MIGRATE.md):"
echo "  1. Push images: ./infra/vps/deploy-vps.sh --with-sabela"
echo "  2. Populate /mnt/sabela (copy users/shares/gallery/allowlist from AWS + build Python/Lean if used)"
echo "  3. Point DNS A record for ${SITE_DOMAIN} to this VPS IP (Caddy auto-provisions HTTPS)"
