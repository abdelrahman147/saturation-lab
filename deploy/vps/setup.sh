#!/usr/bin/env bash
set -euo pipefail

PKG="${1:?usage: setup.sh <site.tgz>}"
HOSTS="${SATLAB_HOSTS:?Set SATLAB_HOSTS, for example 'saturationlab.site, www.saturationlab.site'}"
DOWNLOAD_URL="${SATLAB_DOWNLOAD_URL:-}"
NAME=satlab
BASE=/opt/satlab
PORT=3103
STAMP=$(date +%Y%m%d-%H%M%S)
CADDYFILE=/etc/caddy/Caddyfile
log() { printf '\n== %s\n' "$*"; }

log "Unpack release $STAMP"
id -u "$NAME" >/dev/null 2>&1 || useradd --system --home-dir "$BASE" --shell /usr/sbin/nologin "$NAME"
REL="$BASE/releases/$STAMP"
mkdir -p "$REL" "$BASE/state/cache" "$BASE/state/outputs" "$BASE/state/config"
tar -xzf "$PKG" -C "$REL"
rm -rf "$REL/cache" "$REL/outputs"
ln -s "$BASE/state/cache" "$REL/cache"
ln -s "$BASE/state/outputs" "$REL/outputs"
chown -R root:root "$REL"
chmod -R a+rX "$REL"
chown -R "$NAME:$NAME" "$BASE/state"
ln -sfn "$REL" "$BASE/current"

log "Service"
cat > "/etc/systemd/system/$NAME.service" <<EOF
[Unit]
Description=DDoS Saturation Lab (R Shiny)
After=network.target

[Service]
User=$NAME
Group=$NAME
WorkingDirectory=$BASE/current
Environment=R_LIBS_USER=$BASE/rlib
Environment=LAB_DOWNLOAD_URL=$DOWNLOAD_URL
Environment=LAB_LANG=en
Environment=R_USER_CONFIG_DIR=$BASE/state/config
Environment=HOME=$BASE/state
ExecStart=/usr/bin/Rscript -e "shiny::runApp('.', host = '127.0.0.1', port = $PORT, launch.browser = FALSE)"
Restart=always
RestartSec=3
# The site shares this server with others: it gets a small, closed box.
NoNewPrivileges=yes
ProtectSystem=strict
ProtectHome=yes
PrivateTmp=yes
PrivateDevices=yes
ProtectKernelTunables=yes
ProtectKernelModules=yes
ProtectControlGroups=yes
RestrictSUIDSGID=yes
LockPersonality=yes
# It sees nothing of the other sites: /opt is empty for it except its own folder.
TemporaryFileSystem=/opt:ro
BindReadOnlyPaths=$BASE
BindPaths=$BASE/state
InaccessiblePaths=-/srv -/var/www -/etc/caddy -/var/lib/caddy
MemoryMax=1200M
CPUQuota=120%
Nice=5

[Install]
WantedBy=multi-user.target
EOF
systemctl daemon-reload
systemctl enable "$NAME" >/dev/null 2>&1
systemctl restart "$NAME"

code=000
for i in $(seq 1 90); do
  code=$(curl -s -o /dev/null -w '%{http_code}' "http://127.0.0.1:$PORT/" || true)
  [ "$code" = 200 ] && break
  sleep 1
done
[ "$code" = 200 ] || { echo "App did not answer on $PORT (last status $code)"; journalctl -u "$NAME" -n 40 --no-pager; exit 1; }
echo "App answers on 127.0.0.1:$PORT"

log "Caddy block"
BLOCK=$(cat <<EOF
# SATLAB begin (managed by deploy/vps/setup.sh in the saturation-lab repo: the Shiny app on 127.0.0.1:$PORT, systemd service "satlab")
$HOSTS {
    encode zstd gzip
    request_body {
        max_size 12MB
    }
    reverse_proxy 127.0.0.1:$PORT {
        transport http {
            dial_timeout 5s
        }
    }
    header {
        X-Content-Type-Options nosniff
        Strict-Transport-Security "max-age=31536000"
        -Server
    }
}
# SATLAB end
EOF
)
NEW_CADDY=$(mktemp)
if grep -q '^# SATLAB begin' "$CADDYFILE"; then
  BLOCK="$BLOCK" awk '
    /^# SATLAB begin/ { print ENVIRON["BLOCK"]; skip=1; next }
    /^# SATLAB end/   { skip=0; next }
    !skip { print }
  ' "$CADDYFILE" > "$NEW_CADDY"
else
  { cat "$CADDYFILE"; printf '%s\n' "$BLOCK"; } > "$NEW_CADDY"
fi
if cmp -s "$NEW_CADDY" "$CADDYFILE"; then
  echo "Caddy block unchanged"
  rm -f "$NEW_CADDY"
else
  cp -p "$CADDYFILE" "$CADDYFILE.backup-$STAMP"
  if caddy validate --config "$NEW_CADDY" --adapter caddyfile >/dev/null 2>&1; then
    cat "$NEW_CADDY" > "$CADDYFILE"
    rm -f "$NEW_CADDY"
    systemctl reload caddy
    echo "Caddy reloaded (backup: $CADDYFILE.backup-$STAMP)"
  else
    caddy validate --config "$NEW_CADDY" --adapter caddyfile || true
    rm -f "$NEW_CADDY"
    echo "New Caddy config is invalid; the old one is untouched and still running."
    exit 1
  fi
fi

log "Keep the last 3 releases"
ls -1dt "$BASE"/releases/* | tail -n +4 | xargs -r rm -rf
echo "Done: $HOSTS"
