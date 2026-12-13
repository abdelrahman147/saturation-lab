#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
[ -f deploy/vps/.env ] && set -a && . deploy/vps/.env && set +a
SERVER="${SATLAB_SERVER:?Set SATLAB_SERVER (user@host) in deploy/vps/.env}"
KEY="${SATLAB_SSH_KEY:?Set SATLAB_SSH_KEY in deploy/vps/.env}"
HOSTS="${SATLAB_HOSTS:?Set SATLAB_HOSTS in deploy/vps/.env}"
case "$HOSTS$SATLAB_DOWNLOAD_URL" in *"'"*) echo "No quotes in SATLAB_HOSTS or SATLAB_DOWNLOAD_URL"; exit 1 ;; esac
SSH=(ssh -i "$KEY" -o BatchMode=yes -o ConnectTimeout=20)
SCP=(scp -i "$KEY" -o BatchMode=yes -o ConnectTimeout=20)

PKG=$(mktemp -u).tgz
tar -czf "$PKG" app.R R www artifacts data scripts README.md
"${SCP[@]}" "$PKG" "$SERVER:satlab-site.tgz"
"${SCP[@]}" deploy/vps/setup.sh "$SERVER:satlab-setup.sh"
rm -f "$PKG"
"${SSH[@]}" "$SERVER" "sed -i 's/\r\$//' ~/satlab-setup.sh && sudo SATLAB_HOSTS='$HOSTS' SATLAB_DOWNLOAD_URL='${SATLAB_DOWNLOAD_URL:-}' bash ~/satlab-setup.sh ~/satlab-site.tgz"
