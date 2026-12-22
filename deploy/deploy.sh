#!/usr/bin/env bash
set -euo pipefail

host="${1:?Uso: deploy/deploy.sh <host-ssh>}"
project="$(cd "$(dirname "$0")/.." && pwd)"

ssh -o ServerAliveInterval=15 "$host" 'mkdir -p /opt/opensalon'
scp -q "$project"/deploy/{compose.yaml,compose.demo.yaml,Caddyfile,mailbox.caddy,IHPSchema.sql,backup.sh} "$host:/opt/opensalon/"
ssh -o ServerAliveInterval=15 "$host" 'cd /opt/opensalon && docker compose config --quiet'
image="$(nix build --impure --no-link --print-out-paths "$project#deploy-image")"
"$image" | gzip -1 | ssh -o ServerAliveInterval=15 "$host" docker load
ssh -o ServerAliveInterval=15 "$host" 'cd /opt/opensalon && docker compose up -d --remove-orphans && docker image prune -f'
