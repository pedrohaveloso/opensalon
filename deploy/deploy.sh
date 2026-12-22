#!/usr/bin/env bash
set -euo pipefail

host="${1:?Uso: deploy/deploy.sh <host-ssh>}"
project="$(cd "$(dirname "$0")/.." && pwd)"

image="$(nix build --impure --no-link --print-out-paths "$project#deploy-image")"
schema="$(nix build --impure --no-link --print-out-paths "$project#ihp-schema")"

ssh -o ServerAliveInterval=15 "$host" 'mkdir -p /opt/opensalon'
scp -q "$project"/deploy/{compose.yaml,Caddyfile,backup.sh} "$schema/IHPSchema.sql" "$host:/opt/opensalon/"
"$image" | gzip -1 | ssh -o ServerAliveInterval=15 "$host" docker load
ssh -o ServerAliveInterval=15 "$host" 'cd /opt/opensalon && docker compose up -d --remove-orphans && docker image prune -f'
