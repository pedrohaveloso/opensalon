#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"
umask 077
mkdir -p backups
name="backups/$(date +%F)"

docker compose exec -T database pg_dump -U opensalon opensalon | gzip >"$name.sql.gz"
tar -czf "$name-uploads.tar.gz" -C data uploads
find backups -type f -mtime +7 -delete
