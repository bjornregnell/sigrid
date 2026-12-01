#!/bin/bash
# Build sigrid as one jar and install it for the systemd service (deploy/sigrid.service), run by user srv.
# Usage in the repo: bin/deploy.sh      (asks for the sudo password; needs no sbt running in this repo)
# Creates the service user srv if missing (no login, no password, no sudo), installs the jar to /srv/sigrid
# (root-owned, read-only for srv), keeps the previous version in /srv/sigrid.old, installs the unit, restarts.
# First time: also  sudo systemctl enable sigrid
set -euo pipefail
cd "$(dirname "$0")/.."
sbt -batch -error clean assembly
jars=(target/scala-2.13/*-assembly-*.jar)
[ "${#jars[@]}" = 1 ] && [ -f "${jars[0]}" ] || { echo "expected one assembly jar, got: ${jars[*]}" >&2; exit 1; }
if ! id srv > /dev/null 2>&1; then
  sudo adduser --system --group --no-create-home --home /nonexistent srv
fi
sudo rm -rf /srv/sigrid.new
sudo install -d -m 755 /srv/sigrid.new
sudo install -m 644 "${jars[0]}" /srv/sigrid.new/sigrid.jar
sudo rm -rf /srv/sigrid.old
if [ -d /srv/sigrid ]; then sudo mv /srv/sigrid /srv/sigrid.old; fi
sudo mv /srv/sigrid.new /srv/sigrid
sudo install -m 644 deploy/sigrid.service /etc/systemd/system/sigrid.service
sudo systemctl daemon-reload
sudo systemctl restart sigrid
sleep 8
systemctl --no-pager status sigrid | head -5
