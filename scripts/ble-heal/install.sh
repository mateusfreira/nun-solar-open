#!/bin/sh
# Installs the Bluetooth radio watchdog on the NunSolar host (Linux, systemd). Run as root:
#   sudo sh scripts/ble-heal/install.sh
# Undo: systemctl disable --now nunsolar-ble-heal.timer && rm /etc/systemd/system/nunsolar-ble-heal.* /usr/local/lib/nunsolar/ble-heal.py
set -eu
here=$(cd "$(dirname "$0")" && pwd)
install -D -m 0755 "$here/ble-heal.py" /usr/local/lib/nunsolar/ble-heal.py
install -m 0644 "$here/nunsolar-ble-heal.service" "$here/nunsolar-ble-heal.timer" /etc/systemd/system/
systemctl daemon-reload
systemctl enable --now nunsolar-ble-heal.timer
echo "Installed. Logs: journalctl -u nunsolar-ble-heal"
