#!/usr/bin/env bash
set -euo pipefail
root=$(realpath "$(dirname "$0")/..")
setup=${QUICKLISP_SETUP:-$HOME/quicklisp/setup.lisp}
exec bwrap --die-with-parent --unshare-net --unshare-pid \
  --ro-bind / / --dev /dev --proc /proc --tmpfs /tmp \
  --tmpfs /run --ro-bind /etc/resolv.conf "$(realpath /etc/resolv.conf)" \
  --chdir "$root" --setenv QUICKLISP_SETUP "$setup" \
  --setenv XDG_CONFIG_HOME /tmp/config --setenv XDG_DATA_HOME /tmp/data \
  --setenv XDG_CACHE_HOME /tmp/cache --setenv CLOAK_BRIDGE_DIR /tmp/history \
  --setenv CLOAK_BRIDGE_USER demo --setenv CLOAK_BRIDGE_NETWORK test \
  --setenv CLOAK_BRIDGE_TARGETS '#project @example' \
  timeout 300 python3 -u test/bridge.py
