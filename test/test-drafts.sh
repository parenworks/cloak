#!/usr/bin/env bash
set -euo pipefail
root=$(realpath "$(dirname "$0")/..")
exec bwrap --unshare-net --die-with-parent --ro-bind / / --dev /dev --proc /proc \
  --tmpfs /tmp --tmpfs /run --chdir "$root" --clearenv \
  --setenv HOME /tmp --setenv LANG C.UTF-8 --setenv PATH /usr/local/bin:/usr/bin \
  --setenv QUICKLISP_SETUP "${QUICKLISP_SETUP:-$HOME/quicklisp/setup.lisp}" \
  --setenv CLOAK_DRAFTER "${CLOAK_DRAFTER:-$root/bridge/drafter}" \
  timeout 55 emacs -Q --batch -L "${CLATTER_ROOT:-$root/../clatter.el}" -L bridge \
  -l test/clatter-drafts.el -f ert-run-tests-batch-and-exit
