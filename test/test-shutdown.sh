#!/usr/bin/env bash
# Exercise the saved web image, never a live bouncer or its configuration.
set -euo pipefail
binary=$(realpath "${1:-bin/cloak}")
test -x "$binary"
exec bwrap --die-with-parent --unshare-pid --unshare-net \
  --ro-bind / / --dev /dev --proc /proc --tmpfs /tmp --tmpfs /root --tmpfs /home \
  --ro-bind "$binary" /tmp/cloak-under-test --chdir / \
  --setenv XDG_DATA_HOME /tmp/data --unsetenv XDG_CONFIG_HOME \
  bash -seu -o pipefail <<'SH'
mkdir -p "$HOME/.config/cloak" /tmp/data/cloak/modules
digest=$(printf 'test-saltfixture' | sha256sum | cut -d' ' -f1)
cat > "$HOME/.config/cloak/config.lisp" <<EOF
(:listen-host "127.0.0.1" :listen-port 25667 :listen-tls nil
 :web-host "127.0.0.1" :web-port 25401 :enabled-modules ("savebuff" "clientbuffer")
 :users ((:name "demo" :password-hash "sha256:test-salt:$digest"
          :networks ((:name "test" :server "127.0.0.1" :port 25668
                      :tls nil :nick "demo" :username "demo")))))
EOF
save=/tmp/data/cloak/modules/savebuff.sexp
printf '%s\n' '(("demo/test/#test" (:raw ":demo!u@h PRIVMSG #test :fixture-message" :time 3900000000)))' > "$save"
/tmp/cloak-under-test >/tmp/cloak.log 2>&1 &
pid=$!
trap 'tail -30 /tmp/cloak.log' EXIT
base=http://127.0.0.1:25401
curl -fs --retry 6 --retry-connrefused --retry-delay 1 --max-time 2 "$base/login" -o /tmp/login
grep -qi login /tmp/login
curl -fsS --max-time 3 "$base/static/fluxion.js" -o /tmp/client.js
test -s /tmp/client.js
for path in //etc/hostname /../../../etc/hostname /%2fetc/hostname; do
  test "$(curl -s --path-as-is --max-time 3 -o /dev/null -w '%{http_code}' "$base/static$path")" = 404
done
curl -fsS --max-time 3 "$base/health" | grep -qi hunchentoot
exec 3<>/dev/tcp/127.0.0.1/25667
printf 'PASS demo/test:fixture\r\nNICK demo\r\nUSER demo 0 * :Demo\r\nPING :ready\r\n' >&3
pong=0 playback=0
while (( !pong || !playback )); do
  IFS= read -r -t 8 line <&3
  case "$line" in
    *PONG*ready*) pong=1 ;;
    *fixture-message*) playback=1 ;;
  esac
done
mv "$save" "$save.seed"
kill -TERM "$pid"
timeout 15 tail --pid="$pid" -f /dev/null
wait "$pid"
grep -q 'Bouncer stopped' /tmp/cloak.log
grep -q 'demo/test/demo' /tmp/data/cloak/modules/clientbuffer.sexp
grep -q 'fixture-message' "$save"
grep -q '3900000000' "$save"
echo "PASS: standalone web, IRC listener, SIGTERM and playback flush"
SH
