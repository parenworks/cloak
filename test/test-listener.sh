#!/usr/bin/env bash
# Run the saved image with a private network and disposable TLS, IRC and web ports.
set -euo pipefail
binary=$(realpath "${1:-bin/cloak}")
test -x "$binary"
exec bwrap --die-with-parent --unshare-net --unshare-pid \
  --ro-bind / / --dev /dev --proc /proc --tmpfs /tmp --tmpfs /root --tmpfs /home \
  --ro-bind "$binary" /tmp/cloak-under-test \
  --ro-bind "$(dirname "$(realpath "$0")")/check-listener.py" /tmp/check-listener.py \
  --chdir /tmp --setenv HOME /tmp --setenv XDG_CONFIG_HOME /tmp/config \
  --setenv XDG_DATA_HOME /tmp/data timeout 55 python3 - <<'PY'
import concurrent.futures
import hashlib
import os
from pathlib import Path
import socket
import ssl
import subprocess
import time

assert socket.if_nameindex() == [(1, "lo")]
subprocess.run(["openssl", "req", "-x509", "-newkey", "ec", "-pkeyopt", "ec_paramgen_curve:prime256v1",
                "-nodes", "-days", "1", "-subj", "/CN=localhost", "-addext", "subjectAltName=IP:127.0.0.1",
                "-keyout", "key.pem", "-out", "cert.pem"], check=True, stderr=subprocess.DEVNULL)
os.environ["SSL_CERT_FILE"] = "/tmp/cert.pem"
ctx = ssl.create_default_context()
address = ("127.0.0.1", 25667)
config = Path("config/cloak/config.lisp")
config.parent.mkdir(parents=True)
digest = hashlib.sha256(b"test-saltfixture").hexdigest()
config.write_text(f'''(:listen-host "127.0.0.1" :listen-port 25667 :listen-tls t
 :tls-cert "/tmp/cert.pem" :tls-key "/tmp/key.pem"
 :web-host "127.0.0.1" :web-port 25401 :enabled-modules ("savebuff")
 :users ((:name "demo" :password-hash "sha256:test-salt:{digest}"
          :networks ((:name "test" :server "127.0.0.1" :port 25668
                      :tls nil :nick "demo" :username "demo")))))''')

def connect():
    return socket.create_connection(address, timeout=3)

def secure():
    return ctx.wrap_socket(connect(), server_hostname=address[0])

def check():
    subprocess.run(["python3", "check-listener.py", *map(str, address)], check=True, timeout=6)

def wait_closed(sock, seconds):
    sock.settimeout(seconds)
    assert not sock.recv(1)
    sock.close()

with open("bouncer.log", "w") as log:
    process = subprocess.Popen(["./cloak-under-test"], stdout=log, stderr=log)
    try:
        for _ in range(100):
            try:
                idle = connect()
                break
            except ConnectionRefusedError:
                time.sleep(0.05)
        else:
            raise RuntimeError("Listener did not start")
        pending = secure()
        pending.sendall(b"CAP LS 302\r\n")
        assert b"CAP * LS" in pending.recv(1024)
        active = secure()
        active.sendall(b"PASS demo/test:fixture\r\nNICK demo\r\nUSER demo 0 * :Fixture\r\n")
        reader = active.makefile("rb")
        assert b" 001 demo " in reader.readline()
        with concurrent.futures.ThreadPoolExecutor(4) as pool:
            list(pool.map(lambda _: check(), range(4)))
        wait_closed(idle, 13)
        wait_closed(pending, 25)
        active.sendall(b"PING :still-here\r\n")
        assert any(b"still-here" in reader.readline() for _ in range(20))
        check()
        print("PASS: concurrent setup, TLS and registration expiry, authenticated session retained", flush=True)
        idle = connect()
        pending = secure()
        check()
        process.terminate()
        assert process.wait(timeout=8) == 0
        assert "Bouncer stopped" in Path("bouncer.log").read_text()
        print("PASS: clean shutdown with a live client and pending TLS and IRC clients")
    finally:
        if process.poll() is None:
            process.kill()
            process.wait()
        if process.returncode:
            print(Path("bouncer.log").read_text()[-1600:])
PY
