"""Use only synthetic data and fresh scratch storage, with loopback listeners."""
import hashlib
import os
from pathlib import Path
import socket
import subprocess
import sys
import tempfile
import time


binary, worker = (str(Path(arg).resolve()) for arg in sys.argv[1:])


def port():
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        return sock.getsockname()[1]


with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp)
    config = root / "cloak/config.lisp"
    modules = root / "cloak/modules"
    modules.mkdir(parents=True)
    secret = root / "kairos.key"
    secret.write_bytes(os.urandom(32))
    env = dict(os.environ, HOME=tmp, XDG_CONFIG_HOME=tmp, XDG_DATA_HOME=tmp,
               CLOAK_KAIROS_DIR=tmp, CREDENTIALS_DIRECTORY=tmp, CLOAK_KAIROS_WORKER=worker)
    irc = port()
    digest = hashlib.sha256(b"samplefixture").hexdigest()
    config.write_text(f'''(:listen-host "127.0.0.1" :listen-port {irc} :listen-tls nil
       :web-host "127.0.0.1" :web-port {port()} :enabled-modules ("savebuff" "clientbuffer")
       :users ((:name "demo" :password-hash "sha256:sample:{digest}"
       :networks ((:name "test" :server "127.0.0.1" :port {port()} :tls nil :nick "demo")))))''')
    source = modules / "savebuff.sexp"
    saved = root / "savebuff.kdb"
    source.write_text('''(("demo/test/#test"
        (:raw ":a PRIVMSG #test :first-line" :time 3900000000 :msgid nil)
        (:raw ":b PRIVMSG #test :second-line" :time 3900000000 :msgid "unique")))''')

    def read(name):
        return subprocess.check_output([worker, "read", name], env=env, timeout=25)

    def cycle(**overrides):
        with (root / "test.log").open("wb") as log:
            process = subprocess.Popen([binary], cwd=tmp, env={**env, **overrides},
                                       stdout=log, stderr=log)
            try:
                for _ in range(100):
                    if process.poll() is not None:
                        raise RuntimeError("bouncer stopped")
                    try:
                        conn = socket.create_connection(("127.0.0.1", irc), timeout=5)
                        break
                    except ConnectionRefusedError:
                        time.sleep(.1)
                else:
                    raise RuntimeError("listener not ready")
                with conn, conn.makefile("rb") as reader:
                    conn.sendall(b"PASS demo/test:fixture\r\nNICK demo\r\nUSER device 0 * :Demo\r\n")
                    for marker in [b"first-line", b"second-line"]:
                        assert any(marker in line for line in reader)
            finally:
                process.terminate()
                assert process.wait(timeout=35) == 0
        return (root / "test.log").read_text()

    first = cycle()
    assert "Kairos verified savebuff" in first, first
    assert b"first-line" not in saved.read_bytes()
    assert b"unique" in read("savebuff")
    assert b"demo/test/device" in read("clientbuffer")
    assert b"Bouncer stopped" in read("events")
    source.rename(root / "recovery")
    second = cycle()
    for name in ("events", "savebuff", "clientbuffer"):
        assert f"Kairos restored {name}" in second, second
    assert read("events").count(b"Bouncer starting") == 2
    source.write_text(source.read_text().replace("first-line", "first-line-new"))
    assert "Kairos importing savebuff" in cycle()
    assert b"first-line-new" in read("savebuff")
    print("PASS: encrypted snapshots, tied times, missing ID, Kairos-only recovery, cursors, events and stale-generation reconciliation")
    original = saved.read_bytes()
    assert "preserving snapshot" in cycle(CLOAK_KAIROS_WORKER=str(root / "unavailable"))
    assert saved.read_bytes() == original
    key = secret.read_bytes()
    secret.write_bytes(os.urandom(32))
    assert "preserving snapshot" in cycle()
    assert saved.read_bytes() == original
    secret.write_bytes(key)
    subprocess.run([worker, "write", "savebuff"], env=env, input=b"nil", check=True)
    assert read("savebuff") == b"NIL"
    print("PASS: worker outage, wrong-key preservation, recovery file playback and empty generation")
