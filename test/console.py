"""Run the built console with disposable IRC peers and a clean headless browser."""
import argparse
import hashlib
import os
from pathlib import Path
import shutil
import socket
import subprocess
import tempfile
import threading
import time

from playwright.sync_api import sync_playwright


def listener():
    s = socket.socket()
    s.bind(("127.0.0.1", 0))
    s.listen()
    return s


def port():
    with listener() as s:
        return s.getsockname()[1]


def network(server, rooms):
    with server.accept()[0] as conn, conn.makefile("rb") as reader:
        for line in reader:
            if line.startswith(b"USER "):
                conn.sendall(b":irc.test 001 nova :Welcome\r\n")
                for room in rooms:
                    conn.sendall((f":nova!n@irc.test JOIN {room}\r\n"
                                  f":irc.test 353 nova = {room} :nova birch lin\r\n"
                                  f":irc.test 366 nova {room} :End\r\n").encode())
            if line.startswith(b"QUIT"):
                break


def attach(irc, nick):
    client = socket.create_connection(("127.0.0.1", irc), timeout=6)
    client.sendall((f"PASS nova/Libera:fixture\r\nNICK nova\r\nUSER {nick} 0 * :Fixture\r\n").encode())
    assert b" 001 nova " in client.recv(4096)
    return client


def check(browser, url, irc, out):
    page = browser.new_context(viewport={"width": 1440, "height": 950}).new_page()
    errors = []
    page.on("pageerror", lambda error: errors.append(str(error)))
    syncs = []
    page.on("console", lambda msg: syncs.append(msg.text)
            if msg.text.startswith("Fluxion SSE: synchronized") else None)
    page.set_default_timeout(7500)

    def shot(name):
        if page.locator("#stream").count():
            page.wait_for_selector(".stream.live")
        page.evaluate("document.fonts.ready")
        page.wait_for_timeout(450)
        page.screenshot(path=out / (name + ".png"), full_page=True, animations="disabled")

    page.goto(url + "/diagnostics")
    assert page.url == url + "/login"
    shot("login")
    assert page.locator("input#username").count()
    def fixture_login(user):
        token = page.locator('meta[name="fluxion-csrf"]').get_attribute("content")
        return page.request.post(url + "/action/login-form/login", headers={"X-CSRF-Token": token},
                                 data={"username": user, "password": "fixture"}).text()

    assert "fluxion-redirect" not in fixture_login("guest")
    assert page.request.get(url + "/config", max_redirects=0).status == 303
    assert "fluxion-redirect" in fixture_login("nova")
    page.goto(url + "/")
    page.wait_for_selector(".stream.live")
    page.wait_for_selector("#network-summary li:nth-child(2)")
    page.get_by_text("3/3 online", exact=True).wait_for(timeout=45000)
    shot("dashboard")
    other = page.context.new_page()
    other.goto(url + "/config")
    assert "synthetic-only" not in other.content() and "sha256:" not in other.content()
    other.fill('[name="listen-host"]', "unfinished-value")
    with attach(irc, "mobile") as client:
        page.get_by_text("3 attached", exact=True).wait_for(timeout=9000)
        assert other.input_value('[name="listen-host"]') == "unfinished-value"
        before = len(syncs)
        page.context.set_offline(True)
        page.evaluate("fluxionReconnect()")
        page.wait_for_timeout(900)
        client.sendall(b"QUIT\r\n")
        page.wait_for_timeout(2400)
        page.context.set_offline(False)
    page.get_by_text("2 attached", exact=True).wait_for(timeout=18000)
    assert len(syncs) > before
    assert other.input_value('[name="listen-host"]') == "unfinished-value"
    other.locator('[name="listen-port"]').fill("65536")
    other.locator('[name="listen-port"]').evaluate("e => e.removeAttribute('max')")
    other.get_by_text("Save Listener Settings", exact=True).click()
    other.get_by_text("Listener port must be between 1 and 65535.").wait_for()
    assert other.input_value('[name="listen-host"]') == "unfinished-value"
    other.reload()
    assert other.input_value('[name="listen-host"]') == "127.0.0.1"
    other.goto(url + "/diagnostics")
    with socket.create_connection(("127.0.0.1", irc)):
        other.get_by_text("1 / 32", exact=True).wait_for(timeout=7500)
    other.get_by_text("0 / 32", exact=True).wait_for(timeout=7500)
    other.close()
    page.click(".theme")
    shot("light")
    page.click(".theme")
    for view in ("networks", "clients", "channels", "events", "buffers", "modules",
                 "users", "users/nova", "users/nova/networks/Libera", "config", "diagnostics", ""):
        page.set_viewport_size({"width": 1366, "height": 920})
        assert page.goto(url + "/" + view).status == 200
        page.wait_for_selector("main")
        if view in ("networks", "modules", "config", "diagnostics", "buffers"):
            shot(view)
        if view == "buffers":
            page.locator('button:text("View")').first.click()
            page.wait_for_selector(".message-row")
            assert page.locator("button[data-confirm]").count()
            page.fill('[aria-label="Search messages"]', "Sample message 170")
            assert page.locator(".message-row:visible").count() == 1
        if view == "users":
            assert page.locator('a[href="/users/nova"]').count()
        if view == "users/nova":
            assert page.locator('a[href="/users/nova/networks/Libera"]').count()
        if view == "channels":
            assert page.locator("tbody tr").count() == 8
        page.set_viewport_size({"width": 375, "height": 812})
        assert page.evaluate("document.documentElement.scrollWidth <= innerWidth"), view
        if not view:
            shot("mobile")
            page.click(".menu")
            page.locator('.nav-item[href="/channels"]').click()
            page.wait_for_url(url + "/channels")
    page.goto(url + "/logout")
    page.goto(url + "/networks")
    assert page.url == url + "/login"
    assert not errors, errors
    print("PASS: login, live counts, tabs, drafts, recovery, management pages, mobile navigation and logout")


def run(root, out):
    config = root / "config/cloak"
    data = root / "data/cloak/modules"
    config.mkdir(parents=True)
    data.mkdir(parents=True)
    web, irc = port(), port()
    digest = hashlib.sha256(b"samplefixture").hexdigest()
    networks = []
    peers = []
    playback = []
    for name, rooms in [("Libera", ["#lisp", "#commonlisp", "#emacs", "#linux"]),
                        ("OFTC", ["#debian", "#wayland"]), ("EFnet", ["#irc", "#radio"])]:
        peer = listener()
        peers.append(peer)
        threading.Thread(target=network, args=(peer, rooms), daemon=True).start()
        password = ':password "synthetic-only"' if name == "EFnet" else ""
        networks.append(f'(:name "{name}" :server "127.0.0.1" :port {peer.getsockname()[1]} '
                        f':tls nil :nick "nova" :username "nova" {password})')
        for room in rooms:
            records = ''.join(f'(:raw ":nova!n@irc.test PRIVMSG {room} :Sample message {i}" '
                              f':time {int(time.time()) + 2208988800 - i})' for i in range(183, 0, -1))
            playback.append(f'("nova/{name}/{room}" {records})')
    (data / "savebuff.sexp").write_text("(" + "".join(playback) + ")")
    (config / "config.lisp").write_text(f'''(:listen-host "127.0.0.1" :listen-port {irc} :listen-tls nil
 :web-host "127.0.0.1" :web-port {web} :enabled-modules ("savebuff" "clientbuffer" "auto-away")
 :playback-lines 3 :users ((:name "nova" :admin-p t :password-hash "sha256:sample:{digest}"
 :networks ({" ".join(networks)})) (:name "guest" :admin-p nil :password-hash "sha256:sample:{digest}")))''')
    env = dict(os.environ, HOME=str(root), TMPDIR=str(root), XDG_CONFIG_HOME=str(root / "config"),
               XDG_DATA_HOME=str(root / "data"))
    with open(out / "console.log", "w") as log:
        proc = subprocess.Popen([Path(__file__).resolve().parents[1] / "bin/cloak"],
                                env=env, cwd=root, stdout=log, stderr=log)
        try:
            time.sleep(4.6)
            assert proc.poll() is None, "See console.log"
            with attach(irc, "desktop"), attach(irc, "laptop"), sync_playwright() as pw:
                browser = pw.chromium.launch(executable_path=shutil.which("chromium"))
                check(browser, f"http://127.0.0.1:{web}", irc, out)
                browser.close()
        finally:
            if proc.poll() is None:
                proc.terminate()
                proc.wait(timeout=15)
            for peer in peers:
                peer.close()
            assert proc.returncode == 0


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as directory:
        run(Path(directory), args.output.resolve())
