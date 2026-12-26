"""Run via test-bridge.sh only. Exercise CLoak against a loopback IRC peer."""
import json
import os
from pathlib import Path
import select
import socket
import subprocess
import time
from contextlib import closing


assert socket.if_nameindex() == [(1, "lo")]
directory = Path(os.environ["CLOAK_BRIDGE_DIR"])
directory.mkdir(mode=0o700)
endpoint = directory / "history.sock"
config = Path(os.environ["XDG_CONFIG_HOME"]) / "cloak/config.lisp"
config.parent.mkdir(parents=True)
playback = Path(os.environ["XDG_DATA_HOME"]) / "cloak/modules/savebuff.sexp"
playback.parent.mkdir(parents=True)
playback.write_text('''(("demo/test/#project" (:raw ":demo!u@CLoak PRIVMSG #project :old" :time 3900000000))
                       ("other/test/#project" (:raw ":x!u@host PRIVMSG #project :excluded-user"))
                       ("demo/other/#project" (:raw ":x!u@host PRIVMSG #project :excluded-network")))''')


def call(method, params=None, request_id=1):
    request = dict(jsonrpc="2.0", method=method, params=params or {})
    if request_id is not None:
        request["id"] = request_id
    reader.stdin.write(json.dumps(request) + "\n")
    reader.stdin.flush()
    if request_id is not None:
        reply = json.loads(reader.stdout.readline())
        assert reply["id"] == request_id
        return reply


def tool(name, **args):
    return call("tools/call", {"name": name, "arguments": args})


def result(name="irc_read_messages", **args):
    response = tool(name, **args)["result"]
    assert not response["isError"], response
    return json.loads(response["content"][0]["text"])


def check(server):
    peer, _ = server.accept()
    with peer, closing(peer.makefile("rwb", buffering=0)) as irc:
        peer.settimeout(8)
        assert irc.readline().startswith(b"CAP LS")
        assert irc.readline().startswith(b"NICK demo")
        assert irc.readline().startswith(b"USER demo")

        def feed(*lines):
            peer.sendall(("\r\n".join((*lines, "PING :ready", ""))).encode())
            assert irc.readline().strip().endswith(b"ready")

        feed(":test 001 demo :Welcome",
             "@msgid=excluded-tag :Example!u@private.host PRIVMSG #project :Plan A",
             ":Example!u@private.host PRIVMSG demo :Reply to demo",
             ":Example!u@private.host NOTICE #project :excluded-notice",
             ":Example!u@private.host PRIVMSG #project :\x01VERSION excluded-ctcp\x01",
             ":Example!u@private.host PRIVMSG #private :excluded-channel",
             ":Someone!u@private.host PRIVMSG demo :excluded-dm")
        assert endpoint.stat().st_mode & 0o777 == 0o600
        with socket.socket(socket.AF_UNIX) as wire:
            wire.connect(str(endpoint))
            raw = wire.makefile("rb").read()
            assert b"excluded" not in raw and b"private.host" not in raw
            assert b"Plan A" in raw and b"Reply to demo" in raw
        assert call("tools/list")["error"]["code"] == -32002
        assert call("initialize", {"protocolVersion": "2025-06-18", "capabilities": {},
                                  "clientInfo": {"name": "fixture", "version": "1"}})["result"]["protocolVersion"] == "2025-06-18"
        call("notifications/initialized", request_id=None)
        tools = call("tools/list", request_id="catalog")["result"]["tools"]
        assert {t["name"] for t in tools} == {"irc_list_conversations", "irc_read_messages"}
        assert all(t["annotations"]["readOnlyHint"] for t in tools)
        assert tool("irc_propose_message", network="test", target="#project",
                    text="A draft")["error"]["code"] == -32602
        scope = result("irc_list_conversations")
        assert scope["network"] == "test" and set(scope["targets"]) == {"#project", "@example"}
        assert result(target="@example")["messages"][0]["text"] == "Reply to demo"
        messages = result(target="#project")["messages"]
        assert [m["text"] for m in messages] == ["old", "Plan A"]
        assert messages[0] == {"sender": "demo", "text": "old", "time": 1691011200}
        feed(':other!u@h PRIVMSG #project :Plan B',
             ':Example!u@h PRIVMSG #project :\x02plan "C" \\ \u2603')
        filtered = result(target="#project", sender="example", contains="PLAN",
                          since=messages[1]["time"])["messages"]
        assert [m["text"] for m in filtered] == ["Plan A", 'plan "C" \\ \u2603']
        assert result(target="#project", limit=1)["messages"] == filtered[-1:]
        assert tool("irc_read_messages")["error"]["code"] == -32602
        for args in ({"limit": 51}, {"since": False}, {"network": "other"}, {"limit": 0}):
            assert tool("irc_read_messages", target="#project", **args)["error"]["code"] == -32602
        assert tool("irc_send_message", target="#project")["error"]["code"] == -32602
        assert tool("irc_read_messages", target="#private")["result"]["isError"]
        feed(*(f":bot!u@h PRIVMSG #project :item {n}" for n in range(105)))
        assert not result(target="#project", sender="Example")["messages"]
        assert len(result(target="#project", limit=50)["messages"]) == 50
        directory.chmod(0o755)
        assert tool("irc_list_conversations")["result"]["isError"]
        directory.chmod(0o700)
        print("PASS: playback, new replies, scope, private socket, tools, filters and retention")
        bouncer.terminate()
        assert bouncer.wait(timeout=10) == 0
        assert not endpoint.exists()
        assert tool("irc_list_conversations")["result"]["isError"]
        print("PASS: shutdown removes socket; no cached results")


with socket.socket() as server:
    server.bind(("127.0.0.1", 0))
    server.listen()
    server.settimeout(95)
    config.write_text(f'''(:listen-host "127.0.0.1" :listen-port 25667 :listen-tls nil
      :enabled-modules ("savebuff" "history-bridge")
      :users ((:name "demo" :password-hash "disabled"
               :networks ((:name "test" :server "127.0.0.1" :port {server.getsockname()[1]}
                           :tls nil :nick "demo" :username "demo")))))''')
    command = ["sbcl", "--noinform", "--no-sysinit", "--no-userinit", "--non-interactive",
               "--load", os.environ["QUICKLISP_SETUP"],
               "--eval", '(push (truename "./") asdf:*central-registry*)',
               "--eval", '(ql:quickload "cloak/bridge" :silent t)', "--eval", "(cloak:main)"]
    with subprocess.Popen(command) as bouncer:
        try:
            # Cold SBCL and IOLib builds start with an empty sandbox cache.
            deadline = time.monotonic() + 240
            while not select.select([server], [], [], 0.2)[0]:
                assert bouncer.poll() is None and time.monotonic() < deadline, "CLoak startup failed"
            with subprocess.Popen(["bridge/reader"], stdin=subprocess.PIPE,
                                  stdout=subprocess.PIPE, text=True) as reader:
                check(server)
        finally:
            if bouncer.poll() is None:
                bouncer.terminate()
