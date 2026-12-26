"""Pass synthetic IRC through a clean Emacs, Clatter and the stdio MCP reader."""
import json
import os
from pathlib import Path
import socket
import subprocess
import tempfile
import time


root = Path(__file__).resolve().parents[1]
clatter = os.environ.get("CLATTER_ROOT", root.parent / "clatter.el")
reader = os.environ.get("CLOAK_READER", root / "bridge/reader")
fixture = r'''
(let* ((dir (getenv "CLOAK_BRIDGE_DIR"))
       (clatter-log-directory (expand-file-name "logs" dir))
       (clatter-log-enable t)
       (conn (clatter-connection--create :network-id "test" :state :connected
                                         :nick "demo" :isupport (make-hash-table :test 'equal)))
       (other (clatter-connection--create :network-id "other" :state :connected :nick "other")))
  (puthash "test" conn clatter-connections)
  (puthash "other" other clatter-connections)
  (puthash "STATUSMSG" "@" (clatter-connection-isupport conn))
  (let ((clatter-log-enable nil))
    (cl-assert (null (cloak-history--logs "test" "#project"))))
  (let ((clatter-log-exclude-targets '("#PROJECT")))
    (cl-assert (null (cloak-history--logs "test" "#project"))))
  (cl-assert (condition-case nil (progn (cloak-history-start "test" '("@example") dir) nil)
               (user-error t)))
  (cloak-history-start "test" '("#project" "#project.dev") dir)
  (cl-assert (ring-empty-p (cdar cloak-history--channels)))
  (dotimes (n 105)
    (run-hook-with-args 'clatter-privmsg-hook conn '("tester" "a" "h")
                        "#project" (format "item %d" n) nil))
  (cl-assert (= 100 (ring-length (cdar cloak-history--channels))))
  (cloak-history-stop)
  (let ((buffer (generate-new-buffer " *fixture*")))
    (push (cons (cons "test" "#project") buffer) clatter--buffer-alist)
    (with-current-buffer buffer
      (setq-local clatter--network "test" clatter--target "#project" clatter--buffer-type 'channel)
      (dolist (line '((privmsg "First") (privmsg "Second") (notice "excluded-notice")
                      (privmsg "[ops] excluded-restricted")))
        (insert (propertize "rendered\n" 'clatter-sender "user" 'clatter-msg-type (car line)
                            'clatter-text (cadr line) 'clatter-server-time (seconds-to-time 1609459200))))
      (insert "excluded-draft")))
  (setf (clatter-connection-state conn) :connecting)
  (cloak-history-autostart "test" '("#project" "#project.dev") dir t)
  (run-hook-with-args 'clatter-connect-hook "other")
  (cl-assert (eq (cloak-history-status) :stopped))
  (setf (clatter-connection-state conn) :connected)
  (run-hook-with-args 'clatter-connect-hook "test")
  (cl-assert (eq (nth 1 (cloak-history-status)) :connected))
  (run-hook-with-args 'clatter-disconnect-hook "other" "fixture")
  (cl-assert cloak-history--server)
  (run-hook-with-args 'clatter-disconnect-hook "test" "fixture")
  (cl-assert (eq (cloak-history-status) :stopped))
  (run-hook-with-args 'clatter-connect-hook "test")
  (run-hook-with-args 'clatter-connect-hook "test")
  (unwind-protect
      (progn
        (dolist (line '(":user!a@excluded.host PRIVMSG #PROJECT :Hello"
                        ":user!a@h PRIVMSG demo :excluded-dm"
                        ":user!a@h PRIVMSG #project2 :excluded-channel"
                        ":user!a@h PRIVMSG @#project :excluded-restricted"
                        "@time=2021-01-01T00:00:00Z :user!a@h PRIVMSG #project :First"
                        ":user!a@h NOTICE #project :excluded-notice"))
          (clatter-dispatch-message conn (clatter-parse-line line)))
        (clatter-dispatch-message other (clatter-parse-line ":user!u@h PRIVMSG #project :excluded-network"))
        (dotimes (n 2002)
          (run-hook-with-args 'clatter-privmsg-hook conn '("tester" "a" "h")
                              "#project.dev" (format "item %d" n) nil))
        (run-hook-with-args 'clatter-privmsg-hook conn '("demo" "*" "*")
                            "#project" (concat "\002" (string 9731)) nil)
        (cloak-history-refresh)
        (cl-assert (= 2000 (ring-length (cdadr cloak-history--channels))))
        (with-temp-file (expand-file-name "ready" dir))
        (let ((deadline (+ 25 (float-time))))
          (while (and (not (file-exists-p (expand-file-name "stop" dir)))
                      (< (float-time) deadline))
            (accept-process-output nil 0.05))))
    (cloak-history-stop))
  (cl-assert (not (memq #'cloak-history--record clatter-privmsg-hook)))
  (cl-assert (null cloak-history--channels))
  (run-hook-with-args 'clatter-connect-hook "test")
  (cl-assert (eq (cloak-history-status) :stopped))
  (let ((fresh (expand-file-name "new-socket-dir" dir)))
    (cloak-history-autostart "test" '("#project") fresh t)
    (cl-assert (eq (nth 1 (cloak-history-status)) :connected))
    (cl-assert (= (file-modes fresh) #o700))
    (cloak-history-stop))
  (cloak-history-start "test" '("#project") dir)
  (cl-assert (ring-empty-p (cdar cloak-history--channels)))
  (cloak-history-stop))
'''

with tempfile.TemporaryDirectory() as folder:
    env = dict(os.environ, CLOAK_BRIDGE_DIR=folder, TZ="UTC")
    logs = Path(folder) / "logs/test"
    logs.mkdir(parents=True)
    (logs / "#project-2020-12-31.log").write_text(
        "[2020-12-31 23:59:59] <user> Older\n"
        "[2021-01-01 00:00:00] <user> First\n"
        "[2021-01-01 00:00:00] <user> [ops] excluded-ops\n"
        "[2021-01-01 00:00:00] -user- excluded-notice\n"
        "[2021-01-01 00:00:01] <user> Third\n")
    dm = logs / "user-2020-12-31.log"
    dm.write_text("[2020-12-31 23:59:55] <user> excluded-query\n")
    (logs / "#project-2020-12-30.log").symlink_to(dm)
    (logs / "#projectXdev-2020-12-31.log").write_bytes(dm.read_bytes())
    sock = Path(folder) / "history.sock"
    stop = Path(folder) / "stop"
    cmd = ["emacs", "-Q", "--batch", "-L", clatter,
           "-l", root / "bridge/cloak-history.el", "--eval", fixture]
    with subprocess.Popen(cmd, env=env) as emacs:
        try:
            deadline = time.monotonic() + 10
            while not (Path(folder) / "ready").exists():
                assert emacs.poll() is None and time.monotonic() < deadline
                time.sleep(0.03)
            assert sock.stat().st_mode & 0o777 == 0o600
            with socket.socket(socket.AF_UNIX) as client:
                client.settimeout(5)
                client.connect(str(sock))
                wire = client.makefile("rb").read()
                assert b"excluded" not in wire
                data = json.loads(wire)["conversations"]
                assert len(data["#project"]) == 6
                assert data["#project.dev"][0]["text"] == "item 2"
            requests = [
                dict(id=1, method="initialize", params={"protocolVersion": "2025-06-18"}),
                dict(method="notifications/initialized"),
                dict(id=2, method="tools/call", params={"name": "irc_list_conversations"}),
                dict(id=3, method="tools/call", params={"name": "irc_read_messages",
                                                       "arguments": {"target": "#project"}}),
                dict(id=4, method="tools/call", params={"name": "irc_read_messages",
                                                       "arguments": {"target": "@example"}})]
            for request_id, extra in enumerate([{}, {"offset": 1}, {"offset": 2},
                                                 {"offset": -1}, {"before": False}], 5):
                args = dict(target="#project", since=1609459200, before=1609459201,
                            sender="USER", limit=1)
                args.update(extra)
                requests.append(dict(id=request_id, method="tools/call",
                                     params={"name": "irc_read_messages", "arguments": args}))
            lines = "".join(json.dumps(dict(jsonrpc="2.0", **r)) + "\n" for r in requests)
            output = subprocess.check_output([reader], input=lines, text=True, env=env, timeout=15)
            replies = {r["id"]: r.get("result", r.get("error")) for r in map(json.loads, output.splitlines())}
            assert set(json.loads(replies[2]["content"][0]["text"])["targets"]) == set(data)
            messages = json.loads(replies[3]["content"][0]["text"])["messages"]
            assert [m["text"] for m in messages] == ["Older", "First", "Second", "Third", "Hello", "\u2603"]
            assert messages[0]["source"] == "log" and messages[2]["source"] == "scrollback"
            assert messages[-1]["source"] == "live"
            assert replies[4]["isError"]
            first, second, empty = [json.loads(replies[i]["content"][0]["text"]) for i in (5, 6, 7)]
            assert first["nextOffset"] == 1 and first["messages"] == messages[2:3]
            assert "nextOffset" not in second and second["messages"] == messages[1:2]
            assert empty["messages"] == []
            assert replies[8]["code"] == replies[9]["code"] == -32602
        finally:
            stop.touch()
            assert emacs.wait(timeout=5) == 0
    assert not sock.exists()
    print("PASS: Clatter scope, scrollback, logs, deduplication, UTF-8, paging, reconnect and revocation")
