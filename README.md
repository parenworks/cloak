# ![CLoak](brand/github.png)

[Website and interactive demo](https://bouncer.paren.works/) | [Run the public site](site/README.md)

An IRC bouncer written in Common Lisp with a [Fluxion](https://github.com/parenworks/Fluxion) web admin interface.

## What is CLoak?

CLoak sits between your IRC clients and the IRC server, maintaining a persistent
connection so you stay online 24/7. When your client reconnects, CLoak replays
any messages you missed.

## Community and support

[Join the conversation](https://web.libera.chat/#paren.works) in `#paren.works`
on Libera.Chat. Ask about IRC, running your bouncer or a project of your own.
No installation required. For reproducible bugs, use [GitHub Issues](https://github.com/parenworks/cloak/issues).
Please keep account details, passwords and private messages out of public reports.

## Features

### Core
- **Persistent connections** - stays connected even when all clients disconnect
- **Message buffering** - ring buffer per channel/DM with configurable size
- **Per-client playback** - each client gets only messages it missed
- **Multi-network** - connect to multiple IRC networks simultaneously
- **Multi-user** - host for yourself or your team
- **TLS** - both upstream (to server) and downstream (to clients)
- **SASL** - relay SASL authentication to upstream servers

An optional [read-only MCP bridge](bridge/README.org) can share selected
conversations locally without attaching a client. It is off by default.
A separate opt-in Clatter tool can propose a channel message. Only the
person reviewing it in Emacs can confirm sending through Clatter.

### IRCv3
- CAP negotiation (302)
- Message tags passthrough (server-time, msgid, batch)
- CHATHISTORY integration
- Labeled responses

### Operations console (Fluxion)
- See attached clients, registered networks, joined channels and message counts.
- Inspect connection setup, timeouts, playback and the last 100 operational events.
- Manage accounts, networks, autojoin, modules and server settings.
- Search a playback buffer without exporting its contents.
- Switch between light and dark themes. Both use local fonts and [CLoak artwork](brand/README.org).

The console is for accounts with `:admin-p t`. Check this setting before
upgrading. IRC accounts without that flag can still connect to the bouncer.
Keep the HTTP interface private. The console has access to all users' playback.

### Modules
- Extensible module system (similar to ZNC)
- Modules can hook into upstream and downstream message flow

### Operations
- Runs as a systemd service
- Lisp config file (human-editable, web-editable)
- Config auto-generated on first run

## Screenshots

All screenshots use a disposable bouncer, simulated networks and synthetic messages.

![Sign in](images/login.png)

### Dashboard
![Dashboard](images/dashboard.png)
The connection path links to clients, listener diagnostics and upstream networks.
The top bar's Live indicator tracks the browser stream, not IRC health.
[Light theme](images/light.png) | [Mobile](images/mobile.png)

### Diagnostics
![Listener diagnostics](images/diagnostics.png)
Accepting means the accept loop has made progress within four seconds.
Setup counts exclude authenticated clients and are not the kernel accept queue.
Use the external TLS and IRC check below to verify reachability.

### Networks
![Networks](images/networks.png)
Per-user network management. View connection status, connect/disconnect networks, and add or edit network configurations.

### Modules
![Modules](images/modules.png)
ZNC-style module system with enable/disable toggles and inline settings. Modules extend CLoak with features like auto-away, MOTD blocking, playback extras, and per-client buffer tracking.

### Configuration
![Configuration](images/config.png)
Edit the IRC listener, web interface and playback settings. The configuration
preview omits account hashes and server passwords.

## Dependencies

- SBCL (or CCL)
- Quicklisp
- [Fluxion](https://github.com/parenworks/Fluxion) (optional, tested with `a615ea94c9d122849a8c16eb367e3737c69e0199` for the console)

## Quick Start

For a headless bouncer:

```lisp
(ql:quickload "cloak")
(cloak:start :web nil)
```

To include the web admin, clone Fluxion into Quicklisp's local projects and load the web system:

```bash
git clone https://github.com/parenworks/Fluxion.git ~/quicklisp/local-projects/fluxion
git -C ~/quicklisp/local-projects/fluxion switch --detach a615ea94c9d122849a8c16eb367e3737c69e0199
```

```lisp
(ql:register-local-projects)
(ql:quickload "cloak/web")
(cloak:start)
```

The web admin will be available at `http://127.0.0.1:8076` by default.
Interactive `cloak:start` uses Woo unless you pass `:web-server :hunchentoot`.

To build a standalone executable with the web admin:

```bash
make build
```

To build a headless executable without Fluxion or web-server dependencies:

```bash
make build WEB=0
```

Both commands produce `bin/cloak`.

The standalone web image uses Hunchentoot so that CLoak owns SIGTERM and
SIGINT. Woo's libev signal watchers can stop just HTTP and leave the
bouncer running. On shutdown CLoak stops accepting clients, detaches them,
disconnects upstreams and unloads modules, including a final `savebuff`
write when enabled.

After a web build with the default config location, run
`bash test/test-shutdown.sh` as the build user on Linux. It requires
Bubblewrap, curl and GNU coreutils. It tests the executable with temporary
home directories and private networking, without connecting to IRC servers.

The downstream listener accepts independently of TLS and IRC registration.
It allows 32 pending setups, with 10 seconds for TLS and 30 seconds for
registration, checked once per second. Registered sessions are not counted.
`bash test/test-listener.sh` exercises concurrent TLS connections, expiry
and shutdown using Python 3, OpenSSL and Bubblewrap. For a live TLS endpoint,
`timeout 15 python3 test/check-listener.py HOST [PORT]` verifies the server
certificate and an IRC capability response without logging in. The web
admin health endpoint alone does not check the IRC listener.

For the console regression test, build the standalone image, install Chromium
and run `uv run --no-project --with playwright python test/console.py "$(mktemp -d)"`.
The test starts three loopback IRC peers and captures the running interface.
It checks restricted routes, redaction, validation, live updates, two tabs,
reconnection and phone layouts. Pass an existing output directory to retain
the screenshots and runtime log.

Fluxion delivers keyed network and event rows through session-specific Lattice
cells. A separate worker samples the bouncer every two seconds for active
admin sessions. It sends changed read-only panels and a stream heartbeat, not
the whole application. Configuration and private message bodies are not
recovery roots. By default, the operational event window is in memory.

### Optional Kairos storage

The [private Kairos worker](kairos/README.md) persists the last 100 events,
per-device positions and ordered playback in encrypted Kairos databases.
It needs no network port and runs separately from the public demo and IRC
threads. Existing module files remain **unencrypted** recovery copies.
This is bounded snapshot persistence, not permanent message archiving or
a guarantee that every received message has reached disk.

Configure your IRC client to connect to CLoak:
- **Server**: localhost (or your server IP)
- **Port**: 6697 (TLS)
- **Password**: `username/network:password`

In Clatter, set `:bouncer t` and use your upstream nickname as `:nick`.
Set `:username` to a stable device identifier to keep your playback position.
NickServ and ChanServ notices arrive live and are not replayed.

## Configuration

Config defaults to `~/.config/cloak/config.lisp` or `$XDG_CONFIG_HOME/cloak/config.lisp`.
The standalone image discovers its configuration at runtime. Module data
uses the runtime `$XDG_DATA_HOME` or `~/.local/share`. Check both paths
before replacing a service image. A missing config is migrated from
`~/.cloak/config.lisp` or generated on first run.
Edit it manually or through the web admin at `http://localhost:8076`.

```lisp
(:listen-host "0.0.0.0"
 :listen-port 6697
 :listen-tls t
 :tls-cert "/path/to/cert.pem"
 :tls-key "/path/to/key.pem"
 :web-host "127.0.0.1"
 :web-port 8076
 :users
 ((:name "glenn"
   :password-hash "..."
   :admin-p t
   :networks
   ((:name "libera"
     :server "irc.libera.chat"
     :port 6697
     :tls t
     :nick "glenneth"
     :sasl :plain
     :sasl-account "glenneth"
     :autojoin ("#lisp" "#emacs" "#commonlisp"))))))
```

## Systemd Service

```bash
sudo cp cloak.service /etc/systemd/system/
sudo systemctl enable --now cloak
```

## File Structure

| File | Description |
|------|-------------|
| `src/package.lisp` | Package definitions |
| `src/config.lisp` | Configuration system (read/write/generate) |
| `src/protocol.lisp` | IRC message parsing/formatting, IRCv3 tags |
| `src/buffer.lisp` | Ring buffer for message storage |
| `src/upstream.lisp` | Bouncer → IRC server connections |
| `src/downstream.lisp` | IRC client → Bouncer connections |
| `src/bouncer.lisp` | Core orchestration and message relay |
| `src/modules.lisp` | Extensible module framework |
| `src/main.lisp` | Entry point and CLI |
| `web/` | Fluxion web admin interface |
| `test/` | FiveAM test suite |

## License

MIT
