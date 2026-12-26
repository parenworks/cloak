# CLoak

An IRC bouncer written in Common Lisp with a [Fluxion](https://github.com/parenworks/Fluxion) web admin interface.

## What is CLoak?

CLoak sits between your IRC clients and the IRC server, maintaining a persistent
connection so you stay online 24/7. When your client reconnects, CLoak replays
any messages you missed.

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

### Web Admin (Fluxion)
- Dashboard with connection status and uptime
- Network management (add/edit/remove)
- User management
- Buffer viewer
- Module management
- Config editor
- Live log viewer

### Modules
- Extensible module system (similar to ZNC)
- Modules can hook into upstream and downstream message flow

### Operations
- Runs as a systemd service
- Lisp config file (human-editable, web-editable)
- Config auto-generated on first run

## Screenshots

### Dashboard
![Dashboard](images/dashboard.png)
At-a-glance overview showing uptime, connected networks, attached clients, active channels, and buffered messages. Network status and connected clients are listed below.

### Networks
![Networks](images/networks.png)
Per-user network management. View connection status, connect/disconnect networks, and add or edit network configurations.

### Modules
![Modules](images/modules.png)
ZNC-style module system with enable/disable toggles and inline settings. Modules extend CLoak with features like auto-away, MOTD blocking, playback extras, and per-client buffer tracking.

### Configuration
![Configuration](images/config.png)
Edit IRC listener settings (host, port, TLS), web admin binding, and log level directly from the browser. Also provides raw config access for advanced users.

## Dependencies

- SBCL (or CCL)
- Quicklisp
- [Fluxion](https://github.com/parenworks/Fluxion) (optional, for the web admin)

## Quick Start

For a headless bouncer:

```lisp
(ql:quickload "cloak")
(cloak:start :web nil)
```

To include the web admin, clone Fluxion into Quicklisp's local projects and load the web system:

```bash
git clone https://github.com/parenworks/Fluxion.git ~/quicklisp/local-projects/fluxion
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

Configure your IRC client to connect to CLoak:
- **Server**: localhost (or your server IP)
- **Port**: 6697 (TLS)
- **Password**: `username/network:password`

## Configuration

Config defaults to `~/.config/cloak/config.lisp` or `$XDG_CONFIG_HOME/cloak/config.lisp`.
The saved image retains the config path resolved at build time. Module data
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
