# Changelog

## 0.7.1 - Live service replies

- Relay NickServ and ChanServ notices to attached clients on the same
  account and network without adding the replies to playback. Keep routine
  hostname and ident checks out of both live chat and playback.
- Bound the standalone bouncer's final Kairos drain to 75 seconds after
  module files have been flushed. Report an incomplete drain on shutdown.

## 0.7.0 - Kairos snapshots

- Add optional, encrypted Kairos persistence for ordered playback, client
  cursors and recent operational events, with a separate worker and verified
  recovery before each generation is published.
- Publish the module recovery files atomically and save empty playback when
  the last buffer is cleared. Show worker state in Diagnostics.
- Add a public Fluxion site with a session-local disconnect and replay demo.

## 0.6.0 - Operations console

- Introduce the CLoak mark, local typefaces, responsive navigation and light and dark themes.
- Replace dashboard-wide refreshes with Fluxion session streams, keyed collections,
  component morphs and authorised recovery snapshots.
- Add client, channel, event and diagnostic views with listener progress and setup counters.
- Restrict console access to administrators, omit saved credentials from previews,
  isolate submitted form fields and validate configuration values before applying them.
- Keep Hunchentoot as the standalone transport. Rebuild with Fluxion `a615ea9`
  and verify that at least one account has `:admin-p t` before upgrading.

## 0.5.0 - 2026-07-18

### Added

- Optional Fluxion web administration system with web-enabled and headless standalone builds.
- Separate `:sasl-account` network setting, including configuration serialization and web administration support.
- Explicit downstream nickname synchronization when clients attach to an existing upstream connection.
- Release regression coverage for shared nickname handling, valued IRCv3 capabilities, SASL identities, and credential redaction.

### Changed

- Synthetic downstream hostmasks now use the configured upstream IRC username instead of the CLoak account name.
- Downstream nickname changes are restricted to reclaiming the configured primary upstream nickname, preventing one client from unexpectedly renaming a shared connection.
- SASL PLAIN now uses a standards-compliant authorization/authentication payload and falls back to the configured nick when `:sasl-account` is absent.
- IRCv3 capability matching now recognizes capabilities with values, including Libera.Chat's `sasl=...` advertisement.
- `make test` now loads test dependencies through Quicklisp, runs the suite once, and returns the correct status.

### Security

- Server `PASS` values and encoded SASL authentication payloads are redacted from logs.

### Compatibility

- Existing network configurations remain valid. Adding `:sasl-account` is optional; it defaults to the configured nick.
