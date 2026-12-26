# Private Kairos storage

The optional worker is a separate AGPL-3.0-or-later program built against
[Kairos](https://github.com/parenworks/kairos) at `c5346fd`. It takes no
network connections. The MIT bouncer needs neither Kairos nor a database
server to run. Do not point the public demo at this worker or its data.

## Behaviour

Each `.kdb` is a complete Kairos database snapshot. The worker builds a
fresh basis for each generation, encrypts it with the Kairos backup API,
reopens it, checks the full ordered data and atomically publishes it.
Keeping a fresh basis avoids accumulating prior versions of cleared IRC
messages. This is not secure erasure of disk blocks or older backups.

| Domain | Stored state | Schedule |
| --- | --- | --- |
| `savebuff` | Buffer key, per-buffer sequence, time, raw line and optional ID | Existing save interval (300 s by default), unload and clean shutdown |
| `clientbuffer` | Account/network/ident cursor with existing overlap | Client detach |
| `events` | Last 100 operational events across restarts | Changed window, normally within two seconds, and clean shutdown |

Keep `savebuff` and `clientbuffer` enabled. The bouncer updates the regular
module files first, then coalesces queued generations by domain. A separate
writer thread invokes the worker over pipes. A slow worker can delay a
snapshot, not the listener. A hard crash can still lose unsaved messages.
The three domains are not one atomic transaction.

On shutdown the standalone bouncer waits up to 75 seconds in total for
the snapshot writer after flushing the module files. If the journal reports
`Kairos shutdown TIMEOUT`, retain those files for reconciliation on startup.
Recent events may be missing because they have no file fallback.

At startup the bouncer loads verified Kairos data. If an existing, readable
module file differs, the file wins and is reimported: it may contain a newer
flush after a crash or rollback. A missing file can be recovered from Kairos.
Deleting a file is **not** a clear operation. Use the console to clear a
buffer and verify the next successful save. The module files remain plaintext,
so protect the service directory and any backups. Events have no file fallback.

## Build and enable

From this directory with SBCL, Quicklisp and a sibling `kairos` checkout:

```sh
STORE_BUILD=/absolute/output/cloak-store sbcl --non-interactive --load store.lisp
```

Set `KAIROS_ROOT` for a different checkout. Build CLoak normally, then run
`python3 test/kairos.py bin/cloak /absolute/output/cloak-store` from the
repository root. It uses only disposable fixtures and loopback sockets.

1. Retain the previous executable and preserve a private recovery copy.
   Install `cloak-store` as a root-owned executable in `/usr/local/libexec/`.
2. Provision a new 32-byte random binary key **once** as root-only
   `/etc/cloak/kairos.key`. Back it up separately. Never replace an existing
   key or print it. Create `/var/lib/cloak/data/cloak/kairos` mode 0700
   owned by the service account. Use a local filesystem supporting fsync
   and atomic rename. Only one bouncer may publish in this directory.
3. Install `storage.conf` as a drop-in for `cloak.service`, reload systemd
   and restart the bouncer. systemd supplies the key with `LoadCredential`.
   On first start, existing module data seeds the new databases. Check the
   service journal for `Kairos verified` and Diagnostics for storage state.
4. Keep the original module files through a comparison period. Check
   playback, positions, and a clean restart before relying on the snapshots.
   Monitor worker time and memory as data grows. A read times out after
   30 seconds and a write after 40. An unreadable database is preserved
   until the issue is corrected and the process restarted. If the credential
   itself is missing, systemd can fail before launching the bouncer.
5. To roll back, disable only the optional drop-in, reload systemd and
   restart with the verified previous executable and module files. Preserve
   the encrypted snapshots and key while investigating.

For an offline restore, copy the encrypted generation and its separately
secured credential into an isolated private directory. Use the same worker
and an unused module directory. `cloak-store read savebuff` emits plaintext
to stdout, so redirect it directly into the protected recovery file, never
to the terminal or journal. Test the copy before switching. The same rule
applies to `clientbuffer`. There is no public database or export endpoint.
