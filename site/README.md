# CLoak public site

Run from `site/` with `sbcl --non-interactive --load server.lisp` and
Quicklisp loaded. The default Fluxion checkout is `../../Fluxion/`
(tested at `a615ea9`). Set `FLUXION_ROOT` to an alternate checkout.
Set `BOUNCER_SITE_BUILD` to an absolute output path for a standalone image.
Start it in `site/` with the matching `brand/`, `images/dashboard.png` and
`web/static/` fonts alongside that directory. The default address is
`127.0.0.1:5313`. Override `PORT` for an isolated smoke test.

Use the dedicated service account and Caddy block in this directory.
The release needs Fluxion, not the bouncer, its configuration, Kairos or any
IRC credentials. Only the listed public assets, home page, event stream and
four simulation actions are served. The dashboard image uses synthetic data.
Run `uv run --no-project --with playwright python ../test/site.py http://127.0.0.1:5313 "$(mktemp -d)"`
with Chromium installed to exercise two sessions and both layouts.
