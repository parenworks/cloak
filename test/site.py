"""Exercise only the synthetic public demo, never the bouncer."""
import sys
from pathlib import Path

from playwright.sync_api import expect, sync_playwright


url, out = sys.argv[1].rstrip("/"), Path(sys.argv[2])
with sync_playwright() as pw:
    browser = pw.chromium.launch(executable_path="/usr/bin/chromium")
    errors = []
    for width, height in [(1440, 960), (375, 820)]:
        page = browser.new_page(viewport={"width": width, "height": height})
        page.on("pageerror", lambda exc: errors.append(str(exc)))
        page.on("response", lambda res: errors.append(res.status) if res.status >= 400 else None)
        page.goto(url, wait_until="domcontentloaded")
        page.evaluate("document.fonts.ready")
        expect(page.locator("#relay .message")).to_have_count(2)
        page.screenshot(path=out / f"public-{width}.png", full_page=True, animations="disabled")
        other = browser.new_page()
        page.get_by_role("link", name="Try the demo").click()
        page.get_by_role("button", name="Disconnect client").click()
        expect(page.locator("output")).to_have_text("1 buffered")
        other.goto(url, wait_until="domcontentloaded")
        expect(other.locator("output")).to_have_text("0 replayed")
        for count in range(2, 5):
            page.get_by_role("button", name="Queue another message").click()
            expect(page.locator("output")).to_have_text(f"{count} buffered")
        page.reload(wait_until="domcontentloaded")
        page.get_by_role("button", name="Reconnect").click()
        expect(page.locator("output")).to_have_text("4 replayed")
        expect(page.locator("#relay .message")).to_have_count(6)
        assert page.evaluate("document.documentElement.scrollWidth <= innerWidth")
        page.get_by_role("button", name="Try again").click()
        expect(page.locator("#relay .message")).to_have_count(2)
        assert not errors, errors
        page.close()
        other.close()
    browser.close()
print("PASS: desktop, phone, isolated sessions, refresh, queue, playback and reset")
