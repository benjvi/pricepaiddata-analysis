"""Optional browser regression check. Run after installing Playwright and Chromium."""

import json
import os
import tempfile
from pathlib import Path

from playwright.sync_api import sync_playwright

from build import build


def check(page, url):
    errors = []
    page.on("pageerror", lambda e: errors.append(str(e)))
    page.goto(url)
    page.click("#mapContext")
    assert (
        page.input_value("#layer") == "contextGap"
        and page.input_value("#period") == "50"
    )
    page.click("#watch")
    samples = page.locator(".watchCard").count()
    assert samples >= 3
    for ask in ("€395,000", "€445,000", "€485,000"):
        assert ask in page.locator("#watchList").text_content()
    assert page.evaluate("document.documentElement.scrollWidth<=window.innerWidth")

    def add(date, price=400000, status="seen"):
        page.fill("#ad", "https://example.com/property/123/?tracking=x")
        page.fill("#seenOn", date)
        page.select_option("#status", status)
        if price:
            page.fill("#askPrice", str(price))
            page.fill("#sqm", "80")
            page.select_option("#surface", "built")
        page.click("#watchForm .active")

    add("2025-11-02")
    add("2025-11-02")
    assert "Already" in page.inner_text("#watchMessage")
    add("2025-11-02", 390000)
    assert "Conflict" in page.inner_text("#watchMessage")
    add("2025-11-09", 380000)
    add("2025-11-08", None, "missing")
    page.reload()
    page.click("#watch")
    card = page.locator(".watchCard").filter(has_text="example.com")
    for fragment in ("7 days", "-5.0%", "Day 7", "Reappearances", "Ask per built m²"):
        assert fragment in card.inner_text()
    card.locator("button").last.click()
    assert page.input_value("#askPrice") == "380000"
    with page.expect_download() as d:
        page.click("#exportLog")
    records = json.loads(Path(d.value.path()).read_text())
    assert sum(r["url"] == "https://example.com/property/123" for r in records) == 3
    assert len({r["url"] for r in records}) == samples + 1

    def upload(rows):
        page.set_input_files(
            "#importLog",
            {
                "name": "test.json",
                "mimeType": "application/json",
                "buffer": json.dumps(rows).encode(),
            },
        )

    upload(records)
    page.wait_for_function(
        'document.querySelector("#watchMessage").textContent.includes("Added 0")'
    )
    upload([{**records[0], "url": "javascript:alert(1)"}])
    page.wait_for_function(
        'document.querySelector("#watchMessage").textContent.includes("public listing")'
    )
    assert not errors, errors


if __name__ == "__main__":
    with sync_playwright() as pw, tempfile.TemporaryDirectory() as tmp:
        build(Path(tmp))
        browser = pw.chromium.launch(executable_path=os.getenv("CHROMIUM"))
        for width in [393, 1310]:
            page = browser.new_page(viewport={"width": width, "height": 995})
            check(page, (Path(tmp) / "Barcelona-housing.html").as_uri())
            page.close()
        browser.close()
