"""Exercise the exported Pages site, including the files saved by Chromium."""
from functools import partial
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import subprocess
import tempfile
from threading import Thread

from playwright.sync_api import expect, sync_playwright


def check_exports(url, destination):
    with sync_playwright() as playwright:
        browser = playwright.chromium.launch(channel="chrome")
        page = browser.new_page(accept_downloads=True)
        page.goto(url)
        app = page.frame_locator("iframe")
        expect(app.get_by_text("19.33", exact=True)).to_be_visible(timeout=90000)
        radius = app.get_by_role("spinbutton", name="Gradient band width r")
        radius.fill("0.45")
        radius.press("Tab")
        expect(app.get_by_text("39.22", exact=True)).to_be_visible(timeout=30000)
        app.get_by_role("combobox", name="Figure type").select_option("sensitivity")
        expect(app.get_by_text("Dots show calculated bounds", exact=False)).to_be_visible(timeout=60000)
        page.emulate_media(media="print")
        expect(app.get_by_role("heading", name="Bounds across band widths (r = 0.45)")).to_be_visible()
        expect(app.get_by_role("img")).to_be_visible()
        expect(app.get_by_role("heading", name="Market inputs")).to_be_hidden()
        page.emulate_media(media="screen")

        for label, suffix in [("Download PDF", "pdf"), ("Download R code", "R")]:
            with page.expect_download(timeout=30000) as pending:
                app.get_by_role("link", name=label).click()
            download = pending.value
            assert download.suggested_filename == f"welfare-bounds-sensitivity.{suffix}"
            download.save_as(destination / download.suggested_filename)
        browser.close()

    pdf = destination / "welfare-bounds-sensitivity.pdf"
    assert pdf.read_bytes().startswith(b"%PDF-")
    pdf.rename(destination / "browser-figure.pdf")
    script = destination / "welfare-bounds-sensitivity.R"
    assert 'view <- "sensitivity"' in script.read_text(encoding="utf-8")
    output = subprocess.run(["Rscript", "--vanilla", script.name], cwd=destination,
                            capture_output=True, text=True, check=True)
    assert "39.216" in output.stdout and pdf.read_bytes().startswith(b"%PDF-")
    print("Chromium saved both attachments. The exported R script reproduced the sensitivity figure.")


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        (root / "efc-welfare-bounds").symlink_to(Path("site").resolve(strict=True), target_is_directory=True)
        handler = partial(SimpleHTTPRequestHandler, directory=directory)
        with ThreadingHTTPServer(("127.0.0.1", 0), handler) as server:
            Thread(target=server.serve_forever, daemon=True).start()
            try:
                check_exports(f"http://127.0.0.1:{server.server_port}/efc-welfare-bounds/", root)
            finally:
                server.shutdown()
