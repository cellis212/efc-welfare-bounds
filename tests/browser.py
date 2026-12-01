"""Exercise the exported Pages site, including the files saved by Chromium."""
from functools import partial
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import subprocess
import tempfile
from threading import Thread

from playwright.sync_api import expect, sync_playwright
from pypdf import PdfReader


def download_figure(page, app, view, destination):
    for label, suffix in [("Download PDF", "pdf"), ("Download R code", "R")]:
        with page.expect_download(timeout=30000) as pending:
            app.get_by_role("link", name=label).click()
        download = pending.value
        assert download.suggested_filename == f"welfare-bounds-{view}.{suffix}"
        download.save_as(destination / download.suggested_filename)


def reproduce(view, destination, expected_labels):
    pdf = destination / f"welfare-bounds-{view}.pdf"

    def check_pdf():
        pages = PdfReader(pdf).pages
        assert len(pages) == 1
        text = " ".join(pages[0].extract_text().split())
        for label in expected_labels:
            assert label in text, f"{label} missing from {pdf.name}: {text}"

    check_pdf()
    pdf.rename(destination / f"browser-{view}.pdf")
    script = destination / f"welfare-bounds-{view}.R"
    assert f'view <- "{view}"' in script.read_text(encoding="utf-8")
    subprocess.run(["Rscript", "--vanilla", script.name], cwd=destination, check=True)
    check_pdf()


def check_exports(url, destination):
    with sync_playwright() as playwright:
        browser = playwright.chromium.launch(channel="chrome")
        page = browser.new_page(accept_downloads=True)
        page.goto(url)
        app = page.frame_locator("iframe")
        expect(app.get_by_text("19.33", exact=True)).to_be_visible(timeout=90000)
        selector = app.get_by_role("combobox", name="Figure type")
        expect(selector).to_have_value("scenarios")
        description = ("Deadweight loss by scenario. Main case (affine estimate) 9.50. "
                       "Worst case (upper bound) 19.33. Best case (lower bound) 4.62.")
        expect(app.get_by_role("img", name=description)).to_be_visible(timeout=30000)
        page.emulate_media(media="print")
        expect(app.get_by_role("heading", name="Deadweight loss by scenario (r = 0.2)")).to_be_visible()
        expect(app.get_by_role("img", name=description)).to_be_visible()
        expect(app.get_by_role("heading", name="Market inputs")).to_be_hidden()
        page.emulate_media(media="screen")
        download_figure(page, app, "scenarios", destination)
        radius = app.get_by_role("spinbutton", name="Gradient band width r")
        radius.fill("0.45")
        radius.press("Tab")
        expect(app.get_by_text("39.22", exact=True)).to_be_visible(timeout=30000)
        expect(app.get_by_role("img", name="Deadweight loss by scenario", exact=False)).to_have_attribute(
            "alt", "Deadweight loss by scenario. Main case (affine estimate) 9.50. "
                   "Worst case (upper bound) 39.22. Best case (lower bound) 1.64.")
        selector.select_option("sensitivity")
        expect(app.get_by_text("Dots show calculated bounds", exact=False)).to_be_visible(timeout=60000)
        page.emulate_media(media="print")
        expect(app.get_by_role("heading", name="Bounds across band widths (r = 0.45)")).to_be_visible()
        expect(app.get_by_role("img")).to_be_visible()
        expect(app.get_by_role("heading", name="Market inputs")).to_be_hidden()
        page.emulate_media(media="screen")

        download_figure(page, app, "sensitivity", destination)
        browser.close()

    reproduce("scenarios", destination, ["Main case", "DWL = 9.50", "Worst case", "DWL = 19.33", "Best case", "DWL = 4.62"])
    reproduce("sensitivity", destination, ["Bounds across band widths", "0.45"])
    print("Verified the three-scenario comparison and sensitivity plot in the downloaded and reproduced PDFs.")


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
