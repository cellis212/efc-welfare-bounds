"""Exercise the exported Pages site, including the files saved by Chromium."""
from functools import partial
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import re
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


def select_band_width(app, width):
    track = app.locator(".band-input .irs-line")
    expect(track).to_be_visible()
    track_size = track.bounding_box()
    handle_width = app.locator(".band-input .irs-handle").bounding_box()["width"]
    x = handle_width / 2 + (track_size["width"] - handle_width) * width / 0.99
    track.click(position={"x": x, "y": track_size["height"] / 2}, force=True)
    expect(app.locator("#r")).to_have_value(f"{width:g}")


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
        radius = app.locator("#r")
        expect(radius).to_have_attribute("data-min", "0")
        expect(radius).to_have_attribute("data-max", "0.99")
        expect(radius).to_have_attribute("data-step", "0.01")
        expect(app.locator(".band-input .irs-max")).to_have_text("0.99")
        select_band_width(app, 0)
        expect(app.get_by_text("At zero band width, all three scenarios coincide.", exact=False)).to_be_visible()
        select_band_width(app, 0.99)
        expect(app.get_by_text("59.82", exact=True)).to_be_visible(timeout=30000)
        app.get_by_role("button", name="Reset example").click()
        expect(radius).to_have_value("0.2")
        expect(app.get_by_role("img", name=description)).to_be_visible(timeout=30000)
        select_band_width(app, 0.45)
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

        selector.select_option("relative")
        chart = app.get_by_role("img", name=re.compile(r"Figure 6\. Minimum and maximum"))
        expect(chart).to_have_attribute("alt", re.compile(r"At r = 0\.9 the bounds are 0\.003744 and 5\.902"), timeout=90000)
        expect(app.get_by_text("Both bounds start at 1", exact=False)).to_be_visible()
        page.emulate_media(media="print")
        expect(app.get_by_role("heading", name="Relative bounds (Figure 6)")).to_be_visible()
        expect(chart).to_be_visible()
        expect(app.get_by_text("Figure 6 settings", exact=True)).to_be_hidden()
        page.emulate_media(media="screen")
        download_figure(page, app, "relative", destination)

        app.get_by_text("Figure 6 settings", exact=True).click()
        references = app.get_by_role("textbox", name="Reference widths (optional)")
        references.fill("0.12, 0.3")
        cost_se = app.get_by_role("spinbutton", name="Average-cost slope SE (optional)")
        cost_se.fill("")
        demand_se = app.get_by_role("spinbutton", name="Demand slope SE (optional)")
        demand_se.fill("0.00014")
        demand_se.press("Tab")
        expect(chart).to_have_attribute("alt", re.compile(r"Reference r = 0\.12, 0\.30 Demand SE / \|slope\| = 0\.2$"))
        custom = destination / "custom"
        custom.mkdir()
        download_figure(page, app, "relative", custom)
        maximum = app.get_by_role("spinbutton", name="Maximum plotted r")
        maximum.fill("1")
        maximum.press("Tab")
        expect(app.get_by_text("Choose a maximum plotted r", exact=False)).to_be_visible()
        expect(app.get_by_role("link", name="Download PDF")).to_be_hidden()
        maximum.fill("0.4")
        maximum.press("Tab")
        expect(chart).to_have_attribute("alt", re.compile(r"At r = 0\.4 the bounds are"), timeout=180000)
        browser.close()

    reproduce("scenarios", destination, ["Main case", "DWL = 9.50", "Worst case", "DWL = 19.33", "Best case", "DWL = 4.62"])
    reproduce("sensitivity", destination, ["Bounds across band widths", "0.45"])
    reproduce("relative", destination, ["Relative bounds (Figure 6)", "DWL / affine estimate", "Maximum", "Minimum",
                                        "Reference r = 0.20, 0.45", "Cost SE / slope = 0.411", "Demand SE / |slope| = 0.457"])
    reproduce("relative", custom, ["Relative bounds (Figure 6)", "Reference r = 0.12, 0.30", "Demand SE / |slope| = 0.2"])
    assert "Cost SE" not in PdfReader(custom / "browser-relative.pdf").pages[0].extract_text()
    print("Verified the scenario, sensitivity, and Figure 6 downloads, including custom Figure 6 markers.")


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
