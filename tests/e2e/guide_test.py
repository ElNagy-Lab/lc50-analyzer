# Browser test for the User guide dialog (start the app on port 8765 first).
import os, atexit, urllib.request
from playwright.sync_api import sync_playwright
URL = os.environ.get("LC50_URL", "http://127.0.0.1:8765")
res = []
def check(name, cond, info=""): res.append(("PASS" if cond else "FAIL", name, str(info)[:180]))
atexit.register(lambda: [print(*r) for r in res])

with sync_playwright() as p:
    b = p.chromium.launch(); ctx = b.new_context(accept_downloads=True, viewport={"width": 1500, "height": 1000})
    page = ctx.new_page(); errs = []; page.on("pageerror", lambda e: errs.append(str(e)))
    page.goto(URL); page.wait_for_timeout(4000)
    check("header has User guide button", page.is_visible("#open_guide") and page.inner_text("#open_guide").strip() == "User guide")
    page.click("#open_guide"); page.wait_for_timeout(1200)
    check("dialog opens", page.is_visible(".modal-dialog") and "User guide" in page.inner_text(".modal-title"))
    check("English item LTR", page.get_attribute("#guide-en", "dir") == "ltr")
    check("Arabic item RTL", page.get_attribute("#guide-ar", "dir") == "rtl")
    for key, fname in [("en", "LC50_Analyzer_User_Guide_EN.pdf"), ("ar", "LC50_Analyzer_User_Guide_AR.pdf")]:
        check(f"{key}: view opens new tab", page.get_attribute(f"#guide-view-{key}", "target") == "_blank")
        reqs = []; ctx.on("request", lambda r: reqs.append(r.url))
        with ctx.expect_page() as newp:
            page.click(f"#guide-view-{key}")
        tab = newp.value; tab.wait_for_timeout(1500)  # headless PDF viewer fires no load event
        check(f"{key}: view tab requests the PDF", any(u.endswith("guide/" + fname) for u in reqs), reqs[-1:]); tab.close()
        with page.expect_download() as dl:
            page.click(f"#guide-dl-{key}")
        d = dl.value; path = d.path()
        head = open(path, "rb").read(5); size = os.path.getsize(path)
        check(f"{key}: download filename", d.suggested_filename == fname, d.suggested_filename)
        check(f"{key}: download is a full PDF", head == b"%PDF-" and size > 1_000_000, size)
        r = urllib.request.urlopen(f"{URL}/guide/{fname}")
        check(f"{key}: served as application/pdf", "pdf" in r.headers.get("Content-Type", ""), r.headers.get("Content-Type"))
    page.click(".modal-footer button"); page.wait_for_timeout(600)
    check("dialog closes", not page.is_visible(".modal-dialog"))
    # numbro's language bundle in Debian's r-cran-rhandsontable throws on load; not part of the app
    errs = [e for e in errs if "exports is not defined" not in e]
    check("no JS errors", not errs, errs)
    b.close()
