# Browser test for the Standard analysis tab (start the app on port 8765 first).
import os, atexit, tempfile, zipfile
from playwright.sync_api import sync_playwright

URL = os.environ.get("LC50_URL", "http://127.0.0.1:8765")
res = []
def check(name, cond, info=""): res.append(("PASS" if cond else "FAIL", name, str(info)[:180]))
atexit.register(lambda: [print(*r) for r in res])

def ex(page, k):
    page.evaluate("Shiny.setInputValue('load_example','%s',{priority:'event'})" % k); page.wait_for_timeout(2300)

with sync_playwright() as p:
    b = p.chromium.launch(); page = b.new_page(viewport={"width": 1500, "height": 1100}, accept_downloads=True)
    errs = []; page.on("pageerror", lambda e: errs.append(str(e)))
    alerts = []; page.on("dialog", lambda d: (alerts.append(d.message[:120]), d.dismiss()))
    page.goto(URL); page.wait_for_timeout(4000)

    # Not ready -> note, run refused
    ex(page, "problems")
    page.click("a[data-value='standard']"); page.wait_for_timeout(1200)
    check("not-ready note", "Data not ready" in page.inner_text("#std-ready_note"))
    page.click("#std-run"); page.wait_for_timeout(2000)
    check("run refused with message", "not ready" in page.inner_text("#shiny-notification-panel").lower()
          if page.query_selector("#shiny-notification-panel") else False)

    # Ready data (control 10% -> Abbott)
    page.click("a[data-value='data']"); page.wait_for_timeout(500)
    ex(page, "abbott")
    page.click("a[data-value='standard']"); page.wait_for_timeout(1000)
    check("no results yet", "No analysis yet" in page.inner_text("#std-cards"))
    page.click("#std-run"); page.wait_for_timeout(5000)
    cards = page.inner_text("#std-cards")
    check("cards for both models", "Probit" in cards and "Logit" in cards and "LC50" in cards, cards[:200])
    check("Abbott noted on card", "Abbott (control 10.0%)" in cards, cards[-300:])
    check("fiducial in card", "fiducial limits" in cards)
    img = page.evaluate("(()=>{var i=document.querySelector('#std-plot_dr img'); return i ? i.naturalWidth : 0})()")
    check("dose-response plot rendered", img > 300, img)
    src = lambda: page.evaluate("document.querySelector('#std-plot_dr img').src.length")
    check("show points off by default", not page.is_checked("#std-show_points"))
    s0 = src(); page.check("#std-show_points"); page.wait_for_timeout(2500); s1 = src()
    check("show points toggle redraws", s0 != s1)
    page.check("input[name='std-lc_lines'][value='20']"); page.check("input[name='std-lc_lines'][value='80']")
    page.wait_for_timeout(2500)
    check("LC20/LC80 options redraw", src() != s1)
    page.uncheck("#std-show_points"); page.wait_for_timeout(1500)
    tabs = page.evaluate("Array.from(document.querySelectorAll('#main_tabs .nav-link')).map(a => a.textContent.trim())")
    check("data-entry tabs trimmed", tabs == ["Treatments", "Log"], tabs)

    # Tables tab
    page.click("a[data-value='Tables']"); page.wait_for_timeout(2500)
    t = page.inner_text("div.tab-pane[data-value='Tables']")
    for name in ["Table A", "Table B", "Table C", "Table D", "Table E", "Table F"]:
        check(f"{name} present", name in t)
    check("Pearson explained", "goodness-of-fit chi-square" in t)
    shades = page.evaluate("""(() => { const c = Array.from(document.querySelectorAll("div.tab-pane[data-value='Tables'] td")).map(td => getComputedStyle(td).backgroundColor);
        return [c.filter(x => x === 'rgb(211, 239, 217)').length, c.filter(x => x === 'rgb(248, 215, 213)').length]; })()""")
    check("key results shaded green", shades[0] >= 8, shades)
    check("flag legend shown", "Green = acceptable" in t)
    check("trimmed tables", all(x not in t for x in ["Rows used (eligible)", "Organisms exposed", "mean row pct",
          "corrected pct", "Response specification", "Endpoint"]))
    check("no status/extrapolated columns", page.evaluate("""Array.from(document.querySelectorAll("div.tab-pane[data-value='Tables'] th")).every(th => !/^(status|extrapolated)$/.test(th.textContent.trim()))"""))

    # Comparison tab
    page.click("a[data-value='Probit vs Logit']"); page.wait_for_timeout(2500)
    c = page.inner_text("div.tab-pane[data-value='Probit vs Logit']")
    check("comparison table + notes", "AIC" in c and "not a test of which link" in c, c[:150])
    greens = page.evaluate("""Array.from(document.querySelectorAll('#std-cmp_table td'))
        .filter(td => getComputedStyle(td).backgroundColor === 'rgb(211, 239, 217)').length""")
    check("better values shaded green", greens >= 4, greens)
    check("no Diagnostics tab", page.query_selector("a[data-value='Diagnostics']") is None)

    # LC estimates: focused vs full table
    page.click("a[data-value='LC estimates']"); page.wait_for_timeout(2500)
    info_focus = page.inner_text("#std-lc_table .dataTables_info")
    page.click("input[name='std-lc_view'][value='full']"); page.wait_for_timeout(2500)
    info_full = page.inner_text("#std-lc_table .dataTables_info")
    check("focused table 18 rows", "of 18" in info_focus, info_focus)
    check("full table 198 rows", "of 198" in info_full, info_full)

    # Log tab
    page.click("a[data-value='Exclusions & log']"); page.wait_for_timeout(2000)
    lg = page.inner_text("div.tab-pane[data-value='Exclusions & log']")
    check("log shows Abbott, no endpoint filtering", "Abbott correction" in lg and "Endpoint" not in lg)
    check("no verification line", "Verification" not in lg)

    # Downloads
    with page.expect_download(timeout=60000) as dl: page.click("#std-dl_all")
    zp = os.path.join(tempfile.gettempdir(), "lc50_pkg_test.zip"); dl.value.save_as(zp)
    names = zipfile.ZipFile(zp).namelist()
    check("zip complete", any(n.endswith("results.xlsx") for n in names) and any(n.endswith(".tiff") for n in names)
          and any(n.endswith("report.html") for n in names), len(names))
    with page.expect_download(timeout=60000) as dl: page.click("#std-dl_figs")
    fz = os.path.join(tempfile.gettempdir(), "figs_test.zip"); dl.value.save_as(fz)
    fn = zipfile.ZipFile(fz).namelist()
    check("figures zip", sum(n.endswith(".png") for n in fn) == 3 and sum(n.endswith(".tiff") for n in fn) == 3, fn)
    with page.expect_download() as dl: page.click("#std-dl_csv")
    cp = os.path.join(tempfile.gettempdir(), "lc_test.csv"); dl.value.save_as(cp)
    check("LC csv rows", len(open(cp).read().strip().splitlines()) == 199)
    page.click("a[data-value='Concentration\u2013response']"); page.wait_for_timeout(1500)
    with page.expect_download() as dl: page.click("#std-tiff_dr")
    tp = os.path.join(tempfile.gettempdir(), "dr_test.tiff"); dl.value.save_as(tp)
    check("TIFF download", open(tp, "rb").read(2) in (b"II", b"MM"))

    # Snapshot every results table, to verify they all update after a re-run
    page.click("a[data-value='Tables']"); page.wait_for_timeout(2000)
    snap = lambda: {k: page.inner_text(f"#std-{k} tbody") for k in ["tA", "tB", "tC", "tD", "tE", "tF"]}
    before = snap()

    # Exclusion with reason + stale banner + rerun
    page.select_option("#std-ex_conc", "0.25"); page.fill("#std-ex_reason", "Test exclusion"); page.click("#std-ex_add")
    page.wait_for_timeout(1200)
    check("exclusion listed", "Test exclusion" in page.inner_text("#std-ex_list"))
    check("stale banner after settings change", "Out of date" in page.inner_text("#std-stale"))
    page.click("#std-run"); page.wait_for_timeout(5000)
    check("banner cleared after rerun", "Out of date" not in page.inner_text("#std-stale"))
    page.click("a[data-value='Tables']"); page.wait_for_timeout(2500)
    after = snap()
    unchanged = [k for k in before if before[k] == after[k]]
    check("every results table updates after re-run", not unchanged, unchanged)
    page.click("a[data-value='Exclusions & log']"); page.wait_for_timeout(1500)
    check("exclusion in audit log", "Test exclusion" in page.inner_text("div.tab-pane[data-value='Exclusions & log']"))

    # Single model + delta method
    page.check("input[name='std-models'][value='probit']"); page.check("input[name='std-conf_type'][value='dm']")
    page.click("#std-run"); page.wait_for_timeout(5000)
    cards = page.inner_text("#std-cards")
    check("probit only, delta method", "Logit" not in cards and "delta-method" in cards, cards[:200])

    # Re-visit every table tab after the re-runs (re-rendered tables must not warn)
    for tab in ["Tables", "Probit vs Logit", "LC estimates", "Exclusions & log"]:
        page.click(f"a[data-value='{tab}']"); page.wait_for_timeout(2000)

    # Reset
    page.click("#std-reset"); page.wait_for_timeout(1200)
    check("reset settings", page.is_checked("input[name='std-models'][value='both']") and
          page.is_checked("input[name='std-conf_type'][value='fl']") and "No user exclusions" in page.inner_text("#std-ex_list"))
    check("no JS errors", not errs, errs[:3])
    check("no browser alerts (e.g. DataTables warnings)", not alerts, alerts[:3])
    b.close()
