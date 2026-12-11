# Browser test for the Advanced analysis (drc) tab. Start the app on port 8765 first.
import os, atexit, tempfile, zipfile
from playwright.sync_api import sync_playwright

URL = os.environ.get("LC50_URL", "http://127.0.0.1:8765")
res = []
def check(name, cond, info=""): res.append(("PASS" if cond else "FAIL", name, str(info)[:180]))
atexit.register(lambda: [print(*r) for r in res])
PANE_TEXT = lambda out_id: f"document.getElementById('{out_id}').closest('.tab-pane').innerText"

with sync_playwright() as p:
    b = p.chromium.launch(); page = b.new_page(viewport={"width": 1500, "height": 1100}, accept_downloads=True)
    errs = []; page.on("pageerror", lambda e: errs.append(str(e)))
    alerts = []; page.on("dialog", lambda d: (alerts.append(d.message[:120]), d.dismiss()))
    page.goto(URL); page.wait_for_timeout(4000)
    page.evaluate("Shiny.setInputValue('load_example','grouped',{priority:'event'})"); page.wait_for_timeout(2300)
    page.click("a[data-value='advanced']"); page.wait_for_timeout(1000)
    check("no results yet", "No analysis yet" in page.inner_text("#adv-cards"))
    page.click("#adv-tabs a[data-value='Model guide']"); page.wait_for_timeout(1500)
    check("model guide lists 12 models", page.evaluate("document.querySelectorAll('#adv-tGuide tbody tr').length") == 12)

    page.click("#adv-run"); page.wait_for_timeout(9000)
    cards = page.inner_text("#adv-cards")
    check("selected model card", "LC50" in cards and "Selection decision" in cards and "was selected" in cards, cards[:200])
    page.click("#adv-tabs a[data-value='Concentration\u2013response']"); page.wait_for_timeout(2500)
    src = lambda: page.evaluate("(document.querySelector('#adv-plot_dr img') || {src: ''}).src.length")
    s0 = src(); check("dose-response plot", s0 > 1000, s0)
    check("show points off by default", not page.is_checked("#adv-show_points"))
    page.check("#adv-overlay"); page.wait_for_timeout(2500)
    check("overlay redraws", src() != s0)

    page.click("#adv-tabs a[data-value='Model comparison']"); page.wait_for_timeout(3000)
    rows = page.evaluate("document.querySelectorAll('#adv-tCmp tbody tr').length")
    check("comparison table lists every model", rows == 12, rows)
    col = page.evaluate("""(() => { const c = Array.from(document.querySelectorAll('#adv-tCmp td')).map(td => getComputedStyle(td).backgroundColor);
        return [c.filter(x => x === 'rgb(211, 239, 217)').length, c.filter(x => x === 'rgb(248, 215, 213)').length]; })()""")
    check("comparison shaded green and red", col[0] > 0 and col[1] > 0, col)
    check("AIC and forest plots", page.evaluate("!!document.querySelector('#adv-plot_aic img') && !!document.querySelector('#adv-plot_forest img')"))
    check("selection rules shown", "Selection rules" in page.evaluate(PANE_TEXT("adv-tCmp")))

    page.click("#adv-tabs a[data-value='Tables']"); page.wait_for_timeout(3000)
    n_tables = page.evaluate("['tCase','tPar','tGof','tObs','tLc'].filter(k => document.querySelector('#adv-' + k + ' table.dataTable')).length")
    check("five result tables", n_tables == 5, n_tables)
    snap = lambda: {k: page.inner_text(f"#adv-{k} tbody") for k in ["tCase", "tPar", "tGof", "tObs", "tLc"]}
    before = snap()

    page.click("#adv-tabs a[data-value='LC estimates']"); page.wait_for_timeout(2500)
    page.click("input[name='adv-lc_view'][value='full']"); page.wait_for_timeout(2500)
    check("LC1-LC99 table", "of 99" in page.inner_text("#adv-lc_table .dataTables_info"))
    opts = page.evaluate("Array.from(document.querySelectorAll('#adv-lc_model option')).map(o => o.value)")
    if len(opts) > 1:
        page.select_option("#adv-lc_model", opts[1]); page.wait_for_timeout(2500)
        check("LC table follows chosen model", opts[1] in page.inner_text("#adv-lc_table tbody"), opts[1])
    check("LC plot", page.evaluate("!!document.querySelector('#adv-plot_lc img')"))

    page.click("#adv-tabs a[data-value='Log & warnings']"); page.wait_for_timeout(2000)
    check("decision in log", "Decision" in page.evaluate(PANE_TEXT("adv-tLog")))

    # Downloads
    page.select_option("#adv-dpi", "600"); page.wait_for_timeout(500)
    with page.expect_download(timeout=90000) as dl: page.click("#adv-dl_all")
    zp = os.path.join(tempfile.gettempdir(), "adv_pkg_test.zip"); dl.value.save_as(zp)
    names = zipfile.ZipFile(zp).namelist()
    check("package complete", any(n.endswith("advanced_results.xlsx") for n in names) and any(n.endswith("model_comparison.csv") for n in names)
          and any(n.endswith("advanced_report.html") for n in names) and sum(n.endswith(".tiff") for n in names) == 5, len(names))
    with page.expect_download() as dl: page.click("#adv-dl_cmp")
    cp = os.path.join(tempfile.gettempdir(), "cmp_test.csv"); dl.value.save_as(cp)
    check("comparison CSV", len(open(cp).read().strip().splitlines()) == 13)

    # Re-run with a different strategy: every table must update; stale banner logic
    page.check("input[name='adv-strategy'][value='compare']"); page.wait_for_timeout(500)
    check("stale banner", "Out of date" in page.inner_text("#adv-stale"))
    for m in ["LN.2", "W1.2", "W2.2", "LL.3", "LL.3u", "LL.4"]:
        page.uncheck(f"input[name='adv-models'][value='{m}']")
    page.wait_for_timeout(300)
    page.click("#adv-run"); page.wait_for_timeout(6000)
    check("banner cleared", "Out of date" not in page.inner_text("#adv-stale"))
    page.click("#adv-tabs a[data-value='Model comparison']"); page.wait_for_timeout(2500)
    check("compare strategy: only chosen models", page.evaluate("document.querySelectorAll('#adv-tCmp tbody tr').length") == 1)
    page.click("#adv-tabs a[data-value='Tables']"); page.wait_for_timeout(3000)
    after = snap()
    unchanged = [k for k in ["tPar", "tGof"] if before[k] == after[k]]
    check("tables update after re-run", not unchanged, unchanged)

    # Single model
    page.check("input[name='adv-strategy'][value='single']"); page.select_option("#adv-single", "W1.2")
    page.click("#adv-run"); page.wait_for_timeout(5000)
    check("single model", "W1.2" in page.inner_text("#adv-cards"))

    # Standard mode still works
    page.click("a[data-value='standard']"); page.wait_for_timeout(800); page.click("#std-run"); page.wait_for_timeout(5000)
    check("standard mode unaffected", "LC50" in page.inner_text("#std-cards"))
    check("no JS errors", not errs, errs[:3])
    check("no browser alerts", not alerts, alerts[:3])
    b.close()
