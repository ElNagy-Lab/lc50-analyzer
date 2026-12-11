# Browser end-to-end test. Start the app first:
#   Rscript -e 'shiny::runApp("lc50app", port = 8765)'
# then:  python3 tests/e2e/browser_test.py   (needs: pip install playwright; playwright install chromium)
import os, atexit, tempfile
from playwright.sync_api import sync_playwright

APP_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
URL = os.environ.get("LC50_URL", "http://127.0.0.1:8765")
res = []
def check(name, cond, info=""): res.append(("PASS" if cond else "FAIL", name, str(info)[:160]))
atexit.register(lambda: [print(*r) for r in res])

def H(page, expr, g="treat-hot"): return page.evaluate("(()=>{var h=lc50Hot('%s'); return %s})()" % (g, expr))
def rows(page): return H(page, "h.getData()")
def filled(page): return [r for r in rows(page) if any(v not in (None, "") for v in r[:3])]
def ex(page, k):
    page.evaluate("Shiny.setInputValue('load_example','%s',{priority:'event'})" % k); page.wait_for_timeout(2300)
def status(page): return page.inner_text(".lc-status").replace("\n", " / ")

with sync_playwright() as p:
    b = p.chromium.launch(); page = b.new_page(viewport={"width": 1500, "height": 1000}, accept_downloads=True)
    errs = []; page.on("pageerror", lambda e: errs.append(str(e)))
    alerts = []; page.on("dialog", lambda d: (alerts.append(d.message[:120]), d.dismiss()))
    page.goto(URL); page.wait_for_timeout(4000)

    # Layout
    headers = H(page, "h.getColHeader()")
    check("no ID column", "ID" not in headers, headers)
    check("treatment columns", headers[:6] == ["Concentration", "Total Exposed", "Dead", "Alive", "Mortality (%)", "Notes"], headers)
    check("no data-entry-mode section", page.query_selector("input[name='setup-mode']") is None)
    check("setup fields removed", all(page.query_selector(s) is None for s in
          ["#setup-organism", "#setup-substance", "#setup-design_notes", "#setup-experiment_id"]))
    check("new dataset: 5 empty rows, no extra", H(page, "h.countRows()") == 5, H(page, "h.countRows()"))
    check("control: exactly one row", H(page, "h.countRows()", "ctrlgrid-hot") == 1)

    # Add N rows
    page.fill("#treat-n_rows", "3"); page.click("#treat-add_rows"); page.wait_for_timeout(1500)
    check("add rows uses the number", H(page, "h.countRows()") == 8, H(page, "h.countRows()"))

    # Example: no trailing extra row
    ex(page, "grouped")
    check("example rows exactly 7", H(page, "h.countRows()") == 7, H(page, "h.countRows()"))
    check("grouped example ready", "Ready" in status(page), status(page))
    check("control row", H(page, "h.getDataAtRow(0)", "ctrlgrid-hot")[:3] == ["Control", "20", "1"])
    check("hidden IDs present", all(H(page, "h.lc50ids")), H(page, "h.lc50ids"))

    # Edit -> highlight on the right cell
    page.evaluate("lc50Hot('treat-hot').setDataAtCell(2,2,'25')"); page.wait_for_timeout(1500)
    errcells = page.evaluate("Array.from(document.querySelectorAll('#treat-hot td.lc-cell-error')).map(td=>td.textContent)")
    check("dead > total flagged", "25" in errcells and "Validation Errors" in status(page), errcells)
    page.evaluate("lc50Hot('treat-hot').setDataAtCell(2,2,'4')"); page.wait_for_timeout(1500)

    # Paste beyond the end adds rows with IDs, no spare row left behind
    page.evaluate("lc50Hot('treat-hot').populateFromArray(7,0,[['32','20','20'],['64','20','20']],null,null,'CopyPaste.paste')")
    page.wait_for_timeout(1500)
    ids = H(page, "h.lc50ids")
    check("paste adds rows", H(page, "h.countRows()") == 9 and all(ids) and len(set(ids)) == 9, ids)

    # Remove a row via the sheet: the right observation is deleted on the server
    page.evaluate("lc50Hot('treat-hot').alter('remove_row', 0)"); page.wait_for_timeout(1500)
    page.select_option("#treat-sort_col", "concentration"); page.click("#treat-sort_asc"); page.wait_for_timeout(1800)
    concs = [r[0] for r in filled(page)]
    check("removed row gone after server reload", "0.5" not in concs and concs[0] == "1" and len(concs) == 8, concs)

    # Sort descending keeps rows intact
    page.click("#treat-sort_desc"); page.wait_for_timeout(1800)
    data = filled(page)
    check("sort desc keeps row integrity", data[0][:3] == ["64", "20", "20"] and ["4", "20", "11"] in [r[:3] for r in data], data[:3])

    # Message click selects the row
    ex(page, "problems")
    check("problems -> errors", "Validation Errors" in status(page))
    page.click("#val-list .lc-msg-link >> nth=0"); page.wait_for_timeout(1500)
    check("message click selects a row", H(page, "h.getSelected()") is not None)

    # Error filter, edit, back to all
    page.select_option("#treat-view_filter", "errors"); page.wait_for_timeout(1800)
    nvis = H(page, "h.countRows()")
    vis = rows(page)
    r = next((i for i, v in enumerate(vis) if v[0] == "2"), -1)
    if r >= 0: page.evaluate(f"lc50Hot('treat-hot').setDataAtCell({r},2,'15')"); page.wait_for_timeout(1500)
    page.select_option("#treat-view_filter", "all"); page.wait_for_timeout(1800)
    data = filled(page)
    two = [d for d in data if d[0] == "2"]
    check("filtered edit merged, hidden rows kept", 0 < nvis < 8 and len(data) == 8 and two and two[0][2] == "15", f"{nvis} {len(data)} {two}")

    # Move zero row to control
    page.click("#move_zero"); page.wait_for_timeout(800); page.click("#move_zero_go"); page.wait_for_timeout(2000)
    check("zero row moved to control", all(d[0] != "0" for d in filled(page)) and
          H(page, "h.getDataAtRow(0)", "ctrlgrid-hot")[1:3] == ["20", "0"])

    # Duplicate + fill down
    ex(page, "grouped")
    page.evaluate("var h=lc50Hot('treat-hot'); h.selectCell(0,5,2,5); h.setDataAtCell(0,5,'batch-7'); lc50FillDown(h)"); page.wait_for_timeout(1200)
    check("fill down", H(page, "[h.getDataAtCell(1,5),h.getDataAtCell(2,5)]") == ["batch-7", "batch-7"])
    page.evaluate("var h=lc50Hot('treat-hot'); h.selectCell(0,0,1,0); lc50DuplicateRows(h)"); page.wait_for_timeout(1500)
    ids = H(page, "h.lc50ids")
    check("duplicate rows get new hidden IDs", len(ids) == 9 and len(set(ids)) == 9, ids)

    # Import with a control at 10% -> automatic Abbott
    page.click("#import"); page.wait_for_timeout(800)
    page.set_input_files("#io-file", os.path.join(APP_DIR, "tests", "fixtures", "abbott_example.csv")); page.wait_for_timeout(2500)
    page.click("#io-do_import"); page.wait_for_timeout(2500)
    check("import: 7 treatments, no extra row", H(page, "h.countRows()") == 7, H(page, "h.countRows()"))
    check("import: control 30/3", H(page, "h.getDataAtRow(0)", "ctrlgrid-hot")[1:3] == ["30", "3"])
    check("Abbott message", "Abbott correction will be applied" in page.inner_text("#val-list"))

    # Data entry has only the Treatments and Log tabs
    tabs = page.evaluate("Array.from(document.querySelectorAll('#main_tabs .nav-link')).map(a => a.textContent.trim())")
    check("data-entry tabs trimmed", tabs == ["Treatments", "Log"], tabs)

    # Export workbook and restore
    page.click("#export"); page.wait_for_timeout(800)
    with page.expect_download() as dl: page.click("#io-download")
    path = os.path.join(tempfile.gettempdir(), "lc50_export_test.xlsx"); dl.value.save_as(path)
    page.keyboard.press("Escape"); page.wait_for_timeout(1200)
    page.click("#new_dataset"); page.wait_for_timeout(1000); page.click("#new_confirm"); page.wait_for_timeout(1500)
    page.click("a[data-value='treatments']"); page.wait_for_timeout(1500)
    check("new dataset empty", "Empty" in status(page) and H(page, "h.countRows()") == 5, f"{status(page)} {H(page, 'h.countRows()')}")
    page.click("#import"); page.wait_for_timeout(800)
    page.set_input_files("#io-file", path); page.wait_for_timeout(2500)
    page.click("#io-do_import"); page.wait_for_timeout(2500)
    page.click("a[data-value='treatments']"); page.wait_for_timeout(1000)
    check("workbook restore round trip", H(page, "h.countRows()") == 7 and
          H(page, "h.getDataAtRow(0)", "ctrlgrid-hot")[1:3] == ["30", "3"])

    # Paste block dialog appends
    page.click("#paste_block"); page.wait_for_timeout(800)
    page.fill("#io-paste_text", "Concentration\tTotal\tDead\n32\t30\t30\n64\t30\t30"); page.wait_for_timeout(1500)
    page.click("#io-do_paste"); page.wait_for_timeout(2000)
    check("paste dialog appends", H(page, "h.countRows()") == 9, H(page, "h.countRows()"))
    check("no JS errors", not errs, errs[:3])
    check("no browser alerts (e.g. DataTables warnings)", not alerts, alerts[:3])
    b.close()
