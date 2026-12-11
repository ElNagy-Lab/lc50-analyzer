# Browser test for the Examples dialog (start the app on port 8765 first).
import os, atexit
from playwright.sync_api import sync_playwright
URL = os.environ.get("LC50_URL", "http://127.0.0.1:8765")
res = []
def check(name, cond, info=""): res.append(("PASS" if cond else "FAIL", name, str(info)[:180]))
atexit.register(lambda: [print(*r) for r in res])
active = lambda page: page.evaluate("document.querySelector('#top_nav .nav-link.active').getAttribute('data-value')")

with sync_playwright() as p:
    b = p.chromium.launch(); page = b.new_page(viewport={"width": 1500, "height": 1100})
    errs = []; page.on("pageerror", lambda e: errs.append(str(e)))
    alerts = []; page.on("dialog", lambda d: (alerts.append(d.message[:120]), d.dismiss()))
    page.goto(URL); page.wait_for_timeout(4000)

    page.click("#open_examples"); page.wait_for_timeout(1500)
    groups = page.evaluate("Array.from(document.querySelectorAll('.lc-ex-group')).map(e => e.textContent.trim())")
    check("three groups in order", groups == ["Standard Mode Examples", "Advanced Mode Examples", "Data Validation Example"], groups)
    items = page.evaluate("Array.from(document.querySelectorAll('.lc-ex-item .lc-ex-title')).map(e => e.textContent.trim())")
    check("15 examples, Data with Errors last", len(items) == 15 and items[-1].startswith("Data with Errors"), items[-1:])
    check("synthetic badges", page.evaluate("document.querySelectorAll('.lc-ex-item .lc-badge').length") == 14)
    check("preview hidden at first", not page.is_visible("#pv-STD_01"))
    page.click("#preview-STD_01"); page.wait_for_timeout(500)
    check("preview opens under its example", page.is_visible("#pv-STD_01") and "Concentration" in page.inner_text("#pv-STD_01"))
    check("preview shows all rows", page.evaluate("document.querySelectorAll('#pv-STD_01 tbody tr').length") == 15)
    check("button label toggles", page.inner_text("#preview-STD_01") == "Hide preview")
    page.click("#preview-STD_01"); page.wait_for_timeout(300)
    check("preview closes", not page.is_visible("#pv-STD_01"))

    page.click("#load-STD_01"); page.wait_for_timeout(2500)
    check("STD_01 opens Standard mode", active(page) == "standard", active(page))
    page.click("#std-run"); page.wait_for_timeout(6000)
    page.click("a[data-value='Probit vs Logit']"); page.wait_for_timeout(2500)
    green = page.evaluate("""Array.from(document.querySelectorAll('#std-cmp_table tbody tr')).filter(tr => tr.children[0].textContent === 'AIC')
        .map(tr => [getComputedStyle(tr.children[1]).backgroundColor, getComputedStyle(tr.children[2]).backgroundColor])[0]""")
    check("STD_01: Probit AIC shaded as better", green and green[0] == "rgb(211, 239, 217)", green)

    page.click("#open_examples"); page.wait_for_timeout(1200)
    page.click("#load-ADV_07"); page.wait_for_timeout(2500)
    check("ADV_07 opens Advanced mode", active(page) == "advanced", active(page))
    page.click("#adv-run"); page.wait_for_timeout(9000)
    check("ADV_07: W1.2 selected", "W1.2" in page.inner_text("#adv-cards").split("Selection decision")[0], page.inner_text("#adv-cards")[:60])

    page.click("#open_examples"); page.wait_for_timeout(1200)
    page.click("#load-problems"); page.wait_for_timeout(2500)
    check("Data with Errors opens Data entry with errors", active(page) == "data" and "Validation Errors" in page.inner_text(".lc-status"))
    check("no JS errors", not errs, errs[:3]); check("no browser alerts", not alerts, alerts[:3])
    b.close()
