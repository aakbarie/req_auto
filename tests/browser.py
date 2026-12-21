from playwright.sync_api import sync_playwright
import zipfile
import os
import tempfile
from pathlib import Path

artifacts = Path(tempfile.mkdtemp())
with sync_playwright() as p:
    b = p.chromium.launch(executable_path=os.getenv("CHROME_BIN"), headless=True)
    page = b.new_page(viewport={"width": 1300, "height": 900})
    errors = []
    page.on("pageerror", lambda err: errors.append(str(err)))
    page.on(
        "console",
        lambda m: (
            print(m.type, m.text[:200]) if m.type in ("error", "warning") else None
        ),
    )
    page.set_default_timeout(9000)
    page.goto(os.getenv("REQUEST_URL", "http://127.0.0.1:3896"))
    page.wait_for_selector("[data-op=example]")

    page.screenshot(path=artifacts / "home.png")

    def click(op):
        page.locator('[data-op="' + op + '"]').first.click()

    def wait(sel):
        page.wait_for_selector(sel)

    click("example")
    wait("#Q01")
    page.screenshot(path=artifacts / "input.png")
    click("save")
    wait("text=Saved as revision 1")
    click("home")
    wait(".record")
    click("open")
    wait("#Q01")
    page.locator('button[data-i="5"]').click()
    click("generate")
    wait(".review")

    page.screenshot(path=artifacts / "rev.png")

    def export(ext):
        with page.expect_download(timeout=12000) as f:
            page.locator("#" + ext).click()
        print(f.value.suggested_filename)

        assert zipfile.is_zipfile(f.value.path())

    export("docx")
    export("xlsx")
    click("submit")
    page.get_by_text("REQ-001 still needs a decision.").wait_for()
    page.get_by_text("+ Add a requirement from a response").click()
    page.select_option("#extraSource", "Q12")
    click("add")
    wait('[data-row="5"]')
    for i in range(6):
        card = page.locator(f'[data-row="{i}"]')
        if i and i != 5:
            card.locator("summary").click()
        if not i:
            card.locator('[data-key="test"]').fill(
                "Supervisor sees incomplete referral."
            )
            card.locator('[data-key="priority"]').select_option(index=1)
        card.locator('[data-key="decision"]').select_option(index=1 if not i else 2)
    page.locator('[data-key="notes"]').fill("Verify deadlines with business owner.")
    page.locator('[data-key="level"]').select_option(index=3)
    click("review")
    wait("text=Saved as revision 3")
    click("submit")
    wait(".Submitted")
    click("role")
    wait(".record")
    click("open")
    wait("#feedback")
    page.fill("#feedback", "Revise the test.")
    click("return")
    wait(".listing")
    click("role")
    wait(".record")
    click("open")
    wait('[data-op="correct"]')
    click("correct")
    wait(".Review")
    page.locator('[data-key="test"]').first.fill(
        "Incomplete test referral is visible in supervisor queue."
    )
    click("submit")
    wait(".Submitted")
    click("role")
    wait(".record")
    click("open")
    wait("#feedback")
    page.fill("#feedback", "Ready for review.")
    click("approve")
    wait(".Approved")
    export("docx")
    export("xlsx")
    click("home")
    wait(".listing")
    page.set_viewport_size({"width": 390, "height": 844})
    click("new")
    wait("#Q01")
    page.locator("#Q01").fill("Sample <i>text</i>")
    page.locator('[data-unknown="Q02"]').click()
    click("next")
    wait("#Q05")
    click("prev")
    assert page.locator("#Q01").input_value() == "Sample <i>text</i>"
    assert page.locator("#Q02").input_value() == "Unknown"
    assert page.evaluate("document.documentElement.scrollWidth<=window.innerWidth")
    page.screenshot(path=artifacts / "mobile.png")
    assert not errors, errors
    print("Browser tests passed", artifacts)
