# Request studio

An R Shiny pilot for business requirements intake at the Central California Alliance for Health. The requester completes 20 fixed questions and a separate narrative wishlist. The questions never change in response to answers. The app prepares a draft for direct business review and stops at a technical-assessment handoff.

## Run a private demo

Open `req_auto.Rproj` on the feature branch and run these commands from its root.

```r
install.packages(c("shiny", "jsonlite", "DBI", "RSQLite", "curl", "officer", "openxlsx"))
shiny::runApp(".", launch.browser = TRUE)
```

With no environment variables, each Shiny session uses its own in-memory database. Drafts survive navigation within that session and disappear on disconnect. **Use synthetic data only.** The demo includes a role switch so one person can exercise both sides of review.

1. Choose **Explore a sample** to open a fictional UM authorization assignment example. Save it and reopen it from My requests.
2. Select **Your wishlist**, then **Draft requirements**. The sample marks the deadline unknown. A draft keeps that item visible.
3. Expand each candidate to edit its wording, scope, type, business rule, scenario, priority and acceptance criterion. Add a missed requirement from the original evidence. Accept or exclude each row. For accepted rows, specify a pass/fail check. For example, a supervisor can see an incomplete referral in the review queue.
4. Choose a provisional project level and record who will resolve gaps. **Send for review** adds the request to the local review queue. It sends no messages.
5. **Switch role**, open the request, record a rationale and approve for technical assessment or request changes. Return to the requester to revise. Approved versions are locked.
6. Download the Word BRD and Excel tracker from the saved review. Draft exports are labeled. The tracker has the 19 validation and tracking columns used in the Alliance example. Downstream sign-offs, ADO and UAT fields stay blank. The Evidence sheet preserves excluded candidates and the Interview sheet includes the wishlist.

## Configuration

| Variable | Effect |
| --- | --- |
| `REQ_PROFILE` | Path to an organization JSON instrument. Defaults to `config/alliance.json`. Keep the 20 ordered question meanings and the five groups of four because BRD sections and source-only drafting rely on those IDs. Set a new version for edits. Saved requests retain their original instrument. |
| `REQ_MODEL` | Optional name of an already installed local Ollama model supporting structured output. An empty value uses excerpt drafting. |
| `REQ_DB` | Persistent SQLite file on a single host outside the served application. An empty value selects the temporary demo. |
| `REQ_REVIEWERS` | Comma-separated authenticated host usernames, matched exactly. Every reviewer can see all submitted and approved requests in this instance. |

For local generation, set the model before launching the app. Replace the example value with the installed model tag.

```r
Sys.setenv(REQ_MODEL = "your-local-model-tag")
shiny::runApp(".")
```

The app sends the fixed instrument and answers to `http://127.0.0.1:11434/api/generate` only when configured. Use a local-only installation and local weights. The app cannot verify the server's routing or retention settings. The synchronous call has a 100-second timeout and can occupy the R worker. Model output must follow the supplied JSON schema and cite exact answer text. Matching a quotation does not verify an inference. A person must validate every row. Wishlist-derived items start as proposed. Failures switch to labeled excerpts from Q14, Q16, Q17 and wishlist lines. Users can add a candidate from any answered source.

For a persistent pilot, configure a Shiny host that supplies trusted `session$user`, a writable local file path and a separate business reviewer. Anonymous persistent sessions are refused. The demo role switch is disabled in persistent mode. Use a dedicated instance per review group. No role is assigned from the answer to Q20. The server enforces ownership and prevents self-approval. Every save appends a revision with the actor, UTC timestamp, pinned questionnaire, original text and review data. A stale editor must reopen. The history panel shows events. Administrators with database access can read or modify the underlying snapshots.

## Scope and limitations

- The original Info-Tech workbook remains unchanged. The provisional project levels borrow its 1–5 convention. Classification is a human selection pending agreement on scoring thresholds and the missing row labels. No mandatory policy is inferred from the workbook.
- A scenario describes what a user does. The acceptance criterion describes the check. Approval here only permits technical assessment. The app does not execute development, change operational systems, send tickets or write to Wrike or SharePoint.
- This pilot has no independent source-system investigation, automatic causal analysis, multi-approver routing, retention automation, or production audit hardening. Review hosting, access boundaries, backups and data governance before using live information.

## Verification

Run `Rscript tests/run.R` from the root. It checks fixed inputs, source validation, persistence, concurrent edits, access, approvals, and both exported file formats.

For the browser test, start a clean demo with `shiny::runApp(".", port = 3896, launch.browser = FALSE)` and no model configured. In another terminal run `python -m pip install playwright`, `python -m playwright install chromium` and `python tests/browser.py`. The test uses a fresh synthetic session and stores screenshots in a temporary directory. Optional environment variables are `CHROME_BIN` and `REQUEST_URL`.
