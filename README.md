# req_auto

A local, AI-assisted requirements intake app. An employee gives two things:

1. **Their own words**: they spell out the problem, then say what they would ask
   a genie for. These words become the **desired state**.
2. **Twenty fixed answers** about how the work runs today. These become the
   **current state**.

A model on the server (Qwen 3.5 9B through Ollama) analyses each source
separately, then compares them. The result is gaps, problem statements,
requirements, use cases and the decisions still open. Each requirement keeps
the employee's original words beside it. A business owner confirms, edits or
rejects each requirement before approving the package. The Business
Requirements Document is rendered from a Quarto template, as Word and PDF,
with the Alliance workbook alongside. Once the package is approved, the model
writes a **plan for a coding agent**: a Markdown brief built from the approved
requirements only, with tasks, their tests and the ground rules.

The aim, under limits on what we can ask, store and compute, is to give the
most actionable information. See [DESIGN.md](DESIGN.md) for how the design
serves that aim and for the decisions still open.

For a concise, end-to-end view of the Shiny journey and technical flow, see
[APP_OVERVIEW.md](APP_OVERVIEW.md).

## Run it

You need:

- **R 4.6** with shiny, bslib, mirai, httr2, jsonlite, openxlsx, processx,
  digest, knitr and rmarkdown (the last two for the Quarto template).
- **The Quarto CLI** for the Word and PDF BRD. PDF goes through Typst, which
  Quarto bundles, so no LaTeX is needed.
- **Ollama** with the drafting model, for model drafts. Without it, fixed rules
  draft instead and the page says so.

```r
shiny::runApp()
```

### On the Linux server

```bash
ollama pull qwen3.5:9b
ollama pull nomic-embed-text
```

The second model (270 MB) checks policy passages for the plan by meaning.

Install Quarto from <https://quarto.org/docs/get-started/> (the `.deb`
installs to `/opt/quarto`, which the app looks for). Then start the app
under your usual Shiny host. The defaults below suit this setup, so a
`.env` file is optional.

### Settings

Settings come from environment variables or a `.env` file (not in git):

| Variable | Default | Meaning |
|---|---|---|
| `REQAUTO_ORG` | `alliance` | Which folder under `config/` to use |
| `REQAUTO_DATA_DIR` | `data/requests` | Where requests are saved, one JSON file each |
| `REQAUTO_LLM_ENABLED` | `1` | `0` drafts with fixed rules only |
| `REQAUTO_LLM_PROVIDER` | `ollama` | `ollama` (native API with JSON schemas) or `openai` (any OpenAI-compatible server) |
| `REQAUTO_LLM_URL` | `http://127.0.0.1:11434` | The model server (for `openai`, the base URL ending in `/v1`) |
| `REQAUTO_LLM_MODEL` | `qwen3.5:9b` | Model name on that server |
| `REQAUTO_LLM_NUM_CTX` | `32768` | Context window, in tokens |
| `REQAUTO_LLM_THINK` | `0` | `1` turns on the model's thinking (2–4 times slower, no better on these checks) |
| `REQAUTO_LLM_TEMPERATURE` | `0.1` | Drafting temperature |
| `REQAUTO_LLM_TIMEOUT` | `900` | Seconds to wait for each drafting step |
| `REQAUTO_QUARTO` | found on the path | Full path to `quarto`, if it isn't found automatically |
| `REQAUTO_POLICY_APL` | not set | Folder of DHCS All Plan Letters for the plan's policy check (Markdown with front matter, text or PDF) |
| `REQAUTO_POLICY_ALLIANCE` | not set | Folder of the Alliance's own policies: lhpc_kb's `data/pdf/alliance`, which its Readily fetcher fills (`Rscript -e 'source("R/fetch.R"); fetch_all("alliance")'`) |
| `REQAUTO_EMBED_MODEL` | `nomic-embed-text` | Embedding model that confirms keyword hits by meaning; empty for keywords only |
| `REQAUTO_POLICY_MIN_Z` | `3.5` | How far above a typical passage a hit must be, in standard deviations |
| `REQAUTO_POLICY_CACHE` | `data/policy_index` | Where each library's search index is kept; it is rebuilt when a file changes |

On a Mac without a separate Quarto install, the app uses the copy bundled
with RStudio.

If the model is off, can't be reached, or returns something unusable, fixed
rules take over for that drafting step only, and the draft says which steps
they did.

The libraries the plan checks are listed in `config/<org>/policy_sources.csv`,
and words to treat as the same (urgent and expedited) in
`policy_synonyms.csv`. A library with no folder is reported in the plan as
not checked. A folder can hold a `catalog.csv` (or lhpc_kb's
`catalog.json`) with each file's number, title, status and date: files marked
superseded or retired are left out.

## Layout

| Path | What |
|---|---|
| `app.R` | The Shiny app: Start, New request, Results, Review, Guide |
| `R/analyze.R` | The four drafting steps: today, the wish, the comparison, use cases and decisions |
| `R/checks.R` | Code that checks every draft: quotes, origins, IDs, links |
| `R/llm.R` | The local model client |
| `R/quarto.R`, `R/exports.R` | The BRD (Quarto), the workbook and the data the template reads |
| `R/plan.R` | The plan for a coding agent, written after approval |
| `R/policies.R` | The policy libraries: index, search and the passages each plan quotes |
| `R/` (others) | Config, questions, classification, storage, review, and the Shiny modules (`mod_*.R`) |
| `config/alliance/` | The organization's questions, level rules, priorities, documents, requirement columns and BRD template. See its README |
| `tools/make_reference_docx.R` | Rebuilds the Word styles (`templates/reference.docx`) |
| `www/` | Styles, keyboard support and the in-app guide |
| `tests/testthat/` | Unit tests |
| `tests/uat/` | User acceptance tests with screenshots |

## Tests

```bash
Rscript -e 'testthat::test_dir("tests/testthat")'
```

```bash
Rscript tests/uat/run_uat.R
```

The UAT starts the app on an empty data folder and walks through it in
headless Chrome (chromote), first as a requester and then as a business
owner. It checks the plan for a coding agent, downloads the Word and PDF BRD,
the workbook and the plan, and writes
`tests/uat/report/index.html` with each acceptance criterion and its
screenshots. Add `--model` to include a journey drafted by the local model,
which takes several minutes.
