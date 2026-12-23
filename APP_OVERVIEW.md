# req_auto: End-to-End App Overview

## Purpose

`req_auto` is a local, AI-assisted requirements intake application for a
single organization. It helps an employee describe a work problem, creates a
traceable requirements package, and requires a separate business owner to
review and approve it. It does not make approval decisions or build software;
after approval, it prepares a Markdown brief for a coding agent.

## User journey

**Start.** The employee opens the Shiny app, sees recent requests, starts a new
request, or opens the in-app guide.

**Intake.** A one-screen-at-a-time wizard collects the employee's name, a
plain-language description of the problem, a genie-style description of the
desired future, and 20 organization-configured answers. The 20 questions
cover the process, actors, systems, volume, rules, exceptions, constraints,
success measures, deadlines, and approver. Required values are validated, and
the final check screen lets the employee edit answers before submission.
After submission, the employee cannot change the request.

**Submission and classification.** The app assigns a request ID, records the
submission time and history, saves the employee's original words with a
SHA-256 fingerprint, and classifies the project. Fixed R code calculates the
Alliance priority and each of the four project dimensions; the overall project
level is the most complex dimension. These rules come from
`config/<org>/levels.csv`, `priorities.csv`, and the other organization
configuration files.

**Drafting.** The app starts one background worker and keeps the UI responsive.
It runs four small, structured model steps:

1. **Today** converts the 20 answers into actors, process steps, business rules,
   exceptions, constraints, systems, and measurable facts.
2. **The wish** extracts pain points, suggested solutions, underlying needs,
   desired capabilities, and expected improvements from the employee's words.
3. **Comparison** identifies gaps and drafts problem statements and
   requirements with acceptance criteria.
4. **Use cases and decisions** builds main and alternate flows and lists
   unresolved questions, with an owner and the requirements they block.

The steps use Ollama or an OpenAI-compatible local model. Code supplies
deterministic facts and requirements, validates JSON schemas, assigns IDs,
checks every employee quote against the stored narrative, normalizes requirement
origins, links sources and gaps, detects near-duplicates, and ranks open
decisions. If the model is unavailable or returns unusable output, fixed-rule
fallback produces that step and records what was used.

**Results.** The employee or business analyst opens a request on the Results
page and sees an overview, today and desired-state analyses, requirements, use
cases, decisions, the coding-agent plan, original words, and questionnaire
answers. The page also provides BRD Word/PDF downloads, the Excel workbook,
and the complete JSON record.

**Review.** A business owner opens the Review page, enters a name different
from the requester, and confirms, edits, or rejects every requirement.
Explicit and derived requirements can be confirmed in bulk, but every
`Proposed` requirement needs an individual decision. Original wording, review
notes, approval history, and requirement decisions are preserved.

**Approval.** The app prevents approval if proposed requirements remain
pending, required reviewer information is missing, or the requester tries to
review their own request. Once approved, the package is locked and a final
background job creates the implementation brief.

**Coding-agent plan.** The plan contains discovery work, ordered engineering
tasks, approved-requirement links, acceptance checks, test scenarios, risks,
out-of-scope boundaries, open decisions, and engineering ground rules. The
model proposes the task structure; code enforces approved-requirement coverage,
test names, task links, policy passages, decisions, and exact acceptance
criteria. Policy folders are indexed locally and relevant passages are attached
to the task that completes the affected requirement.

## Outputs and data

The Word and PDF BRD are rendered by Quarto from an organization template.
The Excel workbook contains requirement, current-state, desired-state, gap,
use-case, decision, classification, answer-traceability, and original-word
sheets. The JSON record is the durable source for all views and exports.
Records are one JSON file per request under `data/requests`; progress records
are temporary. This is a single-machine store, not a database.

The main runtime components are `app.R` for Shiny navigation and background
jobs, `R/mod_*.R` for UI modules, `R/analyze.R` for drafting,
`R/checks.R` for traceability and validation, `R/storage.R` for persistence,
`R/llm.R` for model calls, `R/exports.R` and `R/quarto.R` for documents,
`R/plan.R` for the coding-agent brief, and `R/policies.R` for local policy search.
Organization-specific questions and document formats are isolated in
`config/<org>/`.
