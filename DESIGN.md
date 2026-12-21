# req_auto design

Status: built and tested, 20 December 2026. The decisions at the end are still
open; the app uses the proposed answer to each.

## What it is

A local, AI-assisted requirements intake for the Alliance. An employee gives
two independent inputs. The app turns them into a requirements package, and a
business owner reviews and approves it before anything goes to the technical
team.

The app takes over the business analyst's drafting work at intake. It does not
take over approval.

### The goal

> Given finite observational, representational and computational capacity,
> the objective is to maximize actionable information.

Each limit shapes the design:

| Capacity | The limit here | What the design does |
|---|---|---|
| Observational: what we can ask | One employee, two short texts and 20 questions, about ten minutes | No question is there by habit. Each answer feeds a rule, a fact or a requirement, and the workbook's "Used By" column shows what each answer produced. Open-ended effort goes to the two texts, where people say what multiple choice can't. Blank optional answers become decisions to make, not invented content. |
| Representational: what a page, a prompt and a reviewer can hold | A 32k-token context, and a business owner's attention | The overview opens with what happens next, for whom. Decisions are ranked by how many requirements wait on them. Near-duplicate requirements are flagged. Suggested solutions are kept apart from the needs under them. Each requirement carries the employee's words, so nobody has to go back and search for them. The prompts say "never pad with generic items". |
| Computational: what the server can run | A 9B model on one Linux server | Four small drafting steps instead of one large one. Thinking is off: 2–4 times slower, and no better on these checks. Code does everything deterministic: classification, facts, systems, IDs, quote checks and links. Each step falls back to fixed rules on its own, so a failure costs one step, not the draft. |

Actionable means someone knows what to do next: a requirement to confirm, a
question to answer and who answers it, a gap and what closes it.

### Out of scope

- Veritas (`ai_org/governed_work`): evidence search, control gates, the build
  factory, deployment and monitoring.
- Adaptive follow-up questions. The question set is fixed for each organization.
  Anything the app can't resolve becomes a decision for a named role.
- Analysis of operational data and solution architecture. The plan for a
  coding agent (below) is a brief for whoever builds the change; it doesn't
  build anything itself.
- Cloud models. Everything runs against a model server on the Alliance's own
  machine.

## Inputs

There are two inputs, and they are kept apart until the comparison step:

| Input | Gives | How it is asked |
|---|---|---|
| **The employee's words** | The desired state | Two screens. First "Spell out the problem.": what happens today, where it gets stuck, what it costs. Then "If you had a genie, what would you ask for?", with "Don't worry about technology, cost or feasibility." |
| **20 questions** | The current state | One per screen, closed answers where possible so the classification is deterministic. Three are free text: the process today (Q3), the rules (Q11) and the exceptions (Q12). Defined per organization in `config/<org>/questions.csv`. |

The employee's words are stored with a SHA-256 fingerprint and never edited.
The BRD, the workbook and the app all show them as written, and check that the
fingerprint still matches.

### A suggestion is not the need

Employees often describe a solution: "I wish the system would automatically
assign authorizations." That is recorded as a **suggested solution**, with the
needs under it: workload visibility, consistent assignment, capacity
awareness, case complexity, redistribution when someone is out, and a
supervisor override. Requirements address the needs. The suggestion stays
visible as one way to meet them. A requirement that only restates the
suggestion is flagged.

## Pipeline

```mermaid
flowchart TD
    W[The employee's words] --> S2
    Q[20 answers] --> C
    Q --> S1
    O[Organization config] --> C
    C[Classify: code] --> S1
    S1[1 Today: model + code] --> S3
    S2[2 The wish: model + code] --> S3
    S3[3 Compare: model] --> K1[Check: code]
    K1 --> S4[4 Use cases and decisions: model]
    S4 --> K2[Check: code]
    K2 --> R[Business owner review]
    R --> E[BRD through Quarto, workbook, JSON record]
    R --> P[5 Plan for a coding agent: model + code]
```

| Step | Reads | Produces | Done by |
|---|---|---|---|
| Classify | The 20 answers | Project level 1–5, Alliance priority, documents, approvals, change authority | Code. The same answers always give the same result |
| 1 Today | The answers only | Actors, process steps, business rules, exceptions, constraints. Code adds the systems, volume facts and the success measure, moves rules taken from the exceptions question to the exceptions, and replaces steps the model only numbered with the sentences of the process answer | Model, with code |
| 2 The wish | The employee's words only | Pain points, suggested solutions with their needs, desired capabilities, expected improvements, each with a quote | Model, with code |
| 3 Compare | Steps 1 and 2 | Gaps, problem statements, requirements with acceptance criteria | Model |
| Check | Step 3 | IDs, quote checks, origins, links to gaps and solutions, flags | Code |
| 4 Use cases and decisions | The checked requirements | Use cases with main and alternate flows; contradictions, missing evidence and decisions, each with an owner | Model |
| Check | Step 4 | Links to real requirement IDs, decisions ranked by what they unblock | Code |
| Review | The package | Each requirement confirmed, edited or rejected; approval | Business owner |
| 5 Plan | The approved requirements only | Tasks in order, what to find out first, risks. Code adds each task's checks, the ground rules, out of scope and which decisions block which task | Model, with code |

In step 3, code writes the requirements that follow straight from the
answers: the success measure, each business rule, privacy, regulations,
moving information between systems, decisions about members and deadlines,
plus the two proposed ones that this request gives a reason for. The model
is shown them and writes only the requirements that meet the employee's
needs. A model requirement that repeats one of code's is dropped and noted.

| Comes from | Becomes |
|---|---|
| The 20 answers | The current-state model |
| The wish | Desired capabilities |
| The difference between them | Gaps |
| Pain points | Problem statements |
| What they want to be able to do | Functional requirements |
| Constraints (Q13–Q18) | Nonfunctional requirements |
| Business rules (Q11) | Decision logic |
| Exceptions (Q12) | Alternate flows in the use cases |
| Expected improvements and the success measure (Q19) | Acceptance criteria |
| Contradictions and missing evidence | Decisions to make |

Each model step uses a JSON schema, so the model can only answer in that shape.
Enumerations limit it to real question numbers, solution IDs and requirement
IDs. The results page shows each step as it runs.

## Requirement origin

Every requirement carries one of three origins, and the code enforces the rules:

| Origin | Meaning | Must carry | Enforced |
|---|---|---|---|
| Explicit | The employee said it | A quote from the problem or the wish | The quote is checked against the text it claims, then the other one. If it is in neither, it is kept as a paraphrase and the requirement drops to Derived. |
| Derived | Follows from what they said or answered | A quote, a question, a suggested solution or a gap | With none of these, it drops to Proposed. |
| Proposed | The drafter recommends it | A one-line reason | The business owner must decide it before approval. |

Every requirement also carries **In their words**: the employee's quote, which
answers it came from, or "No direct source: recommended by the drafter." The
business owner sees it beside each requirement, and it is a column in the
workbook.

Use cases and acceptance criteria are separate. Each acceptance criterion
belongs to one requirement and is written as Given / When / Then. Each use case
lists the requirements it exercises.

## The 20 questions

| # | Question | Feeds |
|---|---|---|
| 1 | Which department are you in? | Stakeholders |
| 2 | What is your part in this work? | Stakeholders, actors |
| 3 | Walk us through how the work is done today. (text) | Current-state process |
| 4 | Which systems are involved? | Scope, dependencies |
| 5 | Would information need to move between systems? | Scope, impact |
| 6 | Who depends on this work or is affected by it? | Impact |
| 7 | How big a change do you expect? | Scope |
| 8 | How many people do this work today? | Impact, volume |
| 9 | How often does the problem come up? | Volume |
| 10 | In a typical week, how much time does this take? | Effort, metrics |
| 11 | What rules decide how the work is done? (text, optional) | Decision logic |
| 12 | What happens when something doesn't fit the usual way? (text, optional) | Alternate flows |
| 13 | What is driving the request? | Priority |
| 14 | Is there a date it must be done by? | Schedule, priority |
| 15 | Does the work involve member health information or other confidential data? | Risk |
| 16 | Could it affect decisions about members' care, coverage, authorizations, payments or appeals? | Risk, priority |
| 17 | Which rules or audits apply to this work? | Risk |
| 18 | If this process stopped for a day, what would happen? | Services affected, priority |
| 19 | What would show the problem is solved? (text) | Acceptance criteria |
| 20 | Who can approve the requirements for your area? (name) | Approver |

## Classification

### Project level (Info-Tech 1.3.1)

Each of four dimensions gets a level from the answers; Level 1 is the most
complex, as in the workbook. The rules are in `config/alliance/levels.csv`.

| Dimension | Set by |
|---|---|
| Scope of change | Q7, Q5, Q4 (three or more named systems is Level 2) |
| Impact | Q6, Q8, Q5 |
| Risk | Q15, Q16, Q17 |
| Services affected | Q18 |

Proposed rule: the project level is the most complex level among the four
dimensions. "Not sure" counts as the more complex answer and opens a decision
for the business owner.

### Alliance priority

1. **Regulatory**: a regulation, contract or audit requires it (Q13), or sets
   the date (Q14).
2. **Mission Critical**: a one-day stoppage affects members or providers or
   brings a penalty (Q18), the work directly affects decisions about members
   (Q16), or members or providers drive the request (Q13).
3. **Optimization**: everything else.

An individual requirement can have a different priority. For example, an
access-logging requirement in an Optimization request is Regulatory.

## Outputs

| Output | Format | Made by |
|---|---|---|
| BRD | Word and PDF | Quarto, from `config/alliance/templates/brd.qmd` |
| Requirements workbook | Excel, 10 sheets | openxlsx |
| Record | JSON | The stored request |

The BRD covers the summary and what happens next, the employee's words, how
the work runs today, what the employee wants, the gap analysis, requirements
by type, use cases, decisions, classification and approval. An appendix lists
the questionnaire answers and what the checks changed.

The workbook's Requirements sheet starts with the 19 Alliance columns, then
Origin, Employee's Words, Source, Review Decision and Check Notes. The other
sheets: BRD Summary, Current State, Desired State, Gap Analysis, Use Cases,
Decisions and Issues, Classification, Intake Answers (with "Used By") and
Original Words.

Quarto makes the BRD a template. The app writes a JSON file with the package,
and Quarto renders `brd.qmd` with it (`-P data:brd-data.json`). Word uses
`reference.docx` for styles; PDF uses Typst, which Quarto bundles, so no LaTeX
is needed. Changing the document means editing the template, not the app.
Smart punctuation is off, so the employee's words reach the document exactly
as typed.

## The plan for a coding agent

After approval, the local model orders the approved requirements into tasks,
and code checks and completes the plan:

- Every approved requirement is in a task. One the model leaves out gets a
  task of its own, and the plan notes it.
- A requirement's acceptance criteria, word for word, are the checks of the
  task that completes it.
- A task is blocked by every open decision that blocks one of its
  requirements. The agent is told to stop and ask, not guess.
- Rejected requirements, and building a suggested solution as described, are
  listed as out of scope.
- The ground rules depend on the answers: synthetic data only when member
  information is involved; testable, findable business rules when
  regulations apply. Every test and commit names its requirement ID.
- "Find out first" is about the existing systems. Questions for people stay
  under Open decisions.

### Policies in the plan

The plan also quotes the policies each task has to follow. Each organization
lists its libraries in `policy_sources.csv`. For the Alliance there are four:

| Library | Where it comes from |
|---|---|
| DHCS All Plan Letters | apl_agent's Markdown copies (`REQAUTO_POLICY_APL`) |
| Alliance policies | The 436 numbered policies on Readily, fetched by lhpc_kb into its `data/pdf/alliance` (`REQAUTO_POLICY_ALLIANCE`) |
| Alliance provider manual and member documents | `data/policies/alliance_docs`: the 2026 provider manual (the October 2025 one is marked superseded), TotalCare forms, release forms |
| State and federal privacy and access documents | `data/policies/state_federal`: HIPAA, DHCS privacy and nondiscrimination notices |

The last two came from the gauntlet project's PDFs. They are kept out of git.
For each approved requirement:

1. Keyword search (BM25, with word pairs and the synonyms in
   `policy_synonyms.csv`) finds up to eight candidate passages in current
   documents. Superseded and retired ones are left out of the index.
2. An embedding model (`nomic-embed-text`) keeps a candidate only if it is
   much closer in meaning to the requirement than a typical passage is: 3.5
   standard deviations above 200 passages spread over the library.
3. Code puts each passage under the task that completes the requirement it
   was found for, quoted with its document, page and link. The model sees the
   passages, so its steps can follow them, but doesn't choose the citations:
   asked to, the 9B model cited every passage for every task.

The plan says which libraries were searched, how, and which weren't, so a
missing library is visible and not mistaken for "no rules apply". The agent
is told to check that each passage applies and, where a policy and a
requirement disagree, to stop and ask the business owner.

Tested on the nurse request against 312 current letters (7,551 passages):
keyword search alone returned 22 passages, mostly off topic. With the
meaning check, it returned 3, all about decision deadlines, including
APL 21-011 page 5 ("no longer than five business days"). The search takes
about 6 seconds after the index is built (25 to 40 seconds, once per change
to the library).

With the Alliance's own 436 policies added (8,838 passages, indexed in 88
seconds), the same request also gets 404-1201 Authorization Request Process
(pages 15 and 16: expedited and standard time limits, extensions) and
404-1742 Transition Policy for Utilization Management. Readily doesn't fill
in a status for these policies, so none can be left out as retired, and the
plan says so under Policies checked.

The plan is Markdown, so a coding agent such as Claude Code can take it as
its brief. If the model fails, fixed rules write one task per requirement
type.

## Technology

- R Shiny with bslib. Apple-style typography and layout: the system font
  stack, one question per screen, large type, choice tiles with number keys,
  return to continue, and support for reduced motion.
- **Model: Qwen 3.5 9B through Ollama** on the Linux server
  (`ollama pull qwen3.5:9b`). The app uses Ollama's native `/api/chat` with a
  JSON schema as `format`, a 32k context (`num_ctx` 32768), temperature 0.1, a
  fixed seed, and thinking off. A small model now and then repeats itself
  until it runs out of tokens, and GPU runs aren't exactly repeatable even with
  a seed, so an answer that is cut off or isn't valid JSON is tried once more
  with another seed before that step falls back to rules. The check log says
  when that happened. An OpenAI-compatible provider is also built in, for
  other local servers.
- **Basalt** (github.com/jesdga95/basalt) was looked at and not adopted. It
  runs only on NVIDIA Blackwell GPUs (CUDA 13, no macOS) and uses its own
  `.basalt` model packs, with no pack for Qwen 3.5 9B. It also documents no
  JSON-schema output, and its benchmarks are self-reported. If the server gets
  a Blackwell GPU, the OpenAI-compatible provider is the way to try it.
- Drafting runs in a background R process (`ExtendedTask` and `mirai`), so the
  app stays responsive. Each step writes its progress to a small file that the
  results page reads.
- No vector store. Each step's inputs fit in one prompt.
- One JSON file per request, written atomically, with an event log and a
  history for every edited requirement: an edit keeps the original wording.
- Logic in plain R files with no Shiny dependency, tested with testthat. User
  acceptance tests drive the real app in headless Chrome.

## What came from ai_org

| Source | Taken | Left |
|---|---|---|
| AI Execution Capability Assessment | One question per screen; downloads | Cloud calls; regex parsing of model text; the retrieval step |
| governed_work (Veritas) | The pattern: local model config, structured output with a code fallback, an append-only record | The code itself, to keep Veritas separate |
| Skills_Assessment | Question bank in CSV; logic separate from UI; testthat layout | The React client |

## Decisions needed

1. **Classification rule.** Most complex dimension wins (proposed), the median,
   or a weighted score.
2. **Workbook conflicts.** The mapping replaces the workbook's thresholds,
   which disagree with each other:
   - The longest duration is 6–18 months in 1.3.1 but 6–12 months in 3.5.1 and 4.2.
   - Level 3 is 0–6 months in 3.5.1 but 3–6 months in 4.2.
   - In 4.2, Level 1's budget ($100k–500k) is below Level 2's ($500k–1M), and
     Levels 3 and 4 repeat Level 1.
   - 1.3.1 ranks "Module, capability, feature" as more complex than "Multiple
     modules"; 3.5.1 has Levels 1–3 all "Full system".
3. **Required documents by level.** 3.5.1's 22 rows have no labels. Either find
   them in the Info-Tech guide, or replace them with the Alliance document set.
4. **Alliance column headers and allowed values.** The exact 19 headers, and the
   allowed values for requirement type and scope category.
5. **Accountability.** In the Info-Tech RACI the business analyst is accountable
   for most steps. With the drafting automated, someone still has to be
   accountable for verifying requirements with the source, resolving
   clarifications and resolving conflicts. One option: the business owner for
   every request, plus an analyst reviewer for Level 1 and 2 requests.
6. **Who answers the decisions.** The drafter names an owner for each
   (requester, business owner, App Services, Data Analytics, QA, Compliance).
   The app doesn't yet send them anywhere; the decisions are in the package.

## Status (20 December 2026)

See `tests/uat/report/index.html` for the latest run.

- The app: start page, the problem and the wish, 20 questions one per screen, a
  check screen, classification and priority, four-step drafting with a
  per-step fallback, origin checks, business owner review and approval, and
  downloads (BRD in Word and PDF through Quarto, the workbook, the JSON record),
  and the plan for a coding agent after approval.
- Unit tests in `tests/testthat`: 8 files, run with testthat.
- User acceptance tests with screenshots in `tests/uat`: UAT-01 to UAT-14 with
  fixed-rule drafts, UAT-15 with the local model.
