# How it works

## For the person with the problem

1. **Spell out the problem.** What happens today, where it gets stuck, and
   what it costs: time, mistakes, waiting. Write it the way you'd explain it
   to a colleague.
2. **Make a wish.** If you had a genie, what would you ask for? Don't worry
   about technology, cost or feasibility. We work out the needs underneath it.
3. **Answer 20 questions.** One per screen, about how the work runs today:
   who does it, the systems, the volume, the rules, the exceptions, and what
   would show the problem is solved. "Not sure" is a fine answer; it becomes a
   question for your business owner instead of a guess.
4. **Check and submit.** You can't change the request after submitting.
   Your words are kept exactly as you wrote them.

Keyboard: press **return** to continue, **⌘ return** (Ctrl return on Windows)
from a text box, and **1–9** to pick a choice.

Leave out member names, ID numbers and other member details. Describe the
work, not a specific member.

## What happens to your words

Two inputs, analysed separately, then compared:

| Input | Becomes |
|---|---|
| The 20 answers | How the work runs **today** |
| Your problem and your wish | What **should change** |
| The difference between them | The **gaps** |
| What gets in the way | Problem statements |
| What you want to be able to do | Functional requirements |
| Limits such as privacy, rules, volume and systems | Nonfunctional requirements |
| Business rules | Decision logic |
| Exceptions | Alternate flows in the use cases |
| What would get better | Acceptance criteria |
| Contradictions and missing information | Decisions for the business owner |

A suggested solution, such as "assign the work automatically", is recorded as
your suggestion. The requirements describe the needs underneath it, such as
seeing who has capacity, so the team can find the best way to meet them.

## What the app works out by rule

**Project level (1 to 5).** Four dimensions get a level from your answers:
scope of change, impact, risk and services affected. The project level is
the most complex of the four. It decides which documents are needed, who
approves, and who decides later changes.

**Priority**, in the Alliance order: **Regulatory** (a regulation, contract
or audit requires it), then **Mission Critical** (members or providers are
affected), then **Optimization**.

The same answers always give the same level and priority.

## How to read a requirement

| Origin | Meaning |
|---|---|
| **Explicit** | You said it: your exact words, or your answer. |
| **Derived** | It follows from what you said or answered, and shows what. |
| **Proposed** | The drafter recommends it, says why, and waits for the business owner. |

Every requirement shows **In their words**: the exact words or answers it
comes from. The app checks this itself. A quote that isn't really in your
words drops the requirement to Derived, and the check says so.

## For the business owner

1. Open **Review** and pick the request. Enter your name. You can't approve a
   request you submitted.
2. For each requirement choose **Confirm** or **Reject**, and edit the
   wording if needed. The original wording is kept. Every **Proposed**
   requirement needs your decision.
3. **Approve package.** It records your name and the date, and the plan for
   a coding agent is written next.

**Decisions** lists what is still open, most unblocking first, with who
decides and which requirements wait on the answer.

## Downloads

- **BRD · Word** and **BRD · PDF**: built from the organization's Quarto
  template, so the layout can change without changing the app.
- **Workbook**: the Alliance requirements layout (19 columns) plus origin,
  the employee's words, source and review decision; today, the wish, the
  gaps, use cases, decisions, classification, answers (with which
  requirements use each one) and the original words.
- **Record**: the full request with its history, as JSON.
- **Plan for a coding agent** (Results, **Agent plan**, after approval): a
  Markdown brief for a coding agent such as Claude Code. It covers what to
  find out first, the tasks in order, each with the requirements it meets
  and their acceptance criteria as its checks, the scenarios to test, what is
  out of scope, the open decisions to stop and ask about, and the ground
  rules (synthetic data only, every test named after its requirement). Only
  approved requirements go into it. Under each task it quotes the policies
  found for its requirements (DHCS letters and the Alliance's own), with the
  page, and it lists which policy libraries were checked.

## Where the AI is used

A language model running on this server reads the answers, then the words,
then compares them, then writes use cases and decisions: four small steps.
After approval it orders the approved requirements into tasks for the plan.
Code writes the requirements that follow straight from the answers (rules,
privacy, regulations, the success measure), and everything in the plan that
must be exact.
The classification, the origin checks, the traceability and the approval
rules are fixed code. If the model is off or fails, fixed rules draft
instead and the draft says so.
