# Alliance configuration

Everything the app knows about the organization is in these files. Another
organization gets its own folder and `REQAUTO_ORG`.

| File | What it sets |
|---|---|
| `questions.csv` | The 20 questions, their choices, and which need a detail ("Other", a date) |
| `levels.csv` | Which answers put each dimension at which level (1 = most complex). `Q15+Q16` means both answers; `@any` means any choice but the excluded ones; `@count>=N` means at least N choices. `unsure = TRUE` rows open an issue |
| `dimensions.csv` | The four Info-Tech dimensions |
| `level_profiles.csv` | Per level: label, typical duration, who decides changes, approvals, analyst review |
| `documents.csv` | The documents each level needs; a `condition` makes a document depend on an answer |
| `priorities.csv` | Answers that make a request Regulatory or Mission Critical; everything else is Optimization |
| `requirement_columns.csv` | The 19 columns of the Requirements sheet and the field that fills each |
| `roles.csv`, `change_control.csv` | From the Info-Tech workbook, sheet 4.1 |
| `lists/` | Allowed values for requirement type, scope category and priority |
| `templates/brd.qmd` | The Quarto template for the BRD, with `_brd.R` (its helpers) and `reference.docx` (the Word styles, rebuilt by `tools/make_reference_docx.R`). Edit these to change the document without touching the app |

## Provisional values

These were written from the Info-Tech workbook and from descriptions of Alliance
documents, not from the documents themselves. Confirm each before real use.

- **The 20 questions and their choices** (`questions.csv`): a second draft. They
  describe how the work runs today (the current state): the process, systems,
  volume, rules, exceptions, constraints and the success measure. What should
  change comes from the employee's own words, not from these questions.
- **Level thresholds** (`levels.csv`): my mapping. The workbook's own thresholds
  disagree with each other (see DESIGN.md, decision 2). Question 4 puts scope at
  Level 2 for three or more named systems and Level 3 for two (spreadsheets and
  email don't count).
- **Durations and change authority** (`level_profiles.csv`): from workbook 4.2,
  with Level 1 at 6–18 months as in 1.3.1.
- **Documents by level** (`documents.csv`): the Info-Tech 3.1.1 artifacts. The
  labels of workbook 3.5.1 are missing, so the Required/Recommended/Optional
  pattern by level is mine.
- **The 19 column headers** (`requirement_columns.csv`): reconstructed from a
  description of the Sales Call Recording BRD workbook. Check the exact names
  and order against the real sheet.
- **Requirement types and scope categories** (`lists/`): placeholders until the
  Alliance's allowed values are known.
