# Exports: the requirements workbook (Excel, Alliance layout) and the data the
# Quarto BRD template renders. No Shiny dependency.

ORIGIN_LABEL <- c(explicit = "Explicit", derived = "Derived", proposed = "Proposed")
DECISION_LABEL <- c(pending = "Pending", confirmed = "Confirmed", rejected = "Rejected")
KIND_LABEL <- c(contradiction = "Contradiction", `missing evidence` = "Missing evidence", decision = "Decision")

acceptance_text <- function(r) {
  ac <- r$acceptance %||% list()
  if (!length(ac)) return("")
  paste(vapply(seq_along(ac), function(k) {
    sprintf("%d. Given %s, when %s, then %s.", k, sub("[.]$", "", ac[[k]]$given), sub("[.]$", "", ac[[k]]$when), sub("[.]$", "", ac[[k]]$then))
  }, ""), collapse = "\n")
}

source_text <- function(r) {
  parts <- character(0)
  if (nzchar(r$source_quote %||% "")) parts <- c(parts, sprintf("%s (verbatim)", from_label(r$quote_from)))
  if (nzchar(r$paraphrase %||% "")) parts <- c(parts, paste0("Paraphrase of their words: ", r$paraphrase))
  if (length(r$source_questions)) parts <- c(parts, paste("Answers:", paste(r$source_questions, collapse = ", ")))
  if (nzchar(r$solution_ref %||% "")) parts <- c(parts, paste("Need behind", r$solution_ref))
  if (length(r$gap_refs)) parts <- c(parts, paste("Closes", paste(r$gap_refs, collapse = ", ")))
  if (identical(r$origin, "proposed") && nzchar(r$rationale %||% "")) parts <- c(parts, paste("Rationale:", r$rationale))
  paste(parts, collapse = "\n")
}

status_line <- function(rec) {
  switch(rec$status %||% "",
    approved = sprintf("Approved by %s on %s", rec$approval$by, substr(rec$approval$at, 1, 10)),
    drafted = "Draft, not approved",
    drafting = "Drafting",
    "Submitted, not drafted")
}

drafted_by <- function(d) {
  switch(d$generated_by %||% "rules",
    model = paste("Local model,", d$model),
    mixed = paste("Local model", d$model, "with fixed rules for some steps"),
    "Fixed rules (the model was not used)")
}

df_rows <- function(rows, cols) {
  if (!length(rows)) {
    out <- as.data.frame(matrix(character(0), ncol = length(cols)), stringsAsFactors = FALSE)
    names(out) <- cols
    return(out)
  }
  out <- as.data.frame(do.call(rbind, lapply(rows, function(r) unname(r[cols]))), stringsAsFactors = FALSE)
  names(out) <- cols
  out
}

requirements_sheet <- function(rec, org) {
  reqs <- rec$draft$requirements %||% list()
  cols <- org$columns[order(as.integer(org$columns$order)), , drop = FALSE]
  approver <- if (identical(rec$status, "approved")) rec$approval$by else ""
  extra <- c("Origin", "Employee's Words", "Source", "Review Decision", "Check Notes")
  rows <- lapply(reqs, function(r) {
    vals <- vapply(seq_len(nrow(cols)), function(k) {
      f <- cols$field[k]
      if (!nzchar(f)) return("")
      switch(f,
        acceptance_text = acceptance_text(r),
        approver = if (identical(r$decision, "confirmed")) approver else "",
        as.character(r[[f]] %||% ""))
    }, "")
    names(vals) <- cols$column
    c(vals, Origin = unname(ORIGIN_LABEL[r$origin]), `Employee's Words` = paste(r$employee_words, collapse = "\n"),
      Source = source_text(r), `Review Decision` = unname(DECISION_LABEL[r$decision %||% "pending"]),
      `Check Notes` = paste(r$flags, collapse = "\n"))
  })
  df_rows(rows, c(cols$column, extra))
}

current_state_sheet <- function(rec) {
  cs <- rec$draft$current_state %||% list()
  q <- function(x) paste(chr(x$questions), collapse = ", ")
  rows <- c(
    if (nzchar(cs$summary %||% "")) list(c(Section = "Summary", Item = cs$summary, Detail = "", Questions = "")),
    lapply(cs$actors, function(x) c(Section = "Who takes part", Item = x$role, Detail = x$part, Questions = "")),
    lapply(seq_along(cs$steps), function(k) { x <- cs$steps[[k]]
      c(Section = "Process today", Item = sprintf("%d. %s", k, x$step),
        Detail = paste(c(if (nzchar(x$who)) paste("Who:", x$who), if (nzchar(x$system)) paste("System:", x$system)), collapse = ". "), Questions = "") }),
    lapply(cs$business_rules, function(x) c(Section = "Business rule", Item = x$rule, Detail = "", Questions = q(x))),
    lapply(cs$exceptions, function(x) c(Section = "Exception", Item = x$exception, Detail = "", Questions = q(x))),
    lapply(cs$constraints, function(x) c(Section = "Constraint", Item = x$constraint, Detail = tools::toTitleCase(x$kind), Questions = q(x))),
    lapply(cs$facts, function(x) c(Section = "Volume and effort", Item = x$fact, Detail = "", Questions = q(x))),
    if (length(cs$systems)) list(c(Section = "Systems", Item = paste(cs$systems, collapse = "; "), Detail = "", Questions = "")),
    if (nzchar(cs$success_measure %||% "")) list(c(Section = "Success measure", Item = cs$success_measure, Detail = "", Questions = ""))
  )
  df_rows(rows, c("Section", "Item", "Detail", "Questions"))
}

desired_state_sheet <- function(rec) {
  ds <- rec$draft$desired_state %||% list()
  w <- function(x) if (nzchar(x$quote %||% "")) paste0("\u201c", x$quote, "\u201d", if (!isTRUE(x$verbatim)) " (paraphrase)" else "") else ""
  f <- function(x) if (nzchar(x$from %||% "")) from_label(x$from) else ""
  rows <- c(
    if (nzchar(ds$summary %||% "")) list(c(Kind = "Summary", ID = "", Item = ds$summary, `Employee's Words` = "", From = "", `Underlying Needs` = "")),
    lapply(ds$pain_points, function(x) c(Kind = "Pain point", ID = "", Item = x$pain, `Employee's Words` = w(x), From = f(x), `Underlying Needs` = "")),
    lapply(ds$stated_solutions, function(x) c(Kind = "Stated solution", ID = x$id, Item = x$solution, `Employee's Words` = w(x), From = f(x),
                                              `Underlying Needs` = paste(paste0("\u2022 ", x$underlying_needs), collapse = "\n"))),
    lapply(ds$desired_capabilities, function(x) c(Kind = "Desired capability", ID = "", Item = x$capability, `Employee's Words` = w(x), From = f(x), `Underlying Needs` = "")),
    lapply(ds$expected_improvements, function(x) c(Kind = "Expected improvement", ID = "", Item = x$improvement, `Employee's Words` = w(x), From = f(x), `Underlying Needs` = ""))
  )
  df_rows(rows, c("Kind", "ID", "Item", "Employee's Words", "From", "Underlying Needs"))
}

closed_by <- function(rec, gap_id) {
  ids <- vapply(Filter(function(r) gap_id %in% r$gap_refs, rec$draft$requirements %||% list()), `[[`, "", "id")
  paste(ids, collapse = ", ")
}

gap_sheet <- function(rec) {
  rows <- lapply(rec$draft$gaps %||% list(), function(g) c(`Gap ID` = g$id, Area = g$area, Today = g$today, Desired = g$desired,
                                                           Gap = g$gap, `Closed By` = closed_by(rec, g$id)))
  df_rows(rows, c("Gap ID", "Area", "Today", "Desired", "Gap", "Closed By"))
}

use_case_sheet <- function(rec) {
  rows <- lapply(rec$draft$use_cases %||% list(), function(u) c(
    `Use Case ID` = u$id, Title = u$title, Actor = u$actor, Trigger = u$trigger,
    `Main Flow` = paste(sprintf("%d. %s", seq_along(u$main_flow), u$main_flow), collapse = "\n"),
    `Alternate Flows` = paste(vapply(u$alternate_flows, function(a) paste0(a$condition, "\n", paste0("   ", seq_along(a$steps), ". ", a$steps, collapse = "\n")), ""), collapse = "\n\n"),
    `Requirements Exercised` = paste(u$requirement_refs, collapse = ", ")))
  df_rows(rows, c("Use Case ID", "Title", "Actor", "Trigger", "Main Flow", "Alternate Flows", "Requirements Exercised"))
}

issues_sheet <- function(rec) {
  cols <- c("Type", "Item", "Why It Matters", "Owner", "Blocks", "Source")
  rows <- lapply(rec$draft$open_issues %||% list(), function(o) c(Type = unname(KIND_LABEL[o$kind %||% "decision"]), Item = o$question,
    `Why It Matters` = o$why, Owner = o$owner, Blocks = paste(chr(o$blocks), collapse = ", "), Source = "Draft"))
  rows <- c(rows, lapply(rec$classification$issues %||% list(), function(o) c(Type = "Missing evidence", Item = o$question %||% "",
    `Why It Matters` = o$why %||% "", Owner = o$owner %||% "Requester", Blocks = "", Source = "Classification")))
  rows <- c(rows, lapply(rec$draft$assumptions %||% character(0), function(a) c(Type = "Assumption", Item = a,
    `Why It Matters` = "Someone should confirm it.", Owner = "Business owner", Blocks = "", Source = "Draft")))
  for (r in rec$draft$requirements %||% list()) {
    if (identical(r$decision, "rejected")) {
      rows[[length(rows) + 1]] <- c(Type = "Business decision", Item = sprintf("%s rejected: %s", r$id, r$statement),
                                    `Why It Matters` = r$review_note %||% "", Owner = "Business owner", Blocks = "", Source = "Review")
    }
  }
  if (identical(rec$status, "approved")) {
    rows[[length(rows) + 1]] <- c(Type = "Business decision", Item = sprintf("Requirements package approved by %s.", rec$approval$by),
                                  `Why It Matters` = rec$approval$note %||% "", Owner = "Business owner", Blocks = "", Source = "Review")
  }
  df_rows(rows, cols)
}

dimension_table <- function(cl) {
  data.frame(
    Dimension = vapply(cl$dimensions, `[[`, "", "label"),
    Level = vapply(cl$dimensions, function(d) as.character(d$level), ""),
    `Set by` = vapply(cl$dimensions, function(d) paste(d$reasons, collapse = "; "), ""),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

# Which requirements cite each question. Over many requests this shows which
# questions earn their place in the questionnaire.
question_use <- function(rec, org) {
  reqs <- rec$draft$requirements %||% list()
  vapply(org$questions, function(q) {
    paste(vapply(Filter(function(r) q$qid %in% r$source_questions, reqs), `[[`, "", "id"), collapse = ", ")
  }, "")
}

answers_sheet <- function(rec, org) {
  tab <- answers_table(org$questions, rec$answers)
  tab$`Used By` <- question_use(rec, org)
  names(tab) <- c("Question", "Answer", "Used By")
  tab
}

original_words_sheet <- function(rec) {
  data.frame(
    Part = c("The problem", "The wish (if they had a genie)", "Fingerprint (SHA-256)", "Still unchanged"),
    Text = c(rec$narrative$problem, rec$narrative$wishlist, rec$narrative$sha256 %||% "",
             if (narrative_intact(rec)) "Yes. The words match the fingerprint taken at submission." else "No. The words no longer match the fingerprint."),
    stringsAsFactors = FALSE)
}

summary_pairs <- function(rec, org) {
  cl <- rec$classification
  d <- rec$draft %||% list()
  c(
    `Request ID` = rec$id,
    Title = request_title(rec),
    Status = status_line(rec),
    `Submitted by` = rec$requester,
    Department = answer_string(rec$answers, org, "department"),
    `Submitted on` = substr(rec$created_at, 1, 10),
    `Named approver` = named_approver(rec, org),
    `Project level` = sprintf("Level %d: %s", cl$project_level, cl$level_label),
    Priority = cl$priority,
    `Typical duration` = cl$typical_duration,
    `Drafted by` = drafted_by(d),
    Summary = d$summary %||% ""
  )
}

write_workbook <- function(rec, org, path) {
  wb <- openxlsx::createWorkbook()
  openxlsx::modifyBaseFont(wb, fontSize = 10, fontName = "Arial")
  head <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#1D1D1F", fontColour = "#FFFFFF",
                                wrapText = TRUE, valign = "top", border = "Bottom")
  wrap <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  add <- function(name, df, widths) {
    openxlsx::addWorksheet(wb, name)
    openxlsx::writeData(wb, name, df, headerStyle = head)
    if (nrow(df)) openxlsx::addStyle(wb, name, wrap, rows = seq_len(nrow(df)) + 1, cols = seq_len(ncol(df)), gridExpand = TRUE)
    openxlsx::setColWidths(wb, name, cols = seq_len(ncol(df)), widths = rep_len(widths, ncol(df)))
    openxlsx::freezePane(wb, name, firstRow = TRUE)
  }
  pairs <- summary_pairs(rec, org)
  actions <- action_summary(rec)
  next_rows <- unlist(lapply(names(actions), function(o) paste0(o, ": ", actions[[o]])))
  add("BRD Summary", data.frame(Field = c(names(pairs), if (length(next_rows)) "What happens next"),
                                Value = c(unname(pairs), if (length(next_rows)) paste(next_rows, collapse = "\n")),
                                stringsAsFactors = FALSE), c(22, 100))
  add("Requirements", requirements_sheet(rec, org), c(14, 14, 15, 14, 30, 50, 55, rep(18, 12), 12, 60, 30, 14, 30))
  add("Current State", current_state_sheet(rec), c(18, 70, 40, 14))
  add("Desired State", desired_state_sheet(rec), c(20, 8, 45, 60, 14, 50))
  add("Gap Analysis", gap_sheet(rec), c(9, 22, 45, 45, 45, 18))
  add("Use Cases", use_case_sheet(rec), c(12, 30, 22, 30, 60, 60, 22))
  add("Decisions and Issues", issues_sheet(rec), c(18, 60, 45, 18, 18, 15))
  cl <- rec$classification
  add("Classification", dimension_table(cl), c(22, 8, 80))
  docs <- cl$documents
  names(docs) <- c("Document", "Status at this level", "Note")
  openxlsx::writeData(wb, "Classification", docs, startRow = length(cl$dimensions) + 4, headerStyle = head)
  add("Intake Answers", answers_sheet(rec, org), c(60, 70, 24))
  add("Original Words", original_words_sheet(rec), c(30, 110))
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

# --- the data the BRD template renders ------------------------------------------

brd_data <- function(rec, org) {
  d <- rec$draft %||% list()
  cl <- rec$classification
  approved <- identical(rec$status, "approved")
  reqs <- lapply(d$requirements %||% list(), function(r) list(
    id = r$id, statement = r$statement, type = r$type, origin = unname(ORIGIN_LABEL[r$origin]),
    priority = r$priority, decision = unname(DECISION_LABEL[r$decision %||% "pending"]),
    scenario = r$scenario %||% "", rationale = if (identical(r$origin, "proposed")) r$rationale %||% "" else "",
    acceptance = lapply(r$acceptance %||% list(), function(a) list(given = a$given, when = a$when, then = a$then)),
    words = chr(r$employee_words), source = source_text(r), flags = chr(r$flags), note = r$review_note %||% ""))
  docs <- cl$documents
  docs <- docs[docs$status != "Not needed", , drop = FALSE]
  actions <- action_summary(rec)
  use <- question_use(rec, org)
  list(
    org = org$name,
    meta = as.list(summary_pairs(rec, org)),
    approved = approved,
    approval = if (approved) list(by = rec$approval$by, on = substr(rec$approval$at, 1, 10), note = rec$approval$note %||% "") else NULL,
    note = d$note %||% "",
    actions = lapply(names(actions), function(o) list(owner = o, items = actions[[o]])),
    classification = list(
      level = cl$project_level, label = cl$level_label, priority = cl$priority, reasons = chr(cl$priority_reasons),
      duration = cl$typical_duration, authority = cl$change_authority %||% "", approvals = chr(cl$approvals), rule = cl$rule_text %||% "",
      dimensions = lapply(cl$dimensions, function(x) list(label = x$label, level = x$level, reasons = paste(x$reasons, collapse = "; "))),
      documents = lapply(seq_len(nrow(docs)), function(k) list(document = docs$document[k], status = docs$status[k]))),
    narrative = list(problem = rec$narrative$problem, wishlist = rec$narrative$wishlist, sha256 = rec$narrative$sha256 %||% "",
                     intact = narrative_intact(rec)),
    current_state = d$current_state %||% list(),
    desired_state = d$desired_state %||% list(),
    gaps = lapply(d$gaps %||% list(), function(g) c(g, list(closed_by = closed_by(rec, g$id)))),
    problem_statements = d$problem_statements %||% list(),
    requirements = reqs,
    origin_counts = as.list(origin_counts(d$requirements %||% list())),
    use_cases = d$use_cases %||% list(),
    decisions = lapply(d$open_issues %||% list(), function(o) c(o, list(kind_label = unname(KIND_LABEL[o$kind %||% "decision"])))),
    classification_issues = rec$classification$issues %||% list(),
    assumptions = chr(d$assumptions),
    answers = lapply(seq_along(org$questions), function(k) {
      q <- org$questions[[k]]
      list(qid = q$qid, question = q$text, answer = answer_text(q, rec$answers[[q$qid]] %||% empty_answer()), used_by = use[k])
    }),
    check_log = chr(d$check_log),
    stages = d$stages %||% list()
  )
}
