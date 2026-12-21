# UI pieces shared by the modules. Definitions only: nothing here runs when
# the file is sourced, so background drafting can source R/ safely.

reqauto_theme <- function() {
  stack <- bslib::font_collection("-apple-system", "BlinkMacSystemFont", "SF Pro Text", "Segoe UI Variable Text",
                                  "Segoe UI", "system-ui", "Helvetica Neue", "Arial", "sans-serif")
  bslib::bs_theme(
    version = 5,
    primary = "#0071E3", secondary = "#6E6E73", success = "#1D8A4E", danger = "#D70015",
    warning = "#B25000", info = "#0071E3",
    "body-bg" = "#FBFBFD", "body-color" = "#1D1D1F", "border-color" = "#D2D2D7", "link-color" = "#0066CC",
    "border-radius" = "12px", "border-radius-lg" = "18px",
    base_font = stack, heading_font = stack, font_scale = 1
  )
}

chip <- function(text, kind = "plain", ...) shiny::span(class = paste("chip", paste0("chip-", kind)), ..., text)
origin_chip <- function(origin) { origin <- origin %||% "proposed"; chip(unname(ORIGIN_LABEL[origin]), paste0("origin-", origin)) }
decision_chip <- function(decision) { decision <- decision %||% "pending"; chip(unname(DECISION_LABEL[decision]), paste0("decision-", decision)) }
priority_chip <- function(p) chip(p %||% "", paste0("priority-", tolower(gsub("[^A-Za-z]+", "-", p %||% ""))))
level_chip <- function(level, label = NULL) chip(paste0("Level ", level, if (!is.null(label)) paste0(" \u00b7 ", label)), "level")
status_chip <- function(status) {
  label <- switch(status %||% "", submitted = "Submitted", drafting = "Drafting", drafted = "In review", approved = "Approved", status)
  chip(label, paste0("status-", status))
}

notice <- function(..., type = "info", class = NULL) {
  shiny::div(class = paste("notice", paste0("notice-", type), class),
             role = if (type %in% c("danger", "warning")) "alert" else NULL, ...)
}

eyebrow <- function(...) shiny::div(class = "eyebrow", ...)

request_choices <- function(cfg, statuses = NULL) {
  lr <- list_requests(cfg)
  if (!is.null(statuses)) lr <- lr[lr$status %in% statuses, , drop = FALSE]
  if (!nrow(lr)) return(c("No requests yet" = ""))
  stats::setNames(lr$id, sprintf("%s \u00b7 %s \u00b7 %s", lr$title, lr$requester, lr$id))
}

quote_block <- function(text, from = "", class = NULL) {
  if (!nzchar(text %||% "")) return(NULL)
  shiny::tags$blockquote(class = paste("quote", class),
    if (nzchar(from)) shiny::tags$cite(from_label(from)), shiny::p(text))
}

acceptance_list <- function(r) {
  ac <- r$acceptance %||% list()
  if (!length(ac)) return(shiny::p(class = "flag", "No acceptance criteria yet."))
  shiny::tags$ol(class = "acceptance",
    lapply(ac, function(a) shiny::tags$li(
      shiny::span(class = "gwt", "Given "), a$given, shiny::span(class = "gwt", " when "), a$when,
      shiny::span(class = "gwt", " then "), a$then)))
}

words_view <- function(r) {
  w <- chr(r$employee_words)
  shiny::div(class = "their-words",
    shiny::div(class = "label", "In their words"),
    lapply(w, function(x) shiny::div(class = if (startsWith(x, "No direct source")) "word word-none" else "word", x)),
    if (nzchar(r$paraphrase %||% "")) shiny::div(class = "word word-paraphrase", "Paraphrase, not their exact words: ", r$paraphrase))
}

requirement_card <- function(r) {
  shiny::div(class = paste("req-card", paste0("req-", r$origin)), `data-req` = r$id,
    shiny::div(class = "req-top",
      shiny::span(class = "req-id", r$id), origin_chip(r$origin), priority_chip(r$priority), decision_chip(r$decision),
      if (nzchar(r$solution_ref %||% "")) chip(paste("Need behind", r$solution_ref), "plain"),
      if (length(r$gap_refs)) chip(paste("Closes", paste(r$gap_refs, collapse = ", ")), "plain")),
    shiny::div(class = "req-statement", r$statement),
    if (nzchar(r$scenario %||% "")) shiny::div(class = "req-when", "When: ", r$scenario),
    acceptance_list(r),
    words_view(r),
    if (identical(r$origin, "proposed")) shiny::div(class = "rationale", shiny::tags$b("Why the drafter proposes it. "), r$rationale %||% ""),
    if (length(r$flags)) shiny::div(class = "flag", shiny::tags$b("Check. "), paste(r$flags, collapse = " "))
  )
}

requirements_view <- function(reqs) {
  if (!length(reqs)) return(empty_state("No requirements yet."))
  types <- unique(vapply(reqs, `[[`, "", "type"))
  shiny::tagList(lapply(types, function(t) {
    rs <- Filter(function(r) identical(r$type, t), reqs)
    shiny::div(class = "req-group", shiny::h3(class = "group-title", t, shiny::span(class = "count", length(rs))),
               lapply(rs, requirement_card))
  }))
}

empty_state <- function(text) shiny::div(class = "empty", text)

stat_tile <- function(n, label, kind = "plain") shiny::div(class = paste("stat", paste0("stat-", kind)), shiny::div(class = "n", n), shiny::div(class = "l", label))

overview_stats <- function(d) {
  n <- origin_counts(d$requirements)
  shiny::div(class = "stats",
    stat_tile(length(d$requirements), "requirements"),
    stat_tile(n[["explicit"]], "explicit", "explicit"), stat_tile(n[["derived"]], "derived", "derived"),
    stat_tile(n[["proposed"]], "proposed", "proposed"),
    stat_tile(length(d$gaps), "gaps"), stat_tile(length(d$open_issues), "decisions to make"))
}

actions_view <- function(rec) {
  a <- action_summary(rec)
  if (!length(a)) return(NULL)
  shiny::div(class = "next-card",
    shiny::div(class = "label", "What happens next"),
    lapply(names(a), function(o) shiny::div(class = "next-row", shiny::span(class = "who", o),
                                            shiny::span(class = "what", paste0(paste(a[[o]], collapse = ". "), ".")))))
}

classification_view <- function(cl) {
  docs <- cl$documents
  doc_group <- function(status) {
    d <- docs[docs$status == status, , drop = FALSE]
    if (!nrow(d)) return(NULL)
    shiny::div(class = "doc-group", shiny::div(class = "label", status),
               shiny::tags$ul(lapply(seq_len(nrow(d)), function(i) shiny::tags$li(d$document[i]))))
  }
  shiny::div(class = "class-grid",
    shiny::div(class = "panel",
      shiny::div(class = "class-headline", level_chip(cl$project_level, cl$level_label), priority_chip(cl$priority)),
      shiny::tags$dl(class = "kv",
        shiny::tags$dt("Why this priority"), shiny::tags$dd(paste(cl$priority_reasons, collapse = " ")),
        shiny::tags$dt("Typical duration"), shiny::tags$dd(cl$typical_duration),
        shiny::tags$dt("Who decides changes"), shiny::tags$dd(cl$change_authority),
        shiny::tags$dt("Approvals needed"), shiny::tags$dd(paste(cl$approvals, collapse = ", "))),
      shiny::p(class = "fine", cl$rule_text)),
    shiny::div(class = "panel",
      shiny::tags$table(class = "table dim-table",
        shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Dimension"), shiny::tags$th("Level"), shiny::tags$th("Set by"))),
        shiny::tags$tbody(lapply(cl$dimensions, function(d) shiny::tags$tr(
          class = if (d$level == cl$project_level) "deciding" else NULL,
          shiny::tags$td(d$label), shiny::tags$td(d$level), shiny::tags$td(paste(d$reasons, collapse = "; ")))))),
      shiny::div(class = "doc-groups", doc_group("Required"), doc_group("Recommended"), doc_group("Optional")))
  )
}

with_q <- function(text, questions) shiny::tagList(text, if (length(questions)) shiny::span(class = "qref", paste(questions, collapse = ", ")))

today_view <- function(cs) {
  sec <- function(title, items) if (length(items)) shiny::div(class = "state-sec", shiny::div(class = "label", title), items)
  shiny::div(class = "state-col",
    eyebrow("Today"), shiny::h3("How the work runs now"), shiny::p(class = "fine", "From the 20 answers only."),
    if (nzchar(cs$summary %||% "")) shiny::p(class = "state-summary", cs$summary),
    if (length(cs$steps)) sec("The process", shiny::tags$ol(lapply(cs$steps, function(s) {
      extra <- c(s$who, s$system)
      extra <- extra[nzchar(extra)]
      shiny::tags$li(s$step, if (length(extra)) shiny::span(class = "fine", paste0(" \u00b7 ", paste(extra, collapse = ", "))))
    }))),
    if (length(cs$business_rules)) sec("Business rules", shiny::tags$ul(lapply(cs$business_rules, function(x) shiny::tags$li(with_q(x$rule, x$questions))))),
    if (length(cs$exceptions)) sec("Exceptions", shiny::tags$ul(lapply(cs$exceptions, function(x) shiny::tags$li(with_q(x$exception, x$questions))))),
    if (length(cs$constraints)) sec("Constraints", shiny::tags$ul(lapply(cs$constraints, function(x) shiny::tags$li(shiny::span(class = "kind", tools::toTitleCase(x$kind)), with_q(x$constraint, x$questions))))),
    if (length(cs$facts)) sec("Volume and effort", shiny::tags$ul(lapply(cs$facts, function(x) shiny::tags$li(with_q(x$fact, x$questions)))))
  )
}

wish_view <- function(ds) {
  item <- function(text, x) shiny::tags$li(text, if (nzchar(x$quote %||% "")) shiny::div(class = "inline-quote",
    paste0("\u201c", x$quote, "\u201d"), if (!isTRUE(x$verbatim)) shiny::span(class = "fine", " (paraphrase)")))
  sec <- function(title, items) if (length(items)) shiny::div(class = "state-sec", shiny::div(class = "label", title), items)
  shiny::div(class = "state-col",
    eyebrow("The wish"), shiny::h3("What should change"), shiny::p(class = "fine", "From the employee's own words only."),
    if (nzchar(ds$summary %||% "")) shiny::p(class = "state-summary", ds$summary),
    if (length(ds$pain_points)) sec("What gets in the way", shiny::tags$ul(lapply(ds$pain_points, function(x) item(x$pain, x)))),
    if (length(ds$desired_capabilities)) sec("What they want to be able to do", shiny::tags$ul(lapply(ds$desired_capabilities, function(x) item(x$capability, x)))),
    if (length(ds$expected_improvements)) sec("What would get better", shiny::tags$ul(lapply(ds$expected_improvements, function(x) item(x$improvement, x))))
  )
}

solutions_view <- function(ds) {
  sols <- ds$stated_solutions
  if (!length(sols)) return(NULL)
  shiny::div(class = "solutions",
    shiny::h3("Suggested solutions, and the needs underneath"),
    shiny::p(class = "fine", "A suggestion is not a requirement. The needs under it are what the requirements address."),
    lapply(sols, function(s) shiny::div(class = "solution", `data-solution` = s$id,
      shiny::div(class = "sol-said", shiny::span(class = "req-id", s$id), shiny::span(class = "sol-quote", paste0("\u201c", s$quote %||% s$solution, "\u201d"))),
      shiny::div(class = "sol-arrow", "\u2193"),
      shiny::tags$ul(class = "needs", lapply(s$underlying_needs, shiny::tags$li)))))
}

gaps_view <- function(rec) {
  gaps <- rec$draft$gaps
  if (!length(gaps)) return(NULL)
  shiny::div(class = "gaps",
    shiny::h3("Gaps"),
    shiny::tags$table(class = "table gap-table",
      shiny::tags$thead(shiny::tags$tr(shiny::tags$th(""), shiny::tags$th("Today"), shiny::tags$th("Wanted"), shiny::tags$th("What has to change"), shiny::tags$th("Closed by"))),
      shiny::tags$tbody(lapply(gaps, function(g) shiny::tags$tr(
        shiny::tags$td(shiny::span(class = "req-id", g$id), shiny::div(class = "fine", g$area)),
        shiny::tags$td(g$today), shiny::tags$td(g$desired), shiny::tags$td(g$gap),
        shiny::tags$td(closed_by(rec, g$id)))))))
}

use_cases_view <- function(ucs) {
  if (!length(ucs)) return(empty_state("No use cases yet."))
  shiny::div(class = "use-cases", lapply(ucs, function(u) shiny::div(class = "panel use-case",
    shiny::div(class = "uc-head", shiny::span(class = "req-id", u$id), shiny::h3(u$title)),
    shiny::tags$dl(class = "kv", shiny::tags$dt("Actor"), shiny::tags$dd(u$actor), shiny::tags$dt("Starts when"), shiny::tags$dd(u$trigger)),
    shiny::div(class = "label", "Main flow"), shiny::tags$ol(lapply(u$main_flow, shiny::tags$li)),
    lapply(u$alternate_flows, function(a) shiny::div(class = "alt-flow",
      shiny::div(class = "label", "Alternate flow"), shiny::div(class = "alt-cond", a$condition), shiny::tags$ol(lapply(a$steps, shiny::tags$li)))),
    if (length(u$requirement_refs)) shiny::div(class = "fine", "Exercises ", paste(u$requirement_refs, collapse = ", "))
  )))
}

decisions_view <- function(rec) {
  items <- c(rec$draft$open_issues %||% list(),
             lapply(rec$classification$issues %||% list(), function(o) c(o, list(kind = "missing evidence", blocks = character(0)))))
  shiny::tagList(
    if (!length(items)) empty_state("Nothing to decide.") else shiny::tags$ol(class = "decisions", lapply(items, function(o) shiny::tags$li(
      shiny::div(class = "dq", o$question),
      shiny::div(class = "dmeta", chip(unname(KIND_LABEL[o$kind %||% "decision"]), paste0("kind-", gsub(" ", "-", o$kind %||% "decision"))),
                 shiny::span(class = "who", o$owner %||% "Business owner"),
                 if (length(o$blocks)) shiny::span(class = "fine", "Waiting on it: ", paste(o$blocks, collapse = ", "))),
      if (nzchar(o$why %||% "")) shiny::div(class = "fine", o$why)))),
    if (length(rec$draft$assumptions)) shiny::div(class = "state-sec", shiny::div(class = "label", "Assumptions to check"),
                                                  shiny::tags$ul(lapply(rec$draft$assumptions, shiny::tags$li)))
  )
}

narrative_view <- function(rec) {
  shiny::div(class = "words-page",
    shiny::p(class = "fine", "Kept exactly as written, for good. Every requirement traces back to these words or to the answers."),
    shiny::div(class = "label", "The problem"), quote_block(rec$narrative$problem, class = "big"),
    shiny::div(class = "label", "If they had a genie"), quote_block(rec$narrative$wishlist, class = "big"),
    shiny::p(class = "fingerprint", if (narrative_intact(rec)) "\u2713 Unchanged since submission. " else "\u26a0 Changed since submission. ",
             shiny::span(class = "mono", rec$narrative$sha256 %||% "")))
}

answers_view <- function(rec, org) {
  tab <- answers_sheet(rec, org)
  shiny::tags$table(class = "table answers-table",
    shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Question"), shiny::tags$th("Answer"), shiny::tags$th("Used by"))),
    shiny::tags$tbody(lapply(seq_len(nrow(tab)), function(i) shiny::tags$tr(
      shiny::tags$td(tab$Question[i]), shiny::tags$td(tab$Answer[i]), shiny::tags$td(class = "fine", tab$`Used By`[i])))))
}

stage_view <- function(progress, model_ready) {
  current <- as.integer(progress$stage %||% 0)
  shiny::div(class = "stages",
    lapply(seq_along(STAGE_LABELS), function(i) {
      state <- if (i < current) "done" else if (i == current) "now" else "todo"
      shiny::div(class = paste("stage", paste0("stage-", state)),
        shiny::span(class = "dot", if (state == "done") "\u2713" else i), shiny::span(class = "stage-label", STAGE_LABELS[i]))
    }),
    shiny::p(class = "fine", if (model_ready) "The local model works through four small steps. It usually takes a few minutes, and you can leave this page."
                             else "Fixed rules are drafting. This takes a few seconds."))
}

plan_view <- function(r, org, ns, writing = FALSE) {
  if (!identical(r$status, "approved")) {
    return(empty_state("The plan for a coding agent is written once the business owner approves the package. It uses only the approved requirements."))
  }
  if (is.null(r$plan)) {
    return(shiny::div(class = "stages plan-writing",
      shiny::div(class = "stage stage-now", shiny::span(class = "dot", "5"),
                 shiny::span(class = "stage-label", if (writing) "Writing the plan for a coding agent\u2026" else "The plan is queued.")),
      shiny::p(class = "fine", "The local model orders the approved requirements into tasks. Code adds the tests, the ground rules and what is out of scope.")))
  }
  p <- r$plan
  shiny::tagList(
    shiny::div(class = "plan-head",
      shiny::div(
        shiny::h3(class = "group-title", "Plan for a coding agent"),
        shiny::p(class = "fine", sprintf("Written by %s on %s, from the %d approved requirements. Hand the file to a coding agent such as Claude Code as its brief.",
                                         plan_drafted_by(p), substr(p$at, 1, 10), length(plan_inputs(r)$confirmed)))),
      shiny::div(class = "plan-actions",
        shiny::downloadButton(ns("dl_plan"), "Download plan \u00b7 Markdown", class = "btn-primary btn-pill", icon = NULL),
        shiny::actionButton(ns("replan"), "Write it again", class = "btn-quiet"))),
    if (length(p$notes)) notice(type = "info", shiny::tags$b("What the checks changed. "), paste(p$notes, collapse = " ")),
    if (nzchar(p$error %||% "")) notice(type = "warning", "The model failed, so fixed rules wrote this plan: ", p$error),
    shiny::div(class = "plan-doc", shiny::HTML(commonmark::markdown_html(plan_markdown(r, org), extensions = TRUE))))
}
