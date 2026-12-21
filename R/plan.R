# The plan for a coding agent.
#
# Written only after the business owner approves the package, from the
# approved requirements alone. The local model orders the work into tasks and
# says what to find out first; code fills in everything that must be exact:
# requirement IDs, the tests (the acceptance criteria, word for word), the
# ground rules, what is out of scope and which decisions block which task.
# If the model fails, fixed rules write the plan.
#
# Code also searches the organization's policy libraries (R/policies.R) for
# passages that bear on the approved requirements. The model is shown them,
# so its steps can follow them. Code, not the model, puts each passage under
# the task that completes the requirement it was found for: a 9B model asked
# to choose cited every passage for every task.

PLAN_LABEL <- "Writing the plan for a coding agent"
PLAN_TYPE_ORDER <- c("Decision logic", "Nonfunctional", "Functional", "Stakeholder", "Business", "Transition")

plan_inputs <- function(rec) {
  d <- rec$draft
  reqs <- d$requirements %||% list()
  dec <- vapply(reqs, function(r) r$decision %||% "pending", "")
  decisions <- lapply(seq_along(d$open_issues %||% list()), function(k) c(list(n = k), d$open_issues[[k]]))
  list(confirmed = reqs[dec == "confirmed"], rejected = reqs[dec == "rejected"], decisions = decisions)
}

ac_line <- function(a) sprintf("Given %s, when %s, then %s.", a$given, a$when, sub("[.]$", "", a$then))

# --- the model --------------------------------------------------------------

stage_plan_model <- function(rec, org, cfg, pol = list(passages = list())) {
  inp <- plan_inputs(rec)
  pids <- vapply(pol$passages, `[[`, "", "id")
  ids <- vapply(inp$confirmed, `[[`, "", "id")
  if (!length(ids)) stop("No approved requirements to plan.")
  n_dec <- length(inp$decisions)
  schema <- s_obj(
    summary = s_str("Two or three sentences for an engineer: what changes, for whom, and why."),
    discovery = s_arr(s_str("Something the agent finds out by reading the existing systems, code or data before changing them."),
                      "2 to 5 things to find out first. Not questions for people: those are the open decisions."),
    tasks = s_arr(s_obj(
      title = s_str("A short imperative title."),
      goal = s_str("What is true when this task is done, in one sentence."),
      requirements = s_arr(s_enum(ids), "The approved requirements this task completes. Each requirement goes under the one task that completes it."),
      depends_on = s_arr(s_int(), "Numbers (1, 2, ...) of earlier tasks that must be done first."),
      steps = s_arr(s_str("One concrete engineering step."), "2 to 6 steps."),
      blocked_by = s_arr(s_int(), "Numbers of the open decisions that must be settled before this task starts.")
    ), "3 to 8 tasks, in the order to do them. Every approved requirement is in at least one task."),
    risks = s_arr(s_obj(risk = s_str("What could go wrong, specific to this change."), mitigation = s_str("What the agent does about it.")),
                  "The real risks, at most five.")
  )
  system <- paste(SYSTEM_BASE,
    "Your task: write the implementation plan a coding agent will follow. The agent can read and change code,",
    "but knows nothing about this request beyond what you give it.",
    "Use only the approved requirements; never add a feature they don't ask for.",
    "Don't name programming languages, frameworks, files or products the inputs don't name. Say what to find or change instead,",
    "for example 'find where assignments are recorded in the authorization system'.",
    "Order the tasks so each can be built and tested on its own, foundations first: rules and data access before the screens that use them.",
    "Each step is something an engineer does, not a restatement of the requirement.",
    "Questions for people are already listed as open decisions; don't repeat them as steps or as things to find out.",
    if (n_dec) "A task that can't be finished until an open decision is settled lists that decision in blocked_by.",
    if (length(pids)) paste("POLICY PASSAGES are rules found for some of the requirements; code adds them to the plan.",
      "Where one changes how a task is built (a deadline, a record to keep, who may act), add a step for it."))
  reqs <- vapply(inp$confirmed, function(r) sprintf("%s [%s, %s] %s\n   Acceptance: %s", r$id, r$type, r$priority, r$statement,
                                                     paste(vapply(r$acceptance, ac_line, ""), collapse = " ")), "")
  ucs <- vapply(rec$draft$use_cases %||% list(), function(u) {
    alts <- vapply(u$alternate_flows, function(a) paste0("If ", a$condition, ": ", paste(a$steps, collapse = "; ")), "")
    sprintf("%s %s (actor: %s). Main flow: %s.%s", u$id, u$title, u$actor, paste(u$main_flow, collapse = "; "),
            if (length(alts)) paste0(" Alternate flows: ", paste(alts, collapse = " | ")) else "")
  }, "")
  decs <- vapply(inp$decisions, function(x) sprintf("%d. %s (decides: %s; waiting on it: %s)", x$n, x$question, x$owner,
                                                     if (length(x$blocks)) paste(x$blocks, collapse = ", ") else "nothing"), "")
  cs <- rec$draft$current_state
  prompt <- paste0(
    "APPROVED REQUIREMENTS\n", paste(reqs, collapse = "\n"),
    "\n\nHOW THE WORK RUNS TODAY\n", to_json(cs[c("steps", "business_rules", "exceptions", "constraints", "systems")]),
    "\n\nUSE CASES\n", if (length(ucs)) paste(ucs, collapse = "\n") else "(none)",
    "\n\nOPEN DECISIONS\n", if (n_dec) paste(decs, collapse = "\n") else "(none)",
    if (length(pids)) paste0("\n\nPOLICY PASSAGES\n", paste(vapply(pol$passages, function(x)
      sprintf("%s [%s: %s] found for %s: %s", x$id, x$label, policy_cite(x), paste(x$requirements, collapse = ", "),
              policy_excerpt(x$text, 90)), ""), collapse = "\n")))
  llm_structured(cfg, system, prompt, schema, "plan", max_tokens = 5000)
}

# --- fixed rules ------------------------------------------------------------

plan_rules <- function(rec, org, pol = list(passages = list())) {
  inp <- plan_inputs(rec)
  cs <- rec$draft$current_state
  types <- unique(c(intersect(PLAN_TYPE_ORDER, vapply(inp$confirmed, `[[`, "", "type")), vapply(inp$confirmed, `[[`, "", "type")))
  where <- if (length(cs$systems)) paste(cs$systems, collapse = ", ") else "the systems involved"
  titles <- c("Decision logic" = "Put the business rules in place", "Nonfunctional" = "Protect the data and meet the rules that apply",
              "Functional" = "Change how the work is done", "Stakeholder" = "Give each role what it needs",
              "Business" = "Measure the result", "Transition" = "Prepare for go-live")
  tasks <- lapply(types, function(t) {
    rs <- Filter(function(r) identical(r$type, t), inp$confirmed)
    list(title = titles[[t]] %||% paste("Meet the", tolower(t), "requirements"),
         goal = sprintf("The %s requirements below are met and their checks pass.", tolower(t)),
         requirements = vapply(rs, `[[`, "", "id"), depends_on = integer(0),
         steps = c(vapply(rs, function(r) sprintf("Make the change for %s: %s", r$id, r$statement), ""),
                   "Write the checks under Done when as automated tests, named after the requirement IDs."),
         blocked_by = integer(0))
  })
  discovery <- c(
    vapply(head(cs$steps, 4), function(s) sprintf("How does this step work today, and where is it recorded? \u201c%s\u201d", s$step), ""),
    if (length(cs$systems)) sprintf("Find which of these systems can be changed, and who owns each: %s.", where))
  risks <- list()
  kinds <- vapply(cs$constraints, `[[`, "", "kind")
  if ("privacy" %in% kinds) risks[[length(risks) + 1]] <- list(risk = "Member information could end up in test data, logs or screenshots.",
    mitigation = "Use synthetic data everywhere, and keep member details out of logs.")
  if ("regulatory" %in% kinds) risks[[length(risks) + 1]] <- list(risk = "The change could break a rule an auditor checks.",
    mitigation = "Keep the business rules testable and get Compliance's review before go-live.")
  if (length(cs$exceptions)) risks[[length(risks) + 1]] <- list(risk = "The exceptions described today could be missed.",
    mitigation = "Write a test for each alternate flow in the use cases.")
  list(summary = "", discovery = discovery, tasks = tasks, risks = risks)
}

# --- checks -----------------------------------------------------------------

# The passages found for any of these requirements.
policies_of <- function(pol, req_ids) {
  ids <- vapply(Filter(function(x) length(intersect(x$requirements, req_ids)) > 0, pol$passages %||% list()), `[[`, "", "id")
  unname(ids)
}

finish_plan <- function(raw, rec, pol = list(passages = list())) {
  inp <- plan_inputs(rec)
  pids <- vapply(pol$passages %||% list(), `[[`, "", "id")
  ids <- vapply(inp$confirmed, `[[`, "", "id")
  by_id <- stats::setNames(inp$confirmed, ids)
  notes <- character(0)
  tasks <- Filter(function(t) nzchar(t$title), lapply(items(raw$tasks), function(t) list(
    title = s1(t$title), goal = s1(t$goal), requirements = intersect(chr(t$requirements), ids),
    depends_on = suppressWarnings(as.integer(chr(t$depends_on))), steps = s1v(t$steps),
    blocked_by = suppressWarnings(as.integer(chr(t$blocked_by))))))
  # Every approved requirement is in a task.
  missing <- setdiff(ids, unlist(lapply(tasks, `[[`, "requirements")))
  if (length(missing)) {
    notes <- c(notes, sprintf("The plan left out %s; code added a task for them.", paste(missing, collapse = ", ")))
    tasks[[length(tasks) + 1]] <- list(title = "Meet the remaining requirements", goal = "The requirements below are met and their checks pass.",
      requirements = missing, depends_on = integer(0),
      steps = c(vapply(by_id[missing], function(r) sprintf("Make the change for %s: %s", r$id, r$statement), ""),
                "Write the checks under Done when as automated tests, named after the requirement IDs."),
      blocked_by = integer(0))
  }
  n_dec <- length(inp$decisions)
  # A requirement's checks go under the last task that lists it: that task
  # completes it, and earlier ones only prepare it.
  last_task <- vapply(ids, function(id) max(c(0L, which(vapply(tasks, function(t) id %in% t$requirements, logical(1))))), 0L)
  shared <- sum(vapply(ids, function(id) sum(vapply(tasks, function(t) id %in% t$requirements, logical(1))) > 1, logical(1)))
  if (shared) notes <- c(notes, sprintf("%d requirement(s) were in more than one task; their checks are under the last one.", shared))
  for (k in seq_along(tasks)) {
    t <- tasks[[k]]
    t$n <- k
    t$depends_on <- sort(unique(t$depends_on[!is.na(t$depends_on) & t$depends_on >= 1 & t$depends_on < k]))
    t$prepares <- t$requirements[last_task[t$requirements] != k]
    t$requirements <- t$requirements[last_task[t$requirements] == k]
    # Blocked by the decisions that block its requirements. A decision the
    # model named counts only if it is linked to no requirement at all.
    mine <- c(t$requirements, t$prepares)
    by_reqs <- which(vapply(inp$decisions, function(x) length(intersect(x$blocks, mine)) > 0, logical(1)))
    unlinked <- which(vapply(inp$decisions, function(x) !length(x$blocks), logical(1)))
    t$blocked_by <- sort(unique(c(by_reqs, intersect(t$blocked_by, unlinked))))
    t$policies <- policies_of(pol, t$requirements)   # under the task that completes the requirement
    t$done_when <- unlist(lapply(by_id[t$requirements], function(r) vapply(r$acceptance, function(a) paste0(r$id, ": ", ac_line(a)), "")), use.names = FALSE)
    tasks[[k]] <- t
  }
  # Things to find out are about the systems; questions for people are decisions.
  disc <- s1v(raw$discovery)
  asks <- grepl("^(ask|confirm with|check with|get) ", disc, ignore.case = TRUE) |
    vapply(disc, function(x) any(vapply(inp$decisions, function(d) repeats_text(x, d$question), logical(1))), logical(1))
  if (any(asks)) notes <- c(notes, sprintf("Dropped %d thing(s) to find out that were questions for people; they are under Open decisions.", sum(asks)))
  list(summary = s1(raw$summary), discovery = disc[!asks], tasks = tasks,
       risks = Filter(function(x) nzchar(x$risk), lapply(items(raw$risks), function(x) list(risk = s1(x$risk), mitigation = s1(x$mitigation)))),
       notes = notes)
}

run_plan <- function(rec, org, cfg, progress = function(stage, label) invisible()) {
  if (!identical(rec$status, "approved")) stop("The plan is written only for an approved package.")
  progress(5, PLAN_LABEL)
  t0 <- Sys.time()
  err <- ""
  by <- "rules"
  raw <- NULL
  stats <- list()
  inp <- plan_inputs(rec)
  context <- paste(answer_string(rec$answers, org, "current_process"), rec$narrative$problem, rec$narrative$wishlist)
  pol <- tryCatch(policies_for(cfg, inp$confirmed, context), error = function(e) list(passages = list(), sources = list(), error = conditionMessage(e)))
  if (isTRUE(cfg$llm_enabled)) {
    res <- tryCatch(stage_plan_model(rec, org, cfg, pol), error = function(e) e)
    if (inherits(res, "error")) err <- conditionMessage(res) else { raw <- res$value; by <- "model"; stats <- res$stats }
  }
  if (is.null(raw)) raw <- plan_rules(rec, org, pol)
  plan <- finish_plan(raw, rec, pol)
  plan$policies <- pol$passages
  plan$policy_sources <- pol$sources
  if (nzchar(pol$error %||% "")) plan$notes <- c(plan$notes, paste("The policy search failed:", pol$error))
  if (nzchar(stats$retry_reason %||% "")) plan$notes <- c(sprintf("%s; the second try worked.", stats$retry_reason), plan$notes)
  if (!nzchar(plan$summary)) plan$summary <- rec$draft$summary %||% ""
  plan$generated_by <- by
  plan$model <- if (by == "model") cfg$llm_model else ""
  plan$seconds <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")))
  plan$output_tokens <- stats$output_tokens %||% NA
  plan$error <- err
  plan$at <- now_stamp()
  plan$for_approval <- rec$approval$at %||% ""
  plan
}

plan_drafted_by <- function(plan) {
  if (identical(plan$generated_by, "model")) sprintf("the local model (%s) in %d seconds", plan$model, plan$seconds)
  else if (nzchar(plan$error %||% "")) "fixed rules, because the model failed"
  else "fixed rules (the model was not used)"
}

# --- the Markdown the agent reads -------------------------------------------

plan_markdown <- function(rec, org, plan = rec$plan) {
  inp <- plan_inputs(rec)
  d <- rec$draft
  cs <- d$current_state
  kinds <- vapply(cs$constraints %||% list(), `[[`, "", "kind")
  li <- function(x) if (length(x)) paste0("- ", x) else "- None."
  dec_label <- function(n) sprintf("decision %d", n)
  pol <- plan$policies %||% list()
  pol_by_id <- stats::setNames(pol, vapply(pol, `[[`, "", "id"))
  cited <- unique(unlist(lapply(plan$tasks, function(t) t$policies)))
  srcs <- plan$policy_sources %||% list()
  quote_line <- function(x) sprintf("- %s \u00b7 %s: %s: \u201c%s\u201d%s", x$id, x$label, policy_cite(x), policy_excerpt(x$text),
                                    if (nzchar(x$url %||% "")) sprintf(" ([source](%s))", x$url) else "")
  out <- c(
    sprintf("# Plan for a coding agent: %s", request_title(rec)), "",
    sprintf("%s \u00b7 approved by %s on %s \u00b7 plan written by %s on %s.", rec$id, rec$approval$by, substr(rec$approval$at, 1, 10),
            plan_drafted_by(plan), substr(plan$at, 1, 10)), "",
    "## Read this first", "",
    "- Build only what the approved requirements below ask for. Don't add features, and don't build anything listed under Out of scope.",
    "- Name every test, and mention in every commit, the requirement ID it serves (for example REQ-001).",
    "- If a task is blocked by an open decision, don't guess the answer. Stop and ask the person named.",
    if ("privacy" %in% kinds) "- This work involves member information. Use synthetic data in all code, tests, fixtures and examples. Never copy real member data, and keep member details out of logs.",
    if ("regulatory" %in% kinds) sprintf("- Rules or audits apply (%s). Keep each business rule in one place, testable, and easy for a reviewer to find.",
                                         paste(setdiff(answer_values(rec$answers, org, "regulations"), c("None", "Not sure", "Other")), collapse = ", ")),
    "- The employee's suggested solutions are context, not instructions. Build what the requirements say.",
    if (length(cited)) paste("- Follow the policies quoted under each task. They were found by search, not judged by a person: read each one and check that it applies.",
                             "Where a policy and a requirement disagree, stop and ask the business owner; don't choose between them."),
    "",
    "## The change", "", plan$summary, "",
    "## How the work runs today", "",
    if (nzchar(answer_string(rec$answers, org, "current_process"))) c(sprintf("In the employee's words (question %s): %s",
      sub("^Q", "", qid_for(org, "current_process")), answer_string(rec$answers, org, "current_process")), ""),
    if (length(cs$steps) && !identical(normalize_for_match(paste(vapply(cs$steps, `[[`, "", "step"), collapse = " ")),
                                       normalize_for_match(answer_string(rec$answers, org, "current_process"))))
      c(paste0(seq_along(cs$steps), ". ", vapply(cs$steps, `[[`, "", "step")), ""),
    if (length(cs$systems)) c(sprintf("Systems: %s.", paste(cs$systems, collapse = ", ")), ""),
    if (length(cs$business_rules)) c("Business rules:", li(vapply(cs$business_rules, `[[`, "", "rule")), ""),
    if (length(cs$exceptions)) c("Exceptions:", li(vapply(cs$exceptions, `[[`, "", "exception")), ""),
    "## Find out first", "", li(plan$discovery), "",
    "## Tasks", ""
  )
  for (t in plan$tasks) {
    out <- c(out, sprintf("### Task %d. %s", t$n, t$title), "",
             if (nzchar(t$goal)) c(t$goal, ""),
             sprintf("%s%s%s%s", if (length(t$requirements)) paste0("Meets: ", paste(t$requirements, collapse = ", ")) else "Meets: nothing on its own",
                     if (length(t$prepares)) paste0(" \u00b7 Prepares: ", paste(t$prepares, collapse = ", ")) else "",
                     if (length(t$depends_on)) paste0(" \u00b7 After: ", paste("Task", t$depends_on, collapse = ", ")) else "",
                     if (length(t$blocked_by)) paste0(" \u00b7 Blocked by: ", paste(dec_label(t$blocked_by), collapse = ", ")) else ""), "",
             paste0(seq_along(t$steps), ". ", t$steps), "",
             if (length(t$policies)) c("Policies found for its requirements (check that each applies):", "",
                                       vapply(pol_by_id[t$policies], quote_line, ""), ""),
             if (length(t$done_when)) c("Done when:", "", paste0("- [ ] ", t$done_when), "")
             else c("Done when the later tasks that complete its requirements pass their checks.", ""))
  }
  ucs <- d$use_cases %||% list()
  if (length(ucs)) {
    out <- c(out, "## Scenarios to test end to end", "")
    for (u in ucs) {
      refs <- intersect(u$requirement_refs, vapply(inp$confirmed, `[[`, "", "id"))
      out <- c(out, sprintf("### %s %s", u$id, u$title), "",
               sprintf("Actor: %s. Trigger: %s.%s", u$actor, sub("[.]$", "", u$trigger),
                       if (length(refs)) paste0(" Covers: ", paste(refs, collapse = ", "), ".") else ""), "",
               paste0(seq_along(u$main_flow), ". ", u$main_flow), "")
      for (a in u$alternate_flows) out <- c(out, sprintf("Alternate flow: %s", sub("[.]$", "", a$condition)), "", paste0("- ", a$steps), "")
    }
  }
  out <- c(out, "## Approved requirements", "",
           "| ID | Type | Priority | Requirement |", "|---|---|---|---|",
           vapply(inp$confirmed, function(r) sprintf("| %s | %s | %s | %s |", r$id, r$type, r$priority, gsub("\\|", "/", r$statement)), ""), "",
           "## Out of scope", "",
           if (length(inp$rejected)) vapply(inp$rejected, function(r) sprintf("- %s, rejected by the business owner: %s%s", r$id, r$statement,
                                                                               if (nzchar(r$review_note %||% "")) paste0(" (", r$review_note, ")") else ""), ""),
           vapply(d$desired_state$stated_solutions %||% list(), function(s) sprintf("- Building the employee's suggestion %s (\u201c%s\u201d) as described. It is context: the requirements say what it is for.", s$id, s$quote), ""),
           if (!length(inp$rejected) && !length(d$desired_state$stated_solutions)) "- Anything not in the approved requirements.", "",
           policies_checked_md(srcs, pol, cited, quote_line),
           "## Open decisions", "",
           if (length(inp$decisions)) vapply(inp$decisions, function(x) sprintf("%d. %s Decides: %s.%s", x$n, x$question, x$owner,
                                                                                 if (length(x$blocks)) paste0(" Waiting on it: ", paste(x$blocks, collapse = ", "), ".") else ""), "")
           else "None.", "",
           "## Risks", "",
           if (length(plan$risks)) vapply(plan$risks, function(x) sprintf("- %s %s", x$risk, x$mitigation), "") else "- None named.", "",
           "## Definition of done", "",
           "- Every check under every task's Done when passes as an automated test.",
           "- Every approved requirement has at least one passing test named after its ID.",
           if (length(ucs)) "- Each scenario above, including every alternate flow, has been run end to end.",
           if ("privacy" %in% kinds) "- No real member data appears in code, tests, fixtures or logs.",
           if ("regulatory" %in% kinds) "- Compliance has the change to review before go-live.",
           if (length(cited)) "- Each task does what the policies quoted under it require, and a reviewer can see where.",
           "- The business owner has seen it working.")
  paste(c(out, ""), collapse = "\n")
}

# Which libraries were searched, which weren't, and what was found but not
# cited: what the agent and the reviewer need to know about the policy check.
policies_checked_md <- function(srcs, pol, cited, quote_line) {
  if (!length(srcs)) return(character(0))
  lines <- vapply(srcs, function(x) {
    if (!isTRUE(x$ready)) sprintf("- %s: not checked. No library is set up for it on this server.", x$label)
    else if (nzchar(x$error %||% "")) sprintf("- %s: not checked. The search failed: %s", x$label, x$error)
    else {
      ns <- as.integer(x$no_status %||% 0L)
      sprintf("- %s: %d %sdocuments searched%s, by %s; index built %s.%s", x$label, x$documents,
              if (ns >= x$documents) "" else "current ",
              if (x$skipped) sprintf(" (%d superseded or retired %s left out)", x$skipped, if (x$skipped == 1) "one" else "ones") else "",
              x$method %||% "keywords", substr(x$built, 1, 10),
              if (ns >= x$documents) " None has a status, so retired ones may be among them."
              else if (ns > 0) sprintf(" %d have no status, so may be retired.", ns) else "")
    }
  }, "")
  rest <- Filter(function(x) !x$id %in% cited, pol)
  c("## Policies checked", "",
    "Code searched these libraries for passages on each approved requirement. A library that wasn't checked may still have rules that apply.", "",
    lines, "",
    if (length(rest)) c("Found but not cited for any task. Check whether they apply:", "", vapply(rest, quote_line, ""), ""))
}
