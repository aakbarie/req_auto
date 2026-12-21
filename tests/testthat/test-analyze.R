test_that("fixed rules draft a complete, traceable package", {
  rec <- drafted(persona_um_nurse)
  d <- rec$draft
  expect_identical(d$generated_by, "rules")
  expect_true(all(origin_counts(d$requirements) > 0))
  expect_length(d$check_log, 0)
  expect_length(d$stages, 4)
  # The suggestion is recorded as a suggestion, and a requirement points at it.
  expect_identical(d$desired_state$stated_solutions[[1]]$id, "SOL-1")
  expect_match(d$desired_state$stated_solutions[[1]]$quote, "automatically assign")
  expect_true(any(vapply(d$requirements, function(r) identical(r$solution_ref, "SOL-1"), logical(1))))
  # Every quote is verbatim in the field it names, and every requirement carries the fingerprint.
  for (r in d$requirements) {
    if (nzchar(r$source_quote)) expect_true(quote_in_text(r$source_quote, rec$narrative[[r$quote_from]]))
    expect_identical(r$narrative_sha256, rec$narrative$sha256)
    expect_gt(length(r$employee_words), 0)
  }
  # Exceptions become alternate flows.
  expect_length(d$use_cases[[1]]$alternate_flows, length(d$current_state$exceptions))
})
test_that("facts in the multiple-choice answers come from code, not the model", {
  rec <- drafted(persona_um_nurse)
  facts <- vapply(rec$draft$current_state$facts, `[[`, "", "fact")
  expect_true(any(grepl("21\u201340 hours", facts)))
  expect_true("Authorization or utilization management system" %in% rec$draft$current_state$systems)
})
test_that("blank optional answers become decisions, not invented rules", {
  rec <- drafted(persona_report_fix)
  expect_length(rec$draft$current_state$business_rules, 0)
  q <- vapply(rec$draft$open_issues, `[[`, "", "question")
  expect_true(any(grepl("rules decide", q)))
  expect_true(any(grepl("doesn't fit", q)))
})
test_that("a model that can't be reached falls back step by step and says so", {
  org <- test_org()
  cfg <- test_cfg()
  cfg$llm_enabled <- TRUE
  cfg$llm_url <- "http://127.0.0.1:9"
  cfg$llm_timeout <- 3
  d <- run_draft(new_rec(persona_report_fix, org), org, cfg)
  expect_identical(d$generated_by, "rules")
  expect_match(d$note, "failed")
  expect_true(all(vapply(d$stages, function(s) s$by == "rules" && nzchar(s$error), logical(1))))
})
test_that("model output goes through the same checks", {
  org <- test_org()
  cfg <- test_cfg()
  cfg$llm_enabled <- TRUE
  rec <- new_rec(persona_um_nurse, org)
  fake <- function(cfg, system, prompt, schema, name = "result", max_tokens = 4096) {
    value <- switch(name,
      current_state = list(summary = "A supervisor assigns each request by hand.", actors = list(list(role = "Supervisor", part = "Assigns")),
                           steps = list(list(step = "Read the request", who = "Supervisor", system = "")),
                           business_rules = list(list(rule = "Urgent within 72 hours", questions = list("Q11"))),
                           exceptions = list(list(exception = "A nurse is out", questions = list("Q12"))),
                           constraints = list(list(constraint = "Member health information", kind = "privacy", questions = list("Q15")))),
      desired_state = list(summary = "s",
                           pain_points = list(list(pain = "Manual assignment", quote = "manually assigning authorizations", from = "wishlist")),
                           stated_solutions = list(list(solution = "Automatic assignment", quote = "automatically assign authorizations",
                                                        from = "wishlist", underlying_needs = list("Workload visibility", "Supervisor override", "Capacity awareness"))),
                           desired_capabilities = list(), expected_improvements = list()),
      requirements = list(
        gaps = list(list(area = "Assignment", today = "By hand", desired = "Balanced", gap = "Visibility")),
        problem_statements = list(list(statement = "Supervisors spend hours assigning.", quote = "manually assigning authorizations", from = "problem")),
        requirements = list(
          list(statement = "Supervisors must see each nurse's open cases and capacity.", type = "Functional", origin = "derived",
               quote = "", quote_from = "none", questions = list(), solution = "SOL-1", gaps = list(1L), rationale = "",
               priority = "Mission Critical", scope_category = "In scope", scenario = "Assigning",
               acceptance_criteria = list(list(given = "g", when = "w", then = "t"))),
          list(statement = "Staff must see who has capacity at a glance.", type = "Functional", origin = "explicit",
               quote = "see at a glance who has capacity", quote_from = "problem", questions = list(), solution = "none",
               gaps = list(), rationale = "", priority = "Mission Critical", scope_category = "In scope", scenario = "s",
               acceptance_criteria = list(list(given = "g", when = "w", then = "t"))),
          list(statement = "A dashboard.", type = "Functional", origin = "explicit", quote = "we need a dashboard", quote_from = "wishlist",
               questions = list(), solution = "none", gaps = list(), rationale = "", priority = "Optimization",
               scope_category = "In scope", scenario = "s", acceptance_criteria = list()))),
      use_cases = list(summary = "The summary.",
                       use_cases = list(list(title = "Assign", actor = "Supervisor", trigger = "A request arrives", main_flow = list("a", "b"),
                                             alternate_flows = list(list(condition = "A nurse is out", steps = list("Reassign"))),
                                             requirements = list("REQ-001", "REQ-002"))),
                       unresolved_decisions = list(list(question = "Who may override?", why = "w", kind = "decision", owner = "Business owner",
                                                        blocks = list("REQ-001"))),
                       assumptions = list()))
    list(value = value, stats = list(seconds = 1, output_tokens = 10))
  }
  d <- with_fake("llm_structured", fake, run_draft(rec, org, cfg))
  expect_identical(d$generated_by, "model")
  expect_identical(d$summary, "The summary.")
  expect_identical(d$desired_state$stated_solutions[[1]]$underlying_needs, c("Workload visibility", "Supervisor override", "Capacity awareness"))
  expect_identical(d$desired_state$pain_points[[1]]$from, "problem")      # moved to where the words really are
  expect_identical(d$requirements[[1]]$solution_ref, "SOL-1")
  expect_identical(d$requirements[[1]]$gap_refs, "GAP-01")
  expect_identical(d$requirements[[2]]$quote_from, "wishlist")           # claimed problem, found in the wish
  expect_identical(d$requirements[[3]]$origin, "derived")                # quote not in their words
  expect_true(any(grepl("acceptance", d$requirements[[3]]$flags)))
  expect_identical(d$use_cases[[1]]$requirement_refs, c("REQ-001", "REQ-002"))
  expect_identical(closed_by(list(draft = d), "GAP-01"), "REQ-001")
})

test_that("a cut-off model answer is tried once more with another seed", {
  cfg <- test_cfg()
  seeds <- integer(0)
  once <- function(cfg, system, prompt, schema, name, max_tokens, seed = 7) {
    seeds <<- c(seeds, seed)
    if (length(seeds) == 1) bad_answer("The model's answer was cut off at 3000 tokens")
    list(value = list(ok = TRUE), stats = list(seconds = 1))
  }
  res <- with_fake("llm_structured_once", once, llm_structured(cfg, "s", "p", list(), "x", 3000))
  expect_identical(seeds, c(7, 8))
  expect_identical(res$stats$attempts, 2L)
  expect_match(res$stats$retry_reason, "cut off")

  seeds <- integer(0)
  always <- function(...) { seeds <<- c(seeds, 0L); bad_answer("The model's answer was not valid JSON") }
  expect_error(with_fake("llm_structured_once", always, llm_structured(cfg, "s", "p", list(), "x", 3000)), "tried 2 times")
  expect_length(seeds, 2)

  seeds <- integer(0)
  down <- function(...) { seeds <<- c(seeds, 0L); stop("connection refused") }
  expect_error(with_fake("llm_structured_once", down, llm_structured(cfg, "s", "p", list(), "x", 3000)), "connection refused")
  expect_length(seeds, 1)                                               # no retry when the server is down
})
