nar <- list(problem = "We spend too much time assigning work by hand. Urgent cases wait for hours.",
            wishlist = "I wish the system would assign the work automatically. I'd love to see who is free.",
            sha256 = "abc")
fake_rec <- list(narrative = nar, answers = list(Q11 = list(value = "Urgent cases first.", detail = "")))
sol <- list(id = "SOL-1", solution = "Automatic assignment", quote = "I wish the system would assign the work automatically",
            from = "wishlist", verbatim = TRUE, underlying_needs = c("See who is free", "Override an assignment"))
req <- function(...) {
  base <- list(statement = "The process must do X.", origin = "explicit", quote = "", quote_from = "none",
               questions = character(0), solution = "none", gaps = integer(0), rationale = "", type = "Functional",
               priority = "Optimization", scope_category = "In scope", scenario = "s",
               acceptance_criteria = list(list(given = "g", when = "w", then = "t")))
  utils::modifyList(base, list(...))
}
check <- function(reqs, gaps = list(list(area = "a", today = "t", desired = "d", gap = "g"))) {
  draft <- list(desired_state = list(stated_solutions = list(sol)), gaps = gaps, problem_statements = list(), requirements = reqs)
  check_requirements(draft, fake_rec, test_org())
}
one <- function(r) check(list(r))$requirements[[1]]

test_that("an explicit quote must be in the words it claims, or in the other text", {
  r <- one(req(quote = "too much time assigning work", quote_from = "problem"))
  expect_identical(r$origin, "explicit")
  expect_identical(r$quote_from, "problem")
  moved <- one(req(quote = "see who is free", quote_from = "problem"))
  expect_identical(moved$origin, "explicit")
  expect_identical(moved$quote_from, "wishlist")
  expect_identical(one(req(quote = "  TOO much   time assigning work. ", quote_from = "problem"))$origin, "explicit")
})
test_that("a quote that isn't in their words becomes a derived paraphrase", {
  r <- one(req(quote = "we need a dashboard", quote_from = "wishlist"))
  expect_identical(r$origin, "derived")
  expect_identical(r$paraphrase, "we need a dashboard")
  expect_identical(r$source_quote, "")
  expect_true(any(grepl("not in the employee's words", r$flags)))
})
test_that("curly quotes and dashes still match", {
  r <- one(req(quote = "I\u2019d love to see who is free", quote_from = "wishlist"))
  expect_identical(r$origin, "explicit")
})
test_that("derived must cite something; a solution or a gap counts", {
  expect_identical(one(req(origin = "derived"))$origin, "proposed")
  expect_identical(one(req(origin = "derived", questions = "Q11"))$origin, "derived")
  s <- one(req(origin = "derived", solution = "SOL-1"))
  expect_identical(s$origin, "derived")
  expect_identical(s$solution_ref, "SOL-1")
  g <- one(req(origin = "derived", gaps = 1L))
  expect_identical(g$gap_refs, "GAP-01")
  expect_identical(one(req(origin = "derived", gaps = 7L))$origin, "proposed")
  expect_identical(one(req(origin = "derived", solution = "SOL-9"))$origin, "proposed")
})
test_that("proposed must give a rationale; unknown values reset; missing acceptance is flagged", {
  p <- one(req(origin = "proposed"))
  expect_true(any(grepl("rationale", p$flags)))
  bare <- req(questions = "Q11", type = "Weird", priority = "Urgent")
  bare$acceptance_criteria <- list()
  r <- one(bare)
  expect_true(any(grepl("acceptance", r$flags)))
  expect_identical(r$type, "Business")
  expect_identical(r$priority, "Optimization")
})
test_that("restating the suggested solution is flagged, and near duplicates too", {
  r <- one(req(statement = "I wish the system would assign the work automatically.", questions = "Q11"))
  expect_true(any(grepl("suggested solution", r$flags)))
  d <- check(list(req(statement = "Supervisors must see each nurse's open cases.", questions = "Q11"),
                  req(statement = "Supervisors must see each nurse's open cases now.", questions = "Q11")))
  expect_true(any(grepl("REQ-001", d$requirements[[2]]$flags)))
})
test_that("every requirement carries the employee's words it traces to", {
  r <- one(req(quote = "Urgent cases wait for hours", quote_from = "problem", solution = "SOL-1", questions = "Q11"))
  expect_match(r$employee_words[1], "^The problem: \u201cUrgent cases wait for hours\u201d")
  expect_true(any(grepl("their suggested solution", r$employee_words)))
  expect_true(any(grepl("^Q11 ", r$employee_words)))
  expect_identical(r$narrative_sha256, "abc")
  p <- one(req(origin = "proposed", rationale = "Because."))
  expect_match(p$employee_words, "No direct source")
})
test_that("use cases keep only real requirement IDs and decisions are ranked by what they unblock", {
  d <- check(list(req(questions = "Q11"), req(questions = "Q11", statement = "Another thing entirely.")))
  uc <- list(summary = "s",
             use_cases = list(list(title = "t", actor = "a", trigger = "x", main_flow = c("one", "two"),
                                   alternate_flows = list(list(condition = "nurse out", steps = "reassign")),
                                   requirements = c("REQ-002", "REQ-009"))),
             unresolved_decisions = list(
               list(question = "Small", why = "w", kind = "decision", owner = "Requester", blocks = "REQ-001"),
               list(question = "Big", why = "w", kind = "contradiction", owner = "Nobody", blocks = c("REQ-001", "REQ-002"))),
             assumptions = "a")
  out <- check_use_cases(d, uc, test_org())
  expect_identical(out$use_cases[[1]]$requirement_refs, "REQ-002")
  expect_identical(out$use_cases[[1]]$alternate_flows[[1]]$condition, "nurse out")
  expect_identical(out$open_issues[[1]]$question, "Big")
  expect_identical(out$open_issues[[1]]$owner, "Business owner")
})

test_that("gap numbers counted from 0 are shifted by one", {
  two <- list(list(area = "a", today = "t", desired = "d", gap = "g"), list(area = "b", today = "t", desired = "d", gap = "g"))
  d <- check(list(req(gaps = list(0)), req(statement = "The process must do Y.", gaps = list(1))), gaps = two)
  expect_identical(d$requirements[[1]]$gap_refs, "GAP-01")
  expect_identical(d$requirements[[2]]$gap_refs, "GAP-02")
  expect_true(any(grepl("counted from 0", d$check_log)))
  d1 <- check(list(req(gaps = list(1)), req(statement = "The process must do Y.", gaps = list(2))), gaps = two)
  expect_identical(d1$requirements[[2]]$gap_refs, "GAP-02")              # 1-based stays as it is
})

test_that("a requirement written as a system feature is flagged", {
  r <- one(req(statement = "The system must assign every case automatically."))
  expect_true(any(grepl("feature of a system", r$flags)))
  expect_false(any(grepl("feature of a system", one(req(statement = "Supervisors must be able to see who is free."))$flags)))
})

test_that("a business rule taken from the exceptions question is not kept as a rule", {
  org <- test_org()
  rec <- new_rec(persona_um_nurse, org)
  cs <- list(summary = "", actors = list(), steps = list(),
             business_rules = list(list(rule = "Urgent requests first.", questions = "Q11"),
                                   list(rule = "Requests missing clinical notes must wait until the provider is called.", questions = "Q12"),
                                   list(rule = "Weekend requests go to the on-call nurse.", questions = "Q12")),
             exceptions = list(list(exception = "Requests missing clinical notes sit until someone calls the provider.", questions = "Q12")),
             constraints = list())
  out <- finish_current_state(cs, rec, org)
  expect_identical(vapply(out$business_rules, `[[`, "", "rule"), "Urgent requests first.")
  expect_length(out$exceptions, 2)                                       # one repeat dropped, one moved
  expect_length(out$notes, 2)
})

test_that("steps the model only numbered are replaced by the process answer", {
  org <- test_org()
  rec <- new_rec(persona_um_nurse, org)
  base <- list(summary = "", actors = list(), business_rules = list(), exceptions = list(), constraints = list())
  numbered <- modifyList(base, list(steps = lapply(1:3, function(i) list(step = as.character(i), who = "Nurse", system = "UM system"))))
  out <- finish_current_state(numbered, rec, org)
  q3 <- answer_string(rec$answers, org, "current_process")
  expect_identical(vapply(out$steps, `[[`, "", "step"), split_sentences(q3))
  expect_match(out$notes, "numbered 3 step(s) without saying what happens", fixed = TRUE)
  worded <- modifyList(base, list(steps = list(list(step = "A supervisor assigns it", who = "Supervisor", system = ""))))
  out2 <- finish_current_state(worded, rec, org)
  expect_identical(out2$steps[[1]]$step, "A supervisor assigns it")
  expect_length(out2$notes, 0)
})
