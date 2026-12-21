
test_that("the plan is written only for an approved package", {
  org <- test_org()
  rec <- drafted(persona_um_nurse, org)
  expect_error(run_plan(rec, org, test_cfg()), "approved")
})

test_that("the rules plan covers every approved requirement and leaves out rejected ones", {
  org <- test_org()
  rec <- approved(reject = 9)
  plan <- run_plan(rec, org, test_cfg())
  ids <- vapply(plan_inputs(rec)$confirmed, `[[`, "", "id")
  in_tasks <- unique(unlist(lapply(plan$tasks, `[[`, "requirements")))
  expect_setequal(in_tasks, ids)
  expect_false("REQ-009" %in% in_tasks)
  expect_identical(plan$generated_by, "rules")
  md <- plan_markdown(c(rec, list(plan = plan)), org)
  expect_match(md, "REQ-009, rejected by the business owner", fixed = TRUE)
  expect_match(md, "Use synthetic data", fixed = TRUE)                  # member health information
  expect_match(md, "Rules or audits apply (DHCS, NCQA)", fixed = TRUE)
})

test_that("each task's checks are the acceptance criteria of its requirements, word for word", {
  rec <- approved()
  plan <- run_plan(rec, test_org(), test_cfg())
  t1 <- plan$tasks[[1]]
  r <- Filter(function(x) x$id == t1$requirements[1], rec$draft$requirements)[[1]]
  expect_true(paste0(r$id, ": ", ac_line(r$acceptance[[1]])) %in% t1$done_when)
})

test_that("checks fix the model's plan: unknown IDs, missing requirements, bad links", {
  rec <- approved()
  n_dec <- length(rec$draft$open_issues)
  raw <- list(summary = "S", discovery = list("Find the queue."),
              tasks = list(
                list(title = "First", goal = "G", requirements = list("REQ-001", "REQ-999"), depends_on = list(1, 5), steps = list("a"), blocked_by = list(99)),
                list(title = "Second", goal = "G", requirements = list("REQ-003"), depends_on = list(1), steps = list("b"), blocked_by = list())),
              risks = list(list(risk = "R", mitigation = "M")))
  plan <- finish_plan(raw, rec)
  expect_identical(plan$tasks[[1]]$requirements, "REQ-001")            # REQ-999 isn't approved
  expect_length(plan$tasks[[1]]$depends_on, 0)                          # can't depend on itself or a later task
  expect_identical(plan$tasks[[2]]$depends_on, 1L)
  expect_true(all(plan$tasks[[1]]$blocked_by <= n_dec))
  expect_length(plan$tasks, 3)                                          # a task added for what the model left out
  expect_match(plan$notes, "left out")
  covered <- unique(unlist(lapply(plan$tasks, `[[`, "requirements")))
  expect_setequal(covered, vapply(rec$draft$requirements, `[[`, "", "id"))
})

test_that("a task is blocked by any decision that blocks one of its requirements", {
  rec <- approved()
  blocked <- Filter(function(d) length(d$blocks), rec$draft$open_issues)
  skip_if(!length(blocked))
  plan <- run_plan(rec, test_org(), test_cfg())
  target <- blocked[[1]]$blocks[1]
  task <- Filter(function(t) target %in% t$requirements, plan$tasks)[[1]]
  expect_true(length(task$blocked_by) >= 1)
})

test_that("the model's plan is used when the model answers, and survives storage", {
  org <- test_org()
  cfg <- test_cfg()
  cfg$llm_enabled <- TRUE
  rec <- approved()
  ids <- vapply(rec$draft$requirements, `[[`, "", "id")
  fake <- function(cfg, system, prompt, schema, name = "result", max_tokens = 4096) {
    list(value = list(summary = "Assign authorizations by skill and workload.", discovery = list("Where assignments are stored."),
                      tasks = list(list(title = "Everything", goal = "Done.", requirements = as.list(ids), depends_on = list(),
                                        steps = list("Find the assignment code.", "Change it."), blocked_by = list())),
                      risks = list()),
         stats = list(seconds = 1, output_tokens = 10))
  }
  plan <- with_fake("llm_structured", fake, run_plan(rec, org, cfg))
  expect_identical(plan$generated_by, "model")
  expect_identical(plan$summary, "Assign authorizations by skill and workload.")
  rec$plan <- plan
  dir.create(cfg$data_dir)
  save_request(rec, cfg)
  back <- load_request(cfg, rec$id)
  expect_identical(back$plan$tasks[[1]]$requirements, ids)
  expect_identical(back$plan$tasks[[1]]$depends_on, integer(0))
  expect_identical(plan_markdown(back, org), plan_markdown(rec, org))
})

test_that("when the model fails, fixed rules write the plan and say why", {
  org <- test_org()
  cfg <- test_cfg()
  cfg$llm_enabled <- TRUE
  rec <- approved()
  plan <- with_fake("llm_structured", function(...) stop("connection refused"), run_plan(rec, org, cfg))
  expect_identical(plan$generated_by, "rules")
  expect_match(plan$error, "connection refused")
  expect_match(plan_drafted_by(plan), "because the model failed")
})
