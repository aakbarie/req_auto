fixture_src <- function() list(source = "test_reg", label = "Test regulator letters", authority = "regulator",
                               path = file.path(root, "tests", "testthat", "fixtures", "policies"), ready = TRUE)
fake_req <- function(id, statement, then = "the rule is followed") {
  list(id = id, statement = statement, type = "Decision logic",
       acceptance = list(list(given = "a request", when = "it is handled", then = then)))
}

test_that("sources read paths from the environment, and a missing folder is kept as not checked", {
  cfg <- test_cfg()
  s <- policy_sources(cfg)
  expect_identical(vapply(s, `[[`, "", "source"), c("test_reg", "test_plan"))
  expect_true(s[[1]]$ready)
  expect_false(s[[2]]$ready)
  csv <- tempfile(fileext = ".csv")
  writeLines(c("source,label,authority,path", "x,X letters,regulator,${REQAUTO_TEST_POLICY_DIR}"), csv)
  cfg$policy_sources_file <- csv
  Sys.setenv(REQAUTO_TEST_POLICY_DIR = fixture_src()$path)
  on.exit(Sys.unsetenv("REQAUTO_TEST_POLICY_DIR"), add = TRUE)
  expect_true(policy_sources(cfg)[[1]]$ready)
  Sys.setenv(REQAUTO_TEST_POLICY_DIR = "")
  expect_false(policy_sources(cfg)[[1]]$ready)
})

test_that("the index keeps current documents only, with pages and sections", {
  idx <- build_policy_index(fixture_src())
  expect_identical(idx$documents, 3L)
  expect_identical(idx$skipped, 1L)
  expect_false(any(idx$passages$doc_id == "TEST-UM-000"))
  hit <- idx$passages[grepl("Expedited prior authorization", idx$passages$text), ]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$page, 2L)
  expect_identical(hit$section, "TIMEFRAMES")
  expect_identical(hit$url, "https://example.org/test-um-001")
})

test_that("keyword search finds the passage, through synonyms, and nothing for an unrelated need", {
  idx <- index_lookup(build_policy_index(fixture_src()))
  groups <- policy_synonyms(test_cfg())
  h <- search_policies(idx, "Urgent requests must be decided within 72 hours of arrival.", groups = groups, min_terms = 4, min_share = 0.3)
  expect_identical(h$doc_id[1], "TEST-UM-001")
  expect_match(h$text[1], "72 hours", fixed = TRUE)
  none <- search_policies(idx, "Supervisors must see each nurse's open cases at a glance.", groups = groups, min_terms = 4, min_share = 0.3)
  expect_identical(nrow(none), 0L)
})

test_that("the index is cached and rebuilt when a file changes", {
  cfg <- test_cfg()
  dir <- tempfile("lib_"); dir.create(dir)
  file.copy(list.files(fixture_src()$path, full.names = TRUE), dir)
  src <- utils::modifyList(fixture_src(), list(path = dir))
  a <- policy_index(cfg, src)
  expect_true(file.exists(a$cache_file))
  expect_identical(policy_index(cfg, src)$cache_file, a$cache_file)
  cat("\nAnother paragraph about expedited prior authorization requests and the time of receipt that must be recorded for each one, so the index changes and is built again from the folder.\n",
      file = file.path(dir, "TEST-UM-001.md"), append = TRUE)
  b <- policy_index(cfg, src)
  expect_false(identical(b$cache_file, a$cache_file))
  expect_length(list.files(cfg$policy_cache, pattern = "^test_reg-.*[.]rds$"), 1)
})

test_that("with no embedding model, the plan's policies come from keywords and say so", {
  cfg <- test_cfg()
  reqs <- list(fake_req("REQ-001", "Urgent requests must be decided within 72 hours.", "the decision is made within 72 hours of receipt"),
               fake_req("REQ-002", "Supervisors must see each nurse's open cases at a glance."))
  pol <- policies_for(cfg, reqs)
  expect_length(pol$passages, 1)
  expect_identical(pol$passages[[1]]$id, "P1")
  expect_identical(pol$passages[[1]]$requirements, "REQ-001")
  expect_identical(pol$passages[[1]]$page, 2L)
  expect_match(pol$sources[[1]]$method, "keywords only")
  expect_false(pol$sources[[2]]$ready)
})

test_that("the meaning check keeps a keyword hit only when it is far closer than a typical passage", {
  cfg <- test_cfg()
  cfg$embed_model <- "fake-embedder"
  # Texts about deadlines point one way; everything else points elsewhere.
  fake_embed <- function(cfg, texts, kind = "document") {
    m <- t(vapply(texts, function(x) if (grepl("72 hours", x)) c(1, 0.05, 0) else c(0.1, 1, (nchar(x) %% 7) / 10), numeric(3)))
    m / sqrt(rowSums(m^2))
  }
  reqs <- list(fake_req("REQ-001", "Urgent requests must be decided within 72 hours.", "the decision is made within 72 hours of receipt"))
  pol <- with_fake("embed_texts", fake_embed, policies_for(cfg, reqs))
  expect_match(pol$sources[[1]]$method, "meaning (fake-embedder)", fixed = TRUE)
  expect_true(length(pol$passages) >= 1)
  expect_true(all(vapply(pol$passages, function(x) grepl("72 hours", x$text), logical(1))))
  # An embedder that can't be reached falls back to keywords, and says why.
  down <- function(...) stop("connection refused")
  pol2 <- with_fake("embed_texts", down, policies_for(cfg, reqs))
  expect_match(pol2$sources[[1]]$method, "keywords only, because the embedding model fake-embedder isn't available")
})

test_that("the plan quotes the policies under each task, and the model can only cite real passages", {
  org <- test_org()
  rec <- approved()
  cfg <- test_cfg()
  plan <- run_plan(rec, org, cfg)
  expect_true(length(plan$policies) >= 1)
  with_pol <- Filter(function(t) length(t$policies), plan$tasks)
  expect_true(length(with_pol) >= 1)
  rec$plan <- plan
  md <- plan_markdown(rec, org)
  expect_match(md, "Policies found for its requirements (check that each applies):", fixed = TRUE)
  expect_match(md, "TEST-UM-001 (Synthetic test policy: utilization review timeframes), page 2", fixed = TRUE)
  expect_match(md, "Where a policy and a requirement disagree, stop and ask the business owner", fixed = TRUE)
  expect_match(md, "- Test plan policies: not checked. No library is set up for it on this server.", fixed = TRUE)

  # Each passage sits under the task that completes the requirement it was
  # found for, whatever the model says.
  inp <- plan_inputs(rec)
  ids <- vapply(inp$confirmed, `[[`, "", "id")
  pol <- list(passages = plan$policies)
  found_for <- plan$policies[[1]]$requirements[1]
  raw <- list(summary = "s", discovery = list("Find where decisions are recorded."),
              tasks = list(list(title = "First", goal = "g", requirements = as.list(setdiff(ids, found_for)), depends_on = list(),
                                steps = list("a"), blocked_by = list(), policies = list("P1", "P99")),
                           list(title = "Second", goal = "g", requirements = list(found_for), depends_on = list(1),
                                steps = list("b"), blocked_by = list())), risks = list())
  fin <- finish_plan(raw, rec, pol)
  expect_false("P1" %in% fin$tasks[[1]]$policies)
  expect_true("P1" %in% fin$tasks[[2]]$policies)
  expect_false("P99" %in% unlist(lapply(fin$tasks, `[[`, "policies")))
})

test_that("a plan with policies survives a save and load", {
  cfg <- test_cfg()
  dir.create(cfg$data_dir)
  org <- test_org()
  rec <- approved()
  rec$plan <- run_plan(rec, org, cfg)
  save_request(rec, cfg)
  back <- load_request(cfg, rec$id)
  expect_identical(length(back$plan$policies), length(rec$plan$policies))
  expect_type(back$plan$policies[[1]]$requirements, "character")
  expect_type(back$plan$policies[[1]]$page, "integer")
  expect_identical(plan_markdown(back, org), plan_markdown(rec, org))
})

test_that("the plan says when a library's documents have no status", {
  src <- function(no_status) list(source = "x", label = "Test library", ready = TRUE, documents = 4L,
                                  skipped = 0L, no_status = no_status, built = "2026-12-21", method = "keywords only")
  line <- function(s) grep("^- Test library", policies_checked_md(list(s), list(), character(0), function(x) ""), value = TRUE)
  expect_match(line(src(0L)), "4 current documents searched, by keywords only", fixed = TRUE)
  expect_match(line(src(4L)), "4 documents searched, by keywords only; index built 2026-12-21. None has a status, so retired ones may be among them.", fixed = TRUE)
  expect_match(line(src(1L)), "4 current documents searched, by keywords only; index built 2026-12-21. 1 have no status, so may be retired.", fixed = TRUE)
})

test_that("the index counts documents that have no status", {
  dir <- tempfile("nostatus"); dir.create(dir)
  body <- paste(rep("Synthetic test text about parking spaces for visitors and staff at the test office.", 4), collapse = " ")
  writeLines(c("---", "id: TEST-NS-001", "title: Test policy with no status", "---", "", body), file.path(dir, "TEST-NS-001.md"))
  writeLines(c("---", "id: TEST-NS-002", "title: Test policy marked current", "status: current", "---", "", body), file.path(dir, "TEST-NS-002.md"))
  idx <- build_policy_index(list(source = "ns", label = "No status test", authority = "plan", path = dir))
  expect_equal(idx$documents, 2L)
  expect_equal(idx$no_status, 1L)
})
