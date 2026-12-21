root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
for (f in list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE)) source(f)
source(file.path(root, "tests", "personas.R"))
Sys.setenv(REQAUTO_LLM_ENABLED = "0")
test_cfg <- function() {
  cfg <- reqauto_config(root)
  cfg$llm_enabled <- FALSE
  cfg$data_dir <- tempfile("rq_")
  # A small synthetic policy library, keyword search only: no model calls.
  cfg$policy_sources_file <- file.path(root, "tests", "testthat", "fixtures", "policy_sources.csv")
  cfg$policy_cache <- tempfile("pol_")
  cfg$embed_model <- ""
  cfg
}
test_org <- function() load_org(test_cfg())
new_rec <- function(p, org = test_org()) {
  new_request(org, p$requester, p$problem, p$wishlist, p$answers, classify_request(p$answers, org))
}
drafted <- function(p, org = test_org(), cfg = test_cfg()) {
  rec <- new_rec(p, org)
  rec$draft <- run_draft(rec, org, cfg)
  set_status(rec, "drafted")
}
# An approved request with every requirement confirmed, except those rejected.
approved <- function(p = persona_um_nurse, reject = integer(0)) {
  org <- test_org()
  rec <- drafted(p, org)
  for (k in seq_along(rec$draft$requirements)) rec$draft$requirements[[k]]$decision <- "confirmed"
  for (k in reject) rec$draft$requirements[[k]]$decision <- "rejected"
  approve_request(rec, p$answers$Q20$value, org)
}
# Replace a function for one test, wherever the code under test looks it up.
with_fake <- function(name, fake, code) {
  old <- get(name, envir = globalenv())
  assign(name, fake, envir = globalenv())
  on.exit(assign(name, old, envir = globalenv()), add = TRUE)
  force(code)
}
