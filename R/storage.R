# One JSON file per request. History is append-only: every change adds an
# event, and requirement edits keep the original statement. The employee's own
# words (the problem and the wishlist) are stored once, with a SHA-256
# fingerprint, and are never edited. This is a single-machine store, not a
# multi-user database. No Shiny dependency.

STATUSES <- c("submitted", "drafting", "drafted", "approved")

now_stamp <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")

new_request_id <- function() {
  paste0("RQ-", format(Sys.time(), "%Y%m%d-%H%M%S"), "-",
         paste(sample(c(0:9, letters[1:6]), 4, replace = TRUE), collapse = ""))
}

narrative_fingerprint <- function(problem, wishlist) {
  digest::digest(paste0("PROBLEM\n", problem, "\nWISHLIST\n", wishlist), algo = "sha256", serialize = FALSE)
}

new_request <- function(org, requester, problem, wishlist, answers, classification) {
  problem <- trimws(problem)
  wishlist <- trimws(wishlist)
  rec <- list(
    id = new_request_id(),
    org = org$name,
    created_at = now_stamp(),
    requester = trimws(requester),
    narrative = list(problem = problem, wishlist = wishlist,
                     sha256 = narrative_fingerprint(problem, wishlist)),
    answers = answers,
    classification = classification,
    status = "submitted",
    draft = NULL,
    approval = NULL,
    events = list()
  )
  add_event(rec, "submitted", rec$requester, "The problem, the wishlist and 20 answers saved; classification computed.")
}

# Both parts of the employee's words, for prompts and searches.
narrative_text <- function(rec) paste(rec$narrative$problem, rec$narrative$wishlist, sep = "\n\n")

narrative_intact <- function(rec) {
  identical(narrative_fingerprint(rec$narrative$problem, rec$narrative$wishlist), rec$narrative$sha256)
}

# A short title for lists: the first sentence of the problem.
request_title <- function(rec, n = 120) {
  first <- sub("([.!?])\\s.*$", "\\1", gsub("\\s+", " ", trimws(rec$narrative$problem %||% "")))
  if (nchar(first) <= n) return(first)
  cut <- substr(first, 1, n)
  paste0(sub("[[:space:][:punct:]]+[^[:space:]]*$", "", cut), "\u2026")
}

add_event <- function(rec, type, actor, detail = "") {
  rec$events[[length(rec$events) + 1]] <- list(at = now_stamp(), type = type, actor = actor %||% "", detail = detail)
  rec
}

set_status <- function(rec, status) {
  if (!status %in% STATUSES) stop("Unknown status: ", status)
  rec$status <- status
  rec
}

request_path <- function(cfg, id) {
  if (!grepl("^RQ-[0-9]{8}-[0-9]{6}-[0-9a-f]{4}$", id)) stop("Invalid request id.")
  file.path(cfg$data_dir, paste0(id, ".json"))
}

save_request <- function(rec, cfg) {
  dir.create(cfg$data_dir, recursive = TRUE, showWarnings = FALSE)
  path <- request_path(cfg, rec$id)
  tmp <- paste0(path, ".tmp")
  jsonlite::write_json(rec, tmp, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA)
  file.rename(tmp, path)
  invisible(path)
}

load_request <- function(cfg, id) {
  rec <- jsonlite::read_json(request_path(cfg, id), simplifyVector = FALSE)
  restore_request(rec)
}

# JSON drops the difference between a scalar and a one-element vector, and
# turns empty vectors into empty lists. Put the shapes back.
restore_request <- function(rec) {
  rec$answers <- lapply(rec$answers, function(a) list(value = chr(a$value), detail = a$detail %||% ""))
  cl <- rec$classification
  cl$deciding_dimensions <- chr(cl$deciding_dimensions)
  cl$priority_reasons <- chr(cl$priority_reasons)
  cl$approvals <- chr(cl$approvals)
  cl$dimensions <- lapply(cl$dimensions, function(d) { d$reasons <- chr(d$reasons); d$level <- as.integer(d$level); d })
  cl$documents <- if (length(cl$documents)) {
    as.data.frame(do.call(rbind, lapply(cl$documents, function(d) unlist(d))), stringsAsFactors = FALSE)
  } else {
    data.frame(document = character(0), status = character(0), note = character(0))
  }
  cl$project_level <- as.integer(cl$project_level)
  cl$issues <- cl$issues %||% list()
  rec$classification <- cl
  if (!is.null(rec$draft)) rec$draft <- restore_draft(rec$draft)
  if (!is.null(rec[["plan"]])) rec$plan <- restore_plan(rec[["plan"]])   # [[ ]]: no partial matching
  rec
}

restore_plan <- function(p) {
  p$discovery <- chr(p$discovery)
  p$notes <- chr(p$notes)
  p$tasks <- lapply(p$tasks, function(t) {
    for (k in c("requirements", "prepares", "steps", "done_when", "policies")) t[[k]] <- chr(t[[k]])
    for (k in c("depends_on", "blocked_by")) t[[k]] <- as.integer(chr(t[[k]]))
    t
  })
  p$policies <- lapply(p[["policies"]] %||% list(), function(x) {
    x$requirements <- chr(x$requirements)
    x$page <- as.integer(x$page %||% NA)
    x
  })
  p$policy_sources <- lapply(p[["policy_sources"]] %||% list(), function(x) {
    x$context <- chr(x$context)
    x
  })
  p
}

restore_draft <- function(d) {
  lists <- function(x) x %||% list()
  d$requirements <- lapply(lists(d$requirements), function(r) {
    for (f in c("source_questions", "gap_refs", "flags", "employee_words")) r[[f]] <- chr(r[[f]])
    r$acceptance <- lists(r$acceptance)
    r$history <- lists(r$history)
    r
  })
  d$use_cases <- lapply(lists(d$use_cases), function(u) {
    u$main_flow <- chr(u$main_flow)
    u$requirement_refs <- chr(u$requirement_refs)
    u$alternate_flows <- lapply(lists(u$alternate_flows), function(a) { a$steps <- chr(a$steps); a })
    u
  })
  cs <- d$current_state %||% list()
  for (f in c("actors", "steps", "business_rules", "exceptions", "constraints")) cs[[f]] <- lists(cs[[f]])
  cs$systems <- chr(cs$systems)
  cs$facts <- lapply(lists(cs$facts), function(x) { x$questions <- chr(x$questions); x })
  cs$success_measure <- cs$success_measure %||% ""
  cs$business_rules <- lapply(cs$business_rules, function(x) { x$questions <- chr(x$questions); x })
  cs$exceptions <- lapply(cs$exceptions, function(x) { x$questions <- chr(x$questions); x })
  cs$constraints <- lapply(cs$constraints, function(x) { x$questions <- chr(x$questions); x })
  d$current_state <- cs
  ds <- d$desired_state %||% list()
  for (f in c("pain_points", "stated_solutions", "desired_capabilities", "expected_improvements")) ds[[f]] <- lists(ds[[f]])
  ds$stated_solutions <- lapply(ds$stated_solutions, function(s) { s$underlying_needs <- chr(s$underlying_needs); s })
  d$summary <- d$summary %||% ""
  d$desired_state <- ds
  d$gaps <- lists(d$gaps)
  d$problem_statements <- lists(d$problem_statements)
  d$open_issues <- lapply(lists(d$open_issues), function(o) { o$blocks <- chr(o$blocks); o })
  d$assumptions <- chr(d$assumptions)
  d$check_log <- chr(d$check_log)
  d$stages <- lists(d$stages)
  d
}

empty_request_list <- function() {
  data.frame(id = character(0), created_at = character(0), requester = character(0),
             status = character(0), level = integer(0), priority = character(0),
             title = character(0), stringsAsFactors = FALSE)
}

list_requests <- function(cfg) {
  files <- list.files(cfg$data_dir, pattern = "^RQ-[0-9]{8}-[0-9]{6}-[0-9a-f]{4}[.]json$", full.names = TRUE)
  rows <- lapply(files, function(f) {
    rec <- tryCatch(jsonlite::read_json(f, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(rec) || !is.list(rec$narrative)) return(NULL)
    data.frame(id = rec$id, created_at = rec$created_at %||% "", requester = rec$requester %||% "",
               status = rec$status %||% "", level = as.integer(rec$classification$project_level %||% NA),
               priority = rec$classification$priority %||% "", title = request_title(rec), stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(empty_request_list())
  out <- do.call(rbind, rows)
  out[order(out$created_at, decreasing = TRUE), , drop = FALSE]
}

# Drafting progress, written by the background drafter and polled by the app.
progress_path <- function(cfg, id) file.path(cfg$data_dir, paste0(id, ".progress.json"))

write_progress <- function(cfg, id, stage, label) {
  tmp <- paste0(progress_path(cfg, id), ".tmp")
  jsonlite::write_json(list(stage = stage, label = label, at = now_stamp()), tmp, auto_unbox = TRUE)
  file.rename(tmp, progress_path(cfg, id))
}

read_progress <- function(cfg, id) {
  p <- progress_path(cfg, id)
  if (!file.exists(p)) return(NULL)
  tryCatch(jsonlite::read_json(p), error = function(e) NULL)
}

clear_progress <- function(cfg, id) unlink(progress_path(cfg, id))
