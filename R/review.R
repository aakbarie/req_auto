# Business owner review and approval. No Shiny dependency.

same_person <- function(a, b) {
  norm <- function(x) gsub("\\s+", " ", tolower(trimws(x %||% "")))
  nzchar(norm(a)) && identical(norm(a), norm(b))
}

# decisions: named list by requirement id, each list(decision, statement, note).
apply_review <- function(rec, decisions, reviewer) {
  if (identical(rec$status, "approved")) stop("This package is already approved.")
  changed <- 0L
  for (i in seq_along(rec$draft$requirements)) {
    r <- rec$draft$requirements[[i]]
    d <- decisions[[r$id]]
    if (is.null(d)) next
    new_decision <- d$decision %||% r$decision
    if (!new_decision %in% c("pending", "confirmed", "rejected")) new_decision <- "pending"
    new_statement <- trimws(d$statement %||% r$statement)
    new_note <- trimws(d$note %||% r$review_note %||% "")
    if (!nzchar(new_statement)) new_statement <- r$statement
    if (!identical(new_decision, r$decision) || !identical(new_statement, r$statement) ||
        !identical(new_note, r$review_note %||% "")) {
      r$history <- c(r$history %||% list(), list(list(
        at = now_stamp(), by = reviewer,
        from = list(decision = r$decision, statement = r$statement, note = r$review_note %||% ""),
        to = list(decision = new_decision, statement = new_statement, note = new_note)
      )))
      r$decision <- new_decision
      r$statement <- new_statement
      r$review_note <- new_note
      r$edited <- !identical(new_statement, r$original_statement)
      rec$draft$requirements[[i]] <- r
      changed <- changed + 1L
    }
  }
  add_event(rec, "review_saved", reviewer, sprintf("%d requirement(s) changed.", changed))
}

approval_problems <- function(rec, reviewer) {
  problems <- character(0)
  if (is.null(rec$draft)) return("The requirements have not been drafted yet.")
  if (identical(rec$status, "approved")) return("This package is already approved.")
  if (nchar(trimws(reviewer %||% "")) < 2) problems <- c(problems, "Enter your name as the reviewer.")
  if (same_person(reviewer, rec$requester)) {
    problems <- c(problems, "The person who submitted the request can't approve it.")
  }
  pending <- Filter(function(r) identical(r$decision, "pending"), rec$draft$requirements)
  if (length(pending)) {
    ids <- vapply(pending, `[[`, "", "id")
    problems <- c(problems, sprintf("Decide every requirement first. Still pending: %s.", paste(ids, collapse = ", ")))
  }
  confirmed <- Filter(function(r) identical(r$decision, "confirmed"), rec$draft$requirements)
  if (!length(confirmed)) problems <- c(problems, "Confirm at least one requirement.")
  problems
}

named_approver <- function(rec, org) answer_string(rec$answers, org, "approver")

approval_warnings <- function(rec, reviewer, org) {
  named <- named_approver(rec, org)
  if (nzchar(named) && nzchar(trimws(reviewer %||% "")) && !same_person(reviewer, named)) {
    return(sprintf("The intake names %s as the approver. Your approval will be recorded under your own name.", named))
  }
  character(0)
}

approve_request <- function(rec, reviewer, org, note = "") {
  problems <- approval_problems(rec, reviewer)
  if (length(problems)) stop(paste(problems, collapse = " "))
  rec$approval <- list(by = trimws(reviewer), at = now_stamp(), note = note,
                       named_approver = named_approver(rec, org))
  rec <- set_status(rec, "approved")
  add_event(rec, "approved", reviewer, note)
}
