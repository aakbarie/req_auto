# Code-enforced rules on every draft, whoever wrote it. No Shiny dependency.
#
#   Explicit  must quote the employee's words verbatim, or cite a question.
#             A quote that is not in their words drops it to Derived.
#   Derived   must cite what it follows from (words, answers, a stated
#             solution or a gap); otherwise it becomes Proposed.
#   Proposed  must carry a rationale; it can't be approved until accepted.
#
# Every requirement also carries the employee's own words it traces to, and the
# fingerprint of the original narrative, so it can always be traced back.

normalize_for_match <- function(x) {
  x <- tolower(x %||% "")
  x <- gsub("[\u2018\u2019\u201a\u201b`\u00b4]", "'", x)
  x <- gsub("[\u201c\u201d\u201e\u201f]", "\"", x)
  x <- gsub("[\u2013\u2014]", "-", x)
  x <- gsub("\\s+", " ", x)
  x <- gsub("^[[:space:][:punct:]]+|[[:space:][:punct:]]+$", "", x)
  trimws(x)
}

quote_in_text <- function(quote, text) {
  q <- normalize_for_match(quote)
  nzchar(q) && grepl(q, normalize_for_match(text), fixed = TRUE)
}

from_label <- function(from) if (identical(from, "problem") || identical(from, "wishlist")) FROM_LABEL[[from]] else "Their words"

# Near-duplicate statements waste the reviewer's attention.
similar_statements <- function(a, b, threshold = 0.8) {
  words <- function(x) unique(strsplit(gsub("[^a-z0-9 ]", " ", normalize_for_match(x)), " +")[[1]])
  wa <- words(a); wb <- words(b)
  wa <- wa[nchar(wa) > 2]; wb <- wb[nchar(wb) > 2]
  if (!length(wa) || !length(wb)) return(FALSE)
  length(intersect(wa, wb)) / length(union(wa, wb)) >= threshold
}

employee_words <- function(r, rec, org, sols) {
  w <- character(0)
  if (nzchar(r$source_quote)) w <- c(w, sprintf("%s: \u201c%s\u201d", from_label(r$quote_from), r$source_quote))
  if (nzchar(r$solution_ref)) {
    s <- sols[[match(r$solution_ref, vapply(sols, `[[`, "", "id"))]]
    if (isTRUE(s$verbatim) && !identical(normalize_for_match(s$quote), normalize_for_match(r$source_quote))) {
      w <- c(w, sprintf("%s, their suggested solution: \u201c%s\u201d", from_label(s$from), s$quote))
    }
  }
  for (qid in r$source_questions) {
    q <- question_by_id(org$questions, qid)
    a <- rec$answers[[qid]] %||% empty_answer()
    if (length(chr(a$value))) w <- c(w, sprintf("%s \u00b7 %s \u201c%s\u201d", qid, q$text, answer_text(q, a)))
  }
  if (!length(w)) w <- "No direct source: recommended by the drafter."
  w
}

check_requirements <- function(draft, rec, org) {
  nar <- rec$narrative
  qids <- vapply(org$questions, `[[`, "", "qid")
  sols <- draft$desired_state$stated_solutions
  sol_ids <- vapply(sols, `[[`, "", "id")

  gaps <- draft$gaps %||% list()
  gap_ids <- sprintf("GAP-%02d", seq_along(gaps))
  for (k in seq_along(gaps)) gaps[[k]] <- c(list(id = gap_ids[k]), gaps[[k]])

  ps <- lapply(seq_along(draft$problem_statements), function(k) {
    p <- draft$problem_statements[[k]]
    pl <- place_quote(p$quote, p$from, nar)
    list(id = sprintf("PS-%02d", k), statement = p$statement,
         quote = if (pl$verbatim) pl$quote else "", from = if (pl$verbatim) pl$from else "")
  })

  raw <- Filter(function(r) nzchar(s1(r$statement)), draft$requirements %||% list())
  n <- length(raw)
  ids <- sprintf("REQ-%03d", seq_len(n))
  log <- s1v(draft$pre_log)   # notes from the drafting steps
  reqs <- vector("list", n)
  # Small models sometimes count the gaps from 0. A 0 anywhere means every
  # gap number in this draft is one too low.
  all_gaps <- suppressWarnings(as.integer(unlist(lapply(raw, function(r) chr(r$gaps)))))
  shift <- if (any(all_gaps %in% 0L)) 1L else 0L
  if (shift) log <- c(log, "The gap numbers were counted from 0; code shifted them by one.")
  last <- function(x) x[length(x)]

  for (i in seq_len(n)) {
    r <- raw[[i]]
    flags <- character(0)
    flag <- function(msg) {
      flags <<- c(flags, msg)
      log <<- c(log, paste0(ids[i], ": ", msg))
    }
    statement <- s1(r$statement)
    origin <- tolower(s1(r$origin))
    if (!origin %in% c("explicit", "derived", "proposed")) origin <- "proposed"
    questions <- intersect(toupper(chr(r$questions %||% r$source_questions)), qids)
    solution <- s1(r[["solution"]])
    if (!solution %in% sol_ids) solution <- ""
    g <- suppressWarnings(as.integer(chr(r$gaps))) + shift
    gap_refs <- unique(gap_ids[g[!is.na(g) & g >= 1 & g <= length(gaps)]])
    pl <- place_quote(r[["quote"]] %||% r[["source_quote"]], r[["quote_from"]], nar)
    quote <- if (pl$verbatim) pl$quote else ""
    paraphrase <- if (!pl$verbatim && nzchar(pl$quote)) pl$quote else ""

    if (origin == "explicit") {
      if (nzchar(paraphrase)) {
        origin <- "derived"
        flag("Marked explicit, but its quote is not in the employee's words. Changed to derived; the wording is kept as a paraphrase.")
      } else if (!nzchar(quote) && !length(questions)) {
        origin <- "derived"
        flag("Marked explicit with no quote or question number. Changed to derived.")
      }
    }
    if (origin == "derived" && !nzchar(quote) && !nzchar(paraphrase) && !length(questions) &&
        !nzchar(solution) && !length(gap_refs)) {
      origin <- "proposed"
      flag("Marked derived but cites nothing it follows from. Changed to proposed.")
    }
    rationale <- s1(r$rationale)
    if (origin == "proposed" && !nzchar(rationale)) {
      rationale <- "No rationale given."
      flag("Proposed without a rationale.")
    }
    type <- s1(r$type)
    if (!type %in% org$requirement_types) {
      flag(sprintf("Unknown requirement type \u201c%s\u201d; set to %s.", type, org$requirement_types[1]))
      type <- org$requirement_types[1]
    }
    priority <- s1(r$priority)
    if (!priority %in% org$priority_values) {
      flag("Unknown priority; set to the lowest.")
      priority <- last(org$priority_values)
    }
    scope <- s1(r$scope_category)
    if (!scope %in% org$scope_categories) scope <- org$scope_categories[1]
    acceptance <- lapply(items(r$acceptance_criteria %||% r$acceptance), function(a) list(given = s1(a$given), when = s1(a$when), then = s1(a$then)))
    acceptance <- Filter(function(a) nzchar(a$given) || nzchar(a$when) || nzchar(a$then), acceptance)
    if (!length(acceptance)) flag("No acceptance criteria. Someone must add at least one.")
    if (grepl("^the (system|tool|application|app|software) (must|should|will|shall)\\b", statement, ignore.case = TRUE)) {
      flag("Written as a feature of a system. Check that it says who needs to do, see or know what.")
    }
    for (s in sols) {
      sq <- normalize_for_match(s$quote)
      if (nchar(sq) > 15 && grepl(sq, normalize_for_match(statement), fixed = TRUE)) {
        flag("Repeats the employee's suggested solution word for word; check that it states a need.")
        break
      }
    }
    reqs[[i]] <- list(
      id = ids[i], statement = statement, type = type, origin = origin,
      source_quote = quote, quote_from = if (nzchar(quote)) pl$from else "", paraphrase = paraphrase,
      source_questions = questions, solution_ref = solution, gap_refs = gap_refs,
      rationale = rationale, priority = priority, scope_category = scope, scenario = s1(r$scenario),
      acceptance = acceptance, flags = flags,
      original_statement = statement, decision = "pending", review_note = "", history = list(), edited = FALSE,
      narrative_sha256 = nar$sha256 %||% ""
    )
    reqs[[i]]$employee_words <- employee_words(reqs[[i]], rec, org, sols)
  }

  for (i in seq_len(n)) {
    for (j in seq_len(i - 1)) {
      if (similar_statements(reqs[[i]]$statement, reqs[[j]]$statement)) {
        msg <- sprintf("Very close to %s; consider merging them.", ids[j])
        reqs[[i]]$flags <- c(reqs[[i]]$flags, msg)
        log <- c(log, paste0(ids[i], ": ", msg))
        break
      }
    }
  }

  draft$gaps <- gaps
  draft$problem_statements <- ps
  draft$requirements <- reqs
  draft$check_log <- log
  draft
}

check_use_cases <- function(draft, uc, org) {
  uc <- uc %||% list()
  req_ids <- vapply(draft$requirements, `[[`, "", "id")
  ucs <- items(uc$use_cases)
  draft$use_cases <- lapply(seq_along(ucs), function(k) {
    u <- ucs[[k]]
    alts <- lapply(items(u$alternate_flows), function(a) list(condition = s1(a$condition), steps = chr(a$steps)))
    list(id = sprintf("UC-%02d", k), title = s1(u$title), actor = s1(u$actor), trigger = s1(u$trigger),
         main_flow = chr(u$main_flow), alternate_flows = Filter(function(a) nzchar(a$condition), alts),
         requirement_refs = intersect(chr(u$requirements %||% u$requirement_refs), req_ids))
  })
  decisions <- lapply(items(uc$unresolved_decisions %||% uc$open_issues), function(d) {
    kind <- s1(d$kind)
    owner <- s1(d$owner)
    list(question = s1(d$question), why = s1(d$why),
         kind = if (kind %in% DECISION_KINDS) kind else "decision",
         owner = if (owner %in% OWNER_ROLES) owner else "Business owner",
         blocks = intersect(chr(d$blocks), req_ids))
  })
  decisions <- Filter(function(d) nzchar(d$question), decisions)
  # The decisions that unblock the most requirements come first.
  if (length(decisions)) {
    n_blocked <- vapply(decisions, function(d) length(d$blocks), 0L)
    decisions <- decisions[order(-n_blocked, seq_along(decisions))]
  }
  draft$open_issues <- decisions
  draft$summary <- s1(uc$summary)
  draft$assumptions <- chr(uc$assumptions)
  draft$checked_at <- now_stamp()
  draft
}

origin_counts <- function(reqs) {
  o <- vapply(reqs, function(r) r$origin %||% "proposed", "")
  c(explicit = sum(o == "explicit"), derived = sum(o == "derived"), proposed = sum(o == "proposed"))
}

# What the package needs from whom before it can move on. Shown first.
action_summary <- function(rec) {
  d <- rec$draft
  out <- list()
  if (is.null(d)) return(out)
  if (!identical(rec$status, "approved")) {
    pending_prop <- sum(vapply(d$requirements, function(r) identical(r$origin, "proposed") && identical(r$decision, "pending"), logical(1)))
    pending_all <- sum(vapply(d$requirements, function(r) identical(r$decision, "pending"), logical(1)))
    flagged <- sum(vapply(d$requirements, function(r) length(r$flags) > 0, logical(1)))
    out[["Business owner"]] <- c(
      if (pending_all) sprintf("Decide %d requirement%s, %d of them proposed by the drafter", pending_all, if (pending_all == 1) "" else "s", pending_prop),
      if (flagged) sprintf("Look at the %d requirement%s the checks flagged", flagged, if (flagged == 1) "" else "s"))
  }
  owners <- vapply(c(d$open_issues, rec$classification$issues %||% list()), function(o) o$owner %||% "Business owner", "")
  for (o in unique(owners)) {
    n <- sum(owners == o)
    out[[o]] <- c(out[[o]], sprintf("Answer %d open question%s", n, if (n == 1) "" else "s"))
  }
  Filter(length, out)
}
