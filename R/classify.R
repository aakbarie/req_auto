# Info-Tech classification made executable. Deterministic: the same answers
# always give the same result. No Shiny dependency, no model.

selected <- function(answers, qid) chr((answers[[qid]] %||% list())$value)

# Does one levels.csv / documents.csv condition hold for these answers?
# qid may join several questions with "+", and option the matching answers;
# all parts must hold. "@any" means any answer outside `exclude`;
# "@count>=N" means at least N answers outside `exclude`.
condition_holds <- function(answers, qid, option, exclude = "") {
  qids <- strsplit(qid, "+", fixed = TRUE)[[1]]
  opts <- strsplit(option, "+", fixed = TRUE)[[1]]
  excl <- split_pipe(exclude)
  all(vapply(seq_along(qids), function(k) {
    values <- selected(answers, qids[k])
    counted <- setdiff(values, excl)
    o <- opts[k]
    if (identical(o, "@any")) return(length(counted) > 0)
    if (startsWith(o, "@count>=")) return(length(counted) >= as.integer(sub("@count>=", "", o, fixed = TRUE)))
    o %in% values
  }, logical(1)))
}

describe_condition <- function(qid, option) {
  qids <- strsplit(qid, "+", fixed = TRUE)[[1]]
  opts <- strsplit(option, "+", fixed = TRUE)[[1]]
  parts <- vapply(seq_along(qids), function(k) {
    o <- opts[k]
    if (identical(o, "@any")) return(sprintf("%s: at least one named", qids[k]))
    if (startsWith(o, "@count>=")) return(sprintf("%s: %s or more named", qids[k], sub("@count>=", "", o, fixed = TRUE)))
    sprintf("%s: \u201c%s\u201d", qids[k], o)
  }, "")
  paste(parts, collapse = " and ")
}

classify_request <- function(answers, org) {
  lv <- org$levels
  lv$level <- as.integer(lv$level)
  lv$unsure <- toupper(lv$unsure) %in% c("TRUE", "T", "1")
  hit <- vapply(seq_len(nrow(lv)), function(i) {
    condition_holds(answers, lv$qid[i], lv$option[i], lv$exclude[i] %||% "")
  }, logical(1))
  matched <- lv[hit, , drop = FALSE]

  dims <- lapply(seq_len(nrow(org$dimensions)), function(i) {
    d <- org$dimensions$dimension[i]
    rows <- matched[matched$dimension == d, , drop = FALSE]
    if (!nrow(rows)) {
      return(list(dimension = d, label = org$dimensions$label[i], level = 5L,
                  reasons = "No answer raised this dimension above Level 5."))
    }
    level <- min(rows$level)
    deciding <- rows[rows$level == level, , drop = FALSE]
    reasons <- vapply(seq_len(nrow(deciding)), function(k) {
      describe_condition(deciding$qid[k], deciding$option[k])
    }, "")
    list(dimension = d, label = org$dimensions$label[i], level = as.integer(level),
         reasons = unique(reasons))
  })
  names(dims) <- org$dimensions$dimension
  dim_levels <- vapply(dims, `[[`, 0L, "level")
  project_level <- as.integer(min(dim_levels))
  deciding_dims <- names(dim_levels)[dim_levels == project_level]

  # "Not sure" answers that set a level become open issues.
  unsure_rows <- matched[matched$unsure, , drop = FALSE]
  issues <- lapply(seq_len(nrow(unsure_rows)), function(i) {
    r <- unsure_rows[i, ]
    dlabel <- org$dimensions$label[match(r$dimension, org$dimensions$dimension)]
    qtext <- question_by_id(org$questions, r$qid)$text %||% ""
    list(
      question = sprintf("%s (\u201c%s\u201d) was answered \u201cNot sure\u201d. Please confirm the answer.", r$qid, qtext),
      why = sprintf("%s was assumed to be Level %d until someone confirms it.", dlabel, r$level),
      owner = "Business owner",
      source = "classification"
    )
  })

  pr <- classify_priority(answers, org)
  profile <- as.list(org$profiles[as.integer(org$profiles$level) == project_level, , drop = FALSE])
  profile$analyst_review <- toupper(profile$analyst_review) %in% c("TRUE", "T", "1")

  list(
    rule = "most_complex_dimension",
    rule_text = "The project level is the most complex level among the four dimensions. \u201cNot sure\u201d counts as the more complex answer and opens an issue.",
    project_level = project_level,
    level_label = profile$label,
    deciding_dimensions = unname(vapply(dims[deciding_dims], `[[`, "", "label")),
    dimensions = unname(dims),
    priority = pr$priority,
    priority_reasons = pr$reasons,
    typical_duration = profile$typical_duration,
    change_authority = profile$change_authority,
    approvals = split_semicolon(profile$approvals),
    analyst_review = isTRUE(profile$analyst_review),
    documents = documents_for_level(answers, org, project_level),
    issues = issues
  )
}

split_semicolon <- function(x) trimws(strsplit(x %||% "", ";", fixed = TRUE)[[1]])

classify_priority <- function(answers, org) {
  pr <- org$priorities
  pr$order <- as.integer(pr$order)
  for (p in unique(pr$priority[order(pr$order)])) {
    rows <- pr[pr$priority == p, , drop = FALSE]
    rules <- rows[nzchar(rows$qid), , drop = FALSE]
    if (!nrow(rules)) return(list(priority = p, reasons = rows$reason[1]))
    hits <- vapply(seq_len(nrow(rules)), function(i) condition_holds(answers, rules$qid[i], rules$option[i]), logical(1))
    if (any(hits)) return(list(priority = p, reasons = rules$reason[hits]))
  }
  last <- pr[pr$order == max(pr$order), , drop = FALSE]
  list(priority = last$priority[1], reasons = last$reason[1])
}

# Info-Tech 3.1.1 artifacts with the status for this level. "Conditional"
# resolves to Required or Not needed from the condition column.
documents_for_level <- function(answers, org, level) {
  docs <- org$documents
  col <- paste0("L", level)
  status <- docs[[col]]
  note <- rep("", nrow(docs))
  for (i in seq_len(nrow(docs))) {
    if (identical(status[i], "Conditional")) {
      cond <- docs$condition[i]
      if (nzchar(cond)) {
        q <- sub(":.*$", "", cond)
        opt <- sub("^[^:]*:", "", cond)
        holds <- if (identical(opt, "@any")) {
          condition_holds(answers, q, "@any", "None|Not sure")
        } else {
          any(split_pipe(opt) %in% selected(answers, q))
        }
        status[i] <- if (holds) "Required" else "Not needed"
        note[i] <- sprintf("Depends on %s", q)
      }
    }
  }
  data.frame(document = docs$document, status = status, note = note, stringsAsFactors = FALSE)
}
