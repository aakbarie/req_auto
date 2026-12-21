# The fixed question set: loading, answer validation and display.
# No Shiny dependency.

load_questions <- function(path) {
  df <- read_config_csv(path)
  df <- df[order(as.integer(df$order)), , drop = FALSE]
  lapply(seq_len(nrow(df)), function(i) {
    r <- df[i, ]
    list(
      qid = r$qid,
      key = r$key %||% "",
      order = as.integer(r$order),
      section = r$section,
      text = r$text,
      help = r$help,
      type = r$type,
      options = split_pipe(r$options),
      required = toupper(r$required) %in% c("TRUE", "T", "YES", "1"),
      detail_options = split_pipe(r$detail_options),
      detail_label = r$detail_label,
      feeds = r$feeds
    )
  })
}

question_by_id <- function(questions, qid) {
  questions[[match(qid, vapply(questions, `[[`, "", "qid"))]]
}

# Code refers to questions by their meaning (key), never by number, so each
# organization can number and word its questions as it likes.
question_by_key <- function(questions, key) {
  i <- match(key, vapply(questions, function(q) q$key %||% "", ""))
  if (is.na(i)) NULL else questions[[i]]
}
qid_for <- function(org, key) (question_by_key(org$questions, key) %||% list(qid = NA_character_))$qid
answer_values <- function(answers, org, key) {
  q <- question_by_key(org$questions, key)
  if (is.null(q)) character(0) else chr((answers[[q$qid]] %||% list())$value)
}
answer_string <- function(answers, org, key) {
  q <- question_by_key(org$questions, key)
  if (is.null(q)) return("")
  a <- answers[[q$qid]] %||% empty_answer()
  if (!length(chr(a$value))) "" else answer_text(q, a)
}

empty_answer <- function() list(value = character(0), detail = "")

# Problems with one answer, as sentences. Empty when the answer is fine.
answer_problems <- function(q, answer) {
  value <- chr(answer$value)
  value <- value[nzchar(trimws(value))]
  detail <- trimws(answer$detail %||% "")
  if (!length(value)) {
    return(if (isTRUE(q$required)) "Please answer this question." else character(0))
  }
  problems <- character(0)
  if (q$type %in% c("single", "multi")) {
    unknown <- setdiff(value, q$options)
    if (length(unknown)) problems <- c(problems, "That answer is not one of the choices.")
    if (q$type == "single" && length(value) > 1) problems <- c(problems, "Choose one answer.")
    if (q$type == "multi") {
      exclusive <- intersect(value, c("None", "Not sure"))
      if (length(exclusive) && length(value) > 1) {
        problems <- c(problems, sprintf("'%s' can't be combined with other choices.", exclusive[1]))
      }
    }
    if (length(intersect(value, q$detail_options)) && !nzchar(detail)) {
      problems <- c(problems, sprintf("Please fill in: %s.", q$detail_label %||% "details"))
    }
  }
  if (q$type %in% c("text", "name")) {
    if (nchar(trimws(paste(value, collapse = " "))) < 2) problems <- c(problems, "Please answer this question.")
    if (nchar(paste(value, collapse = " ")) > 1000) problems <- c(problems, "Please keep this under 1,000 characters.")
  }
  problems
}

validate_answers <- function(questions, answers) {
  out <- list()
  for (q in questions) {
    p <- answer_problems(q, answers[[q$qid]] %||% empty_answer())
    if (length(p)) out[[q$qid]] <- p
  }
  out
}

# The employee's own words: the problem, spelled out, and the genie wishlist.
problem_problems <- function(requester, problem) {
  problems <- character(0)
  if (nchar(trimws(requester %||% "")) < 2) problems <- c(problems, "Please enter your name.")
  n <- nchar(trimws(problem %||% ""))
  if (n < 40) problems <- c(problems, "Please spell out the problem in at least a couple of sentences.")
  if (n > 6000) problems <- c(problems, "Please keep the problem under 6,000 characters.")
  problems
}

wishlist_problems <- function(wishlist) {
  n <- nchar(trimws(wishlist %||% ""))
  if (n < 20) return("Please make at least one wish. A sentence is enough.")
  if (n > 6000) return("Please keep the wishlist under 6,000 characters.")
  character(0)
}

narrative_problems <- function(requester, problem, wishlist) {
  c(problem_problems(requester, problem), wishlist_problems(wishlist))
}

answer_text <- function(q, answer) {
  value <- chr(answer$value)
  if (!length(value)) return("(not answered)")
  txt <- paste(value, collapse = "; ")
  detail <- trimws(answer$detail %||% "")
  if (nzchar(detail)) txt <- paste0(txt, " (", detail, ")")
  txt
}

answers_table <- function(questions, answers) {
  data.frame(
    Question = vapply(questions, function(q) paste0(q$qid, ". ", q$text), ""),
    Answer = vapply(questions, function(q) answer_text(q, answers[[q$qid]] %||% empty_answer()), ""),
    stringsAsFactors = FALSE
  )
}
