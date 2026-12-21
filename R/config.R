# Configuration: environment settings and the organization's config folder.
# No Shiny dependency.

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x)) || identical(x, "")) y else x
}

# Character vector from anything JSON gave back (NULL, scalar, list).
chr <- function(x) {
  if (is.null(x)) return(character(0))
  out <- as.character(unlist(x, use.names = FALSE))
  out[!is.na(out)]
}

load_dotenv <- function(path) {
  if (!file.exists(path)) return(invisible(FALSE))
  lines <- trimws(readLines(path, warn = FALSE))
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  for (line in lines) {
    eq <- regexpr("=", line, fixed = TRUE)
    if (eq < 2) next
    key <- trimws(substr(line, 1, eq - 1))
    value <- trimws(substr(line, eq + 1, nchar(line)))
    value <- sub("^[\"']", "", sub("[\"']$", "", value))
    if (!nzchar(Sys.getenv(key))) do.call(Sys.setenv, stats::setNames(list(value), key))
  }
  invisible(TRUE)
}

reqauto_config <- function(root = getwd()) {
  root <- normalizePath(root, winslash = "/", mustWork = FALSE)
  load_dotenv(file.path(root, ".env"))
  org <- Sys.getenv("REQAUTO_ORG", "alliance")
  list(
    root = root,
    org = org,
    config_dir = Sys.getenv("REQAUTO_CONFIG_DIR", file.path(root, "config", org)),
    data_dir = Sys.getenv("REQAUTO_DATA_DIR", file.path(root, "data", "requests")),
    llm_enabled = !identical(Sys.getenv("REQAUTO_LLM_ENABLED", "1"), "0"),
    llm_provider = Sys.getenv("REQAUTO_LLM_PROVIDER", "ollama"),
    llm_url = Sys.getenv("REQAUTO_LLM_URL", "http://127.0.0.1:11434"),
    llm_model = Sys.getenv("REQAUTO_LLM_MODEL", "qwen3.5:9b"),
    llm_api_key = Sys.getenv("REQAUTO_LLM_API_KEY", "local"),
    llm_temperature = as.numeric(Sys.getenv("REQAUTO_LLM_TEMPERATURE", "0.1")),
    llm_num_ctx = as.integer(Sys.getenv("REQAUTO_LLM_NUM_CTX", "32768")),
    llm_think = identical(Sys.getenv("REQAUTO_LLM_THINK", "0"), "1"),
    llm_timeout = as.numeric(Sys.getenv("REQAUTO_LLM_TIMEOUT", "900")),
    quarto = Sys.getenv("REQAUTO_QUARTO", ""),
    # The plan's policy check: an embedding model to confirm keyword hits by
    # meaning ("" turns it off), and how far above a random passage a hit
    # must be, in standard deviations.
    embed_model = Sys.getenv("REQAUTO_EMBED_MODEL", "nomic-embed-text"),
    policy_min_z = as.numeric(Sys.getenv("REQAUTO_POLICY_MIN_Z", "3.5")),
    policy_cache = Sys.getenv("REQAUTO_POLICY_CACHE", file.path(root, "data", "policy_index"))
  )
}

read_config_csv <- function(path) {
  if (!file.exists(path)) stop("Missing config file: ", path)
  df <- utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                        na.strings = character(0), check.names = FALSE)
  df[] <- lapply(df, function(col) if (is.character(col)) trimws(col) else col)
  df
}

split_pipe <- function(x) {
  x <- x %||% ""
  if (!nzchar(x)) return(character(0))
  trimws(strsplit(x, "|", fixed = TRUE)[[1]])
}

# Everything the app needs to know about one organization.
load_org <- function(cfg) {
  dir <- cfg$config_dir
  list_values <- function(name) read_config_csv(file.path(dir, "lists", name))$value
  org <- list(
    name = cfg$org,
    questions = load_questions(file.path(dir, "questions.csv")),
    levels = read_config_csv(file.path(dir, "levels.csv")),
    dimensions = read_config_csv(file.path(dir, "dimensions.csv")),
    profiles = read_config_csv(file.path(dir, "level_profiles.csv")),
    documents = read_config_csv(file.path(dir, "documents.csv")),
    priorities = read_config_csv(file.path(dir, "priorities.csv")),
    columns = read_config_csv(file.path(dir, "requirement_columns.csv")),
    roles = read_config_csv(file.path(dir, "roles.csv")),
    change_control = read_config_csv(file.path(dir, "change_control.csv")),
    requirement_types = list_values("requirement_types.csv"),
    scope_categories = list_values("scope_categories.csv"),
    priority_values = list_values("priority_values.csv")
  )
  validate_org(org)
  org
}

validate_org <- function(org) {
  problems <- character(0)
  qids <- vapply(org$questions, `[[`, "", "qid")
  if (length(qids) != 20) problems <- c(problems, sprintf("Expected 20 questions, found %d.", length(qids)))
  for (i in seq_len(nrow(org$levels))) {
    row <- org$levels[i, ]
    parts_q <- strsplit(row$qid, "+", fixed = TRUE)[[1]]
    parts_o <- strsplit(row$option, "+", fixed = TRUE)[[1]]
    if (length(parts_q) != length(parts_o)) {
      problems <- c(problems, sprintf("levels.csv row %d: question and option parts differ.", i))
      next
    }
    for (k in seq_along(parts_q)) {
      q <- org$questions[[match(parts_q[k], qids)]]
      if (is.null(q)) {
        problems <- c(problems, sprintf("levels.csv row %d: unknown question %s.", i, parts_q[k]))
      } else if (!startsWith(parts_o[k], "@") && !parts_o[k] %in% q$options) {
        problems <- c(problems, sprintf("levels.csv row %d: '%s' is not an answer to %s.", i, parts_o[k], q$qid))
      }
    }
  }
  if (!all(org$dimensions$dimension %in% org$levels$dimension)) {
    problems <- c(problems, "Every dimension in dimensions.csv needs rows in levels.csv.")
  }
  if (!identical(sort(as.integer(org$profiles$level)), 1:5)) {
    problems <- c(problems, "level_profiles.csv must define levels 1 to 5.")
  }
  keys <- vapply(org$questions, function(q) q$key %||% "", "")
  missing <- setdiff(c("department", "current_process", "success_measure", "approver"), keys)
  if (length(missing)) {
    problems <- c(problems, sprintf("questions.csv needs questions with these keys: %s.", paste(missing, collapse = ", ")))
  }
  if (nrow(org$columns) != 19) {
    problems <- c(problems, sprintf("requirement_columns.csv should list 19 columns, found %d.", nrow(org$columns)))
  }
  if (length(problems)) stop(paste(c("Organization config is invalid:", problems), collapse = "\n"))
  invisible(TRUE)
}
