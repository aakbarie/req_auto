# The policies a change has to follow, for the plan for a coding agent.
#
# Each organization lists its policy libraries in policy_sources.csv: the
# regulator's (DHCS All Plan Letters) and its own. A library is a folder of
# Markdown, text or PDF files. Code finds the passages that bear on each
# approved requirement in two passes. Keyword search (BM25) finds candidates;
# an embedding model then keeps only those that are much closer in meaning to
# the requirement than a random passage is. Every passage is quoted from the
# file with its page. Without an embedding model, keyword search alone is
# used, with stricter thresholds, and the plan says so.
#
# Markdown may start with YAML front matter (id, title, status, issued or
# date, url) and mark pages with <!-- page N -->. PDFs are read page by page;
# a catalog.json or catalog.csv in the folder (as lhpc_kb's fetchers write)
# gives each PDF its policy number, title, status and link.

POLICY_INDEX_VERSION <- "2"
POLICY_INACTIVE <- c("superseded", "retired", "archived", "inactive", "rescinded", "withdrawn", "obsolete")
POLICY_STOP <- c(
  "a", "an", "and", "are", "as", "at", "be", "been", "being", "but", "by", "can", "could", "did", "do", "does",
  "each", "for", "from", "had", "has", "have", "he", "her", "his", "how", "i", "if", "in", "into", "is", "it",
  "its", "may", "more", "most", "must", "no", "not", "of", "on", "or", "other", "our", "she", "shall", "should",
  "so", "some", "such", "than", "that", "the", "their", "them", "then", "there", "these", "they", "this", "those",
  "to", "under", "up", "upon", "was", "we", "were", "what", "when", "where", "which", "while", "who", "whom",
  "why", "will", "with", "within", "would", "you", "your", "all", "any", "also", "per", "via", "able", "need",
  "needs", "one", "two", "new", "use", "used", "using", "make", "made", "given", "see", "know", "way", "get")

# --- sources ---------------------------------------------------------------------

# The libraries this organization uses, with ${VAR} in a path read from the
# environment. A source with no folder is kept, so the plan can say it was
# not checked.
policy_sources <- function(cfg) {
  path <- cfg$policy_sources_file %||% file.path(cfg$config_dir, "policy_sources.csv")
  if (!file.exists(path)) return(list())
  df <- read_config_csv(path)
  lapply(seq_len(nrow(df)), function(i) {
    vars <- regmatches(df$path[i], gregexpr("\\$\\{[A-Za-z0-9_]+\\}", df$path[i]))[[1]]
    p <- df$path[i]
    for (v in vars) p <- sub(v, Sys.getenv(gsub("[${}]", "", v)), p, fixed = TRUE)
    if (nzchar(p) && !grepl("^(/|~|[A-Za-z]:)", p)) p <- file.path(cfg$root, p)
    p <- path.expand(p)
    list(source = df$source[i], label = df$label[i], authority = df$authority[i] %||% "",
         path = p, ready = nzchar(df$path[i]) && nzchar(p) && dir.exists(p))
  })
}

# --- reading -----------------------------------------------------------------------

split_front_matter <- function(lines) {
  if (length(lines) > 2 && identical(trimws(lines[1]), "---")) {
    end <- which(trimws(lines[-1]) == "---")[1]
    if (!is.na(end)) {
      meta <- tryCatch(yaml::yaml.load(paste(lines[2:end], collapse = "\n")), error = function(e) list())
      return(list(meta = if (is.list(meta)) meta else list(), body = lines[-seq_len(end + 1)]))
    }
  }
  list(meta = list(), body = lines)
}

# One file as a list of pages, each a character vector of lines.
read_policy_file <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "pdf") {
    if (!requireNamespace("pdftools", quietly = TRUE)) return(NULL)
    txt <- tryCatch(pdftools::pdf_text(path), error = function(e) NULL)
    if (is.null(txt)) return(NULL)
    return(list(meta = list(), pages = lapply(txt, function(p) strsplit(p, "\n", fixed = TRUE)[[1]])))
  }
  fm <- split_front_matter(readLines(path, warn = FALSE, encoding = "UTF-8"))
  body <- fm$body
  marks <- grepl("^\\s*<!--\\s*page\\s+[0-9]+\\s*-->\\s*$", body)
  if (!any(marks)) return(list(meta = fm$meta, pages = list(body), page_numbers = 1L))
  page_no <- as.integer(sub(".*page\\s+([0-9]+).*", "\\1", body[marks]))
  grp <- cumsum(marks)
  pages <- lapply(seq_along(page_no), function(k) body[grp == k & !marks])
  list(meta = fm$meta, pages = pages, page_numbers = page_no, preface = body[grp == 0])
}

# Metadata for PDFs from a catalog keyed by file name: in the folder, or up to
# two folders above it (lhpc_kb keeps data/catalog.json for data/pdf/<plan>/).
policy_catalog <- function(dir) {
  for (d in unique(c(dir, dirname(dir), dirname(dirname(dir))))) {
    js <- file.path(d, "catalog.json"); cs <- file.path(d, "catalog.csv")
    df <- if (file.exists(js)) tryCatch(jsonlite::fromJSON(js), error = function(e) NULL)
          else if (file.exists(cs)) tryCatch(utils::read.csv(cs, stringsAsFactors = FALSE), error = function(e) NULL)
    if (is.data.frame(df) && "filename" %in% names(df)) {
      if (d != dir && "plan_id" %in% names(df)) df <- df[df$plan_id == basename(dir), , drop = FALSE]
      if (nrow(df)) return(df)
    }
  }
  NULL
}

meta_field <- function(meta, keys) {
  for (k in keys) {
    v <- meta[[k]]
    if (!is.null(v) && length(v) && !is.na(v[[1]]) && nzchar(as.character(v[[1]]))) return(as.character(v[[1]]))
  }
  ""
}

# Lines that repeat on most pages of a document are headers and footers.
drop_repeats <- function(pages) {
  if (length(pages) < 3) return(pages)
  norm <- function(x) gsub("[0-9]+", "#", tolower(trimws(x)))
  seen <- table(unlist(lapply(pages, function(p) unique(norm(p[nzchar(trimws(p))])))))
  rep_lines <- names(seen)[seen >= max(3, 0.5 * length(pages))]
  lapply(pages, function(p) p[!norm(p) %in% rep_lines])
}

# A page as passages of about 40 to 160 words, split at blank lines, each with
# the heading it falls under.
page_passages <- function(lines, heading = "") {
  out <- list(); buf <- character(0); n_buf <- 0L; head_now <- heading
  flush <- function() {
    txt <- trimws(gsub("\\s+", " ", paste(buf, collapse = " ")))
    if (nzchar(txt)) out[[length(out) + 1]] <<- list(section = head_now, text = txt)
    buf <<- character(0); n_buf <<- 0L
  }
  lines <- c(lines, "")
  is_head <- grepl("^#{1,6}\\s", lines)
  blank <- !nzchar(trimws(lines))
  n_words <- lengths(regmatches(lines, gregexpr("\\S+", lines)))
  for (j in seq_along(lines)) {
    if (is_head[j]) { flush(); head_now <- trimws(sub("^#{1,6}\\s+", "", lines[j])); next }
    if (blank[j]) { if (n_buf >= 40) flush(); next }
    buf <- c(buf, lines[j]); n_buf <- n_buf + n_words[j]
    if (n_buf >= 160) flush()
  }
  flush()
  list(passages = out, heading = head_now)
}

# Every passage of one library, from active documents only.
read_policy_library <- function(src) {
  files <- list.files(src$path, pattern = "\\.(md|markdown|txt|pdf)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  files <- files[!grepl("(^|/)(attachments|archive|old)/", sub(src$path, "", files, fixed = TRUE), ignore.case = TRUE)]
  cat_df <- policy_catalog(src$path)
  rows <- list(); skipped <- 0L; docs <- 0L; no_status <- 0L
  for (f in files) {
    doc <- read_policy_file(f)
    if (is.null(doc)) next
    meta <- doc$meta
    if (!is.null(cat_df)) {
      hit <- cat_df[cat_df$filename == basename(f), , drop = FALSE]
      if (nrow(hit)) meta <- utils::modifyList(as.list(hit[1, , drop = FALSE]), meta)
    }
    status <- tolower(meta_field(meta, c("status", "policy_status")))
    if (status %in% POLICY_INACTIVE) { skipped <- skipped + 1L; next }
    id <- meta_field(meta, c("id", "policy_number"))
    if (!nzchar(id)) id <- tools::file_path_sans_ext(basename(f))
    title <- meta_field(meta, c("title", "policy_title"))
    date <- meta_field(meta, c("issued", "date_published", "date", "effective"))
    url <- meta_field(meta, c("url", "source_url", "dhcs_url"))
    pages <- drop_repeats(doc$pages)
    nums <- doc$page_numbers %||% seq_along(pages)
    heading <- ""
    docs <- docs + 1L
    if (!nzchar(status)) no_status <- no_status + 1L   # can't be told apart from a retired one
    for (k in seq_along(pages)) {
      pp <- page_passages(pages[[k]], heading)
      heading <- pp$heading
      for (p in pp$passages) {
        if (lengths(gregexpr("\\S+", p$text)) < 25) next
        rows[[length(rows) + 1]] <- c(id, title, status, date, url, nums[k], p$section, p$text)
      }
    }
  }
  m <- if (length(rows)) matrix(unlist(rows), ncol = 8, byrow = TRUE) else matrix(character(0), ncol = 8)
  df <- data.frame(source = rep(src$source, nrow(m)), doc_id = m[, 1], title = m[, 2], status = m[, 3], date = m[, 4],
                   url = m[, 5], page = as.integer(m[, 6]), section = m[, 7], text = m[, 8], stringsAsFactors = FALSE)
  list(passages = df, documents = docs, skipped = skipped, no_status = no_status)
}

# --- index -------------------------------------------------------------------------

# Words and adjacent pairs. Short numbers stay ("72 hours"); years and long
# numbers go. A cheap stem: authorize, authorization -> authori.
policy_words <- function(x) {
  w <- unlist(strsplit(tolower(gsub("[^A-Za-z0-9]+", " ", x)), " ", fixed = TRUE))
  w <- w[nzchar(w) & !w %in% POLICY_STOP]
  w <- w[(nchar(w) >= 3 & !grepl("^[0-9]+$", w)) | grepl("^[0-9]{1,3}$", w)]
  substr(w, 1, 7)
}
policy_terms <- function(x, pairs = TRUE) {
  w <- policy_words(x)
  if (!pairs || length(w) < 2) return(w)
  c(w, paste(w[-length(w)], w[-1], sep = "_"))
}

# Words the organization treats as the same (urgent = expedited), from
# policy_synonyms.csv: one group per row, words separated by |.
policy_synonyms <- function(cfg) {
  path <- file.path(cfg$config_dir, "policy_synonyms.csv")
  if (!file.exists(path)) return(list())
  lapply(read_config_csv(path)$words, function(x) unique(policy_words(gsub("\\|", " ", x))))
}
expand_terms <- function(terms, groups) {
  extra <- unlist(lapply(groups, function(g) if (any(terms %in% g)) g))
  setdiff(unique(extra), terms)
}

build_policy_index <- function(src) {
  lib <- read_policy_library(src)
  p <- lib$passages
  toks <- lapply(paste(p$title, p$section, p$text), policy_terms)
  len <- lengths(toks)
  terms <- unlist(toks)
  f <- factor(terms)
  code <- sort(as.numeric(as.integer(f)) * 1e6 + rep(seq_along(toks), len))   # term and passage in one number
  r <- rle(code)
  tf <- data.frame(term = levels(f)[r$values %/% 1e6], doc = as.integer(r$values %% 1e6), tf = r$lengths, stringsAsFactors = FALSE)
  # A word pair in only one passage can't tell passages apart; drop it.
  pair_df <- table(tf$term[grepl("_", tf$term, fixed = TRUE)])
  tf <- tf[!tf$term %in% names(pair_df)[pair_df < 2], , drop = FALSE]
  by_term <- factor(tf$term)
  postings <- split(tf$doc, by_term)      # passages that use each term
  freqs <- split(tf$tf, by_term)          # and how often
  n <- nrow(p)
  df_t <- lengths(postings)
  list(source = src$source, label = src$label, authority = src$authority, passages = p, len = len,
       avg_len = if (n) mean(len) else 0, postings = postings, freqs = freqs,
       idf = log(1 + (n - df_t + 0.5) / (df_t + 0.5)), documents = lib$documents, skipped = lib$skipped,
       no_status = lib$no_status, built = now_stamp())
}

# A cached index per library, rebuilt when any file changes.
policy_index <- function(cfg, src) {
  files <- list.files(src$path, recursive = TRUE, full.names = TRUE)
  info <- file.info(files)
  # POLICY_INDEX_VERSION changes when the index format does, so old caches are rebuilt.
  key <- digest_string(paste(c(POLICY_INDEX_VERSION, src$path, files, info$size, as.numeric(info$mtime)), collapse = "|"))
  dir <- cfg$policy_cache %||% file.path(cfg$root, "data", "policy_index")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  cache <- file.path(dir, sprintf("%s-%s.rds", src$source, substr(key, 1, 12)))
  if (file.exists(cache)) { idx <- index_lookup(readRDS(cache)); idx$cache_file <- cache; return(idx) }
  idx <- build_policy_index(src)
  old <- list.files(dir, pattern = paste0("^", src$source, "-.*[.]rds$"), full.names = TRUE)
  unlink(old)
  saveRDS(idx, cache)
  idx <- index_lookup(idx)
  idx$cache_file <- cache
  idx
}

# A hash from term to its position, so a lookup doesn't scan every name.
index_lookup <- function(idx) {
  idx$where <- list2env(as.list(stats::setNames(seq_along(idx$postings), names(idx$postings))), hash = TRUE,
                        size = max(29L, length(idx$postings)))
  idx
}

digest_string <- function(x) {
  f <- tempfile(); on.exit(unlink(f))
  writeLines(x, f, useBytes = TRUE)
  unname(tools::md5sum(f))
}

# BM25 scores of every passage that shares a term with the query. Terms are
# weighted: the requirement's own words 1, synonyms 0.8, context 0.3. The
# score is also given as a share of the best a passage could get.
policy_scores <- function(idx, weights, k1 = 1.2, b = 0.75) {
  if (is.null(idx$where)) idx <- index_lookup(idx)
  pos <- vapply(names(weights), function(t) idx$where[[t]] %||% NA_integer_, 0L)
  weights <- weights[!is.na(pos)]; pos <- pos[!is.na(pos)]
  n <- nrow(idx$passages)
  if (!length(weights)) return(list(score = numeric(0), share = numeric(0), matched = integer(0)))
  score <- numeric(n); matched <- integer(n)
  for (j in seq_along(pos)) {
    doc <- idx$postings[[pos[j]]]; tf <- idx$freqs[[pos[j]]]; w <- weights[[j]]
    norm <- k1 * (1 - b + b * idx$len[doc] / idx$avg_len)
    score[doc] <- score[doc] + w * idx$idf[[pos[j]]] * tf * (k1 + 1) / (tf + norm)
    if (w >= 0.8 && !grepl("_", names(weights)[j], fixed = TRUE)) matched[doc] <- matched[doc] + 1L
  }
  best <- sum(weights * idx$idf[pos]) * (k1 + 1) / 2
  list(score = score, share = score / best, matched = matched)
}

query_weights <- function(text, context = character(0), groups = list()) {
  own <- unique(policy_terms(text))
  syn <- expand_terms(policy_words(text), groups)
  ctx <- setdiff(unique(context), c(own, syn))
  c(stats::setNames(rep(1, length(own)), own), stats::setNames(rep(0.8, length(syn)), syn),
    stats::setNames(rep(0.3, length(ctx)), ctx))
}

# The passages that bear on one query: strong matches only, one per
# document, at most k.
search_policies <- function(idx, query, k = 3, context = character(0), groups = list(),
                            min_terms = 3, min_share = 0.22, rel = 0.6) {
  s <- policy_scores(idx, query_weights(query, context, groups))
  if (!length(s$score)) return(idx$passages[0, ])
  ok <- which(s$matched >= min_terms & s$share >= min_share)
  if (!length(ok)) return(idx$passages[0, ])
  ok <- ok[order(-s$score[ok])]
  top <- s$score[ok[1]]
  ok <- ok[s$score[ok] >= rel * top]
  ok <- ok[!duplicated(idx$passages$doc_id[ok])]
  out <- idx$passages[utils::head(ok, k), , drop = FALSE]
  out$row <- utils::head(ok, k)
  out$score <- round(s$share[utils::head(ok, k)], 3)
  out$label <- rep(idx$label, nrow(out))
  out$authority <- rep(idx$authority, nrow(out))
  out
}

# --- meaning ----------------------------------------------------------------------

# Unit-length embeddings from the model server (Ollama, or an OpenAI-style
# /embeddings endpoint). nomic models expect a prefix saying which side is which.
embed_texts <- function(cfg, texts, kind = c("document", "query")) {
  kind <- match.arg(kind)
  model <- cfg$embed_model
  pre <- if (grepl("nomic", model)) if (kind == "query") "search_query: " else "search_document: " else ""
  base <- llm_base_url(cfg)
  ollama <- identical(cfg$llm_provider, "ollama")
  out <- NULL
  for (ch in split(texts, ceiling(seq_along(texts) / 64))) {
    body <- if (ollama) list(model = model, input = as.list(paste0(pre, ch)), truncate = TRUE, keep_alive = "30m")
            else list(model = model, input = as.list(paste0(pre, ch)))
    req <- httr2::request(paste0(base, if (ollama) "/api/embed" else "/embeddings"))
    if (!ollama) req <- httr2::req_auth_bearer_token(req, cfg$llm_api_key)
    req <- httr2::req_timeout(httr2::req_body_json(req, body, auto_unbox = TRUE), cfg$llm_timeout)
    res <- httr2::resp_body_json(httr2::req_perform(req), simplifyVector = TRUE)
    m <- if (ollama) res$embeddings else do.call(rbind, res$data$embedding)
    out <- rbind(out, m)
  }
  out / sqrt(rowSums(out^2))
}

# Embeddings of passages by row, cached beside the index for each model.
passage_vectors <- function(cfg, idx, rows) {
  path <- sub("[.]rds$", paste0("-", gsub("[^A-Za-z0-9]+", "_", cfg$embed_model), ".emb.rds"), idx$cache_file %||% tempfile(fileext = ".rds"))
  cache <- if (file.exists(path)) readRDS(path) else list(rows = integer(0), m = NULL)
  todo <- setdiff(unique(rows), cache$rows)
  if (length(todo)) {
    p <- idx$passages[todo, ]
    m <- embed_texts(cfg, paste0(p$title, ". ", p$text), "document")
    cache <- list(rows = c(cache$rows, todo), m = rbind(cache$m, m))
    saveRDS(cache, path)
  }
  cache$m[match(rows, cache$rows), , drop = FALSE]
}

# How far above a typical passage each candidate is, in standard deviations
# of the requirement's closeness to 200 passages spread over the library.
meaning_z <- function(cfg, idx, query, rows) {
  n <- nrow(idx$passages)
  base_rows <- setdiff(unique(round(seq(1, n, length.out = min(200, n)))), rows)   # the candidates aren't their own baseline
  if (length(base_rows) < 3) stop("The library is too small to compare meaning.")
  q <- embed_texts(cfg, query, "query")
  base <- drop(passage_vectors(cfg, idx, base_rows) %*% t(q))
  sim <- drop(passage_vectors(cfg, idx, rows) %*% t(q))
  (sim - mean(base)) / max(stats::sd(base), 1e-6)
}

# Is the embedding model there? One short call, so a missing model costs a
# second, not a failed plan.
embedder_ready <- function(cfg) {
  if (!nzchar(cfg$embed_model %||% "")) return("no embedding model is set (REQAUTO_EMBED_MODEL)")
  res <- tryCatch({ embed_texts(cfg, "test", "query"); "" }, error = function(e) conditionMessage(e))
  if (nzchar(res)) sprintf("the embedding model %s isn't available (%s)", cfg$embed_model, substr(res, 1, 120)) else ""
}

# --- for the plan ------------------------------------------------------------------

# What a requirement asks for, as a search: its statement and what its
# acceptance criteria expect.
requirement_query <- function(r) {
  thens <- vapply(r$acceptance %||% list(), function(a) paste(a$when %||% "", a$then %||% ""), "")
  paste(r$statement, paste(thens, collapse = " "))
}

# The passages for a set of approved requirements, numbered P1, P2... and
# linked to the requirements they were found for. Sources with no folder are
# reported, not skipped silently.
# Topic words from the request (its process and problem) that the library
# uses neither rarely nor everywhere: "authorization", not "land" or "plan".
context_terms <- function(idx, text, n = 6) {
  w <- policy_words(text)
  if (is.null(idx$where)) idx <- index_lookup(idx)
  pos <- vapply(w, function(t) idx$where[[t]] %||% NA_integer_, 0L)
  w <- w[!is.na(pos)]; pos <- pos[!is.na(pos)]
  if (!length(w)) return(character(0))
  share <- stats::setNames(lengths(idx$postings[pos]), w)[unique(w)] / max(1, nrow(idx$passages))
  ok <- names(share)[share >= 0.005 & share <= 0.15]
  counts <- table(w[w %in% ok])
  utils::head(names(sort(counts, decreasing = TRUE)), n)
}

policies_for <- function(cfg, reqs, context_text = "", per_req = 2, max_total = 12) {
  srcs <- policy_sources(cfg)
  groups <- policy_synonyms(cfg)
  no_meaning <- if (any(vapply(srcs, `[[`, FALSE, "ready"))) embedder_ready(cfg) else ""
  method <- if (nzchar(no_meaning)) sprintf("keywords only, because %s", no_meaning)
            else sprintf("keywords, then meaning (%s)", cfg$embed_model)
  status <- lapply(srcs, function(s) list(source = s$source, label = s$label, ready = s$ready, path = s$path,
                                          documents = 0L, skipped = 0L, built = ""))
  found <- list()
  for (i in seq_along(srcs)) {
    s <- srcs[[i]]
    if (!s$ready) next
    idx <- tryCatch(policy_index(cfg, s), error = function(e) e)
    if (inherits(idx, "error")) { status[[i]]$error <- conditionMessage(idx); next }
    status[[i]]$documents <- idx$documents; status[[i]]$skipped <- idx$skipped; status[[i]]$built <- idx$built
    # Documents with no status can't be told apart from retired ones.
    status[[i]]$no_status <- idx$no_status %||% 0L
    status[[i]]$method <- method
    ctx <- context_terms(idx, context_text)
    status[[i]]$context <- ctx
    for (r in reqs) {
      if (nzchar(no_meaning)) {
        hits <- search_policies(idx, requirement_query(r), k = per_req, context = ctx, groups = groups, min_terms = 4, min_share = 0.3)
      } else {
        hits <- search_policies(idx, requirement_query(r), k = 8, context = ctx, groups = groups, min_terms = 2, min_share = 0.12, rel = 0)
        if (nrow(hits)) {
          z <- tryCatch(meaning_z(cfg, idx, r$statement, hits$row), error = function(e) rep(NA_real_, nrow(hits)))
          hits$score <- round(z, 2)
          hits <- hits[!is.na(z) & z >= cfg$policy_min_z, , drop = FALSE]
          hits <- utils::head(hits[order(-hits$score), , drop = FALSE], per_req)
        }
      }
      if (nrow(hits)) { hits$req <- r$id; found[[length(found) + 1]] <- hits }
    }
  }
  if (!length(found)) return(list(passages = list(), sources = status))
  all <- do.call(rbind, found)
  key <- paste(all$source, all$doc_id, all$page, substr(all$text, 1, 60))
  best <- stats::aggregate(list(score = all$score), list(key = key), max)
  reqs_of <- tapply(all$req, key, function(x) unique(x), simplify = FALSE)
  first <- all[!duplicated(key), , drop = FALSE]
  first$score <- best$score[match(key[!duplicated(key)], best$key)]
  first <- first[order(-first$score), , drop = FALSE]
  # Keep each requirement's best passage before filling up with the rest.
  k_first <- key[!duplicated(key)][order(-first$score)]
  keep <- character(0)
  for (r in reqs) {
    mine <- k_first[vapply(k_first, function(k) r$id %in% reqs_of[[k]], logical(1))]
    if (length(mine)) keep <- union(keep, mine[1])
  }
  keep <- utils::head(union(keep, k_first), max_total)
  first <- first[match(keep, k_first), , drop = FALSE]
  passages <- lapply(seq_len(nrow(first)), function(j) {
    x <- first[j, ]
    list(id = sprintf("P%d", j), source = x$source, label = x$label, authority = x$authority, doc_id = x$doc_id,
         title = x$title, date = x$date, url = x$url, page = as.integer(x$page), section = x$section,
         text = x$text, score = x$score, requirements = unname(reqs_of[[keep[j]]]))
  })
  list(passages = passages, sources = status)
}

# A passage cut to about n words, ending at a sentence where it can.
policy_excerpt <- function(text, n = 70) {
  w <- strsplit(text, "\\s+")[[1]]
  if (length(w) <= n) return(text)
  cut <- paste(w[seq_len(n)], collapse = " ")
  stop_at <- max(gregexpr("[.;:](\\s|$)", cut)[[1]])
  if (stop_at > nchar(cut) * 0.5) substr(cut, 1, stop_at) else paste0(cut, " \u2026")
}

policy_cite <- function(p) {
  sprintf("%s%s, page %d", p$doc_id, if (nzchar(p$title %||% "")) paste0(" (", p$title, ")") else "", p$page)
}
