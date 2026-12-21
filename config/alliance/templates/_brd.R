# Helpers for brd.qmd. Each one writes Markdown; chunks use results: asis.
# Everything from the request is escaped, so an employee's words can never
# turn into formatting or code.

`%||%` <- function(x, y) if (is.null(x) || !length(x) || identical(x, "")) y else x
txt <- function(x) paste(unlist(x), collapse = " ")
has <- function(x) length(x) > 0 && any(nzchar(unlist(x)))

esc <- function(x) {
  x <- gsub("[\r\n]+", " ", txt(x))
  x <- gsub("([\\\\`*_{}\\[\\]<>#|$@~^])", "\\\\\\1", x, perl = TRUE)
  sub("^(\\s*)([0-9]+)([.)])", "\\1\\2\\\\\\3", sub("^(\\s*)([-+])", "\\1\\\\\\2", x))
}
out <- function(...) cat(..., "\n\n", sep = "")
para <- function(x) if (has(x)) out(esc(x))
muted <- function(x) if (has(x)) out("*", esc(x), "*")
kv <- function(k, v) if (has(v)) out("**", k, "** ", esc(v))
heading <- function(text, level = 2) out(strrep("#", level), " ", text)
bullets <- function(x) if (has(x)) out(paste0("- ", vapply(unlist(x), esc, ""), collapse = "\n"))
numbered <- function(x) if (has(x)) out(paste0(seq_along(unlist(x)), ". ", vapply(unlist(x), esc, ""), collapse = "\n"))
quoted <- function(x) if (has(x)) out("> ", esc(x))
none <- function(x = "None.") muted(x)

# A pipe table. widths are relative; the long rule line makes pandoc use them.
table_md <- function(header, rows, widths = rep(1, length(header))) {
  if (!length(rows)) return(invisible())
  dashes <- pmax(3, round(110 * widths / sum(widths)))
  line <- function(cells) paste0("| ", paste(cells, collapse = " | "), " |")
  body <- vapply(rows, function(r) line(vapply(r, esc, "")), "")
  out(paste(c(line(header), paste0("|", paste(strrep("-", dashes), collapse = "|"), "|"), body), collapse = "\n"))
}

questions_text <- function(q) if (has(q)) paste0(" (", paste(unlist(q), collapse = ", "), ")") else ""
