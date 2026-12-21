# Renders the BRD from the organization's Quarto template. No Shiny dependency.
#
# The template lives in config/<org>/templates/: brd.qmd (the document),
# _brd.R (helpers it uses) and reference.docx (the Word styles). The app
# writes the request's data to brd-data.json and calls the Quarto CLI, so an
# organization changes the BRD by editing the template, not the app.

find_quarto <- function(cfg) {
  candidates <- c(
    cfg$quarto %||% "",
    Sys.which("quarto"),
    "/opt/quarto/bin/quarto",
    "/usr/local/bin/quarto",
    "/usr/bin/quarto",
    "/Applications/quarto/bin/quarto",
    "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto"
  )
  for (path in candidates[nzchar(candidates)]) if (file.exists(path)) return(normalizePath(path))
  ""
}

template_dir <- function(cfg) file.path(cfg$config_dir, "templates")

BRD_FORMATS <- c(docx = "docx", pdf = "typst")

# format: "docx" (Word, the Alliance standard) or "pdf" (via Typst, bundled
# with Quarto; no LaTeX needed).
render_brd <- function(rec, org, cfg, path, format = "docx") {
  quarto <- find_quarto(cfg)
  if (!nzchar(quarto)) stop("Quarto isn't installed on this server, so the BRD can't be built. See README.md.")
  to <- BRD_FORMATS[[format]]
  src <- template_dir(cfg)
  if (!file.exists(file.path(src, "brd.qmd"))) stop("The BRD template is missing: ", file.path(src, "brd.qmd"))
  work <- tempfile("brd")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  file.copy(list.files(src, full.names = TRUE), work, recursive = TRUE)
  jsonlite::write_json(brd_data(rec, org), file.path(work, "brd-data.json"),
                       auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE, digits = NA)
  out_name <- paste0("brd.", format)
  env <- c(QUARTO_R = file.path(R.home("bin")), R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  res <- processx::run(quarto, c("render", "brd.qmd", "--to", to, "-P", "data:brd-data.json", "--output", out_name),
                       wd = work, error_on_status = FALSE, timeout = 240, env = c("current", env))
  built <- file.path(work, out_name)
  if (res$status != 0 || !file.exists(built)) {
    tail_lines <- utils::tail(strsplit(paste(res$stderr, res$stdout), "\n")[[1]], 12)
    stop("Quarto couldn't build the BRD.\n", paste(tail_lines, collapse = "\n"))
  }
  file.copy(built, path, overwrite = TRUE)
  invisible(path)
}

write_brd <- function(rec, org, path, cfg = NULL, format = "docx") {
  cfg <- cfg %||% reqauto_config()
  render_brd(rec, org, cfg, path, format)
}
