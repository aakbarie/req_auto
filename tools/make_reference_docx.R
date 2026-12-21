# Builds config/<org>/templates/reference.docx, the Word styles Quarto uses
# for the BRD. Starts from pandoc's default and restyles it: Arial throughout,
# near-black headings, a quiet table style, quotes with a blue rule.
# Run from the repository root:  Rscript tools/make_reference_docx.R [org]

args <- commandArgs(trailingOnly = TRUE)
org <- if (length(args)) args[1] else "alliance"
root <- normalizePath(".")
source(file.path(root, "R", "config.R"))
source(file.path(root, "R", "quarto.R"))
quarto <- find_quarto(list(quarto = Sys.getenv("REQAUTO_QUARTO", "")))
if (!nzchar(quarto)) stop("Quarto isn't installed. See README.md.")

work <- tempfile("refdoc"); dir.create(work)
base <- file.path(work, "base.docx")
system2(quarto, c("pandoc", "-o", shQuote(base), "--print-default-data-file", "reference.docx"))
unzipped <- file.path(work, "x"); utils::unzip(base, exdir = unzipped)
styles_path <- file.path(unzipped, "word", "styles.xml")
s <- paste(readLines(styles_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

INK <- "1D1D1F"; MUTED <- "6E6E73"; ACCENT <- "0071E3"; RULE <- "D2D2D7"
font <- 'w:ascii="Arial" w:eastAsia="Arial" w:hAnsi="Arial" w:cs="Arial"'
# Every font reference, theme-based or partial, becomes Arial; some readers
# (Quick Look, older Word viewers) don't resolve theme fonts or docDefaults.
s <- gsub('<w:rFonts[^>]*/>', sprintf('<w:rFonts %s />', font), s, perl = TRUE)
s <- gsub('<w:color w:val="[0-9A-Fa-f]{6}"[^/]*/>', sprintf('<w:color w:val="%s" />', INK), s, perl = TRUE)

style_block <- function(s, id) regmatches(s, regexpr(sprintf('(?s)<w:style [^>]*w:styleId="%s".*?</w:style>', id), s, perl = TRUE))
set_style <- function(s, id, fn) { old <- style_block(s, id); sub(old, fn(old), s, fixed = TRUE) }
size <- function(block, half_points) {
  block <- gsub('<w:sz w:val="[0-9]+" />', sprintf('<w:sz w:val="%d" />', half_points), block)
  gsub('<w:szCs w:val="[0-9]+" />', sprintf('<w:szCs w:val="%d" />', half_points), block)
}

# Body 10.5 pt, a little more line space.
s <- sub('<w:sz w:val="24" />\\s*<w:szCs w:val="24" />', '<w:sz w:val="21" />\n<w:szCs w:val="21" />', s)
s <- sub('<w:spacing w:after="200" />', '<w:spacing w:after="140" w:line="288" w:lineRule="auto" />', s, fixed = TRUE)

for (h in list(c("Heading1", 34), c("Heading2", 26), c("Heading3", 22), c("Heading4", 21))) {
  s <- set_style(s, h[1], function(b) {
    b <- size(b, as.integer(h[2]))
    if (!grepl("<w:b />", b, fixed = TRUE)) b <- sub("<w:rPr>", "<w:rPr>\n<w:b />", b, fixed = TRUE)
    gsub("<w:i />", "", b, fixed = TRUE)
  })
}
s <- set_style(s, "Title", function(b) gsub("<w:b />", "", size(b, 52), fixed = TRUE))
s <- set_style(s, "Subtitle", function(b) {
  b <- size(b, 26)
  gsub(sprintf('<w:color w:val="%s" />', INK), sprintf('<w:color w:val="%s" />', MUTED), b, fixed = TRUE)
})
s <- set_style(s, "BlockText", function(b) {
  b <- sub("<w:pPr>", sprintf('<w:pPr>\n<w:pBdr><w:left w:val="single" w:sz="18" w:space="10" w:color="%s" /></w:pBdr>\n<w:ind w:left="240" w:right="0" />', ACCENT), b, fixed = TRUE)
  b
})
s <- set_style(s, "Hyperlink", function(b) gsub(sprintf('<w:color w:val="%s" />', INK), sprintf('<w:color w:val="%s" />', ACCENT), b, fixed = TRUE))
s <- set_style(s, "Table", function(b) {
  b <- sub("<w:tblPr>", sprintf(paste0('<w:tblPr>\n<w:tblBorders><w:insideH w:val="single" w:sz="4" w:space="0" w:color="%s" />',
                                        '<w:bottom w:val="single" w:sz="4" w:space="0" w:color="%s" /></w:tblBorders>'), RULE, RULE), b, fixed = TRUE)
  b <- gsub('<w:top w:w="0" w:type="dxa" />', '<w:top w:w="70" w:type="dxa" />', b, fixed = TRUE)
  b <- gsub('<w:bottom w:w="0" w:type="dxa" />', '<w:bottom w:w="70" w:type="dxa" />', b, fixed = TRUE)
  sub('<w:tblStylePr w:type="firstRow">\\s*<w:tcPr>\\s*<w:tcBorders>\\s*<w:bottom w:val="single"/>',
      sprintf('<w:tblStylePr w:type="firstRow">\n<w:rPr><w:b /><w:color w:val="%s" /><w:sz w:val="18" /></w:rPr>\n<w:tcPr>\n<w:tcBorders>\n<w:bottom w:val="single" w:sz="8" w:color="%s"/>', MUTED, INK), b, perl = TRUE)
})
s <- set_style(s, "Normal", function(b) sub("<w:qFormat />", sprintf('<w:qFormat />\n<w:rPr><w:rFonts %s /><w:color w:val="%s" /><w:sz w:val="21" /><w:szCs w:val="21" /></w:rPr>', font, INK), b, fixed = TRUE))
writeLines(s, styles_path, useBytes = TRUE)

out <- file.path(root, "config", org, "templates", "reference.docx")
old <- setwd(unzipped)
files <- list.files(".", recursive = TRUE, all.files = TRUE, no.. = TRUE)
utils::zip(file.path(work, "ref.docx"), files, flags = "-q -X -r")
setwd(old)
invisible(file.copy(file.path(work, "ref.docx"), out, overwrite = TRUE))
cat("Wrote", out, "\n")
