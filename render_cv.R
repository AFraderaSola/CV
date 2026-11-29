# CV build entry point ---------------------------------------------------------
#
# Run this file from the repository root with `source("render_cv.R")`.
# Configuration is supplied through environment variables so the same command
# works in Positron, RStudio, and a terminal:
#
#   CV_VARIANT     academic (default), industry, or all
#   CV_RENDER_DATE ISO date used in the filename, for example 2026-11-29
#   CV_OUTPUT_STEM custom filename without an extension; single variant only
#   PAGEDOWN_BROWSER path/name of a Chrome or Chromium executable
#
# Each selected variant produces a self-contained HTML file and an A4 PDF in
# `output/`. The HTML is rendered first; the PDF uses a temporary HTML file with
# `pdf_mode = TRUE` so print-only layout adjustments can be applied.

project_root <- normalizePath(".", winslash = "/", mustWork = TRUE)

if (!requireNamespace("renv", quietly = TRUE)) {
  stop(
    "This project uses renv. Install it with install.packages('renv'), ",
    "then run renv::restore().",
    call. = FALSE
  )
}

active_project <- tryCatch(renv::project(), error = function(...) NULL)
if (is.null(active_project) ||
    !identical(normalizePath(active_project, winslash = "/"), project_root)) {
  renv::load(project = project_root)
}

renv_state <- renv::status(project = project_root)
if (!isTRUE(renv_state$synchronized)) {
  stop(
    "The renv library is not synchronized with renv.lock. ",
    "Run renv::restore() and try again.",
    call. = FALSE
  )
}

render_date <- as.Date(Sys.getenv("CV_RENDER_DATE", unset = as.character(Sys.Date())))
output_dir <- file.path(project_root, "output")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

browser <- Sys.getenv("PAGEDOWN_BROWSER", unset = "")
macos_chrome <- "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
if (!nzchar(browser)) {
  browser <- if (file.exists(macos_chrome)) macos_chrome else "google-chrome"
}

variant_config <- list(
  academic = list(template = "cv.Rmd", suffix = "academic"),
  industry = list(template = "cv_industry.Rmd", suffix = "industry")
)

requested_variant <- Sys.getenv("CV_VARIANT", unset = "academic")
variants <- if (identical(requested_variant, "all")) {
  names(variant_config)
} else {
  requested_variant
}

unknown_variants <- setdiff(variants, names(variant_config))
if (length(unknown_variants) > 0L) {
  stop(
    "Unknown CV_VARIANT: ", paste(unknown_variants, collapse = ", "),
    ". Use academic, industry, or all.",
    call. = FALSE
  )
}

custom_output_stem <- Sys.getenv("CV_OUTPUT_STEM", unset = "")
if (nzchar(custom_output_stem) && length(variants) > 1L) {
  stop(
    "CV_OUTPUT_STEM can only be used when rendering one variant.",
    call. = FALSE
  )
}

render_cv_variant <- function(variant) {
  # Resolve a deterministic output name unless the caller supplied one.
  config <- variant_config[[variant]]
  output_stem <- if (nzchar(custom_output_stem)) {
    custom_output_stem
  } else {
    paste(format(render_date, "%Y%m%d"), "cv", config$suffix, sep = "_")
  }

  render_params <- list(
    pdf_mode = FALSE,
    cv_date = render_date,
    cv_variant = variant
  )

  rmarkdown::render(
    config$template,
    params = render_params,
    output_file = paste0(output_stem, ".html"),
    output_dir = output_dir
  )

  tmp_html_cv_loc <- fs::file_temp(ext = ".html")
  on.exit(unlink(tmp_html_cv_loc), add = TRUE)

  # Re-render with print-specific parameters before handing the page to Chrome.
  render_params$pdf_mode <- TRUE
  rmarkdown::render(
    config$template,
    params = render_params,
    output_file = tmp_html_cv_loc
  )

  pagedown::chrome_print(
    input = tmp_html_cv_loc,
    output = file.path(output_dir, paste0(output_stem, ".pdf")),
    browser = browser
  )

  invisible(file.path(output_dir, paste0(output_stem, c(".html", ".pdf"))))
}

invisible(lapply(variants, render_cv_variant))

