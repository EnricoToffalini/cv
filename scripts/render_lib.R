find_quarto <- function() {
  path <- Sys.which("quarto")
  if (!nzchar(path)) stop("Quarto is not available on PATH", call. = FALSE)
  unname(path)
}

render_variant <- function(lang, level, format = c("html", "pdf"), root = ".") {
  allowed_lang <- c("it", "en")
  allowed_level <- c("full", "short")
  allowed_format <- c("html", "pdf")
  if (!lang %in% allowed_lang) stop("Invalid --lang. Allowed: it, en", call. = FALSE)
  if (!level %in% allowed_level) stop("Invalid --level. Allowed: full, short", call. = FALSE)
  if (any(!format %in% allowed_format)) stop("Invalid --format. Allowed: html, pdf, both", call. = FALSE)
  quarto <- find_quarto()
  old <- setwd(root)
  on.exit(setwd(old), add = TRUE)
  system_root <- Sys.getenv("SystemRoot", "C:/Windows")
  latex <- Sys.which("lualatex")
  essential_path <- unique(c(
    dirname(quarto),
    file.path(R.home("bin")),
    if (nzchar(latex)) dirname(latex) else character(),
    file.path(system_root, "System32"),
    system_root,
    file.path(system_root, "System32", "WindowsPowerShell", "v1.0")
  ))
  Sys.setenv(PATH = paste(essential_path, collapse = .Platform$path.sep))
  Sys.setenv(
    QUARTO_R = file.path(R.home("bin"), "R.exe"),
    R_USER = normalizePath(getwd(), winslash = "/", mustWork = TRUE),
    R_LIBS_USER = paste(.libPaths(), collapse = .Platform$path.sep)
  )
  Sys.setenv(
    R_PROFILE_USER = normalizePath(file.path(getwd(), ".Rprofile"), winslash = "/", mustWork = FALSE),
    R_ENVIRON_USER = ""
  )
  for (target in format) {
    output_dir <- file.path("dist", target)
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    output_name <- paste0("cv-", lang, "-", level, ".", target)
    args <- c(
      "render", "cv.qmd", "--to", target,
      "-P", paste0("lang:", lang),
      "-P", paste0("level:", level),
      "-M", paste0("lang:", lang),
      "--output", output_name,
      "--output-dir", output_dir
    )
    message("Rendering ", lang, "/", level, " -> ", target)
    status <- system2(quarto, args = args)
    if (!identical(status, 0L)) stop("Quarto rendering failed for ", lang, "/", level, "/", target, call. = FALSE)
  }
  invisible(TRUE)
}

assemble_static_site <- function(root = ".") {
  html_dir <- file.path(root, "dist", "html")
  pdf_dir <- file.path(root, "dist", "pdf")
  index_source <- file.path(html_dir, "cv-en-full.html")
  if (!file.exists(index_source)) stop("Cannot create site homepage: cv-en-full.html is missing", call. = FALSE)
  file.copy(index_source, file.path(html_dir, "index.html"), overwrite = TRUE)

  site_pdf_dir <- file.path(html_dir, "pdf")
  dir.create(site_pdf_dir, recursive = TRUE, showWarnings = FALSE)
  pdfs <- list.files(pdf_dir, pattern = "^cv-(it|en)-(full|short)[.]pdf$", full.names = TRUE)
  if (length(pdfs)) file.copy(pdfs, site_pdf_dir, overwrite = TRUE)

  # Quarto's automatically generated "Other Formats" link cannot infer the
  # separately rendered PDF filename, so it otherwise points back to the HTML.
  html_files <- list.files(html_dir, pattern = "^(index|cv-(it|en)-(full|short))[.]html$", full.names = TRUE)
  for (html_file in html_files) {
    name <- basename(html_file)
    variant <- if (identical(name, "index.html")) "en-full" else sub("^cv-(it|en)-(full|short)[.]html$", "\\1-\\2", name)
    pdf_href <- paste0("pdf/cv-", variant, ".pdf")
    contents <- paste(readLines(html_file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    contents <- gsub(
      '(<div class="quarto-alternate-formats">.*?<a href=")[^"]+("[^>]*>.*?</a>)',
      paste0("\\1", pdf_href, "\\2"),
      contents,
      perl = TRUE
    )
    writeLines(contents, html_file, useBytes = TRUE)
  }
  invisible(TRUE)
}

# Copy the full English PDF into the personal website (Quarto project with
# output-dir docs): source assets/ for future renders, docs/assets/ so that a
# commit+push publishes it without re-rendering the website.
export_to_website <- function(root = ".", site_dir = "C:/enricotoffalini.github.io") {
  pdf <- file.path(root, "dist", "pdf", "cv-en-full.pdf")
  if (!dir.exists(site_dir)) {
    warning("ALERT: website folder not found (", site_dir, "): CV PDF not exported there.", call. = FALSE, immediate. = TRUE)
    return(invisible(FALSE))
  }
  if (!file.exists(pdf)) {
    warning("ALERT: ", pdf, " is missing: CV PDF not exported to the website.", call. = FALSE, immediate. = TRUE)
    return(invisible(FALSE))
  }
  targets <- file.path(site_dir, c("assets", "docs/assets"), "ToffaliniCV.pdf")
  for (target in targets) {
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(pdf, target, overwrite = TRUE)) stop("Cannot copy CV PDF to ", target, call. = FALSE)
    message("Copied cv-en-full.pdf -> ", target)
  }
  invisible(TRUE)
}

parse_cli_args <- function(args) {
  result <- list()
  i <- 1L
  while (i <= length(args)) {
    key <- args[[i]]
    if (!startsWith(key, "--") || i == length(args)) stop("Arguments must be provided as --name value", call. = FALSE)
    result[[sub("^--", "", key)]] <- args[[i + 1L]]
    i <- i + 2L
  }
  result
}
