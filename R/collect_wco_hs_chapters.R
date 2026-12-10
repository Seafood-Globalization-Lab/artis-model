#' Download WCO HS Nomenclature chapter PDFs
#'
#' Downloads WCO Harmonized System (HS) Nomenclature chapter PDFs for one or
#' more editions and chapters to `outdir`. Edition-specific URL sub-paths and
#' filename patterns are resolved internally. HS 1996 is not available on the
#' WCO website and is skipped with a warning. All expected output paths for
#' valid editions are returned regardless of whether each file was freshly
#' downloaded or already existed.
#'
#' @details
#' ## Source
#'
#' WCO Nomenclature instruments and tools page:
#' <https://www.wcoomd.org/en/topics/nomenclature/instrument-and-tools.aspx>
#'
#' ## Edition availability
#'
#' Supported editions: `"2002"`, `"2007"`, `"2012"`, `"2017"`, `"2022"`.
#' Edition `"1996"` is not available on the WCO website and will be skipped.
#'
#' ## URL structure
#'
#' Chapter filenames encode the HS section number as a 2-digit prefix. The
#' `chapter_prefix` lookup covers only the chapters relevant to ARTIS:
#'
#' * Chapter 3, 5 → Section I (`"01"`)
#' * Chapter 15 → Section III (`"03"`)
#' * Chapter 16, 23 → Section IV (`"04"`)
#'
#' For the 2002 edition, filenames omit the year suffix (e.g. `0103e.pdf`
#' rather than `0103_2002e.pdf`).
#'
#' @param outdir Character. Path to an existing directory where PDFs will be
#'   saved. The directory must exist before calling this function.
#' @param hs_editions Character vector. HS edition years to download (e.g.
#'   `c("2007", "2012", "2017", "2022")`). Unsupported editions are skipped
#'   with a warning.
#' @param hs_chapters Integer or numeric vector. HS chapter numbers to download
#'   (e.g. `c(3, 15, 16, 23)`). Must be drawn from the supported set:
#'   3, 5, 15, 16, 23.
#' @param overwrite Logical. If `TRUE`, re-download and overwrite existing PDF
#'   files. Defaults to `FALSE`.
#'
#' @return Character vector. Full file paths to all expected PDF files for
#'   valid editions and all requested chapters, one path per
#'   edition-chapter combination. Paths are returned regardless of whether the
#'   file was freshly downloaded or already existed on disk. Editions not
#'   available on the WCO website are excluded from the return. Suitable for
#'   use as file targets in a `targets` pipeline.
#'
#' @note HS 1996 is not available on the WCO website and will always be
#'   skipped, regardless of whether it appears in `hs_editions`.
#'
#' @seealso
#' * WCO HS Nomenclature 2022 edition:
#'   <https://www.wcoomd.org/en/topics/nomenclature/instrument-and-tools/hs-nomenclature-2022-edition/hs-nomenclature-2022-edition.aspx>
#' * WCO HS previous editions:
#'   <https://www.wcoomd.org/en/topics/nomenclature/instrument-and-tools/hs_nomenclature_previous_editions.aspx>
#'
#'
#'
#' *Documentation generated with `claude-sonnet-4-5` using the
#' [`roxygen2-function-documentation`](https://github.com/Seafood-Globalization-Lab/lab-genAI-toolbox/commit/6e040e1536d22424a2e776745471aacf9127a92b)
#' skill (commit `6e040e1`).*
#'
#' @import cli
#' @import glue
#' @importFrom utils download.file
#' @export
collect_wco_hs_chapters <- function(outdir, hs_editions, hs_chapters, overwrite = FALSE) {

  # Edition URL sub-path and filename suffix behavior -----------------------
  # year_suffix: TRUE  → filename is "{stem}_{edition}e.pdf"
  #              FALSE → filename is "{stem}e.pdf" (2002 drops the year)

  edition_specs <- list(
    "2022" = list(path = "hs-nomenclature-2022/2022",                  year_suffix = TRUE),
    "2017" = list(path = "hs-nomenclature-2017/2017",                  year_suffix = TRUE),
    "2012" = list(path = "hs-nomenclature-2012/hs-2012",               year_suffix = TRUE),
    "2007" = list(path = "hs-nomenclature-older-edition/2007/hs-2007", year_suffix = TRUE),
    "2002" = list(path = "hs-nomenclature-older-edition/2002/hs-2002", year_suffix = FALSE)
  )

  # HS section prefix per chapter number ------------------------------------
  # Covers only the chapters relevant to ARTIS (03, 15, 16, 23).
  # The prefix reflects the HS section the chapter belongs to.

  chapter_prefix <- c("3" = "01", "5" = "01", "15" = "03", "16" = "04", "23" = "04")

  wco_base_url <- "https://www.wcoomd.org/-/media/wco/public/global/pdf/topics/nomenclature/instruments-and-tools"

  # Guard: outdir must exist ------------------------------------------------

  if (!dir.exists(outdir)) {
    cli::cli_abort(
      "Output directory does not exist: {.file {outdir}}. Create it before calling {.fn collect_wco_hs_chapters}."
    )
  }

  # Guard: check all requested chapters have a known prefix -----------------

  unknown_chapters <- hs_chapters[!as.character(hs_chapters) %in% names(chapter_prefix)]
  if (length(unknown_chapters) > 0) {
    cli::cli_abort(
      c(
        "Unknown HS chapter{?s}: {.val {unknown_chapters}}",
        "i" = "Supported chapters: {.val {as.integer(names(chapter_prefix))}}"
      )
    )
  }

  # Loop: edition (outer) → chapter (inner) ---------------------------------

  downloaded <- character(0)

  for (edition in hs_editions) {

    # Skip editions not available on the WCO website
    if (!edition %in% names(edition_specs)) {
      cli::cli_alert_warning(
        "HS {.val {edition}} is not available on the WCO website — skipping all chapters."
      )
      next
    }

    spec <- edition_specs[[edition]]

    for (chapter in hs_chapters) {

      prefix    <- chapter_prefix[[as.character(chapter)]]
      stem      <- glue::glue("{prefix}{sprintf('%02d', chapter)}")
      pdf_name  <- if (spec$year_suffix) glue::glue("{stem}_{edition}e.pdf") else glue::glue("{stem}e.pdf")
      url       <- glue::glue("{wco_base_url}/{spec$path}/{pdf_name}?la=en")
      filename  <- glue::glue("wco_hs_{edition}_chapter_{sprintf('%02d', chapter)}.pdf")
      dest_file <- file.path(outdir, filename)

      # Always track expected output path before any skip logic
      downloaded <- c(downloaded, dest_file)

      # Guard: skip if file already exists
      if (file.exists(dest_file)) {
        if (!overwrite) {
          cli::cli_alert_info(
            "HS {.val {edition}} chapter {.val {chapter}} PDF already exists — skipping download. \\
            Set {.arg overwrite = TRUE} to re-download. {.file {dest_file}}"
          )
          next
        }
        cli::cli_alert_warning(
          "Overwriting existing HS {.val {edition}} chapter {.val {chapter}} PDF: {.file {dest_file}}"
        )
      }

      # Download
      cli::cli_alert_info(
        "Downloading WCO HS {.val {edition}} chapter {.val {chapter}} from {.url {url}}"
      )

      tryCatch(
        utils::download.file(url, destfile = dest_file, mode = "wb", quiet = FALSE),
        error = function(e) {
          cli::cli_abort(
            c(
              "Download failed for WCO HS {.val {edition}} chapter {.val {chapter}}.",
              "URL: {.url {url}}",
              "Error: {conditionMessage(e)}"
            )
          )
        }
      )

      # Verify download
      if (!file.exists(dest_file) || file.size(dest_file) == 0) {
        cli::cli_abort(
          "Download completed but output file is missing or empty: {.file {dest_file}}"
        )
      }

      size_kb <- round(file.size(dest_file) / 1e3, 1)
      cli::cli_alert_success(
        "Downloaded WCO HS {.val {edition}} chapter {.val {chapter}} ({size_kb} KB) to {.file {dest_file}}"
      )
    }
  }

  downloaded
}
