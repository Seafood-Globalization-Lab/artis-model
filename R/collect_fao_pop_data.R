#' Download FAO Annual Population data
#'
#' Downloads the FAOSTAT Annual Population zip archive to `outdir`. Because the
#' FAOSTAT download URL is static (no version embedded), the download date is
#' encoded directly in the output filename for versioning. If the destination
#' file already exists and `overwrite` is `FALSE`, the download is skipped and
#' the existing path is returned.
#'
#' @details
#' ## Source
#'
#' Data page: <https://www.fao.org/faostat/en/#data/OA>
#'
#' Static download URL:
#' `https://bulks-faostat.fao.org/production/Population_E_All_Data.zip`
#'
#' The output filename encodes the download date as
#' `Population_E_All_Data_{download_date}.zip`.
#'
#' @param outdir Character. Path to an existing directory where the zip file
#'   will be saved. The directory must exist before calling this function.
#' @param download_date Character. Date string used to version the output
#'   filename (e.g. `"2026_06_01"`). Defaults to today's date formatted as
#'   `"%Y_%m_%d"`.
#' @param overwrite Logical. If `TRUE`, re-download and overwrite an existing
#'   zip file. Defaults to `FALSE`.
#'
#' @return Character scalar. The full file path to the downloaded zip archive.
#'   Returned whether the file was freshly downloaded or already existed on
#'   disk. Suitable for use as a file target in a `targets` pipeline.
#'
#' @seealso
#' * FAOSTAT Annual Population data page: <https://www.fao.org/faostat/en/#data/OA>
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
collect_fao_pop_data <- function(outdir,
                                 download_date = format(Sys.Date(), "%Y_%m_%d"),
                                 overwrite = FALSE) {

  # Construct paths and URL -------------------------------------------------
  # The FAOSTAT download URL is static (no version in URL). Versioning is
  # encoded directly in the filename using the download date.

  filename  <- glue::glue("Population_E_All_Data_{download_date}.zip")
  dest_file <- file.path(outdir, filename)
  url       <- "https://bulks-faostat.fao.org/production/Population_E_All_Data.zip"

  # Guard: outdir must exist ------------------------------------------------

  if (!dir.exists(outdir)) {
    cli::cli_abort(
      "Output directory does not exist: {.file {outdir}}. Create it before calling {.fn collect_fao_pop_data}."
    )
  }

  # Guard: skip if file already exists --------------------------------------

  if (file.exists(dest_file)) {
    if (!overwrite) {
      cli::cli_alert_info(
        "FAO population zip already exists for {.val {download_date}} — skipping download. \\
        Set {.arg overwrite = TRUE} to re-download. {.file {dest_file}}"
      )
      return(dest_file)
    }
    cli::cli_alert_warning(
      "Overwriting existing FAO population zip: {.file {dest_file}}"
    )
  }

  # Download ----------------------------------------------------------------

  cli::cli_alert_info("Downloading FAO Annual Population ({.val {download_date}}) from {.url {url}}")

  tryCatch(
    utils::download.file(url, destfile = dest_file, mode = "wb", quiet = FALSE),
    error = function(e) {
      cli::cli_abort(
        c(
          "Download failed for FAO Annual Population.",
          "URL: {.url {url}}",
          "Error: {conditionMessage(e)}"
        )
      )
    }
  )

  # Verify download ---------------------------------------------------------

  if (!file.exists(dest_file) || file.size(dest_file) == 0) {
    cli::cli_abort(
      "Download completed but output file is missing or empty: {.file {dest_file}}"
    )
  }

  size_mb <- round(file.size(dest_file) / 1e6, 1)
  cli::cli_alert_success(
    "Downloaded FAO Annual Population ({.val {download_date}}) ({size_mb} MB) to {.file {dest_file}}"
  )

  dest_file
}
