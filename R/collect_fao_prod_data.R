#' Download FAO Global Production data
#'
#' Downloads the FAO Global Production zip archive for a given `version` to
#' `outdir`. If the destination file already exists and `overwrite` is `FALSE`,
#' the download is skipped and the existing path is returned. The download is
#' verified for file existence and non-zero size after completion.
#'
#' @details
#' ## Source
#'
#' Data page: <https://www.fao.org/fishery/collection/global_production/en?lang=en>
#'
#' Download URL structure:
#' `https://www.fao.org/fishery/static/Data/GlobalProduction_{version}.zip`
#'
#' @param outdir Character. Path to an existing directory where the zip file
#'   will be saved. The directory must exist before calling this function.
#' @param version Character. FAO Global Production dataset version string
#'   (e.g. `"2026.1.0"`), used to construct the filename and download URL.
#' @param overwrite Logical. If `TRUE`, re-download and overwrite an existing
#'   zip file. Defaults to `FALSE`.
#'
#' @return Character scalar. The full file path to the downloaded zip archive,
#'   whether the file was freshly downloaded or already existed on disk.
#'
#' @seealso
#' * FAO Global Production collection page:
#'   <https://www.fao.org/fishery/collection/global_production/en?lang=en>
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
collect_fao_prod_data <- function(outdir, version, overwrite = FALSE) {

  # Construct paths and URL -------------------------------------------------

  filename  <- glue::glue("GlobalProduction_{version}.zip")
  path_fao_prod_raw <- file.path(outdir, filename)
  url       <- glue::glue("https://www.fao.org/fishery/static/Data/{filename}")

  # Guard: outdir must exist ------------------------------------------------

  if (!dir.exists(outdir)) {
    cli::cli_abort(
      "Output directory does not exist: {.file {outdir}}. Create it before calling {.fn collect_fao_prod_data}."
    )
  }

  # Guard: skip if file already exists --------------------------------------

  if (file.exists(path_fao_prod_raw)) {
    if (!overwrite) {
      cli::cli_alert_info(
        "FAO production zip already exists — skipping download. \\
        Set {.arg overwrite = TRUE} to re-download. {.file {path_fao_prod_raw}}"
      )
      return(path_fao_prod_raw)
    }
    cli::cli_alert_warning(
      "Overwriting existing FAO production zip: {.file {path_fao_prod_raw}}"
    )
  }

  # Download ----------------------------------------------------------------

  cli::cli_alert_info("Downloading FAO Global Production {.val {version}} from {.url {url}}")

  tryCatch(
    utils::download.file(url, destfile = path_fao_prod_raw, mode = "wb", quiet = FALSE),
    error = function(e) {
      cli::cli_abort(
        c(
          "Download failed for FAO Global Production {.val {version}}.",
          "URL: {.url {url}}",
          "Error: {conditionMessage(e)}"
        )
      )
    }
  )

  # Verify download ---------------------------------------------------------

  if (!file.exists(path_fao_prod_raw) || file.size(path_fao_prod_raw) == 0) {
    cli::cli_abort(
      "Download completed but output file is missing or empty: {.file {path_fao_prod_raw}}"
    )
  }

  size_mb <- round(file.size(path_fao_prod_raw) / 1e6, 1)
  cli::cli_alert_success(
    "Downloaded FAO Global Production {.val {version}} ({size_mb} MB) to {.file {path_fao_prod_raw}}"
  )

  return(path_fao_prod_raw)
}
