#' Download BACI bilateral trade data
#'
#' Downloads BACI bilateral trade zip archives for one or more HS versions to
#' `outdir`. Files that already exist on disk are skipped unless `overwrite` is
#' `TRUE`. All expected output paths are returned regardless of whether a file
#' was freshly downloaded or already existed.
#'
#' @details
#' ## Source
#'
#' CEPII BACI page: <https://www.cepii.fr/CEPII/en/bdd_modele/bdd_modele_item.asp?id=37>
#'
#' Download URL structure:
#' `https://www.cepii.fr/DATA_DOWNLOAD/baci/data/BACI_HS{hs_ver}_V{baci_version}.zip`
#'
#' ## Skip behaviour
#'
#' A download is skipped if either the zip file or its unzipped folder already
#' exists in `outdir`. Both the zip path and the unzipped folder path are
#' checked.
#'
#' @param outdir Character. Path to an existing directory where zip files will
#'   be saved. The directory must exist before calling this function.
#' @param baci_version Character. BACI dataset version string (e.g.
#'   `"202601"`), used to construct filenames and download URLs. Set in the
#'   pipeline configuration file.
#' @param hs_versions Character vector. HS edition two-digit codes to download
#'   (e.g. `c("96", "02", "07", "12", "17", "22")`). Defaults to all editions
#'   available in BACI.
#' @param overwrite Logical. If `TRUE`, re-download and overwrite existing zip
#'   files. Defaults to `FALSE`.
#'
#' @return Character vector. Full file paths to all expected zip archives, one
#'   per element of `hs_versions`. Paths are returned regardless of whether the
#'   file was freshly downloaded or already existed on disk. Suitable for use
#'   as file targets in a `targets` pipeline.
#'
#' @seealso
#' * CEPII BACI database page:
#'   <https://www.cepii.fr/CEPII/en/bdd_modele/bdd_modele_item.asp?id=37>
#'
#'
#'
#' *Documentation generated with `claude-sonnet-4-5` using the
#' [`roxygen2-function-documentation`](https://github.com/Seafood-Globalization-Lab/lab-genAI-toolbox/commit/6e040e1536d22424a2e776745471aacf9127a92b)
#' skill (commit `6e040e1`).*
#'
#' @import cli
#' @import glue
#' @importFrom tools file_path_sans_ext
#' @importFrom utils download.file
#' @export
collect_baci_data <- function(outdir,
                              baci_version,
                              hs_versions = c("96", "02", "07", "12", "17", "22"),
                              overwrite = FALSE) {

  baci_base_url <- "https://www.cepii.fr/DATA_DOWNLOAD/baci/data"

  # Guard: outdir must exist ------------------------------------------------

  if (!dir.exists(outdir)) {
    cli::cli_abort(
      "Output directory does not exist: {.file {outdir}}. Create it before calling {.fn collect_baci_data}."
    )
  }

  # Compute all expected output paths upfront --------------------------------

  expected_files <- file.path(outdir, glue::glue("BACI_HS{hs_versions}_V{baci_version}.zip"))

  # Pre-flight: report which files or unzipped folders already exist ---------

  expected_dirs  <- tools::file_path_sans_ext(expected_files)
  already_exists <- expected_files[file.exists(expected_files) | dir.exists(expected_dirs)]

  if (length(already_exists) > 0) {
    if (!overwrite) {
      cli::cli_alert_info(
        "{length(already_exists)} of {length(hs_versions)} BACI version{?s} already exist (as zip or unzipped folder) and will be skipped: \\
        {.file {basename(tools::file_path_sans_ext(already_exists))}}"
      )
    } else {
      cli::cli_alert_warning(
        "{length(already_exists)} of {length(hs_versions)} existing BACI zip{?s} will be overwritten: \\
        {.file {basename(already_exists)}}"
      )
    }
  }

  # Loop: hs_versions -------------------------------------------------------

  for (i in seq_along(hs_versions)) {

    hs_ver    <- hs_versions[i]
    dest_file <- expected_files[i]
    dest_dir  <- tools::file_path_sans_ext(dest_file)
    url       <- glue::glue("{baci_base_url}/{basename(dest_file)}")

    # Guard: skip if zip or unzipped folder already exists
    if (file.exists(dest_file) || dir.exists(dest_dir)) {
      if (!overwrite) {
        existing <- if (dir.exists(dest_dir)) dest_dir else dest_file
        cli::cli_alert_info(
          "BACI HS{hs_ver} already exists — skipping download. \\
          Set {.arg overwrite = TRUE} to re-download. {.file {existing}}"
        )
        next
      }
      cli::cli_alert_warning(
        "Overwriting existing BACI HS{hs_ver} zip: {.file {dest_file}}"
      )
    }

    # Download
    cli::cli_alert_info(
      "Downloading BACI HS{hs_ver} version {.val {baci_version}} from {.url {url}}"
    )

    tryCatch(
      utils::download.file(url, destfile = dest_file, mode = "wb", quiet = FALSE),
      error = function(e) {
        cli::cli_abort(
          c(
            "Download failed for BACI HS{hs_ver} version {.val {baci_version}}.",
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

    size_mb <- round(file.size(dest_file) / 1e6, 1)
    cli::cli_alert_success(
      "Downloaded BACI HS{hs_ver} version {.val {baci_version}} ({size_mb} MB) to {.file {dest_file}}"
    )
  }

  expected_files
}
