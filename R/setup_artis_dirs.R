#' Create ARTIS directory architecture
#'
#' Creates each directory in `dirs` if it does not already exist, using
#' `recursive = TRUE` so intermediate parent directories are also created when
#' missing. Reports which directories were created and which already existed.
#'
#' @param dirs Character vector. Absolute or relative paths of directories to
#'   create.
#'
#' @return Character vector. The input `dirs` vector, returned unchanged.
#'   Suitable for use as a sentinel target in a `targets` pipeline — downstream
#'   targets can declare a dependency on this return value to ensure the
#'   directory structure exists before they execute.
#'
#'
#'
#' *Documentation generated with `claude-sonnet-4-5` using the
#' [`roxygen2-function-documentation`](https://github.com/Seafood-Globalization-Lab/lab-genAI-toolbox/commit/6e040e1536d22424a2e776745471aacf9127a92b)
#' skill (commit `6e040e1`).*
#'
#' @import cli
#' @export
setup_artis_dirs <- function(dirs) {

  dirs_created  <- character(0)
  dirs_existing <- character(0)

  for (d in dirs) {
    if (!dir.exists(d)) {
      dir.create(d, recursive = TRUE)
      dirs_created <- c(dirs_created, d)
    } else {
      dirs_existing <- c(dirs_existing, d)
    }
  }

  # Report created directories ----------------------------------------------

  if (length(dirs_created) > 0) {
    cli::cli_alert_success(
      "Created {length(dirs_created)} director{?y/ies}: {.file {basename(dirs_created)}}"
    )
  }

  # Report pre-existing directories -----------------------------------------

  if (length(dirs_existing) > 0) {
    cli::cli_alert_info(
      "{length(dirs_existing)} director{?y/ies} already exist — \\
      contents may be overwritten: {.file {basename(dirs_existing)}}"
    )
  }

  return(dirs_created)
}
