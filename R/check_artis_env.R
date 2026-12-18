#' Check ARTIS environment path accessibility
#'
#' Verifies that the root data storage environment path is accessible, such as
#' a locally-mapped NAS or remote server volume. Aborts with a connection
#' instruction if the path is not found.
#'
#' @param path_env Character. Absolute path to the root data storage
#'   environment directory (e.g. a locally-mapped NAS or remote server volume).
#'
#' @return Character scalar. The validated `path_env`, returned unchanged on
#'   success. Intended for use as a sentinel target in a `targets` pipeline so
#'   that downstream targets can declare a dependency on this return value.
#'   Because this function checks live system state (directory mount) rather
#'   than a trackable value, the corresponding `tar_target()` call should use
#'   `cue = tar_cue(mode = "always")` to bypass targets caching and re-run the
#'   check on every `tar_make()` invocation.
#'
#' @seealso
#' * UW Connect VPN and server mapping instructions:
#'   <https://uwconnect.uw.edu/it?id=kb_article_view&sysparm_article=KB0034311>
#'
#'
#'
#' *Documentation generated with `claude-sonnet-4-5` using the
#' [`roxygen2-function-documentation`](https://github.com/Seafood-Globalization-Lab/lab-genAI-toolbox/commit/6e040e1536d22424a2e776745471aacf9127a92b)
#' skill (commit `6e040e1`).*
#'
#' @import cli
#' @export
check_artis_env <- function(path_env) {

  if (!dir.exists(path_env)) {
    cli::cli_abort(
      c(
        "Environment path not accessible: {.file {path_env}}",
        "i" = "Map the server to your local machine before proceeding: \\
               {.url https://uwconnect.uw.edu/it?id=kb_article_view&sysparm_article=KB0034311}"
      )
    )
  }

  cli::cli_alert_success("Environment path accessible: {.file {path_env}}")
  path_env
}
