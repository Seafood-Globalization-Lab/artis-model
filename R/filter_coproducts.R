#' Remove previously identified co-product rows from an HS description data frame
#'
#' Takes the a data frame of HS hs6 codes and a co-product reference table produced
#' by [detect_coproducts()], and returns `df` with all co-product rows removed.
#' Matching is performed on `hs_version` and `hs6` jointly.
#'
#' @param df Data frame. The full `hs_desc` data frame, as output by
#'   [compile_hs_descriptions()]. Must contain columns `hs_version` and `hs6`.
#' @param coproducts Data frame. The co-product reference table returned by
#'   [detect_coproducts()]. Must contain columns `hs_version` and `hs6`.
#'
#' @return
#' `df` with co-product rows removed. All columns and column order are
#' preserved. Returns `df` unchanged when `coproducts` has zero rows.
#'
#' @seealso [detect_coproducts()], [compile_hs_descriptions()]
#'
#' @importFrom dplyr anti_join join_by
#' @importFrom cli cli_alert_success cli_alert_info
#' @export
filter_coproducts <- function(df, coproducts) {
  # Validate inputs --------------------------
  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg df} must be a data frame, not {.cls {class(df)[1]}}")
  }
  if (!is.data.frame(coproducts)) {
    cli::cli_abort(
      "{.arg coproducts} must be a data frame, not {.cls {class(coproducts)[1]}}"
    )
  }
  key_cols <- c("hs_version", "hs6")
  missing_df <- key_cols[!key_cols %in% names(df)]
  missing_coprod <- key_cols[!key_cols %in% names(coproducts)]
  if (length(missing_df) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {missing_df}} not found in {.arg df}",
      call = NULL
    )
  }
  if (length(missing_coprod) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {missing_coprod}} not found in {.arg coproducts}",
      call = NULL
    )
  }

  n_before <- nrow(df)

  # Short-circuit when nothing to remove --------------------------
  if (nrow(coproducts) == 0L) {
    cli::cli_alert_info(
      "{.arg coproducts} is empty — {.arg df} returned unchanged ({n_before} row{?s})"
    )
    return(df)
  }

  # Remove co-product rows --------------------------
  result <- dplyr::anti_join(
    df,
    coproducts,
    by = dplyr::join_by(hs_version, hs6)
  )
  n_after <- nrow(result)
  n_removed <- n_before - n_after

  cli::cli_alert_success(
    "Removed {n_removed} co-product row{?s} | {n_after} row{?s} remaining"
  )

  return(result)
}
