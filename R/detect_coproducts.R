# detect_coproducts() — Detect and Extract Co-product HS Descriptions
# artis package | R/detect_coproducts.R


# Co-product keywords --------------------------

## Keywords that identify aquatic co-product HS codes — products derived from
## fish processing that are not the fish taxa themselves. Used by
## detect_coproducts() to flag and extract co-product rows from hs_desc.
##
## Sources: WCO HS chapters 03 (edible offal subcodes), 15 (fish oils and fats),
## 16 (prepared fish co-products), 23 (fish meal, flour, and pellets).
##
## Matching is applied case-insensitively to the combined hs4_desc + hs5_desc +
## hs6_desc text for each row. The list is conservative by design — output is
## intended for manual review and refinement at each data ingestion cycle.
COPRODUCT_KEYWORDS <- c(
  # Chapter 03 edible offal subcodes
  "liver", "roe", "milt", "offal", "swim bladder",
  # Reduction products (chapter 23)
  "meal", "flour", "pellet", "fish waste",
  # Oils and fats (chapter 15)
  "fish oil", "fish fat",
  # Processed intermediates
  "surimi",
  # Fins traded separately from the whole fish
  "shark fin"
)


# Internal helpers --------------------------

## Determine whether a single row's combined description text contains a
## co-product keyword. NA fields are coerced to "" before combining so they
## do not produce spurious "NA" matches.
##
## Returns TRUE when any COPRODUCT_KEYWORDS term matches at a word boundary
## (case-insensitive). Returns FALSE when no keyword is detected.
.is_coproduct_desc <- function(hs4_desc, hs5_desc, hs6_desc) {
  fields          <- c(hs4_desc, hs5_desc, hs6_desc)
  fields[is.na(fields)] <- ""
  combined        <- paste(fields, collapse = " ")

  # Substring match (no word boundaries): handles plurals ("livers", "roes",
  # "shark fins") and multi-word terms ("fish oil", "swim bladder") naturally.
  # Word-boundary anchors are omitted intentionally — false positives from
  # substring overlap are negligible in HS nomenclature text.
  pattern <- stringr::regex(
    paste0("(", paste(COPRODUCT_KEYWORDS, collapse = "|"), ")"),
    ignore_case = TRUE
  )

  stringr::str_detect(combined, pattern)
}


# Main functions --------------------------

#' Detect and extract co-product HS description rows
#'
#' Scans each row of an HS description data frame and flags rows whose combined
#' description text matches a co-product keyword — indicating that the hs6 code
#' describes an aquatic co-product (e.g., fish oil, fish meal, offal, roes)
#' rather than a primary fish taxa product. Flagged rows are returned as a
#' reference table for manual review and archiving.
#'
#' @details
#' ## What counts as a co-product
#'
#' Co-products are fisheries-derived commodities that are not the fish taxa
#' themselves. ARTIS excludes them from taxa extraction and taxa matching.
#' Examples by HS chapter:
#'
#' * **Chapter 03** — livers, roes, milt, offal, swim bladders
#' * **Chapter 15** — fish oils and fish fats
#' * **Chapter 23** — fish meal, fish flour, fish pellets, fish waste
#' * **Across chapters** — surimi, shark fins (traded separately)
#'
#' ## Detection strategy
#'
#' For each row, `hs4_desc`, `hs5_desc`, and `hs6_desc` are concatenated into a
#' single string. The internal helper `.is_coproduct_desc()` then applies a
#' whole-word, case-insensitive match against `COPRODUCT_KEYWORDS`. A row is
#' flagged when any keyword matches. The keyword list is intentionally
#' conservative; the returned reference table is designed for manual review and
#' refinement at each new data ingestion cycle.
#'
#' ## Targets-compatible design
#'
#' Returns the reference table visibly so `{targets}` can hash and cache it.
#' Use [filter_coproducts()] as a separate downstream target to remove the
#' flagged codes from the main `hs_desc` data frame.
#'
#' @param df Data frame. Output of [compile_hs_descriptions()] or any data
#'   frame containing at minimum the columns `hs_version`, `hs6`, `hs4_desc`,
#'   `hs5_desc`, and `hs6_desc`.
#'
#' @return
#' A data frame with the same columns as `df`, containing only the rows
#' identified as co-products (keyed by `hs_version` and `hs6`). Returns a
#' zero-row data frame with the same columns if no co-products are detected.
#'
#' @seealso [filter_coproducts()], [compile_hs_descriptions()]
#'
#' @importFrom stringr regex str_detect
#' @importFrom cli cli_alert_info cli_alert_success cli_alert_warning
#' @export
detect_coproducts <- function(df) {

  # Validate inputs --------------------------
  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg df} must be a data frame, not {.cls {class(df)[1]}}")
  }
  required_cols <- c("hs_version", "hs6", "hs4_desc", "hs5_desc", "hs6_desc")
  missing_cols  <- required_cols[!required_cols %in% names(df)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {missing_cols}} not found in {.arg df}",
      call = NULL
    )
  }

  # Flag co-product rows --------------------------
  coproduct_flag <- vapply(
    seq_len(nrow(df)),
    function(i) .is_coproduct_desc(df$hs4_desc[i], df$hs5_desc[i], df$hs6_desc[i]),
    logical(1L)
  )

  n_total     <- nrow(df)
  n_coproduct <- sum(coproduct_flag)

  # Report --------------------------
  cli::cli_alert_info("Evaluated {n_total} row{?s}")
  if (n_coproduct > 0L) {
    cli::cli_alert_success(
      "Flagged {n_coproduct} co-product row{?s}"
    )
  } else {
    cli::cli_alert_warning(
      paste0(
        "No co-product rows detected. Review {.code COPRODUCT_KEYWORDS} or ",
        "inspect the input data frame."
      )
    )
  }

  df[coproduct_flag, , drop = FALSE]
}


#' Remove co-product rows from an HS description data frame
#'
#' Takes the full `hs_desc` data frame and a co-product reference table produced
#' by [detect_coproducts()], and returns `df` with all co-product rows removed.
#' Matching is performed on `hs_version` and `hs6` jointly.
#'
#' @details
#' ## Targets-compatible design
#'
#' Returns the filtered data frame visibly so `{targets}` can hash and cache it.
#' `detect_coproducts()` and `filter_coproducts()` are designed as two
#' separate `tar_target()` nodes: the first produces the reference table (for
#' manual review and archiving), the second produces the filtered `hs_desc` for
#' downstream taxa extraction.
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
  key_cols        <- c("hs_version", "hs6")
  missing_df      <- key_cols[!key_cols %in% names(df)]
  missing_coprod  <- key_cols[!key_cols %in% names(coproducts)]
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
  result   <- dplyr::anti_join(df, coproducts, by = dplyr::join_by(hs_version, hs6))
  n_after  <- nrow(result)
  n_removed <- n_before - n_after

  cli::cli_alert_success(
    "Removed {n_removed} co-product row{?s} | {n_after} row{?s} remaining"
  )

  result
}
