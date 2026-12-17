# detect_coproducts() — Detect and Extract Co-product HS Descriptions
# artis package | R/detect_coproducts.R

# Co-product keywords --------------------------

## Keywords that identify aquatic co-product HS codes — products derived from
## fish processing that are not the fish taxa themselves. Used by
## detect_coproducts() to flag and extract co-product rows from hs_desc.
##
## Sources: WCO HS chapters 03 (edible offal subcodes), 15 (fish oils and fats),
## 16 (prepared fish co-products).
##
## Matching is applied case-insensitively to the combined hs5_desc + hs6_desc
## text for each row (hs4_desc is excluded). The list is conservative by design
## — output is intended for manual review and refinement at each data ingestion
## cycle.
##
COPRODUCT_KEYWORDS <- c(
  # Chapter 03 edible offal subcodes
  "liver",
  "roe",
  "milt",
  "offal",
  "swim bladder",
  # Reduction products (chapters 03 and 23) — flours, meals, and pellets of
  # fish and aquatic invertebrates, whether for human consumption (chapter 03)
  # or animal feed (chapter 23).
  "meal",
  "flour",
  "pellet",
  # Oils and fats (chapter 15)
  "fish oil",
  "fish fat",
  # Processed intermediates
  "surimi",
  # Fins traded separately from the whole fish
  "shark fin",
  # Other co-products
  "caviar"
)


# Internal helpers --------------------------

## Determine whether a single row's combined description text contains a
## co-product keyword. Only hs5_desc and hs6_desc are used; hs4_desc is
## intentionally excluded because it carries broad chapter-level text that
## can produce false positives. NA fields are coerced to "" before combining
## so they do not produce spurious "NA" matches.
##
## Returns TRUE when any COPRODUCT_KEYWORDS term matches (case-insensitive).
## Returns FALSE when no keyword is detected, or when every keyword occurrence
## appears exclusively inside an exclusion clause. Two exclusion clause forms
## are recognised:
##   - "excluding ..." / "exclusion of ..." (e.g. "excluding livers and roes")
##   - "other than ... offal" (e.g. "other than edible fish offal")
## Both describe primary-product codes that name an absent co-product, not
## co-product codes themselves.
.is_coproduct_desc <- function(hs5_desc, hs6_desc) {
  fields <- c(hs5_desc, hs6_desc)
  fields[is.na(fields)] <- ""
  combined <- paste(fields, collapse = " ")

  # Strip "excluding ..." / "exclusion of ..." clauses up to the next comma,
  # semicolon, full stop, opening parenthesis, or end of string.
  combined <- stringr::str_remove_all(
    combined,
    stringr::regex("exclu(?:ding|sion)\\s+[^,;.(]+", ignore_case = TRUE)
  )

  # Strip "other than ... offal" clauses. These appear in descriptions of
  # primary smoked, dried, and salted fish codes (e.g. "smoked fish, including
  # fillets, other than edible fish offal") where "offal" names an excluded
  # category, not the product itself. The pattern matches "other than" followed
  # by any text up to the keyword "offal" (inclusive).
  combined <- stringr::str_remove_all(
    combined,
    stringr::regex("other\\s+than\\s+[^,;.(]*offal", ignore_case = TRUE)
  )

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
#' * **Chapter 03** — livers, roes, milt, offal, swim bladders; flours, meals,
#'   and pellets of fish and aquatic invertebrates
#' * **Chapter 15** — fish oils and fish fats
#' * **Chapter 23** — flours, meals, and pellets for animal feed
#' * **Across chapters** — surimi, shark fins (traded separately)
#'
#' ## Detection strategy
#'
#' For each row, `hs5_desc` and `hs6_desc` are concatenated into a single
#' string (`hs4_desc` is excluded — it carries broad chapter-level text that
#' produces false positives). The helper `.is_coproduct_desc()` applies a
#' case-insensitive match against `COPRODUCT_KEYWORDS`. Before matching,
#' exclusion clauses are stripped from the combined text so that primary-product
#' descriptions that explicitly name an absent co-product (e.g. "smoked fish,
#' other than edible fish offal") are not falsely flagged. The keyword list is
#' intentionally conservative; the returned reference table is designed for
#' manual review and refinement at each new data ingestion cycle.
#'
#' ## Targets-compatible design
#'
#' Returns the reference table visibly so `{targets}` can hash and cache it.
#' Use [filter_coproducts()] as a separate downstream target to remove the
#' flagged codes from the main `hs_desc` data frame.
#'
#' @param df Data frame. Output of [compile_hs_descriptions()] or any data
#'   frame containing at minimum the columns `hs_version`, `hs6`, `hs5_desc`,
#'   and `hs6_desc`.
#'
#' @return
#' A data frame with the same columns as `df`, containing only the rows
#' identified as co-products (keyed by `hs_version` and `hs6`). Returns a
#' zero-row data frame with the same columns if no co-products are detected.
#'
#' @seealso [filter_coproducts()], [compile_hs_descriptions()]
#'
#' @importFrom stringr regex str_detect str_remove_all
#' @importFrom cli cli_alert_info cli_alert_success cli_alert_warning
#' @export
detect_coproducts <- function(df) {
  # Validate inputs --------------------------
  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg df} must be a data frame, not {.cls {class(df)[1]}}")
  }
  required_cols <- c("hs_version", "hs6", "hs5_desc", "hs6_desc")
  missing_cols <- required_cols[!required_cols %in% names(df)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {missing_cols}} not found in {.arg df}",
      call = NULL
    )
  }

  # Flag co-product rows --------------------------
  coproduct_flag <- vapply(
    seq_len(nrow(df)),
    function(i) .is_coproduct_desc(df$hs5_desc[i], df$hs6_desc[i]),
    logical(1L)
  )

  n_total <- nrow(df)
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
