# align_hs_desc_str() — Align HS Description Column Structure
# artis package | R/align_hs_desc_str.R


# Regex patterns --------------------------

## Preparation/presentation keywords anchored to the start of a description
## string. These terms appear as hs6-level descriptions in WCO HS PDFs under
## Layout B (structural flip). Matched case-insensitively.
PATTERN_PREP <- stringr::regex(
  paste0(
    "^(fresh|chilled|frozen|dried|salted|smoked|live|cooked|prepared|",
    "preserved|other|not elsewhere|n\\.e\\.c|in brine|whole|",
    "fillets?|livers?|roes?|offal|shark fins?|fins?|oil|meal|",
    "surimi|flours?|pellets?)"
  ),
  ignore_case = TRUE
)

## Taxon-indicator patterns used as a negative guard in `.is_prep_desc()`.
## A string matching either of these is a taxa description, not a prep string.
## PATTERN_BINOMIAL_GUARD requires the second token to be spp. or ≥5 lowercase
## characters (Latin species epithets); this prevents short English prepositions
## such as "or", "in", "and" from triggering the guard on prep strings like
## "Fresh or chilled" or "Livers and roes".
PATTERN_BINOMIAL_GUARD <- stringr::regex("[A-Z][a-z]+\\s+(?:spp\\.|[a-z]{5,})")
PATTERN_HIGHER_RANK_GUARD <- stringr::regex("(?:idae|inae|oidea|formes)\\b")


# Internal helpers --------------------------

## Determine whether a single description string is a preparation/presentation
## description rather than a taxon description. Used row-wise to detect the
## Layout B structural flip in WCO HS PDF output.
##
## Returns TRUE only when:
##   (1) the string matches PATTERN_PREP (preparation keyword at start), AND
##   (2) the string does NOT match taxon-indicator patterns (negative guard).
##
## NA input returns FALSE — no swap is triggered.
.is_prep_desc <- function(text) {
  if (is.na(text)) return(FALSE)

  # Condition 1: preparation keyword at start of string ----------
  is_prep <- stringr::str_detect(text, PATTERN_PREP)

  if (!is_prep) return(FALSE)

  # Condition 2: absence of taxon indicators (negative guard) ----------
  has_binomial     <- stringr::str_detect(text, PATTERN_BINOMIAL_GUARD)
  has_higher_rank  <- stringr::str_detect(text, PATTERN_HIGHER_RANK_GUARD)

  !(has_binomial || has_higher_rank)
}


# Main function --------------------------

#' Align HS description column structure
#'
#' Detects and corrects a structural flip in WCO HS PDF output where
#' `hs6_desc` contains a preparation/presentation string and `hs5_desc`
#' contains the taxa description — the inverse of the desired schema. Swaps
#' the two values in affected rows so that `hs5_desc` consistently holds the
#' preparation/presentation text and `hs6_desc` consistently holds the
#' taxa-specific description.
#'
#' @details
#' ## Background: two layout types in WCO HS PDFs
#'
#' WCO HS nomenclature PDFs use two description layouts depending on HS version
#' and chapter. `compile_hs_descriptions()` preserves the indentation-based
#' column assignments from the source PDF, so the two layouts produce different
#' column structures in the parsed output:
#'
#' * **Layout A** — desired; no action needed:
#'   `hs5_desc` = preparation text, `hs6_desc` = taxa text.
#'
#' * **Layout B** — structural flip; swap required:
#'   `hs5_desc` = taxa text, `hs6_desc` = preparation text.
#'
#' ## Detection strategy
#'
#' Each row is evaluated by `.is_prep_desc(hs6_desc)`, an internal helper that
#' returns `TRUE` only when two conditions hold simultaneously:
#'
#' 1. `hs6_desc` matches a preparation/presentation keyword anchored to the
#'    start of the string (`PATTERN_PREP`).
#' 2. `hs6_desc` does NOT contain taxon-indicator patterns — a capitalized
#'    binomial sequence (`[A-Z][a-z]+\\s+[a-z]`) or a higher-rank suffix
#'    (`idae`, `inae`, `oidea`, `formes`). This negative guard prevents false
#'    positives when a preparation word coincidentally heads a taxa string.
#'
#' A swap is applied only when `.is_prep_desc(hs6_desc)` is `TRUE` **and**
#' `hs5_desc` is not `NA`.
#'
#' @param df Data frame. Output of `compile_hs_descriptions()` or any data
#'   frame containing at minimum columns `hs5_desc` and `hs6_desc`. All other
#'   columns are passed through unchanged.
#'
#' @return
#' The input `df` with identical structure (same columns, same column order,
#' same number of rows). Only the **values** of `hs5_desc` and `hs6_desc` are
#' modified in rows where a structural flip is detected. The data frame is
#' returned visibly so `{targets}` can hash and cache it as a pipeline object.
#'
#' @seealso [compile_hs_descriptions()], [extract_scinames()]
#'
#' @importFrom stringr str_detect regex
#' @importFrom cli cli_alert_info cli_alert_success cli_alert_warning
#' @export
# TEMP: `audit` parameter added for development inspection only — remove before release.
align_hs_desc_str <- function(df, audit = FALSE) {

  # Validate inputs --------------------------
  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg df} must be a data frame, not {.cls {class(df)[1]}}")
  }
  required_cols <- c("hs5_desc", "hs6_desc")
  missing_cols <- required_cols[!required_cols %in% names(df)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {missing_cols}} not found in {.arg df}",
      call = NULL
    )
  }

  # Identify rows to swap --------------------------
  swap_flag <- vapply(
    seq_len(nrow(df)),
    function(i) .is_prep_desc(df$hs6_desc[i]) && !is.na(df$hs5_desc[i]),
    logical(1L)
  )

  n_total <- nrow(df)
  n_swaps <- sum(swap_flag)

  # Apply swaps --------------------------
  if (n_swaps > 0L) {
    tmp                    <- df$hs5_desc[swap_flag]
    df$hs5_desc[swap_flag] <- df$hs6_desc[swap_flag]
    df$hs6_desc[swap_flag] <- tmp
  }

  # Audit column (temporary) --------------------------
  # TEMP: append swap flag for development inspection; remove before release.
  if (audit) {
    df$swapped <- swap_flag
  }

  # Report --------------------------
  cli::cli_alert_info("Evaluated {n_total} row{?s}")
  if (n_swaps > 0L) {
    cli::cli_alert_success(
      "Swapped hs5_desc \u2194 hs6_desc in {n_swaps} row{?s}"
    )
  } else {
    cli::cli_alert_warning(
      paste0(
        "No swaps applied. Data may already be aligned, or upstream ",
        "parsing may have changed."
      )
    )
  }

  df
}
