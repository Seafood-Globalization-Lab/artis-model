# extract_common_names_wo_def() / extract_common_names_w_def() — Extract Common Names from HS Description Columns
# artis package | R/extract_common_names.R


# Internal helpers --------------------------

## Build a common name lookup from a taxa reference data frame.
## Returns a named list:
##   head_nouns — last word of each CommonName phrase, deduplicated, used for
##                matching with singular/+s plural tolerance
.build_common_name_lookup <- function(taxa_df) {
  stopwords <- c("nei", "and", "or", "of", "the", "in", "no")

  # Collect unique non-NA CommonName values, lowercased
  raw_names <- unique(na.omit(taxa_df$CommonName))
  phrases <- stringr::str_to_lower(raw_names)

  # Remove entries that are only stopwords or <= 2 characters
  phrases <- phrases[nchar(phrases) > 2L & !(phrases %in% stopwords)]

  # Extract last word (head noun) of each phrase, deduplicated
  head_nouns <- stringr::str_extract(phrases, "\\w+$") |>
    unique() |>
    (\(x) x[!is.na(x) & nchar(x) > 2L & !(x %in% stopwords)])()

  list(head_nouns = head_nouns)
}


## Escape special regex metacharacters in a plain-text string so it can be
## safely embedded in a regex pattern.
.regex_escape_cn <- function(x) {
  stringr::str_replace_all(x, "([.+*?^${}()|\\[\\]\\\\])", "\\\\\\1")
}


## Apply head-noun matching to a single text string.
## Matches the last word of each CommonName phrase against the text with
## singular/+s plural tolerance (e.g., "eel" matches "eels").
## Returns a deduplicated character vector of lowercased matched terms as found
## in the text, or character(0) for NA or empty input.
.match_common_names <- function(text, lookup) {
  if (is.na(text) || nchar(trimws(text)) == 0L) return(character(0))
  if (length(lookup$head_nouns) == 0L) return(character(0))

  text_lower <- stringr::str_to_lower(trimws(text))

  # Head-noun matching with singular/+s plural tolerance --------------------------
  matches <- purrr::map(lookup$head_nouns, function(noun) {
    # Build both singular and +s plural variant patterns
    noun_patterns <- paste0(
      "\\b",
      .regex_escape_cn(c(noun, paste0(noun, "s"))),
      "\\b"
    )
    combined <- stringr::regex(
      paste(noun_patterns, collapse = "|"),
      ignore_case = TRUE
    )
    m <- stringr::str_extract(text_lower, combined)
    if (!is.na(m)) m else NULL
  }) |>
    purrr::compact() |>
    unlist()

  unique(stringr::str_to_lower(matches))
}


## Apply Function 1 (wo_def) logic to a single description string.
## Skips any description that contains parenthetical content.
## Returns a semicolon-separated character string of matched names,
## or NA_character_ when no match or input contains parentheses.
.extract_common_names_from_string_wo_def <- function(text, lookup) {
  if (is.na(text)) return(NA_character_)

  # Skip descriptions that contain any parenthetical content
  if (stringr::str_detect(text, "\\(")) return(NA_character_)

  matches <- .match_common_names(text, lookup)
  if (length(matches) == 0L) NA_character_ else paste(matches, collapse = ";")
}


## Apply w_def logic to a single description string.
## Processes only Type B descriptions (those with parenthetical content).
## Extracts all pre-paren text segments and matches head nouns in each.
## Handles compound entries with multiple "name (sciname)" units:
##   - single: "Atlantic salmon (Salmo salar)" → "Atlantic salmon"
##   - compound: "Tilapias (...), catfish (...)" → ["Tilapias", "catfish"]
##   - commas inside parens: "Trout (Salmo trutta, ...)" → ["Trout"]
## Returns a semicolon-separated character string of matched names,
## or NA_character_ when no parens are present or no matches are found.
.extract_common_names_from_string_w_def <- function(text, lookup) {
  if (is.na(text)) return(NA_character_)

  # Only process descriptions with parenthetical content
  if (!stringr::str_detect(text, "\\(")) return(NA_character_)

  # Extract all pre-paren text segments
  pre_paren_segments <- stringr::str_extract_all(text, "[^(,]+(?=\\s*\\()")[[1]] |>
    trimws() |>
    (\(x) x[nchar(x) > 0L])()

  # Apply head-noun matching to each pre-paren text segment
  matches <- purrr::map(pre_paren_segments, .match_common_names, lookup = lookup) |>
    unlist() |>
    unique()

  if (length(matches) == 0L) NA_character_ else paste(matches, collapse = ";")
}


# Main functions --------------------------

#' Extract common names from HS descriptions without parenthetical definitions
#'
#' Scans a text column of an HS description data frame for animal common names
#' that appear as standalone descriptions — without any following parenthetical
#' scientific definition — and returns the data frame with a new
#' semicolon-separated character column of matched names per row.
#'
#' @details
#' ## Description types handled
#'
#' This function processes only Type A descriptions: entries where the entire
#' text is a common name or non-animal descriptor with no parenthetical content
#' (e.g., `"Eels"`, `"Carp"`, `"Dogfish and other sharks"`). Rows whose
#' description contains any `(...)` are skipped and return `NA`. Use
#' `extract_common_names_w_def()` to process Type B descriptions (those with
#' parenthetical scientific definitions).
#'
#' ## Matching strategy
#'
#' Common names are identified using head-noun matching against a lookup derived
#' from `taxa_df$CommonName`. The last word of each `CommonName` phrase (the
#' head noun, e.g., `"eel"` from `"european eel"`, `"salmon"` from `"atlantic
#' salmon"`) is matched against the description text with case-insensitive
#' word-boundary regex and singular/`+s` plural tolerance (e.g., `"eel"` matches
#' `"eels"`). Stopwords (`"nei"`, `"and"`, `"or"`, `"of"`, `"the"`, `"in"`,
#' `"no"`) and tokens of two characters or fewer are excluded from the lookup.
#' Matched terms are returned lowercased as found in the description text.
#'
#' @param df Data frame. Input data frame containing the text column to process.
#' @param col Character. Name of the column in `df` from which to extract
#'   common names. Must be a single string naming an existing column.
#' @param taxa_df Data frame. Taxa reference data frame containing a
#'   `CommonName` column used to build the common name lookup.
#'
#' @return
#' The input `df` with one additional character column named
#' `<col>_com_name_wo_def` (e.g., `"hs6_desc_com_name_wo_def"` when
#' `col = "hs6_desc"`). Each element is a semicolon-separated string of matched
#' common names for that row (e.g., `"eels"` or `"salmon;cod"`).
#' Rows with no matches or with parenthetical content return `NA_character_`.
#' Returned invisibly.
#'
#' @note
#' Rows where `col` is `NA` return `NA_character_` silently. Rows whose
#' description contains any `(` are always skipped — this includes both
#' scientific-definition parentheticals and family-name parentheticals.
#'
#' @importFrom stringr str_to_lower str_detect str_extract str_replace_all regex
#' @importFrom purrr map map_chr compact
#' @importFrom cli cli_abort
#' @export
extract_common_names_wo_def <- function(df, col, taxa_df) {

  # Validate inputs --------------------------
  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg df} must be a data frame, not {.cls {class(df)[1]}}")
  }
  if (!is.character(col) || length(col) != 1L) {
    cli::cli_abort("{.arg col} must be a single character string")
  }
  if (!col %in% names(df)) {
    cli::cli_abort(
      "Column {.field {col}} not found in {.arg df}",
      call = NULL
    )
  }
  if (!is.data.frame(taxa_df)) {
    cli::cli_abort("{.arg taxa_df} must be a data frame, not {.cls {class(taxa_df)[1]}}")
  }
  if (!"CommonName" %in% names(taxa_df)) {
    cli::cli_abort(
      "Column {.field CommonName} not found in {.arg taxa_df}",
      call = NULL
    )
  }

  # Build lookup and extract common names for each row --------------------------
  lookup <- .build_common_name_lookup(taxa_df)

  df[[paste0(col, "_com_name_wo_def")]] <- purrr::map_chr(
    df[[col]],
    .extract_common_names_from_string_wo_def,
    lookup = lookup
  )

  invisible(df)
}


#' Extract common names from HS descriptions with parenthetical definitions
#'
#' Scans a text column of an HS description data frame for animal common names
#' that appear before a parenthetical scientific definition and returns the data
#' frame with a new semicolon-separated character column of matched names per row.
#'
#' @details
#' ## Description types handled
#'
#' This function processes only Type B descriptions: entries where a common name
#' precedes a parenthetical scientific definition (e.g., `"Atlantic salmon (Salmo
#' salar)"`, `"Tilapias (Oreochromis spp.)"`, `"Cod (Gadus morhua, ...)"`).
#' Rows whose description contains no `(` are skipped and return `NA`. Use
#' `extract_common_names_wo_def()` to process Type A descriptions (standalone,
#' no parenthetical).
#'
#' For compound entries containing multiple `name (sciname)` units (e.g.,
#' `"Tilapias (...), catfish (...), eels (...)"`), each pre-paren text segment
#' is extracted and scanned independently. Commas inside parentheses (e.g., in
#' multi-species definitions like `"Trout (Salmo trutta, Salmo gairdneri, ...)"`)
#' are handled correctly and do not create spurious splits.
#'
#' ## Matching strategy
#'
#' Common names are identified using head-noun matching against a lookup derived
#' from `taxa_df$CommonName`. The last word of each `CommonName` phrase (the
#' head noun, e.g., `"salmon"` from `"atlantic salmon"`, `"cod"` from
#' `"atlantic cod"`) is matched against the pre-paren text segment with
#' case-insensitive word-boundary regex and singular/`+s` plural tolerance (e.g.,
#' `"tilapia"` matches `"Tilapias"`). Stopwords (`"nei"`, `"and"`, `"or"`,
#' `"of"`, `"the"`, `"in"`, `"no"`) and tokens of two characters or fewer are
#' excluded from the lookup. Matched terms are returned lowercased as found in
#' the description text.
#'
#' @param df Data frame. Input data frame containing the text column to process.
#' @param col Character. Name of the column in `df` from which to extract
#'   common names. Must be a single string naming an existing column.
#' @param taxa_df Data frame. Taxa reference data frame containing a
#'   `CommonName` column used to build the common name lookup.
#'
#' @return
#' The input `df` with one additional character column named
#' `<col>_com_name_w_def` (e.g., `"hs6_desc_com_name_w_def"` when
#' `col = "hs6_desc"`). Each element is a semicolon-separated string of matched
#' common names for that row (e.g., `"salmon"` or `"tilapias;catfish;eels"`).
#' Rows with no parenthetical content or no matches return `NA_character_`.
#' Returned invisibly.
#'
#' @note
#' Rows where `col` is `NA` return `NA_character_` silently. All matched terms
#' across all pre-paren segments within a single row are deduplicated before
#' collapsing.
#'
#' @importFrom stringr str_to_lower str_detect str_extract str_extract_all str_replace_all regex
#' @importFrom purrr map map_chr compact
#' @importFrom cli cli_abort
#' @export
extract_common_names_w_def <- function(df, col, taxa_df) {

  # Validate inputs --------------------------
  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg df} must be a data frame, not {.cls {class(df)[1]}}")
  }
  if (!is.character(col) || length(col) != 1L) {
    cli::cli_abort("{.arg col} must be a single character string")
  }
  if (!col %in% names(df)) {
    cli::cli_abort(
      "Column {.field {col}} not found in {.arg df}",
      call = NULL
    )
  }
  if (!is.data.frame(taxa_df)) {
    cli::cli_abort("{.arg taxa_df} must be a data frame, not {.cls {class(taxa_df)[1]}}")
  }
  if (!"CommonName" %in% names(taxa_df)) {
    cli::cli_abort(
      "Column {.field CommonName} not found in {.arg taxa_df}",
      call = NULL
    )
  }

  # Build lookup and extract common names for each row --------------------------
  lookup <- .build_common_name_lookup(taxa_df)

  df[[paste0(col, "_com_name_w_def")]] <- purrr::map_chr(
    df[[col]],
    .extract_common_names_from_string_w_def,
    lookup = lookup
  )

  invisible(df)
}
