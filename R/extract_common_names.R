# extract_common_names() — Extract Common Names from HS Description Columns
# artis package | R/extract_common_names.R


# Internal helpers --------------------------

## Build a common name lookup from a taxa reference data frame.
## Returns a named list:
##   phrases    — full CommonName strings (lowercased), sorted longest-first for
##                greedy Pass 1 matching
##   head_nouns — last word of each phrase, deduplicated, for Pass 2 fallback
.build_common_name_lookup <- function(taxa_df) {
  stopwords <- c("nei", "and", "or", "of", "the", "in", "no")

  # Collect unique non-NA CommonName values, lowercased
  raw_names <- unique(na.omit(taxa_df$CommonName))
  phrases <- stringr::str_to_lower(raw_names)

  # Remove entries that are only stopwords or <= 2 characters
  phrases <- phrases[nchar(phrases) > 2L & !(phrases %in% stopwords)]

  # Sort longest-first so greedy phrase matching prefers specificity
  phrases <- phrases[order(nchar(phrases), decreasing = TRUE)]

  # Extract last word (head noun) of each phrase for Pass 2
  head_nouns <- stringr::str_extract(phrases, "\\w+$") |>
    unique() |>
    (\(x) x[!is.na(x) & nchar(x) > 2L & !(x %in% stopwords)])()

  list(phrases = phrases, head_nouns = head_nouns)
}


## Escape special regex metacharacters in a plain-text string so it can be
## safely embedded in a regex pattern.
.regex_escape_cn <- function(x) {
  stringr::str_replace_all(x, "([.+*?^${}()|\\[\\]\\\\])", "\\\\\\1")
}


## Apply two-pass common name matching to a single text string.
## Pass 1: full-phrase matches (longest-first, word-boundary, case-insensitive)
## Pass 2: head-noun fallback with singular/+s plural tolerance on remaining text
## Returns a deduplicated character vector of lowercased matched terms,
## or character(0) for NA or empty input.
.match_common_names <- function(text, lookup) {
  if (is.na(text) || nchar(trimws(text)) == 0L) return(character(0))
  if (length(lookup$phrases) == 0L) return(character(0))

  text_lower <- stringr::str_to_lower(trimws(text))

  # Pass 1: sequential full-phrase matching (longest first) --------------------------
  # Phrases are pre-sorted longest-first; each match is removed from the working
  # text before the next phrase is tested, preventing shorter phrases from
  # double-matching within an already-matched longer phrase (e.g. "salmon"
  # inside "atlantic salmon").
  remaining <- text_lower
  pass1_matches <- character(0)
  for (phrase in lookup$phrases) {
    pattern <- stringr::regex(
      paste0("\\b", .regex_escape_cn(phrase), "\\b"),
      ignore_case = TRUE
    )
    if (stringr::str_detect(remaining, pattern)) {
      pass1_matches <- c(pass1_matches, phrase)
      remaining <- stringr::str_remove_all(remaining, pattern)
    }
  }

  # Pass 2: head-noun fallback with plural tolerance --------------------------
  pass2_matches <- character(0)
  if (length(lookup$head_nouns) > 0L) {
    pass2_matches <- purrr::map(lookup$head_nouns, function(noun) {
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
      m <- stringr::str_extract(remaining, combined)
      if (!is.na(m)) m else NULL
    }) |>
      purrr::compact() |>
      unlist()
  }

  # Combine, lowercase, and deduplicate --------------------------
  unique(stringr::str_to_lower(c(pass1_matches, pass2_matches)))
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


## Apply Function 2 (all) logic to a single description string.
## Handles both standalone (Type A) and parenthetical (Type B) descriptions,
## including compound entries with multiple "name (sciname)" units.
## Returns a semicolon-separated character string of matched names,
## or NA_character_ when no matches are found.
.extract_common_names_from_string_all <- function(text, lookup) {
  if (is.na(text)) return(NA_character_)

  if (!stringr::str_detect(text, "\\(")) {
    # Type A: no parenthetical — scan the full description string
    matches <- .match_common_names(text, lookup)
  } else {
    # Type B: has parenthetical — extract all pre-paren text segments.
    # Pattern matches one or more non-paren, non-comma characters immediately
    # followed by an optional space and "(". This correctly handles:
    #   - single entries: "Atlantic salmon (Salmo salar)" → "Atlantic salmon"
    #   - compound entries: "Tilapias (...), catfish (...)" → ["Tilapias", "catfish"]
    #   - commas inside parens: "Trout (Salmo trutta, ...)" → ["Trout"]
    pre_paren_segments <- stringr::str_extract_all(text, "[^(,]+(?=\\s*\\()")[[1]] |>
      trimws() |>
      (\(x) x[nchar(x) > 0L])()

    # Apply two-pass matching to each pre-paren text segment
    matches <- purrr::map(pre_paren_segments, .match_common_names, lookup = lookup) |>
      unlist() |>
      unique()
  }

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
#' description contains any `(...)` are skipped and return `NA`.
#'
#' ## Two-pass matching strategy
#'
#' Common names are identified against a lookup derived from `taxa_df$CommonName`
#' using a two-pass approach:
#'
#' * **Pass 1 — Full-phrase match:** Full `CommonName` values are matched
#'   against the description using case-insensitive word-boundary regex. Phrases
#'   are tested longest-first to prefer specific matches (e.g., `"atlantic
#'   salmon"` before `"salmon"`). Stopwords (`"nei"`, `"and"`, `"or"`, `"of"`,
#'   `"the"`, `"in"`, `"no"`) and tokens of two characters or fewer are excluded
#'   from the lookup before matching.
#'
#' * **Pass 2 — Head-noun fallback:** For text remaining after Pass 1 matches
#'   are removed, the last word of each lookup phrase (the head noun, e.g.,
#'   `"eel"` from `"european eel"`) is tested with plural tolerance: both the
#'   singular form and the `+s` variant are tried (e.g., `"eel"` and `"eels"`).
#'
#' Matched terms are returned lowercased as found in the description text.
#' Geographic terms are retained in the lookup (e.g., `"Atlantic salmon"`,
#' `"Norway lobsters"`, `"Alaska Pollack"`).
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
#' common names for that row (e.g., `"eels"` or `"atlantic salmon;cod"`).
#' Rows with no matches or with parenthetical content return `NA_character_`.
#' Returned invisibly.
#'
#' @note
#' Rows where `col` is `NA` return `NA_character_` silently. Rows whose
#' description contains any `(` are always skipped — this includes both
#' scientific-definition parentheticals and family-name parentheticals. Use
#' `extract_common_names()` to process those descriptions.
#'
#'
#'
#' *Documentation generated with `claude-sonnet-4-5` using the
#' [`roxygen2-function-documentation`](https://github.com/Seafood-Globalization-Lab/lab-genAI-toolbox/commit/3c77732cd696330c9c3489ea1eb68c52286e8d1e)
#' skill (commit `3c77732`).*
#'
#' @importFrom stringr str_to_lower str_detect str_extract str_extract_all str_remove_all str_replace_all regex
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


#' Extract common names from all HS description types
#'
#' Scans a text column of an HS description data frame for animal common names
#' across all description types — both standalone descriptions and those with
#' parenthetical scientific definitions — and returns the data frame with a new
#' semicolon-separated character column of matched names per row.
#'
#' @details
#' ## Description types handled
#'
#' This function processes both HS description types:
#'
#' * **Type A — Standalone:** The full description text is a common name or
#'   non-animal descriptor with no parenthetical content (e.g., `"Eels"`,
#'   `"Dogfish and other sharks"`). The full string is scanned.
#'
#' * **Type B — Common name with parenthetical:** A common name precedes a
#'   parenthetical scientific definition (e.g., `"Atlantic salmon (Salmo
#'   salar)"`, `"Tilapias (Oreochromis spp.)"`). Only the text before the first
#'   `(` is scanned per entry.
#'
#' For compound entries containing multiple `name (sciname)` units (e.g.,
#' `"Tilapias (...), catfish (...), eels (...)"`), each pre-paren text segment
#' is extracted and scanned independently. Commas inside parentheses (e.g., in
#' multi-species definitions like `"Trout (Salmo trutta, Salmo gairdneri, ...)"`)
#' are handled correctly and do not create spurious splits.
#'
#' ## Two-pass matching strategy
#'
#' Common names are identified against a lookup derived from `taxa_df$CommonName`
#' using a two-pass approach:
#'
#' * **Pass 1 — Full-phrase match:** Full `CommonName` values are matched
#'   using case-insensitive word-boundary regex. Phrases are tested
#'   longest-first to prefer specific matches (e.g., `"atlantic salmon"` before
#'   `"salmon"`). Stopwords (`"nei"`, `"and"`, `"or"`, `"of"`, `"the"`, `"in"`,
#'   `"no"`) and tokens of two characters or fewer are excluded from the lookup.
#'
#' * **Pass 2 — Head-noun fallback:** For text remaining after Pass 1 matches
#'   are removed, the last word of each lookup phrase (the head noun, e.g.,
#'   `"eel"` from `"european eel"`) is tested with plural tolerance: both the
#'   singular form and the `+s` variant are tried (e.g., `"eel"` and `"eels"`).
#'
#' Matched terms are returned lowercased as found in the description text.
#' Geographic terms are retained in the lookup (e.g., `"Atlantic salmon"`,
#' `"Norway lobsters"`, `"Alaska Pollack"`).
#'
#' @param df Data frame. Input data frame containing the text column to process.
#' @param col Character. Name of the column in `df` from which to extract
#'   common names. Must be a single string naming an existing column.
#' @param taxa_df Data frame. Taxa reference data frame containing a
#'   `CommonName` column used to build the common name lookup.
#'
#' @return
#' The input `df` with one additional character column named
#' `<col>_com_name_all` (e.g., `"hs6_desc_com_name_all"` when
#' `col = "hs6_desc"`). Each element is a semicolon-separated string of matched
#' common names for that row (e.g., `"eels"` or `"tilapias;catfish;eels"`).
#' Rows with no matches return `NA_character_`. Returned invisibly.
#'
#' @note Rows where `col` is `NA` return `NA_character_` silently. All matched
#' terms across all pre-paren segments within a single row are deduplicated
#' before collapsing.
#'
#'
#'
#' *Documentation generated with `claude-sonnet-4-5` using the
#' [`roxygen2-function-documentation`](https://github.com/Seafood-Globalization-Lab/lab-genAI-toolbox/commit/3c77732cd696330c9c3489ea1eb68c52286e8d1e)
#' skill (commit `3c77732`).*
#'
#' @importFrom stringr str_to_lower str_detect str_extract str_extract_all str_remove_all str_replace_all regex
#' @importFrom purrr map map_chr compact
#' @importFrom cli cli_abort
#' @export
extract_common_names <- function(df, col, taxa_df) {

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

  df[[paste0(col, "_com_name_all")]] <- purrr::map_chr(
    df[[col]],
    .extract_common_names_from_string_all,
    lookup = lookup
  )

  invisible(df)
}
