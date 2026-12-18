#' Build HS version and analysis year assignment table
#'
#' Constructs a data frame mapping each HS edition to all analysis years it
#' covers, from the edition's start year through `max_year`. Each HS edition
#' block is built as a separate data frame then stacked into a single output.
#'
#' @param hs_versions Character vector. HS version identifiers (e.g. `"H3"`,
#'   `"H4"`), one per entry in `hs_editions`. Names are assigned internally
#'   from `hs_editions`.
#' @param hs_editions Character vector. Edition start years (e.g.
#'   `c("2007", "2012", "2017")`), used as names on `hs_versions` and as the
#'   first `analysis_year` for each HS block.
#' @param max_year Numeric. The last analysis year to include in the output.
#'   The final HS edition block extends from its start year through `max_year`.
#'
#' @return
#' A data frame with one row per HS version and analysis year combination. The
#' output has the following properties:
#'
#' * Columns are `HS_year` (character, HS version identifier) and
#'   `analysis_year` (numeric, the calendar analysis year).
#' * Each HS edition block spans from its own start year through `max_year`.
#' * Blocks are stacked in the order of `hs_editions`.
#'
#'
#'
#' *Documentation generated with `claude-sonnet-4-5` using the
#' [`roxygen2-function-documentation`](https://github.com/Seafood-Globalization-Lab/lab-genAI-toolbox/commit/6e040e1536d22424a2e776745471aacf9127a92b)
#' skill (commit `6e040e1`).*
#'
#' @import dplyr
#' @importFrom magrittr %>%
#' @importFrom purrr imap
#' @export
build_df_years <- function(hs_versions, hs_editions, max_year) {
  names(hs_versions) <- hs_editions

  # Build each hs version x analysis year data frame block
  purrr::imap(hs_versions, function(hs_version, edition_year) {
    # HS_year column with the single hs_version by rows equal to the number of years associated
    # analysis_year column with the vector of each associated year value
    data.frame(
      HS_year = rep(hs_version, length(as.numeric(edition_year):max_year)),
      analysis_year = as.numeric(edition_year):max_year
    )
  }) %>%
    # Append all chunks together into single data frame
    dplyr::bind_rows()
}
