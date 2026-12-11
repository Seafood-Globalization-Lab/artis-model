# Tests for extract_common_names_wo_def() and extract_common_names_w_def()
# artis package | tests/testthat/test-extract_common_names.R

# Shared test fixture --------------------------

## Minimal taxa_df with CommonName values covering multiple head-noun cases
taxa_fixture <- data.frame(
  CommonName = c(
    "Atlantic salmon", "European eel", "Common carp", "Atlantic cod",
    "Norway lobster", "Tilapia", "Catfish", "Dogfish", "Trout", "Shark",
    "Anchovy", "Mussel", "Oyster", "Abalone", "Bonito"
  ),
  stringsAsFactors = FALSE
)

## Helper: build a one-row data frame for a single description
desc_df <- function(text) data.frame(desc = text, stringsAsFactors = FALSE)


# extract_common_names_wo_def() --------------------------

test_that("wo_def matches a single-noun Type A description", {
  result <- extract_common_names_wo_def(desc_df("Eels"), "desc", taxa_fixture)
  expect_equal(result$desc_com_name_wo_def, "eels")
})

test_that("wo_def matches a plural head noun", {
  result <- extract_common_names_wo_def(desc_df("Oysters"), "desc", taxa_fixture)
  expect_equal(result$desc_com_name_wo_def, "oysters")
})

test_that("wo_def matches multiple head nouns in one description", {
  result <- extract_common_names_wo_def(
    desc_df("Dogfish and other sharks"), "desc", taxa_fixture
  )
  matched <- strsplit(result$desc_com_name_wo_def, ";")[[1]]
  expect_true("dogfish" %in% matched)
  expect_true("sharks" %in% matched)
})

test_that("wo_def returns NA for a Type B description (has parens)", {
  result <- extract_common_names_wo_def(
    desc_df("Atlantic salmon (Salmo salar)"), "desc", taxa_fixture
  )
  expect_true(is.na(result$desc_com_name_wo_def))
})

test_that("wo_def returns NA when description has no matching common name", {
  result <- extract_common_names_wo_def(
    desc_df("Not in airtight container"), "desc", taxa_fixture
  )
  expect_true(is.na(result$desc_com_name_wo_def))
})

test_that("wo_def returns NA for NA input", {
  result <- extract_common_names_wo_def(desc_df(NA_character_), "desc", taxa_fixture)
  expect_true(is.na(result$desc_com_name_wo_def))
})

test_that("wo_def output column is named <col>_com_name_wo_def", {
  result <- extract_common_names_wo_def(desc_df("Carp"), "desc", taxa_fixture)
  expect_true("desc_com_name_wo_def" %in% names(result))
})

test_that("wo_def handles multiple rows correctly", {
  df <- data.frame(
    desc = c("Eels", "Atlantic salmon (Salmo salar)", NA, "Other"),
    stringsAsFactors = FALSE
  )
  result <- extract_common_names_wo_def(df, "desc", taxa_fixture)
  expect_equal(result$desc_com_name_wo_def[1], "eels")
  expect_true(is.na(result$desc_com_name_wo_def[2]))
  expect_true(is.na(result$desc_com_name_wo_def[3]))
  expect_true(is.na(result$desc_com_name_wo_def[4]))
})


# extract_common_names_w_def() --------------------------

test_that("w_def matches common name before a single parenthetical", {
  result <- extract_common_names_w_def(
    desc_df("Atlantic salmon (Salmo salar)"), "desc", taxa_fixture
  )
  expect_equal(result$desc_com_name_w_def, "salmon")
})

test_that("w_def matches a plural before a parenthetical", {
  result <- extract_common_names_w_def(
    desc_df("Tilapias (Oreochromis spp.)"), "desc", taxa_fixture
  )
  expect_equal(result$desc_com_name_w_def, "tilapias")
})

test_that("w_def handles compound entries with multiple name (sciname) units", {
  result <- extract_common_names_w_def(
    desc_df("Tilapias (Oreochromis spp.), catfish (Pangasius spp.), eels (Anguilla spp.)"),
    "desc", taxa_fixture
  )
  matched <- strsplit(result$desc_com_name_w_def, ";")[[1]]
  expect_true("tilapias" %in% matched)
  expect_true("catfish" %in% matched)
  expect_true("eels" %in% matched)
})

test_that("w_def does not split on commas inside parentheses", {
  result <- extract_common_names_w_def(
    desc_df("Trout (Salmo trutta, Salmo gairdneri, Oncorhynchus spp.)"),
    "desc", taxa_fixture
  )
  # Should produce exactly one match — "trout" — not spurious splits inside the paren
  expect_equal(result$desc_com_name_w_def, "trout")
})

test_that("w_def returns NA for a Type A description (no parens)", {
  result <- extract_common_names_w_def(desc_df("Eels"), "desc", taxa_fixture)
  expect_true(is.na(result$desc_com_name_w_def))
})

test_that("w_def returns NA when no head noun matches the pre-paren text", {
  result <- extract_common_names_w_def(
    desc_df("Other (unspecified)"), "desc", taxa_fixture
  )
  expect_true(is.na(result$desc_com_name_w_def))
})

test_that("w_def returns NA for NA input", {
  result <- extract_common_names_w_def(desc_df(NA_character_), "desc", taxa_fixture)
  expect_true(is.na(result$desc_com_name_w_def))
})

test_that("w_def output column is named <col>_com_name_w_def", {
  result <- extract_common_names_w_def(
    desc_df("Atlantic salmon (Salmo salar)"), "desc", taxa_fixture
  )
  expect_true("desc_com_name_w_def" %in% names(result))
})

test_that("w_def handles multiple rows correctly", {
  df <- data.frame(
    desc = c(
      "Atlantic salmon (Salmo salar)",
      "Eels",
      NA,
      "Tilapias (Oreochromis spp.), catfish (Pangasius spp.)"
    ),
    stringsAsFactors = FALSE
  )
  result <- extract_common_names_w_def(df, "desc", taxa_fixture)
  expect_equal(result$desc_com_name_w_def[1], "salmon")
  expect_true(is.na(result$desc_com_name_w_def[2]))
  expect_true(is.na(result$desc_com_name_w_def[3]))
  matched <- strsplit(result$desc_com_name_w_def[4], ";")[[1]]
  expect_true("tilapias" %in% matched)
  expect_true("catfish" %in% matched)
})


# Input validation — extract_common_names_wo_def() --------------------------

test_that("wo_def aborts when df is not a data frame", {
  expect_error(
    extract_common_names_wo_def("not_a_df", "desc", taxa_fixture),
    class = "rlang_error"
  )
})

test_that("wo_def aborts when col is not a single string", {
  expect_error(
    extract_common_names_wo_def(desc_df("Eels"), c("desc", "other"), taxa_fixture),
    class = "rlang_error"
  )
})

test_that("wo_def aborts when col is not found in df", {
  expect_error(
    extract_common_names_wo_def(desc_df("Eels"), "missing_col", taxa_fixture),
    class = "rlang_error"
  )
})

test_that("wo_def aborts when taxa_df is not a data frame", {
  expect_error(
    extract_common_names_wo_def(desc_df("Eels"), "desc", list(CommonName = "eel")),
    class = "rlang_error"
  )
})

test_that("wo_def aborts when taxa_df lacks a CommonName column", {
  expect_error(
    extract_common_names_wo_def(desc_df("Eels"), "desc", data.frame(Name = "eel")),
    class = "rlang_error"
  )
})


# Input validation — extract_common_names_w_def() --------------------------

test_that("w_def aborts when df is not a data frame", {
  expect_error(
    extract_common_names_w_def("not_a_df", "desc", taxa_fixture),
    class = "rlang_error"
  )
})

test_that("w_def aborts when col is not a single string", {
  expect_error(
    extract_common_names_w_def(
      desc_df("Atlantic salmon (Salmo salar)"), c("desc", "other"), taxa_fixture
    ),
    class = "rlang_error"
  )
})

test_that("w_def aborts when col is not found in df", {
  expect_error(
    extract_common_names_w_def(
      desc_df("Atlantic salmon (Salmo salar)"), "missing_col", taxa_fixture
    ),
    class = "rlang_error"
  )
})

test_that("w_def aborts when taxa_df is not a data frame", {
  expect_error(
    extract_common_names_w_def(
      desc_df("Atlantic salmon (Salmo salar)"), "desc",
      list(CommonName = "salmon")
    ),
    class = "rlang_error"
  )
})

test_that("w_def aborts when taxa_df lacks a CommonName column", {
  expect_error(
    extract_common_names_w_def(
      desc_df("Atlantic salmon (Salmo salar)"), "desc",
      data.frame(Name = "salmon")
    ),
    class = "rlang_error"
  )
})


# Edge cases --------------------------

test_that("wo_def returns NA for an empty string", {
  result <- extract_common_names_wo_def(desc_df(""), "desc", taxa_fixture)
  expect_true(is.na(result$desc_com_name_wo_def))
})

test_that("w_def returns NA for a description with only a paren and no pre-paren text", {
  result <- extract_common_names_w_def(desc_df("(Salmo salar)"), "desc", taxa_fixture)
  expect_true(is.na(result$desc_com_name_w_def))
})

test_that("matched terms are deduplicated across compound segments", {
  # Both segments would match "salmon" — should appear only once
  df <- desc_df("Salmon (Salmo salar), salmon (Oncorhynchus spp.)")
  result <- extract_common_names_w_def(df, "desc", taxa_fixture)
  matched <- strsplit(result$desc_com_name_w_def, ";")[[1]]
  expect_equal(length(matched[matched == "salmon"]), 1L)
})
