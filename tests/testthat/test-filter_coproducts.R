# ── filter_coproducts(): correct filtering behaviour ─────────────────────────

test_that("filter_coproducts removes co-product rows, retains primary rows", {
  df <- data.frame(
    hs_version = c("HS22", "HS22", "HS22"),
    hs6        = c("030291", "030299", "030111"),
    hs4_desc   = c("Fish, fresh or chilled", "Fish, fresh or chilled", "Live fish"),
    hs5_desc   = c(NA, NA, NA),
    hs6_desc   = c("Livers and roes", "Shark fins", "Trout (Salmo trutta, Oncorhynchus mykiss)"),
    stringsAsFactors = FALSE
  )
  coproducts <- detect_coproducts(df)
  result     <- filter_coproducts(df, coproducts)

  expect_equal(nrow(result), 1L)
  expect_equal(result$hs6[1], "030111")
})

test_that("filter_coproducts returns df unchanged when coproducts is empty", {
  df <- data.frame(
    hs_version = "HS22",
    hs6        = "030111",
    hs4_desc   = "Live fish",
    hs5_desc   = NA_character_,
    hs6_desc   = "Trout (Salmo trutta, Oncorhynchus mykiss)",
    stringsAsFactors = FALSE
  )
  empty_coproducts <- df[0, ]
  result           <- filter_coproducts(df, empty_coproducts)

  expect_equal(nrow(result), 1L)
  expect_equal(result, df)
})

test_that("filter_coproducts return value is visible (targets-compatible)", {
  df <- data.frame(
    hs_version = "HS22",
    hs6        = "030111",
    hs4_desc   = "Live fish",
    hs5_desc   = NA_character_,
    hs6_desc   = "Trout (Salmo trutta, Oncorhynchus mykiss)",
    stringsAsFactors = FALSE
  )
  coproducts <- df[0, ]
  expect_true(withVisible(filter_coproducts(df, coproducts))$visible)
})

test_that("filter_coproducts preserves all columns and column order", {
  df <- data.frame(
    hs_version = c("HS22", "HS22"),
    hs6        = c("030291", "030111"),
    hs4_desc   = c("Fish, fresh or chilled", "Live fish"),
    hs5_desc   = c(NA, NA),
    hs6_desc   = c("Livers and roes", "Trout (Salmo trutta, Oncorhynchus mykiss)"),
    stringsAsFactors = FALSE
  )
  coproducts <- detect_coproducts(df)
  result     <- filter_coproducts(df, coproducts)

  expect_equal(names(result), names(df))
})


# ── filter_coproducts(): input validation ────────────────────────────────────

test_that("filter_coproducts errors on non-data-frame df", {
  expect_error(
    filter_coproducts(list(), data.frame()),
    class = "rlang_error"
  )
})

test_that("filter_coproducts errors on non-data-frame coproducts", {
  df <- data.frame(hs_version = "HS22", hs6 = "030111", stringsAsFactors = FALSE)
  expect_error(
    filter_coproducts(df, list()),
    class = "rlang_error"
  )
})

test_that("filter_coproducts errors when df is missing key columns", {
  df         <- data.frame(hs6_desc = "Trout", stringsAsFactors = FALSE)
  coproducts <- data.frame(hs_version = "HS22", hs6 = "030291", stringsAsFactors = FALSE)
  expect_error(filter_coproducts(df, coproducts), class = "rlang_error")
})

test_that("filter_coproducts errors when coproducts is missing key columns", {
  df         <- data.frame(hs_version = "HS22", hs6 = "030111", stringsAsFactors = FALSE)
  coproducts <- data.frame(hs6_desc = "Livers and roes", stringsAsFactors = FALSE)
  expect_error(filter_coproducts(df, coproducts), class = "rlang_error")
})
