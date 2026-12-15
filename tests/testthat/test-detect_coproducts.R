# ── .is_coproduct_desc(): co-product strings → TRUE ──────────────────────────

test_that(".is_coproduct_desc returns TRUE for 'livers and roes'", {
  expect_true(artis:::.is_coproduct_desc(NA, NA, "livers and roes"))
})

test_that(".is_coproduct_desc returns TRUE for 'fish meal' in hs4_desc", {
  expect_true(artis:::.is_coproduct_desc("Flours, meals and pellets, of fish", NA, "Fish meal"))
})

test_that(".is_coproduct_desc returns TRUE for 'shark fin' in hs6_desc", {
  expect_true(artis:::.is_coproduct_desc(NA, NA, "Shark fins"))
})

test_that(".is_coproduct_desc returns TRUE for 'offal' in hs5_desc", {
  expect_true(artis:::.is_coproduct_desc("Fresh or chilled fish", "Edible fish offal", NA))
})

test_that(".is_coproduct_desc returns TRUE for 'surimi'", {
  expect_true(artis:::.is_coproduct_desc(NA, NA, "Surimi"))
})

test_that(".is_coproduct_desc is case-insensitive: 'FISH OIL' → TRUE", {
  expect_true(artis:::.is_coproduct_desc(NA, NA, "FISH OIL"))
})


# ── .is_coproduct_desc(): primary taxa strings → FALSE ───────────────────────

test_that(".is_coproduct_desc returns FALSE for primary taxa binomial", {
  expect_false(artis:::.is_coproduct_desc("Live fish", "Salmonidae", "Trout (Salmo trutta, Oncorhynchus mykiss)"))
})

test_that(".is_coproduct_desc returns FALSE for 'Carp'", {
  expect_false(artis:::.is_coproduct_desc("Live fish", "Other live fish :", "Carp"))
})

test_that(".is_coproduct_desc returns FALSE for 'Live fish'", {
  expect_false(artis:::.is_coproduct_desc("Live fish", NA, "Eels (Anguilla spp.)"))
})


# ── .is_coproduct_desc(): NA handling ────────────────────────────────────────

test_that(".is_coproduct_desc handles all-NA inputs without error", {
  expect_false(artis:::.is_coproduct_desc(NA, NA, NA))
})

test_that(".is_coproduct_desc does not match the literal string 'NA'", {
  # NA fields should be coerced to "", not "NA"
  expect_false(artis:::.is_coproduct_desc(NA, NA, "Fresh or chilled"))
})


# ── detect_coproducts(): correct detection behaviour ─────────────────────────

test_that("detect_coproducts returns co-product rows from a fixture df", {
  df <- data.frame(
    hs_version = c("HS22", "HS22", "HS22"),
    hs6        = c("030291", "030299", "030390"),
    hs4_desc   = c("Fish, fresh or chilled", "Fish, fresh or chilled", "Fish, frozen"),
    hs5_desc   = c(NA, NA, NA),
    hs6_desc   = c("Livers and roes", "Shark fins", "Eels (Anguilla spp.)"),
    stringsAsFactors = FALSE
  )
  result <- detect_coproducts(df)

  expect_equal(nrow(result), 2L)
  expect_true(all(result$hs6 %in% c("030291", "030299")))
})

test_that("detect_coproducts returns zero-row df when no co-products present", {
  df <- data.frame(
    hs_version = "HS22",
    hs6        = "030111",
    hs4_desc   = "Live fish",
    hs5_desc   = NA_character_,
    hs6_desc   = "Trout (Salmo trutta, Oncorhynchus mykiss)",
    stringsAsFactors = FALSE
  )
  result <- detect_coproducts(df)

  expect_equal(nrow(result), 0L)
  expect_equal(names(result), names(df))
})

test_that("detect_coproducts return value is visible (targets-compatible)", {
  df <- data.frame(
    hs_version = "HS22",
    hs6        = "030291",
    hs4_desc   = "Fish, fresh or chilled",
    hs5_desc   = NA_character_,
    hs6_desc   = "Livers and roes",
    stringsAsFactors = FALSE
  )
  expect_true(withVisible(detect_coproducts(df))$visible)
})


# ── detect_coproducts(): input validation ────────────────────────────────────

test_that("detect_coproducts errors on non-data-frame input", {
  expect_error(
    detect_coproducts(list(hs_version = "HS22", hs6 = "030291")),
    class = "rlang_error"
  )
})

test_that("detect_coproducts errors when required columns are missing", {
  df <- data.frame(hs6 = "030291", hs6_desc = "Livers and roes", stringsAsFactors = FALSE)
  expect_error(detect_coproducts(df), class = "rlang_error")
})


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
