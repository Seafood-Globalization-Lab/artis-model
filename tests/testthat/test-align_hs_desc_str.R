# ── .is_prep_desc(): canonical preparation strings → TRUE ────────────────────

test_that(".is_prep_desc returns TRUE for 'Fresh or chilled'", {
  expect_true(artis:::.is_prep_desc("Fresh or chilled"))
})

test_that(".is_prep_desc returns TRUE for 'Frozen'", {
  expect_true(artis:::.is_prep_desc("Frozen"))
})

test_that(".is_prep_desc returns TRUE for 'Dried, salted or in brine'", {
  expect_true(artis:::.is_prep_desc("Dried, salted or in brine"))
})

test_that(".is_prep_desc returns TRUE for 'Other'", {
  expect_true(artis:::.is_prep_desc("Other"))
})

test_that(".is_prep_desc is case-insensitive: 'FRESH OR CHILLED' → TRUE", {
  expect_true(artis:::.is_prep_desc("FRESH OR CHILLED"))
})


# ── .is_prep_desc(): taxon strings → FALSE ───────────────────────────────────

test_that(".is_prep_desc returns FALSE for binomial taxa string", {
  expect_false(artis:::.is_prep_desc("Salmon (Salmo salar, Oncorhynchus spp.)"))
})

test_that(".is_prep_desc returns FALSE for family-level taxa string", {
  expect_false(artis:::.is_prep_desc("Gadidae"))
})

test_that(".is_prep_desc returns FALSE for common name + binomial", {
  expect_false(artis:::.is_prep_desc("Atlantic cod (Gadus morhua)"))
})

test_that(".is_prep_desc returns FALSE for NA input", {
  expect_false(artis:::.is_prep_desc(NA_character_))
})


# ── align_hs_desc_str(): correct swap behaviour ───────────────────────────────

test_that("swaps hs5_desc and hs6_desc when hs6_desc is a prep string", {
  df <- data.frame(
    hs6      = "030211",
    hs_version = "HS17",
    hs4_desc = "Salmon",
    hs5_desc = "Salmon (Salmo salar, Oncorhynchus spp.)",
    hs6_desc = "Fresh or chilled",
    stringsAsFactors = FALSE
  )
  result <- align_hs_desc_str(df)
  expect_equal(result$hs6_desc[1], "Salmon (Salmo salar, Oncorhynchus spp.)")
  expect_equal(result$hs5_desc[1], "Fresh or chilled")
})

test_that("does not swap when hs6_desc is a taxa string", {
  df <- data.frame(
    hs6      = "030211",
    hs_version = "HS17",
    hs4_desc = "Salmon",
    hs5_desc = "Fresh or chilled",
    hs6_desc = "Salmon (Salmo salar, Oncorhynchus spp.)",
    stringsAsFactors = FALSE
  )
  result <- align_hs_desc_str(df)
  expect_equal(result$hs6_desc[1], "Salmon (Salmo salar, Oncorhynchus spp.)")
  expect_equal(result$hs5_desc[1], "Fresh or chilled")
})

test_that("does not swap when hs6_desc is prep but hs5_desc is NA", {
  df <- data.frame(
    hs6      = "030211",
    hs_version = "HS17",
    hs4_desc = "Salmon",
    hs5_desc = NA_character_,
    hs6_desc = "Frozen",
    stringsAsFactors = FALSE
  )
  result <- align_hs_desc_str(df)
  expect_equal(result$hs6_desc[1], "Frozen")
  expect_true(is.na(result$hs5_desc[1]))
})

test_that("leaves all columns other than hs5_desc and hs6_desc unchanged", {
  df <- data.frame(
    hs6        = "030211",
    hs_version = "HS17",
    hs4_desc   = "Salmon",
    hs5_desc   = "Salmon (Salmo salar, Oncorhynchus spp.)",
    hs6_desc   = "Fresh or chilled",
    extra_col  = "untouched",
    stringsAsFactors = FALSE
  )
  result <- align_hs_desc_str(df)
  expect_equal(result$hs6, df$hs6)
  expect_equal(result$hs_version, df$hs_version)
  expect_equal(result$hs4_desc, df$hs4_desc)
  expect_equal(result$extra_col, df$extra_col)
})

test_that("handles multiple rows with mixed flip and no-flip", {
  df <- data.frame(
    hs5_desc = c(
      "Salmon (Salmo salar, Oncorhynchus spp.)",  # Layout B → swap
      "Fresh or chilled",                          # Layout A → no swap
      NA_character_,                               # NA hs5 → no swap
      "Cod (Gadus morhua)"                         # Layout B → swap
    ),
    hs6_desc = c(
      "Fresh or chilled",
      "Salmon (Salmo salar, Oncorhynchus spp.)",
      "Frozen",
      "Frozen"
    ),
    stringsAsFactors = FALSE
  )
  result <- align_hs_desc_str(df)

  # Row 1: swapped
  expect_equal(result$hs6_desc[1], "Salmon (Salmo salar, Oncorhynchus spp.)")
  expect_equal(result$hs5_desc[1], "Fresh or chilled")

  # Row 2: unchanged
  expect_equal(result$hs6_desc[2], "Salmon (Salmo salar, Oncorhynchus spp.)")
  expect_equal(result$hs5_desc[2], "Fresh or chilled")

  # Row 3: unchanged (hs5_desc is NA)
  expect_equal(result$hs6_desc[3], "Frozen")
  expect_true(is.na(result$hs5_desc[3]))

  # Row 4: swapped
  expect_equal(result$hs6_desc[4], "Cod (Gadus morhua)")
  expect_equal(result$hs5_desc[4], "Frozen")
})

test_that("return value is visible (not invisible)", {
  df <- data.frame(
    hs5_desc = "Salmon (Salmo salar)",
    hs6_desc = "Frozen",
    stringsAsFactors = FALSE
  )
  expect_true(withVisible(align_hs_desc_str(df))$visible)
})

test_that("output has identical structure to input (same columns, same nrow)", {
  df <- data.frame(
    hs5_desc = c("Salmon (Salmo salar)", "Fresh"),
    hs6_desc = c("Frozen", "Cod (Gadus morhua)"),
    stringsAsFactors = FALSE
  )
  result <- align_hs_desc_str(df)
  expect_equal(names(result), names(df))
  expect_equal(nrow(result), nrow(df))
})


# ── align_hs_desc_str(): input validation ────────────────────────────────────

test_that("errors on non-data-frame input", {
  expect_error(align_hs_desc_str(list(hs5_desc = "a", hs6_desc = "b")),
               class = "rlang_error")
})

test_that("errors when hs5_desc column is missing", {
  df <- data.frame(hs6_desc = "Frozen", stringsAsFactors = FALSE)
  expect_error(align_hs_desc_str(df), class = "rlang_error")
})

test_that("errors when hs6_desc column is missing", {
  df <- data.frame(hs5_desc = "Salmon (Salmo salar)", stringsAsFactors = FALSE)
  expect_error(align_hs_desc_str(df), class = "rlang_error")
})

test_that("errors when both required columns are missing", {
  df <- data.frame(hs4_desc = "Fish", stringsAsFactors = FALSE)
  expect_error(align_hs_desc_str(df), class = "rlang_error")
})
