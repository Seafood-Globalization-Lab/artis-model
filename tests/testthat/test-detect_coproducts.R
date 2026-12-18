# ── .is_coproduct_desc(): co-product strings → TRUE ──────────────────────────

test_that(".is_coproduct_desc returns TRUE for 'livers and roes'", {
  expect_true(artis:::.is_coproduct_desc(NA, "livers and roes"))
})

test_that(".is_coproduct_desc returns TRUE for 'shark fin' in hs6_desc", {
  expect_true(artis:::.is_coproduct_desc(NA, "Shark fins"))
})

test_that(".is_coproduct_desc returns TRUE for 'offal' in hs5_desc", {
  expect_true(artis:::.is_coproduct_desc("Edible fish offal", NA))
})

test_that(".is_coproduct_desc returns TRUE for 'surimi'", {
  expect_true(artis:::.is_coproduct_desc(NA, "Surimi"))
})

test_that(".is_coproduct_desc is case-insensitive: 'FISH OIL' → TRUE", {
  expect_true(artis:::.is_coproduct_desc(NA, "FISH OIL"))
})


# ── .is_coproduct_desc(): primary taxa strings → FALSE ───────────────────────

test_that(".is_coproduct_desc returns FALSE for primary taxa binomial", {
  expect_false(artis:::.is_coproduct_desc("Salmonidae", "Trout (Salmo trutta, Oncorhynchus mykiss)"))
})

test_that(".is_coproduct_desc returns FALSE for 'Carp'", {
  expect_false(artis:::.is_coproduct_desc("Other live fish :", "Carp"))
})

test_that(".is_coproduct_desc returns FALSE for 'Live fish'", {
  expect_false(artis:::.is_coproduct_desc(NA, "Eels (Anguilla spp.)"))
})


# ── .is_coproduct_desc(): NA handling ────────────────────────────────────────

test_that(".is_coproduct_desc handles all-NA inputs without error", {
  expect_false(artis:::.is_coproduct_desc(NA, NA))
})

test_that(".is_coproduct_desc does not match the literal string 'NA'", {
  expect_false(artis:::.is_coproduct_desc(NA, "Fresh or chilled"))
})


# ── .is_coproduct_desc(): exclusion-clause guard ─────────────────────────────

test_that(".is_coproduct_desc returns FALSE for 'excluding livers and roes'", {
  expect_false(
    artis:::.is_coproduct_desc(
      "Salmonidae",
      "Fresh or chilled Atlantic salmon, excluding livers and roes"
    )
  )
})

test_that(".is_coproduct_desc returns FALSE when entire hs6_desc is an exclusion clause", {
  expect_false(artis:::.is_coproduct_desc(NA, "Excluding roes and milt"))
})

test_that(".is_coproduct_desc returns TRUE for affirmative co-product without exclusion prefix", {
  expect_true(artis:::.is_coproduct_desc(NA, "Livers and roes, fresh or chilled"))
})

test_that(".is_coproduct_desc returns FALSE for 'other than edible fish offal' in hs5_desc", {
  expect_false(
    artis:::.is_coproduct_desc(
      "smoked fish, including fillets, other than edible fish offal :",
      "pacific salmon (oncorhynchus nerka, oncorhynchus gorbuscha)"
    )
  )
})

test_that(".is_coproduct_desc returns FALSE for 'other than edible fish offal' in salted fish code", {
  expect_false(
    artis:::.is_coproduct_desc(
      "fish, salted but not dried or smoked and fish in brine, other than edible fish offal :",
      "herrings (clupea harengus, clupea pallasii)"
    )
  )
})

test_that(".is_coproduct_desc returns TRUE for meal/flour/pellet in Chapter 03 form (030510)", {
  expect_true(
    artis:::.is_coproduct_desc(
      "flours, meals and pellets of fish, fit for human consumption",
      NA
    )
  )
})

test_that(".is_coproduct_desc returns TRUE for meal/flour/pellet with 'other than crustaceans' (030791)", {
  expect_true(
    artis:::.is_coproduct_desc(
      "other, including flours, meals and pellets of aquatic invertebrates other than crustaceans, fit for human consumption :",
      "live, fresh or chilled"
    )
  )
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


