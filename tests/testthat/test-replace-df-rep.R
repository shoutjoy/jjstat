test_that("exact replacement accepts duplicate patterns and uses the first value", {
  changes <- c("a", "first", "a", "second", "b", "last")
  expect_identical(
    replace_df_rep(c("a", "b", "aa", NA_character_), changes, exact = TRUE),
    c("first", "last", "aa", NA_character_)
  )
  expect_identical(
    replace_df_rep("a", "a", "same", "a", "same", exact = TRUE),
    "same"
  )
  expect_identical(
    replace_df_rep("a", "a", NA_character_, "a", "second", exact = TRUE),
    NA_character_
  )
})

test_that("duplicate mappings preserve data frame columns and selected scope", {
  dat <- data.frame(
    term = c("a", "b", NA_character_),
    other = c("a", "b", "aa"),
    value = c(1.5, NA_real_, 3),
    date = as.Date(c("2026-01-01", NA, "2026-01-03"))
  )
  changes <- c("a", "b", "a", "ignored", "b", "c")
  expected <- dat
  expected$term <- c("b", "c", NA_character_)
  expect_identical(
    replace_df_rep(dat, changes, exact = TRUE, col = "term"), expected
  )
  expected$other <- c("b", "c", "aa")
  expect_identical(replace_df_rep(dat, changes, exact = TRUE), expected)
})

test_that("duplicate mappings preserve factors and merge recoded levels", {
  x <- ordered(c("a", "b", "c", NA), levels = c("a", "b", "c"))
  changes <- c("a", "same", "a", "ignored", "b", "same")
  expected <- ordered(c("same", "same", "c", NA), levels = c("same", "c"))
  expect_identical(replace_df_rep(x, changes, exact = TRUE, chr = FALSE), expected)
  expect_identical(
    replace_df_rep(x, changes, exact = TRUE),
    c("same", "same", "c", NA_character_)
  )
})

test_that("exact replacement still validates invalid mappings", {
  expect_error(replace_df_rep("a", "a", exact = TRUE), "pairs")
  expect_error(replace_df_rep("a", NA_character_, "b", exact = TRUE), "NA")
})