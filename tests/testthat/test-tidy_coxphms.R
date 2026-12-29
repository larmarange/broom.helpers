test_that("tidy_coxphms() works with survival::coxphms.object models", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("survival")

  df <- MASS::Melanoma
  df$id <- row.names(df)
  df$sex <- factor(df$sex, 0:1, c("male", "female"))
  df$status <-
    df$status |>
    factor(c(2, 1, 3), c("alive", "died from melanoma", "dead from other causes"))

  mod <- survival::coxph(survival::Surv(time, status) ~ sex, data = df, id = id)
  res <- tidy_coxphms(mod)

  expect_equal(res$original_term, c("sexfemale_1:2", "sexfemale_1:3"))
  expect_equal(res$term, c("sexfemale", "sexfemale"))
  expect_equal(res$state, c("1:2", "1:3"))
  expect_equal(res$y.level, c("died from melanoma", "dead from other causes"))
})

test_that("tidy_coxphms() works when variable names contain underscores", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("survival")

  df <- MASS::Melanoma
  df$id <- row.names(df)
  df$sex <- factor(df$sex, 0:1, c("male", "female"))
  df$status <-
    df$status |>
    factor(c(2, 1, 3), c("alive", "died from melanoma", "dead from other causes"))
  df$my_var <- factor(df$ulcer)

  mod <- survival::coxph(survival::Surv(time, status) ~ sex + my_var, data = df, id = id)
  res <- tidy_coxphms(mod)

  # terms are not split at the underscores inside variable names
  expect_setequal(unique(res$term), c("sexfemale", "my_var1"))
  expect_false(anyNA(res$term))
  expect_false(anyNA(res$y.level))
  expect_setequal(unique(res$y.level), c("died from melanoma", "dead from other causes"))

  # tidy_plus_plus() does not silently drop rows (#309 regression)
  res_tpp <- tidy_plus_plus(mod)
  expect_setequal(unique(res_tpp$variable), c("sex", "my_var"))
})

test_that("tidy_coxphms() requires a coxphms object", {
  expect_error(
    tidy_coxphms(stats::lm(mpg ~ disp, data = mtcars)),
    "coxphms"
  )
})
