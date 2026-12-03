test_that("tabular_icl() is registered with parsnip", {
  reregister_model("tabular_icl")
  expect_no_error(make_tabular_icl())

  engines <- parsnip::show_engines("tabular_icl")
  expect_true("brulee" %in% engines$engine)
  expect_setequal(
    engines$mode,
    c("classification", "quantile regression", "regression")
  )
})

test_that("required_pkgs.tabular_icl() returns expected packages", {
  spec <- tabular_icl()
  expect_equal(required_pkgs(spec), c("brulee", "tabby"))
})

test_that("tabular_icl() registers engine arguments for tuning", {
  expect_engine_args(
    tabular_icl(),
    c(
      normalization = "normalization",
      training_set_limit = "training_set_limit"
    )
  )
})

test_that("tabular_icl() fits and predicts in classification mode", {
  skip_on_cran()
  skip_if_not_installed("brulee")
  skip_if_not_installed("torch")
  skip_if_not(torch::torch_is_installed())

  stub_tabicl_loaders()

  spec <- tabular_icl() |>
    parsnip::set_engine("brulee") |>
    parsnip::set_mode("classification")

  fit <- parsnip::fit(spec, Species ~ ., data = iris)
  expect_s3_class(fit, "model_fit")
  expect_s3_class(fit$fit, "brulee_tab_icl")

  cls <- predict(fit, iris)
  expect_s3_class(cls, "tbl_df")
  expect_named(cls, ".pred_class")
  expect_s3_class(cls$.pred_class, "factor")
  expect_equal(nrow(cls), nrow(iris))
  # The deterministic stub rotates the arg-max across rows, so predictions must
  # not collapse to a single class.
  expect_gt(length(unique(cls$.pred_class)), 1L)

  prob <- predict(fit, iris, type = "prob")
  expect_s3_class(prob, "tbl_df")
  expect_named(
    prob,
    paste0(".pred_", levels(iris$Species))
  )
  expect_equal(nrow(prob), nrow(iris))
})

test_that("tabular_icl() fits and predicts in regression mode", {
  skip_on_cran()
  skip_if_not_installed("brulee")
  skip_if_not_installed("torch")
  skip_if_not(torch::torch_is_installed())

  stub_tabicl_loaders()

  spec <- tabular_icl() |>
    parsnip::set_engine("brulee") |>
    parsnip::set_mode("regression")

  fit <- parsnip::fit(spec, mpg ~ ., data = mtcars)
  expect_s3_class(fit, "model_fit")
  expect_s3_class(fit$fit, "brulee_tab_icl")

  preds <- predict(fit, mtcars)
  expect_s3_class(preds, "tbl_df")
  expect_named(preds, ".pred")
  expect_true(is.numeric(preds$.pred))
  expect_equal(nrow(preds), nrow(mtcars))
  # The deterministic stub varies the prediction by row, so .pred must be
  # non-constant.
  expect_gt(length(unique(preds$.pred)), 1L)
})

test_that("quantile levels are not part of the tabular_icl() fit call", {
  spec <- tabular_icl() |>
    parsnip::set_engine("brulee") |>
    parsnip::set_mode("quantile regression", quantile_levels = (1:9) / 10)

  trans <- parsnip::translate(spec)

  expect_equal(trans$method$fit$func, c(pkg = "brulee", fun = "brulee_tab_icl"))
  # brulee takes the levels when predicting, not when fitting.
  expect_false("quantile_levels" %in% names(trans$method$fit$args))
})

test_that("tabular_icl() fits and predicts in quantile regression mode", {
  skip_on_cran()
  skip_if_not_installed("brulee")
  skip_if_not_installed("torch")
  skip_if_not(torch::torch_is_installed())
  skip_if_not_installed("modeldata")

  stub_tabicl_loaders()
  dat <- deliveries_subset()
  levels <- c(0.1, 0.5, 0.9)

  spec <- tabular_icl() |>
    parsnip::set_engine("brulee") |>
    parsnip::set_mode("quantile regression", quantile_levels = levels)

  fit <- parsnip::fit(spec, time_to_delivery ~ ., data = dat)
  expect_s3_class(fit, "model_fit")
  expect_s3_class(fit$fit, "brulee_tab_icl")

  preds <- predict(fit, dat)
  expect_s3_class(preds, "tbl_df")
  expect_named(preds, ".pred_quantile")
  expect_s3_class(preds$.pred_quantile, "quantile_pred")
  expect_equal(nrow(preds), nrow(dat))
  expect_equal(hardhat::extract_quantile_levels(preds$.pred_quantile), levels)

  values <- as.matrix(preds$.pred_quantile)
  expect_all_true(values[, 1] < values[, 3])

  aug <- parsnip::augment(fit, dat)
  expect_named(aug, c(".pred_quantile", names(dat)))

  expect_snapshot(
    error = TRUE,
    predict(fit, dat, quantile_levels = 0.5)
  )
})
