test_that("tabular_pfn() is registered with parsnip", {
  reregister_model("tabular_pfn")
  expect_no_error(make_tabular_pfn())

  engines <- parsnip::show_engines("tabular_pfn")
  expect_true("tabpfn" %in% engines$engine)
  expect_setequal(engines$mode, c("classification", "regression"))
})

test_that("required_pkgs.tabular_pfn() returns expected packages", {
  spec <- tabular_pfn()
  expect_equal(required_pkgs(spec), c("tabpfn", "tabby"))
})

test_that("tabular_pfn() registers brulee engine arguments for tuning", {
  reregister_model("tabular_pfn")
  make_tabular_pfn()
  make_tabular_brulee_pfn()

  res <- generics::tunable(parsnip::set_engine(tabular_pfn(), "brulee"))
  res <- res[res$component_id == "engine", ]
  expect_identical(res$name, "training_set_limit")
  expect_identical(res$call_info[[1]]$pkg, "dials")
  expect_identical(res$call_info[[1]]$fun, "training_set_limit")
})

test_that("tabular_pfn() registers engine arguments for tuning", {
  expect_engine_args(
    tabular_pfn(),
    c(training_set_limit = "training_set_limit")
  )
})

test_that("the brulee engine for tabular_pfn() has a quantile regression mode", {
  reregister_model("tabular_pfn")
  make_tabular_pfn()
  make_tabular_brulee_pfn()

  engines <- parsnip::show_engines("tabular_pfn")
  brulee_modes <- engines$mode[engines$engine == "brulee"]
  expect_setequal(
    brulee_modes,
    c("classification", "quantile regression", "regression")
  )
  expect_setequal(
    engines$mode[engines$engine == "tabpfn"],
    c("classification", "regression")
  )
})

test_that("quantile levels are not part of the tabular_pfn() fit call", {
  spec <- tabular_pfn() |>
    parsnip::set_engine("brulee") |>
    parsnip::set_mode("quantile regression", quantile_levels = (1:9) / 10)

  trans <- parsnip::translate(spec)

  expect_equal(trans$method$fit$func, c(pkg = "brulee", fun = "brulee_tab_pfn"))
  # brulee takes the levels when predicting, not when fitting.
  expect_false("quantile_levels" %in% names(trans$method$fit$args))
})

test_that("tabular_pfn() fits and predicts in quantile regression mode", {
  skip_on_cran()
  skip_if_not_installed("brulee")
  skip_if_not_installed("torch")
  skip_if_not(torch::torch_is_installed())
  skip_if_not_installed("modeldata")

  stub_tabpfn_loaders()
  dat <- deliveries_subset()
  levels <- c(0.1, 0.5, 0.9)

  spec <- tabular_pfn() |>
    parsnip::set_engine("brulee") |>
    parsnip::set_mode("quantile regression", quantile_levels = levels)

  fit <- parsnip::fit(spec, time_to_delivery ~ ., data = dat)
  expect_s3_class(fit, "model_fit")
  expect_s3_class(fit$fit, "brulee_tab_pfn")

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
