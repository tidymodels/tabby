# Mocks brulee's TabPFN weight loading and inference so the parsnip wrapper's
# fit + predict can be exercised end-to-end without network access or the
# pretrained weights (fetched by `brulee::tab_pfn_download_weights()`). Mirrors
# the approach in `helper-icl.R`. Only regression fits are covered.

stub_tabpfn_loaders <- function() {
  bindings <- list(
    # `tabpfn_impl()` loads the checkpoint and builds the ensemble members. The
    # stand-in keeps only what `new_brulee_tab_pfn()` and `print()` read.
    tabpfn_impl = function(x, y, options, version, ...) {
      list(
        version = version,
        device = "cpu",
        n_estimators = 1L,
        x_train = x,
        y_train = y
      )
    },
    # The real encoder is built by `tabpfn_impl()`; the predictors are only
    # counted by the mocked inference below.
    tabpfn_encode = function(encoder, x, ...) {
      x
    },
    # Deterministic, non-constant predictions with quantiles that increase with
    # the level.
    tabpfn_predict_regression = function(fit, x_new, quantile_levels = NULL) {
      center <- seq_len(nrow(x_new)) + mean(fit$y_train)
      res <- list(mean = center)
      if (length(quantile_levels) > 0) {
        res$quantiles <- outer(center, stats::qnorm(quantile_levels), "+")
      }
      res
    }
  )

  do.call(
    testthat::local_mocked_bindings,
    c(bindings, list(.package = "brulee", .env = parent.frame()))
  )
}

# A small regression data set for the foundation model tests.
deliveries_subset <- function() {
  dat <- modeldata::deliveries[1:40, ]
  dat[, c("time_to_delivery", "hour", "day", "distance")]
}
