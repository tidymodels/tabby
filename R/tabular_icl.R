#' @export
required_pkgs.tabular_icl <- function(x, infra = TRUE, ...) {
  c("brulee", "tabby")
}

# ------------------------------------------------------------------------------

make_tabular_icl <- function() {
  parsnip::set_model_engine(
    "tabular_icl",
    mode = "classification",
    eng = "brulee"
  )
  parsnip::set_dependency(
    "tabular_icl",
    eng = "brulee",
    pkg = "brulee",
    mode = "classification"
  )
  parsnip::set_dependency(
    "tabular_icl",
    eng = "brulee",
    pkg = "tabby",
    mode = "classification"
  )

  parsnip::set_fit(
    model = "tabular_icl",
    eng = "brulee",
    mode = "classification",
    value = list(
      interface = "formula",
      protect = c("formula", "data"),
      func = c(pkg = "brulee", fun = "brulee_tab_icl"),
      defaults = list()
    )
  )

  parsnip::set_encoding(
    model = "tabular_icl",
    eng = "brulee",
    mode = "classification",
    options = list(
      predictor_indicators = "none",
      compute_intercept = FALSE,
      remove_intercept = FALSE,
      allow_sparse_x = FALSE
    )
  )

  parsnip::set_pred(
    model = "tabular_icl",
    eng = "brulee",
    mode = "classification",
    type = "class",
    value = list(
      pre = NULL,
      post = NULL,
      func = c(fun = "predict"),
      args = list(
        type = "class",
        object = quote(object$fit),
        new_data = quote(new_data)
      )
    )
  )

  parsnip::set_pred(
    model = "tabular_icl",
    eng = "brulee",
    mode = "classification",
    type = "prob",
    value = list(
      pre = NULL,
      post = NULL,
      func = c(fun = "predict"),
      args = list(
        type = "prob",
        object = quote(object$fit),
        new_data = quote(new_data)
      )
    )
  )

  parsnip::set_model_arg(
    model = "tabular_icl",
    eng = "brulee",
    parsnip = "num_estimators",
    original = "num_estimators",
    func = list(pkg = "dials", fun = "num_estimators"),
    has_submodel = FALSE
  )

  parsnip::set_model_arg(
    model = "tabular_icl",
    eng = "brulee",
    parsnip = "softmax_temperature",
    original = "softmax_temperature",
    func = list(pkg = "dials", fun = "softmax_temperature"),
    has_submodel = FALSE
  )

  parsnip::set_model_arg(
    model = "tabular_icl",
    eng = "brulee",
    parsnip = "normalization",
    original = "normalization",
    func = list(pkg = "dials", fun = "normalization"),
    has_submodel = FALSE
  )

  parsnip::set_model_arg(
    model = "tabular_icl",
    eng = "brulee",
    parsnip = "training_set_limit",
    original = "training_set_limit",
    func = list(pkg = "dials", fun = "training_set_limit"),
    has_submodel = FALSE
  )

  # ----------------------------------------------------------------------------

  parsnip::set_model_engine("tabular_icl", mode = "regression", eng = "brulee")
  parsnip::set_dependency(
    "tabular_icl",
    eng = "brulee",
    pkg = "brulee",
    mode = "regression"
  )
  parsnip::set_dependency(
    "tabular_icl",
    eng = "brulee",
    pkg = "tabby",
    mode = "regression"
  )

  parsnip::set_fit(
    model = "tabular_icl",
    eng = "brulee",
    mode = "regression",
    value = list(
      interface = "formula",
      protect = c("formula", "data"),
      func = c(pkg = "brulee", fun = "brulee_tab_icl"),
      defaults = list()
    )
  )

  parsnip::set_encoding(
    model = "tabular_icl",
    eng = "brulee",
    mode = "regression",
    options = list(
      predictor_indicators = "none",
      compute_intercept = FALSE,
      remove_intercept = FALSE,
      allow_sparse_x = FALSE
    )
  )

  parsnip::set_pred(
    model = "tabular_icl",
    eng = "brulee",
    mode = "regression",
    type = "numeric",
    value = list(
      pre = NULL,
      post = NULL,
      func = c(fun = "predict"),
      args = list(
        object = quote(object$fit),
        new_data = quote(new_data)
      )
    )
  )

  # ----------------------------------------------------------------------------

  # Released versions of parsnip do not declare this mode for the model, and
  # an engine cannot be registered for an undeclared mode.
  parsnip::set_model_mode("tabular_icl", mode = "quantile regression")

  parsnip::set_model_engine(
    "tabular_icl",
    mode = "quantile regression",
    eng = "brulee"
  )
  parsnip::set_dependency(
    "tabular_icl",
    eng = "brulee",
    pkg = "brulee",
    mode = "quantile regression"
  )
  parsnip::set_dependency(
    "tabular_icl",
    eng = "brulee",
    pkg = "tabby",
    mode = "quantile regression"
  )

  parsnip::set_fit(
    model = "tabular_icl",
    eng = "brulee",
    mode = "quantile regression",
    value = list(
      interface = "formula",
      protect = c("formula", "data"),
      func = c(pkg = "brulee", fun = "brulee_tab_icl"),
      defaults = list()
    )
  )

  parsnip::set_encoding(
    model = "tabular_icl",
    eng = "brulee",
    mode = "quantile regression",
    options = list(
      predictor_indicators = "none",
      compute_intercept = FALSE,
      remove_intercept = FALSE,
      allow_sparse_x = FALSE
    )
  )

  # brulee takes the quantile levels when predicting, not when fitting (unlike
  # `tabular_chronos()`), so they are read from the mode stored in the spec.
  parsnip::set_pred(
    model = "tabular_icl",
    eng = "brulee",
    mode = "quantile regression",
    type = "quantile",
    value = list(
      pre = NULL,
      post = NULL,
      func = c(fun = "predict"),
      args = list(
        object = quote(object$fit),
        new_data = quote(new_data),
        type = "quantile",
        quantile_levels = quote(object$spec$quantile_levels)
      )
    )
  )
}
