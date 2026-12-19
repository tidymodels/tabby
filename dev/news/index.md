# Changelog

## tabby (development version)

## tabby 0.1.1

CRAN release: 2026-12-18

- The brulee engines for
  [`tabular_icl()`](https://parsnip.tidymodels.org/reference/tabular_icl.html)
  and
  [`tabular_pfn()`](https://parsnip.tidymodels.org/reference/tabular_pfn.html)
  gain a `"quantile regression"` mode. The quantile levels are given to
  [`set_mode()`](https://parsnip.tidymodels.org/reference/set_args.html)
  and predictions are returned in a `.pred_quantile` column.

- Saint’s `target_token` parameter was removed in brulee and here.

## tabby 0.1.0

CRAN release: 2026-11-26

- A
  [`tabular_pfn()`](https://parsnip.tidymodels.org/reference/tabular_pfn.html)
  engine for the pure R torch TabPFN implementation of that model was
  added (`method = "brulee"`).

- Engine arguments for the brulee and tabpfn engines are now registered
  as tuning parameters: the learning rate schedule arguments (`initial`,
  `largest`, `reduction`, `steps`, `step_size`, `decay`) for
  [`tabular_auto_int()`](https://parsnip.tidymodels.org/reference/tabular_auto_int.html),
  [`tabular_resnet()`](https://parsnip.tidymodels.org/reference/tabular_resnet.html),
  [`tabular_rln()`](https://parsnip.tidymodels.org/reference/tabular_rln.html),
  and
  [`tabular_saint()`](https://parsnip.tidymodels.org/reference/tabular_saint.html);
  `normalization` and `training_set_limit` for
  [`tabular_icl()`](https://parsnip.tidymodels.org/reference/tabular_icl.html);
  and `training_set_limit` for
  [`tabular_pfn()`](https://parsnip.tidymodels.org/reference/tabular_pfn.html).

## tabby 0.0.1

CRAN release: 2026-10-15

- Initial CRAN submission.
