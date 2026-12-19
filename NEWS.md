# tabby (development version)

# tabby 0.1.1

* The brulee engines for `tabular_icl()` and `tabular_pfn()` gain a `"quantile regression"` mode. The quantile levels are given to `set_mode()` and predictions are returned in a `.pred_quantile` column.

* Saint's `target_token` parameter was removed in brulee and here. 

# tabby 0.1.0

* A `tabular_pfn()` engine for the pure R torch TabPFN implementation of that model was added (`method = "brulee"`). 

* Engine arguments for the brulee and tabpfn engines are now registered as tuning parameters: the learning rate schedule arguments (`initial`, `largest`, `reduction`, `steps`, `step_size`, `decay`) for `tabular_auto_int()`, `tabular_resnet()`, `tabular_rln()`, and `tabular_saint()`; `normalization` and `training_set_limit` for `tabular_icl()`; and `training_set_limit` for `tabular_pfn()`.

# tabby 0.0.1

* Initial CRAN submission.
