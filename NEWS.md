# statease 1.5.0

* `analyze()` now routes a formula with a binary outcome and at least one
  numeric predictor to `logistic_interpret()`.
* `logistic_interpret()` now accepts text and factor outcomes (these
  previously failed with an error) and states which level is modelled as the
  event. Numeric outcomes must be coded 0/1.
* Assumption checks now include an outlier note: the 1.5 x IQR rule within
  each group or variable for `ttest_interpret()`, `anova_interpret()` and
  `cor_interpret()`, and standardized residuals (|r| > 3) for
  `reg_interpret()`, `mlr_interpret()` and `anova2_interpret()`. Outliers
  are reported as a NOTE, never a WARNING.
* The bundled Shiny app (`run_app()`) has a study design / context box on
  every analysis tab, shows the installed package version on its About page,
  and `run_app()` now tells you which suggested packages are missing instead
  of failing with an obscure error.
* Reworded the relationship sentence in `cor_interpret()` output.
* Removed the hosted web version of the app and deployment metadata from
  `inst/shiny`. Use `statease::run_app()`.

# statease 1.4.0

# statease 1.3.0

# statease 1.2.1

# statease 1.2.0

# statease 1.1.0

# statease 1.0.0

# statease 0.1.0

* Initial CRAN submission.
