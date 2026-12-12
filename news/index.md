# Changelog

## statease 1.5.0

- [`analyze()`](https://devwebwacky.github.io/statease/reference/analyze.md)
  now routes a formula with a binary outcome and at least one numeric
  predictor to
  [`logistic_interpret()`](https://devwebwacky.github.io/statease/reference/logistic_interpret.md).
- [`logistic_interpret()`](https://devwebwacky.github.io/statease/reference/logistic_interpret.md)
  now accepts text and factor outcomes (these previously failed with an
  error) and states which level is modelled as the event. Numeric
  outcomes must be coded 0/1.
- Assumption checks now include an outlier note: the 1.5 x IQR rule
  within each group or variable for
  [`ttest_interpret()`](https://devwebwacky.github.io/statease/reference/ttest_interpret.md),
  [`anova_interpret()`](https://devwebwacky.github.io/statease/reference/anova_interpret.md)
  and
  [`cor_interpret()`](https://devwebwacky.github.io/statease/reference/cor_interpret.md),
  and standardized residuals (\|r\| \> 3) for
  [`reg_interpret()`](https://devwebwacky.github.io/statease/reference/reg_interpret.md),
  [`mlr_interpret()`](https://devwebwacky.github.io/statease/reference/mlr_interpret.md)
  and
  [`anova2_interpret()`](https://devwebwacky.github.io/statease/reference/anova2_interpret.md).
  Outliers are reported as a NOTE, never a WARNING.
- The bundled Shiny app (`run_app()`) has a study design / context box
  on every analysis tab, shows the installed package version on its
  About page, and `run_app()` now tells you which suggested packages are
  missing instead of failing with an obscure error.
- Reworded the relationship sentence in
  [`cor_interpret()`](https://devwebwacky.github.io/statease/reference/cor_interpret.md)
  output.
- Removed the hosted web version of the app and deployment metadata from
  `inst/shiny`. Use `statease::run_app()`.

## statease 1.4.0

CRAN release: 2026-08-20

## statease 1.3.0

CRAN release: 2026-07-02

## statease 1.2.1

CRAN release: 2026-06-07

## statease 1.2.0

CRAN release: 2026-06-03

## statease 1.1.0

CRAN release: 2026-05-16

## statease 1.0.0

CRAN release: 2026-05-05

## statease 0.1.0

- Initial CRAN submission.
