## R CMD check results
0 errors | 0 warnings | 0 notes

## Comments to CRAN
This is a submission of statease 1.5.0.

Changes in this version:
1. analyze() now routes a formula with a binary outcome and a numeric
   predictor to logistic_interpret().
2. logistic_interpret() now accepts text and factor outcomes, which
   previously failed with an error, and reports which level is modelled
   as the event.
3. The assumption checks now include outlier notes (the 1.5 x IQR rule
   and standardized residuals).
4. Bundled Shiny app: added a study-design context field on each tab and
   a clear message from run_app() when suggested packages are missing.
   Removed deployment metadata from inst/shiny.
5. Minor wording fix in cor_interpret().
