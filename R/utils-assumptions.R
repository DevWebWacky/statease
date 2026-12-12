# Internal shared regression diagnostic helpers.
# Used by reg_interpret(), mlr_interpret(), and check_assumptions()
# so all three compute homoscedasticity, independence, and VIF the
# same way, from one source, rather than three separate implementations.

.se_check_homoscedasticity <- function(model) {
  bp <- tryCatch(car::ncvTest(model), error = function(e) NULL)
  if (is.null(bp)) return(NULL)
  list(
    p      = bp$p,
    status = if (bp$p >= 0.05) "PASSED" else "WARNING"
  )
}

.se_check_independence <- function(model) {
  dw <- tryCatch(car::durbinWatsonTest(model), error = function(e) NULL)
  if (is.null(dw)) return(NULL)
  list(
    dw     = dw$dw,
    p      = dw$p,
    status = if (dw$p >= 0.05) "PASSED" else "WARNING"
  )
}

.se_check_vif <- function(model) {
  vif_vals <- tryCatch(car::vif(model), error = function(e) NULL)
  if (is.null(vif_vals)) return(NULL)
  max_vif <- max(vif_vals)
  list(
    max_vif = max_vif,
    status  = if (max_vif < 5) "PASSED" else "WARNING"
  )
}

.se_check_separation <- function(model) {
  coefs <- suppressWarnings(summary(model)$coefficients)
  se    <- coefs[, "Std. Error"]
  est   <- coefs[, "Estimate"]

  # Signal 1: any coefficient with an implausibly large standard error
  # (a well-known numerical fingerprint of separation, not a formal test)
  huge_se <- any(se > 20, na.rm = TRUE)

  # Signal 2: fitted probabilities pushed to the numerical boundary
  fitted_vals    <- fitted(model)
  extreme_fitted <- any(fitted_vals < 1e-6 | fitted_vals > 1 - 1e-6)

  # Signal 3: glm() itself failed to converge cleanly
  no_converge <- !isTRUE(model$converged)

  flagged <- huge_se || extreme_fitted || no_converge

  list(
    status = if (flagged) "WARNING" else "PASSED",
    detail = if (flagged) {
      "possible separation detected; coefficient estimates may be unreliable"
    } else {
      "no obvious numerical evidence of separation"
    }
  )
}

.se_check_outliers <- function(groups) {
  # groups: a NAMED list of numeric vectors (one per group or variable)
  info <- lapply(groups, function(v) {
    v <- v[is.finite(v)]
    if (length(v) < 4) {
      return(list(n = length(v), out = NA_integer_, why = "fewer than 4 values"))
    }
    q   <- quantile(v, c(0.25, 0.75), names = FALSE)
    iqr <- q[2] - q[1]
    if (iqr == 0) {
      return(list(n = length(v), out = NA_integer_, why = "IQR is 0"))
    }
    list(n   = length(v),
         out = sum(v < q[1] - 1.5 * iqr | v > q[2] + 1.5 * iqr),
         why = NA_character_)
  })

  nm       <- names(groups)
  out      <- vapply(info, function(i) i$out, integer(1))
  n_each   <- vapply(info, function(i) i$n, integer(1))
  assessed <- !is.na(out)

  reasons <- ""
  if (any(!assessed)) {
    why     <- vapply(info[!assessed], function(i) i$why, character(1))
    reasons <- paste0(nm[!assessed], " (", why, ")", collapse = ", ")
  }

  if (!any(assessed)) {
    return(list(status = "NOTE",
                detail = paste0("could not be assessed: ", reasons)))
  }

  extra     <- if (nzchar(reasons)) paste0("; not assessed: ", reasons) else ""
  total_out <- sum(out[assessed])
  total_n   <- sum(n_each[assessed])

  if (total_out == 0) {
    return(list(status = "PASSED",
                detail = paste0("no values outside 1.5 x IQR", extra)))
  }

  hits     <- assessed & out > 0
  by_group <- if (length(groups) > 1) {
    paste0(" (", paste0(nm[hits], ": ", out[hits], collapse = ", "), ")")
  } else ""

  list(status = "NOTE",
       detail = sprintf(
         "%d of %d values outside 1.5 x IQR%s; inspect these values before relying on the result%s",
         total_out, total_n, by_group, extra))
}

.se_check_std_residuals <- function(model) {
  r <- tryCatch(rstandard(model), error = function(e) NULL)
  if (is.null(r)) return(NULL)
  r     <- r[is.finite(r)]
  n_out <- sum(abs(r) > 3)
  if (n_out == 0) {
    list(status = "PASSED",
         detail = "no observations with |standardized residual| > 3")
  } else {
    list(status = "NOTE",
         detail = sprintf(
           "%d of %d observations with |standardized residual| > 3; inspect these observations before relying on the result",
           n_out, length(r)))
  }
}
