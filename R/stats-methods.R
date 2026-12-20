##
## Stats methods for dbreg objects
##

#' Number of estimation rows
#'
#' @param object A fitted `dbreg` or `dbivreg` object.
#' @param ... Unused.
#' @return The number of retained observations before aggregation or
#'   compression, as in [glance()].
#' @examples
#' nobs(dbreg(Temp ~ Wind | Month, data = airquality))
#' @importFrom stats nobs
#' @export
nobs.dbreg = function(object, ...) {
  as.numeric(object[["nobs_orig"]])
}

#' Extract coefficients from dbreg objects
#'
#' @param object A `dbreg` object.
#' @param fe Should the fixed effects be included? Default is `FALSE`.
#' @param ... Additional arguments. Currently unused, except to capture
#' superseded arguments.
#' @examples
#' mod = dbreg(Temp ~ Wind | Month, data = airquality)
#' 
#' # coefficients
#' coef(mod)
#' coef(mod, fe = TRUE)  # include fixed effects
#' 
#' # confidence intervals
#' confint(mod)
#' 
#' # variance-covariance matrix
#' vcov(mod)
#' 
#' # predictions
#' head(predict(mod, newdata = airquality))
#' head(predict(mod, newdata = airquality, interval = "confidence"))
#' @export
coef.dbreg = function(object, fe = FALSE, ...) {
  
  # superseded args handled through ...
  dots = list(...)
  if (length(dots)) {
    if (!is.null(dots[["fes"]]) && !identical(fe, dots[["fes"]])) {
      fe = dots[["fes"]]
      warning('The `fes` argument has been superseded by `fe` (without the "s") and will be deprecated in a future `dbreg` release.\n')

    }
  }
  
  ct = object[["coeftable"]]
  
  if (!isTRUE(fe) && !is.null(object[["fe"]])) {
    coef_names = object[["coef_names"]]
    if (!is.null(coef_names)) {
      ct = ct[coef_names, , drop = FALSE]
    } else {
      xvars = object[["xvars"]]
      ct = ct[xvars, , drop = FALSE]
    }
  }
  
  out = ct[, "estimate"]
  names(out) = rownames(ct)
  out
}

#' Predict method for dbreg objects
#'
#' @param object A `dbreg` object.
#' @param newdata Data frame for predictions. Required for objects that were
#'   estimated using the `"mundlak"` and `"moments"` strategies, since `dbreg`
#'   does not retain any data for these estimations.
#' @param interval Type of interval to compute: `"none"` (default), 
#'   `"confidence"`, or `"prediction"`. Note that `"confidence"` intervals
#'   reflect uncertainty in the estimated mean, while `"prediction"` intervals
#'   additionally account for residual variance. See
#'   \code{\link[stats]{predict.lm}} for details.
#' @param level Confidence level for intervals. Default is 0.95.
#' @param type For generalized linear models, `"response"` (default, as in
#'   `fixest`) for predictions on the scale of the outcome, or `"link"` for the
#'   linear predictor. Ignored for linear models.
#' @param ... Additional arguments (currently unused).
#'
#' @section Generalized linear models:
#' Predictions add the offset (from `newdata`) and, with fixed effects, the
#' estimated value of each row's FE levels; rows with a level not seen in
#' estimation are `NA`. Intervals are not supported.
#'
#' @section Offsets:
#' Predictions with an offset need its column in `newdata`. The cells that
#' `"compress"` models store don't hold it, so these models predict from
#' `newdata` only, not from their stored cells (`newdata = NULL` is an error).
#' 
#' @section Predicting on "demean" strategy objects:
#' 
#' Predicting on `dbreg` objects should generally work as expected. However,
#' predictions from `"demean"` strategy models carry two important caveats:
#' 
#' 1. Predictions require group means to transform back to the original scale.
#' If `newdata` contains the outcome variable, group means are computed from
#' `newdata` and used to return level predictions. If the outcome is absent,
#' within-group predictions (deviations from group means) are returned instead,
#' with a message.
#' 
#' 2. Confidence/prediction intervals are not supported. A demeaned model cannot
#' account for uncertainty in the fixed-effects (since these were absorbed at
#' estimation time), which in turn would yield intervals that are too narrow.
#' Requesting intervals for `"demean"` strategy models will return point
#' predictions with a message. Users should re-estimate with a different
#' strategy if intervals are needed.
#'
#' @seealso [dbreg()] for examples.
#' @inherit coef.dbreg examples
#' @importFrom stats model.matrix reformulate ave update as.formula coef vcov qt
#' @importFrom Matrix sparse.model.matrix
#' @export
predict.dbreg = function(
  object,
  newdata = NULL,
  interval = c("none", "confidence", "prediction"),
  level = 0.95,
  type = c("response", "link"),
  ...
) {
  interval = match.arg(interval)
  strategy = object[["strategy"]] 
  family = object[["family"]]
  if (!is.null(family)) {
    type = match.arg(type)
  }
  # (demeaned OLS rebuilds the FE contribution from newdata; GLMs store it)
  demean_ols = strategy == "demean" && is.null(family)
  if (!is.null(family) && interval != "none") {
    message("Intervals are not supported for GLMs. Returning point predictions.")
    interval = "none"
  }

  # Demean strategy doesn't support intervals (FE uncertainty not available)
  if (strategy == "demean" && interval != "none") {
    message(
      "Confidence/prediction intervals not supported for demean strategy ",
      "(fixed effect uncertainty unavailable). Returning point predictions."
    )
    interval = "none"
  }

  stored_cells = is.null(newdata)
  if (stored_cells) {
    if (strategy == "compress" && !is.null(object[["data"]])) {
      newdata = object[["data"]]
    } else {
      stop("newdata is required for predictions, as dbreg does not retain the original data.")
    }
  }

  # Demean predictions recover the FE contribution via (double) demeaning,
  # which only covers one or two FE
  if (demean_ols && length(object[["fe"]]) > 2) {
    stop(
      "predict() is not yet supported for demean models with more than two fixed effects.",
      call. = FALSE
    )
  }

  # Extract common components from object
  betas = coef(object, fe = TRUE)
  fml = object[["fml"]]
  fe = object[["fe"]]
  yvar = object[["yvar"]]
  intercept = "(Intercept)" %in% names(betas)

  # Rebuild the design from the model's own terms (so factors, interactions and
  # no-intercept models expand exactly as in estimation), then align its
  # columns to the coefficients by name
  terms_rhs = attr(terms(formula(fml, lhs = 0, rhs = 1)), "term.labels")
  # i() terms: build their columns directly (model.matrix() can't expand them)
  i_cols = object[["i_columns"]]
  if (NROW(i_cols)) {
    terms_rhs = terms_rhs[vapply(terms_rhs, function(t) is.null(parse_i_term(t)), logical(1))]
    # Stored cells already contain the indicator columns constructed in SQL.
    if (!stored_cells) {
      for (k in seq_len(nrow(i_cols))) {
        col = as.numeric(as.character(newdata[[i_cols[["var"]][k]]]) == i_cols[["level"]][k])
        if (!is.na(i_cols[["by"]][k])) col = col * newdata[[i_cols[["by"]][k]]]
        newdata[[i_cols[["name"]][k]]] = col
      }
    }
    terms_rhs = c(terms_rhs, paste0("`", i_cols[["name"]], "`"))
  }
  if (strategy %in% c("compress", "moments")) {
    # FE enter as dummies (compress)
    terms_rhs = c(terms_rhs, fe)
  }
  if (!length(terms_rhs)) {
    terms_rhs = "1"
  }
  fml_mm = reformulate(terms_rhs, intercept = intercept)
  numeric_vars = c(all.vars(fml_mm), if (strategy == "demean") yvar)
  # Reuse the fitted levels instead of deriving contrasts from `newdata`,
  # which may contain only a subset of the levels seen during estimation.
  # Numeric variables expanded by i() are also in factor_levels, but remain
  # numeric here and are therefore excluded from xlev.
  fitted_levels = object[["factor_levels"]]
  xlev = NULL
  if (length(fitted_levels)) {
    factor_vars = intersect(names(fitted_levels), all.vars(fml_mm))
    factor_vars = factor_vars[vapply(factor_vars, function(v) {
      x = newdata[[v]]
      is.factor(x) || is.character(x) || is.logical(x)
    }, logical(1))]
    if (length(factor_vars)) {
      xlev = lapply(fitted_levels[factor_vars], as.character)
    }
  }
  # GLMs match each row's FE levels to the stored FE values by key, from
  # newdata as given (factor labels of numbers can differ, e.g. "1e+05")
  fe_keys = if (!is.null(object[["fe_values"]])) {
    lapply(seq_along(fe), function(k) fe_level_key(newdata[[fe[k]]], numeric = isTRUE(attr(object[["fe_values"]][["values"]][[k]], "numeric"))))
  }
  # The offset, from newdata as given (before FE columns become factors)
  off = 0
  if (!is.null(object[["offset"]])) {
    if (!object[["offset"]] %in% names(newdata)) {
      stop(sprintf("newdata must contain the offset column `%s`.", object[["offset"]]), call. = FALSE)
    }
    off = newdata[[object[["offset"]]]]
    if (!is.null(object[["offset_fun"]])) off = match.fun(object[["offset_fun"]])(off)
  }
  # model.frame warns rather than applying xlev to logical columns, so make
  # their categorical role explicit. Character and factor columns use xlev
  # directly and then report unseen levels in the usual way.
  for (v in names(xlev)) {
    if (is.logical(newdata[[v]])) {
      newdata[[v]] = factor(as.character(newdata[[v]]), levels = xlev[[v]])
    }
  }
  newdata = prepare_model_data(newdata, numeric_vars, fe)
  # (sparse.model.matrix() can't handle backticked, non-syntactic names)
  mm = tryCatch(
    sparse.model.matrix(fml_mm, data = newdata, xlev = xlev),
    error = function(e) model.matrix(fml_mm, data = newdata, xlev = xlev)
  )
  if (NROW(i_cols)) {
    is_i = colnames(mm) %in% paste0("`", i_cols[["name"]], "`")
    colnames(mm)[is_i] = gsub("`", "", colnames(mm)[is_i], fixed = TRUE)
  }
  if (strategy == "mundlak") {
    # Group means of each design column, one set per FE
    mm_means = mapply(
      function(term, f) ave(as.numeric(mm[, term]), newdata[[f]], FUN = function(y) mean(y, na.rm = TRUE)),
      object[["mundlak_means"]][["term"]],
      object[["mundlak_means"]][["fe"]]
    )
    mm_means = matrix(mm_means, nrow = nrow(mm), dimnames = list(NULL, object[["mundlak_means"]][["name"]]))
    mm = cbind(mm, mm_means)
  }
  missing_cols = setdiff(names(betas), colnames(mm))
  if (length(missing_cols)) {
    stop(
      "predict() could not rebuild the design for coefficient(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }
  mm = mm[, names(betas), drop = FALSE]

  if (demean_ols) {
    # demean: sweep the FE out of the regressors (and recover the outcome's
    # group means, if available, to return level predictions)
    has_y = yvar %in% names(newdata)
    mean_fn = function(y) mean(y, na.rm = TRUE)
    sweep_fe = function(v) {
      if (length(fe) == 1) {
        v - ave(v, newdata[[fe[1]]], FUN = mean_fn)
      } else {
        v - ave(v, newdata[[fe[1]]], FUN = mean_fn) - ave(v, newdata[[fe[2]]], FUN = mean_fn) + mean_fn(v)
      }
    }
    mm = apply(as.matrix(mm), 2, sweep_fe)
    if (is.null(dim(mm))) {
      mm = matrix(mm, nrow = 1)
    }
    if (has_y) {
      y = newdata[[yvar]] - off
      y_group_mean = y - sweep_fe(y)
    } else {
      y_group_mean = 0
      message(sprintf(
        "Outcome '%s' not found in newdata. Returning within-group predictions (demean strategy only).",
        yvar
      ))
    }
  }

  # Generate predictions
  fit = as.vector(mm %*% betas) + off
  if (demean_ols) {
    fit = fit + y_group_mean
  }
  if (!is.null(family)) {
    # GLM: the FE values of each row's levels, then the inverse link
    fv = object[["fe_values"]]
    if (!is.null(fv)) {
      fit = fit + fv[["constant"]]
      for (k in seq_along(fe)) {
        v = fv[["values"]][[k]]
        fit = fit + v[["value"]][match(fe_keys[[k]], v[["level"]])]
      }
    }
    if (type == "response") fit = family[["linkinv"]](fit)
    return(fit)
  }
 
  if (interval != "none") {
    vcovm = vcov(object)
    dof = object[["df_residual"]]
    if (interval == "confidence") {
      ses = sqrt(Matrix::rowSums((mm %*% vcovm) * mm))
    } else if (interval == "prediction") {
      # Use stored RSS from training to estimate sigma^2
      rss = attr(object[["vcov"]], "rss")
      if (is.null(rss)) {
        stop("Prediction intervals require RSS, which is not stored in this model.")
      }
      sig2 = rss / dof
      ses = sqrt(Matrix::rowSums((mm %*% vcovm) * mm) + sig2)
    }
    a = (1 - level) / 2
    # (the noise variance uses the residual df, the critical value the test df)
    t_crit = qt(1 - a, test_df(object[["vcov"]], dof))
    lwr = fit - t_crit * ses
    upr = fit + t_crit * ses
    fit = data.frame(fit = fit, lwr = lwr, upr = upr)
  }

  return(fit)
}

#' Variance-covariance matrix for dbreg objects
#'
#' @param object A `dbreg` object.
#' @param ... Additional arguments (currently unused).
#' @inherit coef.dbreg examples
#' @export
vcov.dbreg = function(object, ...) {
  object[["vcov"]]
}

#' Confidence intervals for dbreg objects
#'
#' @param object A `dbreg` object.
#' @param parm a specification of which parameters are to be given confidence
#'   intervals, either a vector of numbers or a vector of names. If missing,
#'   all parameters are considered.
#' @param level the confidence level required. Default is 0.95.
#' @param fe Should the fixed effects be included? Default is `FALSE`.
#' @param ... Additional arguments. Currently unused, except to capture
#' superseded arguments.
#' @inherit coef.dbreg examples
#' @importFrom stats qt
#' @export
confint.dbreg = function(object, parm, level = 0.95, fe = FALSE, ...) {

  # superseded args handled through ...
  dots = list(...)
  if (length(dots)) {
    if (!is.null(dots[["fes"]]) && !identical(fe, dots[["fes"]])) {
      fe = dots[["fes"]]
      warning('The `fes` argument has been superseded by `fe` (without the "s") and will be deprecated in a future `dbreg` release.\n')

    }
  }

  ct = object[["coeftable"]]
  
  if (!isTRUE(fe) && !is.null(object[["fe"]])) {
    coef_names = object[["coef_names"]]
    if (!is.null(coef_names)) {
      ct = ct[coef_names, , drop = FALSE]
    } else {
      xvars = object[["xvars"]]
      ct = ct[xvars, , drop = FALSE]
    }
  }
  
  cf = ct[, "estimate"]
  ses = ct[, "std.error"]
  df = test_df(object[["vcov"]], object[["df_residual"]], object[["family"]])
  
  a = (1 - level) / 2
  t_crit = qt(1 - a, df)
  ci = cbind(cf - t_crit * ses, cf + t_crit * ses)
  rownames(ci) = rownames(ct)
  colnames(ci) = sprintf("%.1f %%", 100 * c(a, 1 - a))
  
  if (!missing(parm)) {
    ci = ci[parm, , drop = FALSE]
  }
  
  ci
}

