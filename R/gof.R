#' Calculate goodness-of-fit metrics for dbreg objects
#'
#' @param object A `dbreg` object.
#' @param ... Additional arguments (currently unused)
#' @return Named vector with r2, adj_r2, and rmse (for GLMs, the deviance).
#'   Models fit by demeaning (`strategy = "demean"`) see only the demeaned
#'   outcome, so they report the within R2 and adjusted within R2 instead
#'   (`within_r2`, `adj_within_r2`), as fixest's `wr2` and `war2`.
#' @examples
#' mod = dbreg(Temp ~ Wind | Month, data = airquality)
#' gof(mod)
#' @export
gof = function(object, ...) {
  if (!is.null(object[["family"]])) {
    return(c(deviance = object[["deviance"]]))
  }
  nobs = object[["nobs_orig"]]
  df_res = object[["df_residual"]]
  
  rss = attr(object[["vcov"]], "rss")
  tss = attr(object[["vcov"]], "tss")
  
  if (is.null(rss) || is.null(tss)) {
    warning("RSS or TSS not available in model object.")
    return(c(r2 = NA_real_, adj_r2 = NA_real_, rmse = NA_real_))
  }
  
  r2_val = 1 - rss / tss
  rmse_val = sqrt(rss / nobs)
  within_df = attr(object[["vcov"]], "within_df")
  if (!is.null(within_df)) {
    return(c(within_r2 = r2_val, adj_within_r2 = 1 - (rss / df_res) / (tss / within_df), rmse = rmse_val))
  }
  adj_r2_val = 1 - (rss / df_res) / (tss / (nobs - 1))

  c(r2 = r2_val, adj_r2 = adj_r2_val, rmse = rmse_val)
}
