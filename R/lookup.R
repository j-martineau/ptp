#' @encoding UTF-8
#' @family CTT
#' @family lookup
#' @family scaling
#' @title Create a Classical Test Theory (CTT) Scoring Lookup Table
#' @description Creates a scoring lookup \code{\link[tibble]{tibble}} for CTT psychometrics with the following variables:
#' \tabular{ll}{
#'     `x`   \tab \eqn{ x } (total raw score).          \cr
#'     `u`   \tab \eqn{ u } (unprocessed scaled score). \cr
#'     `s`   \tab \eqn{ s } (reportable scaled score).  \cr
#'     `n`   \tab Number of observations.
#' }
#' @param x Numeric vector of \eqn{ n_i + 1 } values of total raw score.
#' @param ni Positive integer scalar count of items \eqn{ n_i }.
#' @param params The result of a call to \code{\link{params_loss_loss}}, \code{\link{params_piecewise}}, \code{\link{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, or \code{\link{params_mean_sd}} with total raw score as the argument `tau`.
#' @return A \code{\link[tibble]{tibble}}.
#' @export
lookup_CTT <- function(x, ni, params) {
  base::cat("\nGenerate a CTT scoring lookup table")
  ux  <- 0:ni
  nux <- base::length(ux)
  out <- tibble::tibble(x = 0:ni, u = NA_real_, s = NA_real_, n = NA_integer_)
  for (i in 1:nux) {out$n[i] <- base::length(base::which(x == ux[i]))}
  out$u <- ptp::tau2u(out$x, params)
  out$s <- ptp::u2s(out$u, params)
  out
}

#' @encoding UTF-8
#' @family IRT_1PL
#' @family lookup
#' @family scaling
#' @title Create a 1-Parameter Logistic Item Response Theory (1PL IRT) Scoring Lookup Table
#' @description Creates a scoring lookup \code{\link[tibble]{tibble}} for 1PL IRT psychometrics with the following variables:
#' \tabular{ll}{
#'     `t`   \tab \eqn{ \hat{ \theta } }.               \cr
#'     `x`   \tab \eqn{ x } (total raw score).          \cr
#'     `u`   \tab \eqn{ u } (unprocessed scaled score). \cr
#'     `s`   \tab \eqn{ s } (reportable scaled score).  \cr
#'     `n`   \tab Number of observations.
#' }
#' @param x Numeric vector of \eqn{ n_i + 1 } values of CTT total raw score.
#' @param t Numeric vector of \eqn{ n_i + 1 } values of \eqn{ \hat{ \theta } }.
#' @param ni Positive integer scalar count of items \eqn{ n_i }.
#' @param params The result of a call to \code{\link{params_loss_loss}}, \code{\link{params_piecewise}}, \code{\link{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, or \code{\link{params_mean_sd}} with 1PL IRT \eqn{\hat{\theta}} as the argument `tau`.
#' @return A \code{\link[tibble]{tibble}}.
#' @export
lookup_1PL <- function(x, t, ni, params) {
  base::cat("\nGenerate a 1-PL IRT scoring lookup table")
  ux  <- 0:ni
  nux <- base::length(ux)
  out <- tibble::tibble(t = NA_real_, x = 0:ni, u = NA_real_, s = NA_real_, n = NA_integer_)
  for (i in 1:nux) {
    j <- base::which(x == ux[i])
    out$n[i] <- base::length(j)
    if (base::length(j) > 0) {out$t[i] <- t[j[1]]}
  }
  out$u <- ptp::tau2u(out$t, params)
  out$s <- ptp::u2s(out$u, params)
  out
}

#' @encoding UTF-8
#' @family IRT_ETX
#' @family lookup
#' @family scaling
#' @title Create an 2-Parameter Logistic Item Response Theory (2PL IRT) Scoring Lookup Table Based on Expected Theta-Hat at Total Raw Score
#' @description Creates a scoring lookup \code{\link[tibble]{tibble}} for 2PL IRT psychometrics based on \eqn{ E \left( \hat{ \theta } | x \right) } with the following variables:
#' \tabular{ll}{
#'     `e`   \tab \eqn{ E \left( \hat{ \theta } | x \right) }. \cr
#'     `x`   \tab \eqn{ x } (total raw score).                 \cr
#'     `u`   \tab \eqn{ u } (unprocessed scaled score).        \cr
#'     `s`   \tab \eqn{ s } (reportable scaled score).         \cr
#'     `n`   \tab Number of observations.
#' }
#' @param x Numeric vector of \eqn{ n_i + 1 } values of total raw score.
#' @param e Numeric vector of \eqn{ n_i + 1 } values of \eqn{ E \left( \hat{ \theta } | x \right) }.
#' @param ni Integer scalar count of items \eqn{ n_i }.
#' @param params The result of a call to \code{\link{params_loss_loss}}, \code{\link{params_piecewise}}, \code{\link{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, or \code{\link{params_mean_sd}} with 1PL IRT \eqn{\hat{\theta}} as the argument `tau`.
#' @return A \code{\link[tibble]{tibble}}.
#' @export
lookup_ETX <- function(x, e, ni, params) {
  base::cat("\nGenerate a 2-PL IRT E(theta|x) scoring lookup table")
  ux  <- 0:ni
  nux <- base::length(ux)
  out <- tibble::tibble(e = NA_real_, x = 0:ni, u = NA_real_, s = NA_real_, n = NA_integer_)
  for (i in 1:nux) {
    j <- base::which(x == ux[i])
    out$n[i] <- base::length(j)
    if (base::length(j) > 0) {out$e[i] <- e[j[1]]}
  }
  out$u <- ptp::tau2u(out$e, params)
  out$s <- ptp::u2s(out$u, params)
  out
}
