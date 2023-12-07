#' @encoding UTF-8
#' @family CTT
#' @family lookup
#' @family scaling
#' @title Create a Classical Test Theory Score Lookup Table
#' @description Creates a scoring lookup \code{\link[tibble]{tibble}} for CTT psychometrics with the following variables:
#' \tabular{ll}{
#'     `x`   \tab Total raw score.
#'     `u`   \tab Unprocessed scaled score.
#'     `s`   \tab Reportable scaled score.
#'     `n`   \tab Number of observations.
#' }
#' @param x Numeric vector of \eqn{N_{person}} values of CTT total raw score.
#' @param n.item Positive integer scalar count of items.
#' @param params The result of a call to \code{\link{params_loss_loss}}, \code{\link{params_piecewise}}, \code{\ink{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, or \code{\link{params_mean_sd}} with total raw score as the argument `tau`.
#' @return A \code{\link[tibble]{tibble}}.
#' @export
lookup_ctt <- function(x, n.item, params) {
  base::cat("\nGenerate a CTT scoring lookup table")
  ux  <- 0:n.item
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
#' @title Create a 1-Parameter Logistic Item Resposne Theory (1PL IRT) Score Lookup Table
#' @description Creates a scoring lookup \code{\link[tibble]{tibble}} for 1PL IRT psychometrics with the following variables:
#' \tabular{ll}{
#'     `t`   \tab \eqn{\hat{\theta}_{1PL}}.
#'     `x`   \tab Total raw score.
#'     `u`   \tab Unprocessed scaled score.
#'     `s`   \tab Reportable scaled score.
#'     `n`   \tab Number of observations.
#' }
#' @param x Numeric vector of \eqn{N_{person}} values of CTT total raw score.
#' @param t Numeric vector of \eqn{N_{person}} values of \eqn{\hat{\theta}_{1PL}}.
#' @param n.item Positive integer scalar count of items.
#' @param params The result of a call to \code{\link{params_loss_loss}}, \code{\link{params_piecewise}}, \code{\ink{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, or \code{\link{params_mean_sd}} with 1PL IRT \eqn{\hat{\theta}} as the argument `tau`.
#' @return A \code{\link[tibble]{tibble}}.
#' @export
lookup_1PL <- function(x, t, n.item, params) {
  base::cat("\nGenerate a 1-PL IRT scoring lookup table")
  ux  <- 0:n.item
  nux <- base::length(ux)
  out <- tibble::tibble(t = NA_real_, x = 0:n.item, u = NA_real_, s = NA_real_, n = NA_integer_)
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
#' @title Create an 2-Parameter Logistic Item Response Theory (2PL IRT) Expected-Theta-at-Total-Raw-Score Lookup Table
#' @description Creates a scoring lookup \code{\link[tibble]{tibble}} for \eqn{E\left(\hat{\theta}_{2PL}|x\right)} psychometrics with the following variables:
#' \tabular{ll}{
#'     `t`   \tab \eqn{E\left(\hat{\theta}_{2PL}|x\right)}.
#'     `x`   \tab Total raw score.
#'     `u`   \tab Unprocessed scaled score.
#'     `s`   \tab Reportable scaled score.
#'     `n`   \tab Number of observations.
#' }
#' @param x Numeric vector of \eqn{N_{person}} values of CTT total raw score.
#' @param e Numeric vector of \eqn{N_{person}} values of \eqn{E\left(\hat{\theta}_{2PL}\right)}.
#' @param n.item Positive integer scalar count of items.
#' @param params The result of a call to \code{\link{params_loss_loss}}, \code{\link{params_piecewise}}, \code{\ink{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, or \code{\link{params_mean_sd}} with 1PL IRT \eqn{\hat{\theta}} as the argument `tau`.
#' @return A \code{\link[tibble]{tibble}}.
#' @export
lookup_ETX <- function(x, t, n.item, params) {
  base::cat("\nGenerate a 2-PL IRT E(theta|x) scoring lookup table")
  ux  <- 0:n.item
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
