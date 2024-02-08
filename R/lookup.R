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
#' @param .quiet Logical scalar indicating whether to suppress user update message.
#' @return A \code{\link[tibble]{tibble}}.
#' @export
lookup_CTT <- function(x, ni, params, .quiet) {
  if (!.quiet) {base::cat("\nGenerate a CTT scoring lookup table")}                                                      # update user
  ux  <- 0:ni                                                                                                            # sorted vector of unique possible total raw score values
  nux <- ptp::N(ux)                                                                                                      # number of unique total raw score values
  y <- tibble::tibble(x = 0:ni, u = NA_real_, s = NA_real_, n = NA_integer_)                                             # allocate result tibble
  for (i in 1:nux) {y$n[i] <- ptp::N(base::which(x == ux[i]))}                                                           # FOR each unique total raw score, store the number of persons with that score
  y$u <- ptp::tau2u(y$x, params)                                                                                         # calculate and store unprocessed scaled score
  y$s <- ptp::u2s(y$u, params)                                                                                           # calculate and store reportable scaled score
  y                                                                                                                      #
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
#' @param .quiet Logical scalar indicating whether to suppress user update message.
#' @return A \code{\link[tibble]{tibble}}.
#' @export
lookup_1PL <- function(x, t, ni, params, .quiet) {
  if (!.quiet) {base::cat("\nGenerate a 1-PL IRT scoring lookup table")}                                                 # update user
  ux  <- 0:ni                                                                                                            # sorted vector of all possible unique total raw scores
  nux <- ptp::N(ux)                                                                                                      # number of unique possible total raw scores
  y <- tibble::tibble(t = NA_real_, x = 0:ni, u = NA_real_, s = NA_real_, n = NA_integer_)                               # allocate the result tibble
  for (i in 1:nux) {                                                                                                     # FOR each unique total raw score value
    j <- base::which(x == ux[i])                                                                                         # : index persons with that total raw score
    y$n[i] <- ptp::N(j)                                                                                                  # : store the number of matching persons
    if (ptp::N(j) > 0) {y$t[i] <- t[j[1]]}                                                                               # : if there are any, store the matching theta-hat value
  }                                                                                                                      # END FOR
  y$u <- ptp::tau2u(y$t, params)                                                                                         # calculate and store unprocessed scaled scores
  y$s <- ptp::u2s(y$u, params)                                                                                           # calculate and store reportable scaled scores
  y                                                                                                                      #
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
#' @param .quiet Logical scalar indicating whether to suppress user update message.
#' @return A \code{\link[tibble]{tibble}}.
#' @export
lookup_ETX <- function(x, e, ni, params, .quiet = F) {
  if (!.quiet) {base::cat("\nGenerate a 2-PL IRT E(theta|x) scoring lookup table")}                                      # update user
  ux  <- 0:ni                                                                                                            # all possible unique total raw scores
  nux <- ptp::N(ux)                                                                                                      # number of unique total raw scores
  y <- tibble::tibble(e = NA_real_, x = 0:ni, u = NA_real_, s = NA_real_, n = NA_integer_)                               # allocate result
  for (i in 1:nux) {                                                                                                     # FOR each unique total raw score value
    j <- base::which(x == ux[i])                                                                                         # : index persons with that total raw score
    y$n[i] <- ptp::N(j)                                                                                                  # : store the number of matching persons
    if (ptp::N(j) > 0) {y$e[i] <- e[j[1]]}                                                                               # : if there are any matching persons, store the expected theta value
  }                                                                                                                      # END FOR
  y$u <- ptp::tau2u(y$e, params)                                                                                         # calculate unprocessed scaled score
  y$s <- ptp::u2s(y$u, params)                                                                                           # calculate reportable scaled score
  y                                                                                                                      # return the result
}
