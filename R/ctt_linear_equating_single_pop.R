#' @encoding UTF-8
#' @family equating
#' @family ctt
#' @title Conduct Classical Test Theory Raw Score Equating for a Single Population
#' @description Conducts a new-form to reference-form total raw score equating where equating is conducted as
#' \deqn{ x^{ * }_{ new } = A x_{ new } + B }
#' where \eqn{ A = \hat{ \sigma }_{x_{ ref } } / \hat{ \sigma }_{x_{ new } } } and \eqn{ B = \hat{ \mu }_{ x_{ ref } } / \hat{ \mu }_{ x_{ new } } }.
#' @param x.new Total raw scores on the new form.
#' @param x.ref Total raw scores on the reference form.
#' @param n.boot The number of bootstrap samples to take in calculating conditional standard error of equating.
#' @param x.max The maximum possible observed raw score on the new form.
#' @param quiet Logical scalar indicating whether to suppress progress update messages.
#' @return `ctt_lin_equate_sp` returns a list with the following elements:
#' ```
#'   $ x.star         [x.new] equated to the scale of [x.ref]
#'   $ x.new          The value of argument [x.new]
#'   $ x.ref          The value of argument [x.ref]
#'   $ equating.params  A list of equating parameters
#'     $ A              The calculated slope equating constant
#'     $ B              The calculated intercept equating constant
#'     $ new.mean       The mean of [x.new]
#'     $ ref.mean       The mean of [x.ref]
#'     $ new.sd         The standard deviation of [x.new]
#'     $ ref.sd         The standard deviation of [x.ref]
#'     $ n.boot         The number of bootstrap samples used to calculate CSEE
#'     $ see            The data frame returns by [ctt_lin_equate_sp_csee]
#' ```
#' `ctt_lin_equate_sp_csee` returns the data frame
#' ```
#'   $ x.new  All possible unique total raw score values on the new form
#'   $ see    Associated bootstrapped standard error of equating conditional on [x.new]
#'   $ n      Number of observations at [x.new]
#' ```
#' @export
ctt_linear_equating_single_pop <- function() {utils::help("ctt_linear_equating_single_pop", package = "ptp")}

#' @describeIn ctt_linear_equating_single_pop Conducts a new-form to reference-form total raw score equating for a single group or equivalent groups.
#' @export
ctt_lin_equate_sp <- function(x.new, x.ref, n.boot = 1000, x.max = max(x.new), quiet = F) {
  if (!quiet) {ptp::say("Conduct a classical test theory linear raw score equating")}                                    # user update
  rMean <- ptp::mean0(x.ref)                                                                                             # calculate the reference-form mean
  nMean <- ptp::mean0(x.new)                                                                                             # calculate the new-form mean
  rSD   <- ptp::sd0(x.ref)                                                                                               # calculate the reference-form SD
  nSD   <- ptp::sd0(x.new)                                                                                               # calculate the new-form SD
  A     <- rSD / nSD                                                                                                     # calculate the equating slope
  B     <- rMean - A * nMean                                                                                             # calculate the equating intercept
  xStar <- ptp::atoms(x.new * A + B)                                                                                     # calculate new-form scores equated to the reference-form scale
  see   <- ptp::ctt_lin_equate_sp_see(x.new, x.ref, n.boot = n.boot, x.max = x.max, quiet = quiet)                       # calculate bootstrapped linear observed score equating conditional standard error of equating
  base::list(x.star = xStar, x.new = x.new, x.ref = x.ref, equating.params = base::list(A = A, B = B, new.mean = nMean, ref.mean = rMean, new.sd = nSD, ref.sd = rSD, n.boot = n.boot, see = see))
}

#' @describeIn ctt_linear_equating_single_pop Extracts `n.boot` matching bootstrap samples from vectors `x.new` and `x.ref`, conducts a linear observed score equating for each possible observed score value on the new form based on each matching bootstrap sample, and returns the bootstrapped standard error of equating at each possible observed score value on the new form.
#' @export
ctt_lin_equate_sp_see <- function(x.new, x.ref, n.boot = 1000, x.max = max(x.new), quiet = F) {
  if (!quiet) {ptp::say("Estimate conditional standard error of equating from ", n.boot, " bootstrap resamplings")}      # user update
  n <- x.max + 1                                                                                                         # number of unique new-form total raw score values
  i <- base::matrix(1, nrow = 1, ncol = n)                                                                               # [1 x n] matrix of 1s
  x <- base::matrix(0:x.max, nrow = 1, ncol = n)                                                                         # [1 x n] matrix of all possible unique new-form total raw score values
  np <- ptp::N(x.new)                                                                                                    # number of persons
  ind <- base::sample(1:np, np * n.boot, replace = T)                                                                    # the person-indices of all values to be sampled (number of bootstrap samples times number of people)
  newN <- ptp::n0(x.new, 0, x.max)                                                                                       # frequency table including zero-frequency values
  newX <- base::matrix(x.new[ind], nrow = n.boot, ncol = np)                                                             # an [n.boot] x [np] matrix of resampled new-form total raw scores (one row per resampling)
  refX <- base::matrix(x.ref[ind], nrow = n.boot, ncol = np)                                                             # an [n.boot] x [np] matrix of resampled ref-form total raw scores (one row per resampling)
  newS <- ptp::rsds0(newX)                                                                                               # new-form mple-specific SDs of resampled total raw scores
  refS <- ptp::rsds0(refX)                                                                                               # ref-form sample-specific SDs of resampled total raw scores
  newM <- ptp::rmeans0(newX)                                                                                             # new-form sample-specific means of resampled total raw scores
  refM <- ptp::rmeans0(refX)                                                                                             # ref-form sample-specific means of resampled total raw scores
  ptp::release(x.new, x.ref, newX, refX)                                                                                 # housekeeping
  A    <- base::matrix(refS     / newS, nrow = n.boot, ncol = 1)                                                         # [n.boot x 1] matrix of sample-specific slope equating constants
  B    <- base::matrix(refM - A * newM, nrow = n.boot, ncol = 1)                                                         # [n.boot x 1] matrix of sample-specific intercept equating constants
  e    <- A %*% x + B %*% i                                                                                              # [n.boot x n] matrix of sample-specific rows of all possible equated new-form total raw score values
  see  <- ptp::csds0(e)                                                                                                  # CSEE at each possible new-form total raw score value is the column SD for that value
  see = tibble::tibble(x.new = ptp::atoms(x), see = see, n = newN)
}
