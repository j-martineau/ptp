#' @encoding UTF-8
#' @family internals
#' @title Internal Function to Calculate the Number of Dichotomous Items
#' @param b Numeric vector of \eqn{b}-parameters.
#' @param a Optional numeric vector of \eqn{a}-parameters.
#' @param c Optional numeric vector of \eqn{c}-parameters.
#' @return Integer scalar.
ni_xpl <- function(b, a = NULL, c = NULL) {
  uni <- base::unique(base::c(ptp::N(b), ptp::N(a), ptp::N(c)))                                                          # unique numbers of item parameters
  nu  <- ptp::N(uni)                                                                                                     # length of the vector
  if (nu > 1) {                                                                                                          # IF there is more than one
    uni <- uni[uni != 0]                                                                                                 # : remove any zero lengths
    if (ptp::N(uni) > 1) {                                                                                               # : IF there are still more than one
      uni <- uni[uni != 1]                                                                                               # : : remove any one lengths
      if (ptp::N(uni) > 1) {base::stop("Inconsistent lengths among [a], [b], and [c] item parameters.")}                 # : : IF there are still more than one, lengths mismatch
    }}                                                                                                                   # END IF : END IF
  uni
}

#' @encoding UTF-8
#' @family internals
#' @title Internal Function to Fill Out Item Parameters into an \eqn{n_p} by \eqn{n_i} Matrix.
#' @param x Numeric vector of parameters.
#' @param np Integer scalar number of persons (\eqn{n_p}).
#' @param ni Integer scalar number of items (\eqn{n_i}).
#' @return An \eqn{n_p} by \eqn{n_i} matrix.
par_mat <- function(x, np, ni) {
  if      (ptp::N(x) == ni) {base::matrix(base::rep(x, each  = np     ), nrow = np, ncol = ni)}                          # IF length matches number of items, rep each np times
  else if (ptp::N(x) == np) {base::matrix(base::rep(x, times = ni     ), nrow = np, ncol = ni)}                          # ELSE IF length matches number of persons, rep the vector ni times
  else if (ptp::N(x) == 1 ) {base::matrix(base::rep(x, times = ni * np), nrow = np, ncol = ni)}                          # ELSE IF length one, fill the whole matrix with the value
  else {stop("Invalid argument length of [x]")}
}

#' @encoding UTF-8
#' @family internals
#' @title Internal Function to Infer a Dichotomous IRT Model
#' @param a Optional numeric vector of item \eqn{a}-parameter values.
#' @param c Optional numeric vector of item \eqn{c}-parameter values.
#' @return Character scalar.
infer_mod <- function(a = NULL, c = NULL) {
  customA <- ptp::fork(ptp::N(a) == 1, a != 1, ptp::N(a) != 0)                                                           # whether there is any custom a param (i.e., not the default = 1)
  customC <- ptp::fork(ptp::N(c) == 1, c != 0, ptp::N(c) != 0)                                                           # whether there is any custom c param (i.e., not the default = 0)
  ptp::fork(customC, "3PL", ptp::fork(customA, "2PL", "1PL"))
}
