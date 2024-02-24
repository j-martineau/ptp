#' @encoding UTF-8
#' @family IRT_curves
#' @family IRT_functions
#' @name xpl
#' @title Calculate Basic Values for an XPL IRT model (1PL, 2PL, or 3PL)
#' @description This family of functions calculates basic 1PL, 2PL, or 3PL quantities for \eqn{ n_p } persons and \eqn{ n_i } items from a vector of \eqn{ n_p } person train (\eqn{ \theta }) values, a vector of \eqn{n_i} item difficulty (\eqn{ b }) values, an optional vector of \eqn{n_i} item discrimination (\eqn{ a }) values, and an optional vector of \eqn{n_i} pseudo-guessin (\eqn{ c }) values.
#' \cr\cr The 1-parameter logistic (1PL) IRT model is parameterized as \eqn{ P \left( X_{ ij } = 1 | \theta_j, b_i \right) = 1 / \left( 1 + e^{ -D \left( \theta_j - b_i \right) } \right) } where
#' \tabular{lrll}{
#'      \tab \eqn{ X_{ ij } } \tab    \tab is person \eqn{ j }'s score on item \eqn{ i }, \cr
#'      \tab \eqn{ \theta_j } \tab    \tab is person \eqn{ j }'s latent trait parameter,  \cr
#'      \tab \eqn{ b_i      } \tab    \tab is item \eqn{ i }'s difficulty parameter, and  \cr
#'      \tab \eqn{ D        } \tab    \tab is a scaling parameter (either \eqn{ 1 } or \eqn{ 1.702 } where a value of
#'                                         \eqn{ 1.702 } ensures that a logistic IRT model closely approximates an IRT
#'                                         model based on the normal ogive).
#' }
#' The 2-parameter logistic (2PL) IRT model is parameterized as \eqn{ P \left( X_{ ij } = 1 | \theta_j, b_i, a_i \right) = 1 / \left( 1 + e^{ -D a_i \left( \theta_j - b_i \right) } \right) } where
#' \tabular{lrll}{
#'      \tab \eqn{ a_i } \tab    \tab is item \eqn{ i }'s discrimination parameter
#' }
#' When \eqn{ a_i = 1 }, the 2PL IRT model resolves to the 1PL IRT model.
#' \cr\cr The 3-parameter logistic (2PL) IRT model is parameterized as \eqn{ P \left( X_{ ij } = 1 | \theta_j, b_i, a_i, c_i \right) = c_i + \left( 1 - c_i \right) / \left( 1 + e^{ -D a_i \left( \theta_j - b_i \right) } \right) } where
#' \tabular{lrll}{
#'      \tab \eqn{ c_i } \tab    \tab is item \eqn{ i }'s pseudo-guessing parameter (which might rather be thought of as some combination of item guessability and the sample mean examinee propensity to guess).
#' }
#' When \eqn{ c_i = 0 }, the 3PL IRT model resolves to the 2PL IRT model.
#'
#' ## Item Characteristic Curve (ICC)
#' Item \eqn{ i }'s 1PL ICC is simply \eqn{ P_i \left( \theta \right) = P \left( X_i = 1 | \theta, b_i \right) }.
#' \cr
#' \cr Its 2PL ICC is simply \eqn{ P_i \left( \theta \right) = P \left( X_i = 1 | \theta, b_i, a_i \right) }.
#' \cr
#' \cr Its 3PL ICC is simply \eqn{ P_i \left( \theta \right) = P \left( X_i = 1 | \theta, b_i, a_i, c_i \right) }.
#'
#' ## Item Information Function (IIF)
#' Item \eqn{ i }' 1PL IIF is \eqn{ I_i \left( \theta \right) = P_i \left( \theta, \right) Q_i \left( \theta, \right) } where \eqn{ Q_i \left( \theta \right) = 1 - P_i \left( \theta \right)}
#' \cr
#' \cr Its 2PL IIF is \eqn{ I_i \left( \theta \right) = D^2 a_i^2 P_i \left( \theta \right) Q_i \left( \theta \right) }.
#' \cr
#' \cr Its 3PL IIF is \eqn{ I_i \left( \theta \right) = D^2 a_i^2 Q_i \left( P_i \left( \theta \right) - c_i \right)^2 / P_i \left( 1 - c_i \right)^2 }.
#'
#' ## Test Characteristic Curve (TCC)
#' A TCC is calculated for a collection of items as \eqn{ E \left( x | \theta \right) = \sum_i P_i \left( \theta \right) }.
#'
#' ## Test Information Function (TIF)
#' A TIF is calculated for a collection of items as \eqn{ I \left( \theta \right) = \sum_i I_i \left( \theta \right) }.
#'
#' ## Conditional Standard Error of Measurement (CSEM) Curve
#' A test's CSEM curve is calculated as \eqn{ CSEM \left( \theta \right) = 1 / \sqrt{ I \left( \theta \right) } }.
#' @param t Numeric vector of \eqn{ n_p } person latent trait values (\eqn{ \theta }).
#' @param b Numeric vector of \eqn{ n_i } item difficulty values.
#' @param a Optional numeric vector of \eqn{ n_i } item discrimination values.
#' @param c Optional numeric vector of \eqn{ n_i } item guessability values.
#' @param D Scaling constant (default ensures that logistic item characteristic curves approximate a normal item characteristic curve).
#' @return **`xpl_icc`** and **`xpl_iif`** return either a numeric vector of length \eqn{ n_p } (when `length(b) = 1`) or an \eqn{ n_p } by \eqn{ n_i } numeric matrix (when `length(b) > 1`).
#' \cr\cr **`xpl_tif`**, **`xpl_csem`**, and **`xpl_tcc`** return a numeric vector of length \eqn{ n_p }.
#' @export
xpl <- function() {utils::help("xpl", package = "ptp")}

#' @describeIn xpl Calculates a 1PL, 2PL, or 3PL ICC.
#' @export
xpl_icc <- function(t, b, a = NULL, c = NULL, D = 1.702) {
  D  <- ptp:::D_value(D)                                                                                                 # validate
  np <- base::length(t)                                                                                                  # number of persons
  ni <- ptp:::ni_xpl(b, a = a, c = c)                                                                                    # number of items
  if (base::is.null(a)) {a <- 1}                                                                                         # IF there are no [a] values: set it to the default
  if (base::is.null(c)) {c <- 0}                                                                                         # IF there are no [c] values: set it to the default
  if (ni > 1) {                                                                                                          # IF there is more than one item
    t <- ptp:::par_mat(t, np, ni)                                                                                        # : create an [np] x [ni] matrix of thetas, with each column containing a copy of theta
    a <- ptp:::par_mat(a, np, ni)                                                                                        # : create an [np] x [ni] matrix of as, with each column containing a copy of theta
    b <- ptp:::par_mat(b, np, ni)                                                                                        # : create an [np] x [ni] matrix of bs, with each column containing a copy of theta
    c <- ptp:::par_mat(c, np, ni)                                                                                        # : create an [np] x [ni] matrix of cs, with each column containing a copy of theta
  }                                                                                                                      # END IF
  c + (1 - c) / (1 + base::exp(-D * a * (t - b)))                                                                        # standard 3PL expression for probability of correct response
}

#' @describeIn xpl An alias for `xpl_icc`
#' @export
xpl_prob <- function(t, b, a = NULL, c = NULL, D = 1.702) {ptp::xpl_icc(t, b, a = a, c = c, D = D)}

#' @describeIn xpl Calculates a 1PL, 2PL, or 3PL IIF.
#' @export
xpl_iif <- function(t, b, a = NULL, c = NULL, D = 1702) {
  D  <- ptp:::D_value(D)                                                                                                 # validate
  np <- base::length(t)                                                                                                  # number of persons
  ni <- ptp:::ni_xpl(b, a = a, c = c)                                                                                    # number of items
  if (base::is.null(a)) {a <- 1}                                                                                         # IF there are no [a] values: set it to the default
  if (base::is.null(c)) {c <- 0}                                                                                         # IF there are no [c] values: set it to the default
  if (ni > 1) {                                                                                                          # IF there is more than one item
    t <- ptp:::par_mat(t, np, ni)                                                                                        # : create an [np] x [ni] matrix of thetas, with each column containing a copy of theta
    a <- ptp:::par_mat(a, np, ni)                                                                                        # : create an [np] x [ni] matrix of as, with each column containing a copy of theta
    b <- ptp:::par_mat(b, np, ni)                                                                                        # : create an [np] x [ni] matrix of bs, with each column containing a copy of theta
    c <- ptp:::par_mat(c, np, ni)                                                                                        # : create an [np] x [ni] matrix of cs, with each column containing a copy of theta
  }                                                                                                                      # END IF
  p  <- c + (1 - c) / (1 + base::exp(-D * a * (t - b)))                                                                  # standard 3PL expression for probability of correct response
  q  <- 1 - p                                                                                                            # q
  i  <- (D ^ 2) * (a ^ 2) * (q / p) * (((p - c) / (1 - c)) ^ 2)                                                          # standard 3PL expression for item information
  ptp::fork(ni == 1, ptp::atoms(i), i)                                                                                   # return either a vector of a matrix
}

#' @describeIn xpl An alias for `xpl_iif`
#' @export
xpl_info <- function(t, b, a = NULL, c = NULL, D = 1.702) {ptp::xpl_iif(t, b, a = a, c = c, D = D)}

#' @describeIn xpl Calculates a 1PL, 2PL, or 3PL TIF.
#' @export
xpl_tif <- function(t, b, a = NULL, c = NULL, D = 1.702) {ptp::rsums0(ptp::xpl_iif(t, b, a = a, c = c, D = D))}

#' @describeIn xpl Calculates a 1PL, 2PL, or 3PL CSEM curve.
#' @export
xpl_csem <- function(t, b, a = NULL, c = NULL, D = 1.702) {1 / base::sqrt(ptp::xpl_tif(t, b, a = a, c = c, D = D))}

#' @describeIn xpl Calculates a 1PL, 2PL, or 3PL TCC.
#' @export
xpl_tcc <- function(t, b, a = NULL, c = NULL, D = 1.702) {ptp::rsums0(ptp::xpl_icc(t, b, a = a, c = c, D = D))}
