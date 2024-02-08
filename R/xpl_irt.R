#' @encoding UTF-8
#' @family IRT
#' @name XPL_IRT
#' @title Calculate Basic Values for an XPL IRT MODEL (1PL, 2PL, or 3PL)
#' @description This family of functions calculates basic 1PL, 2PL, or 3PL quantities for \eqn{ n_p } persons and \eqn{ n_i } items from a vector of \eqn{ n_p } \eqn{ \theta } values, a vector of \eqn{n_i} \eqn{ b } values, a vector of \eqn{n_i} \eqn{ a } values, and a vector of \eqn{n_i} \eqn{ c } values.
#' \cr\cr **`XPL_ICC`** (alias `XPL_prob`) calculates the probability of correct response on item \eqn{ i } at \eqn{ \theta } with the 3PL IRT model \eqn{ p_i \left( \theta \right) = c_i + \left( 1 - c_i \right) / \left( 1 + e^{ -a_i \left( \theta - b_i \right) } \right) }.
#' When `c` is `NULL`, this resolves to the 2PL IRT model \eqn{ p_i \left( \theta \right) =  1 / \left( 1 + e^{ -a_i \left( \theta_j - b_i \right) } \right) }.
#' When `a` is also `NULL`, this resolves to the 1PL IRT model \eqn{ p_i \left( \theta \right) = 1 / \left( 1 + e^{ - \left( \theta - b_i \right) } \right) }.
#' \cr\cr **`XPL_IIF`** (alias `XPL_info`) calculates item information function values at \eqn{ \theta } as \eqn{ I_i \left( \theta \right) = a_i^2 q_i \left( p_i \left( \theta \right) - c_i \right)^2 / p_i \left( 1 - c_i \right)^2 } where \eqn{ q_i \left( \theta \right) = 1 - p_i \left( \theta \right) }.
#' When `c` is `NULL`, this resolves to \eqn{ I_i \left( \theta \right) = a_i^2 p_i \left( \theta \right) q_i \left( \theta \right) }.
#' When `a` is also `NULL`, this resolves to  \eqn{ I_i \left( \theta \right) = p_i \left( \theta \right) q_i \left( \theta \right) }.
#' \cr\cr **`XPL_TIF`** calculates values of the test information function at \eqn{ \theta } as \eqn{ I \left( \theta \right) = \sum_i I_i \left( \theta \right) }.
#' \cr\cr **`XPL_CSEM`** calculates conditional standard error of measurement at \eqn{ \theta } as \eqn{ CSEM \left( \theta \right) = 1 / \sqrt{ I \left( \theta \right) } }.
#' \cr\cr **`XPL_TCC`** calculates a test characteristic curve (or the expected total raw score at \eqn{ \theta }) as \eqn{ E_x \left( \theta \right) = \sum_i p_i \left( \theta \right) }.
#' @param t Numeric vector of \eqn{ n_p } person latent trait values (\eqn{ \theta }).
#' @param b Numeric vector of \eqn{ n_i } item difficulty values.
#' @param a Optional numeric vector of \eqn{ n_i } item discrimination values.
#' @param c Optional numeric vector of \eqn{ n_i } item guessability values.
#' @param D Scaling constant (default ensures that logistic item characteristic curves approximate a normal item characteristic curve).
#' @return **`XPL_ICC`** and **`XPL_IIF`** return either a numeric vector of length \eqn{ n_p } (when `length(b) = 1`) or an \eqn{ n_p } by \eqn{ n_i } numeric matrix (when `length(b) > 1`).
#' \cr\cr **`XPL_TIF`**, **`XPL_CSEM`**, and **`XPL_TCC`** return a numeric vector of length \eqn{ n_p }.
#' @export
XPL_ICC <- function(t, b, a = NULL, c = NULL, D = 1.702) {
  D  <- ptp:::D_value(D)                                                                                                 # validate
  np <- base::length(t)                                                                                                  # number of persons
  ni <- ptp:::ni_XPL(b, a = a, c = c)                                                                                    # number of items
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

#' @rdname XPL_IRT
#' @export
XPL_prob <- function(t, b, a = NULL, c = NULL, D = 1.702) {ptp::XPL_ICC(t, b, a = a, c = c, D = D)}

#' @rdname XPL_IRT
#' @export
XPL_IIF <- function(t, b, a = NULL, c = NULL, D = 1702) {
  D  <- ptp:::D_value(D)                                                                                                 # validate
  np <- base::length(t)                                                                                                  # number of persons
  ni <- ptp:::ni_XPL(b, a = a, c = c)                                                                                    # number of items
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

#' @rdname XPL_IRT
#' @export
XPL_info <- function(t, b, a = NULL, c = NULL, D = 1.702) {ptp::XPL_IIF(t, b, a = a, c = c, D = D)}

#' @rdname XPL_IRT
#' @export
XPL_TIF <- function(t, b, a = NULL, c = NULL, D = 1.702) {ptp::rsums0(ptp::XPL_IIF(t, b, a = a, c = c, D = D))}

#' @rdname XPL_IRT
#' @export
XPL_CSEM <- function(t, b, a = NULL, c = NULL, D = 1.702) {1 / base::sqrt(ptp::XPL_TIF(t, b, a = a, c = c, D = D))}

#' @rdname XPL_IRT
#' @export
XPL_TCC <- function(t, b, a = NULL, c = NULL, D = 1.702) {ptp::rsums0(ptp::XPL_ICC(t, b, a = a, c = c, D = D))}
