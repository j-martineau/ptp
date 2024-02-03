#' @encoding UTF-8
#' @family IRT
#' @name xpl_irt
#' @title Calculate Basic Values for an xpl IRT MODEL (1PL, 2PL, or 3PL)
#' @description This family of functions calculates basic 1PL, 2PL, or 3PL quantities for \eqn{ n_p } persons and \eqn{ n_i } items from a vector of \eqn{ n_p } \eqn{ \theta } values, a vector of \eqn{n_i} \eqn{ b } values, a vector of \eqn{n_i} \eqn{ a } values, and a vector of \eqn{n_i} \eqn{ c } values.
#' \cr\cr **`xpl_prob`** calculates the probability of correct response on item \eqn{ i } at \eqn{ \theta } with the 3PL IRT model \eqn{ p_i \left( \theta \right) = c_i + \left( 1 - c_i \right) / \left( 1 + e^{ -a_i \left( \theta - b_i \right) } \right) }.
#' When `c` is `NULL`, this resolves to the 2PL IRT model \eqn{ p_i \left( \theta \right) =  1 / \left( 1 + e^{ -a_i \left( \theta_j - b_i \right) } \right) }.
#' When `a` is also `NULL`, this resolves to the 1PL IRT model \eqn{ p_i \left( \theta \right) = 1 / \left( 1 + e^{ - \left( \theta - b_i \right) } \right) }.
#' \cr\cr **`xpl_iif`** calculates item information function values at \eqn{ \theta } as \eqn{ I_i \left( \theta \right) = a_i^2 q_i \left( p_i \left( \theta \right) - c_i \right)^2 / p_i \left( 1 - c_i \right)^2 } where \eqn{ q_i \left( \theta \right) = 1 - p_i \left( \theta \right) }.
#' When `c` is `NULL`, this resolves to \eqn{ I_i \left( \theta \right) = a_i^2 p_i \left( \theta \right) q_i \left( \theta \right) }.
#' When `a` is also `NULL`, this resolves to  \eqn{ I_i \left( \theta \right) = p_i \left( \theta \right) q_i \left( \theta \right) }.
#' \cr\cr **`xpl_tif`** calculates values of the test information function at \eqn{ \theta } as \eqn{ I \left( \theta \right) = \sum_i I_i \left( \theta \right) }.
#' \cr\cr **`xpl_csem`** calculates conditional standard error of measurement at \eqn{ \theta } as \eqn{ CSEM \left( \theta \right) = 1 / \sqrt{ I \left( \theta \right) } }.
#' \cr\cr **`xpl_tcc`** calculates a test characteristic curve (or the expected total raw score at \eqn{ \theta }) as \eqn{ E_x \left( \theta \right) = \sum_i p_i \left( \theta \right) }.
#' @param b Numeric vector of \eqn{ n_i } item difficulty values.
#' @param a Optional numeric vector of \eqn{ n_i } item discrimination values.
#' @param c Optional numeric vector of \eqn{ n_i } item guessability values.
#' @param theta Optional numeric vector of \eqn{ n_p } person latent trait values.
#' @return **`xpl_prob`** and **`xpl_iif`** return either a numeric vector of length \eqn{ n_p } (when `length(b) = 1`) or an \eqn{ n_p } by \eqn{ n_i } numeric matrix (when `length(b) > 1`).
#' \cr\cr **`xpl_tif`**, **`xpl_csem`**, and **`xpl_tcc`** return a numeric vector of length \eqn{ n_p }.
#' @export
xpl_prob <- function(theta, b, a = NULL, c = NULL) {
  np <- base::length(theta)                                                                                              # number of persons
  ni <- base::length(b)                                                                                                  # number of items
  if (base::is.null(a)) {a <- base::rep(1, ni)}                                                                          # IF there are no [a]     values: generate a vector of ones
  if (base::is.null(c)) {c <- base::rep(0, ni)}                                                                          # IF there are no [c]     values: generate a vector of zeroes
  if (ni > 1) {                                                                                                          # IF there is more than one item
    theta <- base::matrix(base::rep(theta, times = ni), nrow = np)                                                       # : create an [np] x [ni] matrix of thetas, with each column containing a copy of theta
    a     <- base::matrix(base::rep(a    , each  = np), ncol = ni)                                                       # : create an [np] x [ni] matrix of thetas, with each row containing a copy of [a]
    b     <- base::matrix(base::rep(b    , each  = np), ncol = ni)                                                       # : create an [np] x [ni] matrix of thetas, with each row containing a copy of [b]
    c     <- base::matrix(base::rep(c    , each  = np), ncol = ni)                                                       # : create an [np] x [ni] matrix of thetas, with each row containing a copy of [c]
  }                                                                                                                      # END IF
  c + (1 - c) / (1 + base::exp(-a * (theta - b)))                                                                        # standard 3PL expression for probability of correct response
}

#' @rdname xpl_irt
#' @export
xpl_iif <- function(theta, b, a = NULL, c = NULL) {
  np    <- ptp::N(theta)                                                                                                 # number of person
  ni    <- ptp::N(b)                                                                                                     # number of items
  theta <- base::matrix(base::rep(theta, ni), nrow = np)                                                                 # expand theta to an [np] by [ni] matrix
  b     <- base::matrix(base::rep(b, each = np), ncol = ni)                                                              # expand b to an [np] by [ni] matrix
  a     <- ptp::fork(base::is.null(a), NULL, base::matrix(base::rep(a, each = np), ncol = ni))                           # IF supplied: expand a to an [np] by [ni] matrix
  c     <- ptp::fork(base::is.null(c), NULL, base::matrix(base::rep(c, each = np), ncol = ni))                           # IF supplied: expand c to an [np] by [ni] matrix
  if (!base::is.null(c)) {                                                                                               # IF this is for 3PL
    p  <- c + (1 - c) / (1 + base::exp(-a * (theta - b)))                                                                # : standard 3PL expression for probability of correct response
    q  <- 1 - p                                                                                                          # :
    a2 <- a^2                                                                                                            # : term 1 in information function
    p1 <- ((p - c)^2) / ((1 - c)^2)                                                                                      # : term 2 in information function
    qp <- q / p                                                                                                          # : term 3 in information function
    ii <- a2 * p1 * qp                                                                                                   # : standard 3PL expression for item information
  } else if (!base::is.null(a)) {                                                                                        # ELSE IF this is for 2PL
    p  <- 1 / (1 + base::exp(-a * (theta - b)))                                                                          # : standard 2PL expression for probability of correct response
    q  <- 1 - p                                                                                                          # :
    ii <- a^2 * p * q                                                                                                    # : standard 2PL expression for item information
  } else {                                                                                                               # ELSE (this if for 1PL)
    p  <- 1 / (1 + base::exp(-(theta - b)))                                                                              # : standard 1PL expression for probability of correct response
    q  <- 1 - p                                                                                                          # :
    ii <- p * q                                                                                                          # : standard 1PL expression for item information
  }                                                                                                                      # END IF
  ptp::fork(ni == 1, ptp::atoms(ii), ii)                                                                                 # return either a vector of a matrix
}

#' @rdname xpl_irt
#' @export
xpl_tif <- function(theta, b, a = NULL, c = NULL) {ptp::rsums0(ptp::xpl_iif(theta, b, a = a, c = c))}

#' @rdname xpl_irt
#' @export
xpl_csem <- function(theta, b, a = NULL, c = NULL) {1 / base::sqrt(ptp::xpl_tif(theta, b, a = a, c = c))}

#' @rdname xpl_irt
#' @export
xpl_tcc <- function(theta, b, a = NULL, c = NULL) {ptp::rsums0(ptp::xpl_prob(theta, b, a = a, c = c))}
