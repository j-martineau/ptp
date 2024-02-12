#' @encoding UTF-8
#' @name GPCM_IRT
#' @family GPCM
#' @title Calculate the Probability of Achieving Each Possible Item Score on a Single Item Under the Generalized Partial Credit Models
#' @description Calculates an item score probability matrix \eqn{ P } for \eqn{ n_p } persons/test takers and \eqn{ m + 1 } item score categories items (accounting for a zero score category) using the following steps:
#' \enumerate{
#'   \item Calculate an \eqn{ n_p } by \eqn{ 1 } matrix of probabilities of each test taker \eqn{ j } scoring in the zero category as \eqn{ P_{ i0j } = 1 / \left( 1 + \sum_{ r = 1 }^{ m } e^{ \sum_{ k = 1 }^{ r } a \left( \theta_j - b_{ k } \right) } \right) }.
#'   \item Calculate an \eqn{ n_p } by \eqn{ m } matrix of probabilities of each test taker \eqn{ j } scoring in each non-zero category \eqn{ s } of each item \eqn{ i } as \eqn{ P_{ isj } = e ^ { \sum_{ k = 1 }^{ s } a \left( \theta_j - b_{ k } \right) } / \left( 1 + \sum_{ r = 1 }^{ m } e^{ \sum_{ k = 1 }^{ r } a \left( \theta_j - b_{ k } \right) } \right) }.
#'   \item Bind the \eqn{ n_p } by \eqn{ m } matrix to the \eqn{ n_p } by \eqn{ 1 } matrix
#' }
#' Note that this parameterization of the GPCM model is based on item category thresholds defined as the location at which the item score characteristic curve for item score \eqn{ s } crosses the item score characteristic curve of the next lower item score.
#' @param t Numeric vector of \eqn{ n_p } values of \eqn{ \theta }.
#' @param b Numeric vector of \eqn{ n_c - 1 } item category thresholds.
#' @param a Numeric scalar item discrimination (\eqn{ a }).
#' @param x Integer scalar item score value (must be > 0 for `GPCM_ISIF`; may be 0 for `GPCM_ISCC`).
#' @param D Scaling constant (default value ensures very close approximate of normal rather than the default logistic IRT).
#' @return An \eqn{ n_{ p } } by \eqn{ n_{ m + 1 } } matrix of score probabilities.
#' @export
GPCM_probs <- function(t, b, a, D = 1.702) {
  D    <- ptp:::D_value(D)                                                                                               # validate arg
  np   <- ptp::N(t)                                                                                                      # number of persons
  maxX <- ptp::N(b)                                                                                                      # maximum item score
  t    <- base::matrix(base::rep(t, times = maxX), nrow = np, ncol = maxX)                                               # expand vectors or scalars to an [np] by [nc] matrix
  b    <- base::matrix(base::rep(b, each  = np  ), nrow = np, ncol = maxX)                                               #   ...
  p    <- base::matrix(0                         , nrow = np, ncol = maxX)                                               #   ...
  sz   <- p                                                                                                              # initialize a cumulative sum of exponents matrix for all non-zero item scores
  z    <- D * a * (t - b)                                                                                                # calculate the exponent for each difficulty threshold
  sz[ , 1] <- z[ , 1]                                                                                                    # the cumulative sum of exponent up to threshold 1 is just the exponent for threshold 1
  for (x in 2:maxX) {sz[ , x] <- ptp::rsums0(z[ , 1:x])}                                                                 # FOR each non-zero item score: calculate the cumulative sum of threshold exponents
  esz  <- base::exp(sz)                                                                                                  # take e to the cumulative sum of exponents matrix
  sesz <- ptp::rsums0(esz)                                                                                               # calculate the sum of all item score values of e to the cumulative sum of z for each item score
  p0   <- base::matrix(1 / (1 + sesz), nrow = np, ncol = 1)                                                              # store the probabilities of scoring 0 in a 1 column matrix
  for (x in 1:maxX) {p[ , x] <- esz[ , x] / (1 + sesz)}                                                                  # FOR each non-zero item score: calculate the probabillity of scoring in that category and store in that column of the probability matrix
  y    <- base::cbind(p0, p)                                                                                             # column bind the non-zero prob matrix to the zero-prob matrix
  base::colnames(y) <- ptp::p0("P(x=", 0:maxX, ")")                                                                      # name the columns to correspond to the item score it represents
  y
}

#' @describeIn GPCM_IRT Calculates GPCM item score characteristic curves (an alias for `GPCM_probs`, see description).
#' @export
GPCM_ISCCs <- function(t, b, a, D = 1.702) {ptp::GPCM_probs(t, b, a, D = D)}

#' @describeIn GPCM_IRT Calculates a GPCM item score characteristic curve for item score \eqn{ x } (see description).
#' @export
GPCM_ISCC <- function(t, b, a, x, D = 1.702) {ptp::GPCM_probs(t, b, a, D = D)[ , x + 1]}

#' @describeIn GPCM_IRT Calculates a overall GPCM item characteristic curve (ICC) as \eqn{ E \left( X | \theta \right ) = \sum_{ s = 1 }^{ m } k P \left( X = s | \theta \right) }.
#' @export
GPCM_ICC <- function(t, b, a, D = 1.702) {
  D      <- ptp:::D_value(D)                                                                                             # validate arg
  np     <- ptp::N(t)                                                                                                    # number of persons
  maxX   <- ptp::N(b)                                                                                                    # number of non-zero item score categories
  prob   <- ptp::GPCM_probs(t, b, a, D = D)                                                                              # item score probability matrix
  scores <- base::matrix(base::rep(0:maxX, each = np), nrow = np)                                                        # corresponding matrix with each possible item score in its own column
  ptp::rsums0(prob * scores)                                                                                             # expected score is row sums of (item scores times their probabilities)
}

#' @describeIn GPCM_IRT Calculates a GPCM item score information functions for each non-zero item score \eqn{ s } as \eqn{ I_s \left( \theta \right) = P \left( X = s \right) I \left( \theta | b_s \right) } where \eqn{ I \left( \theta | b_s \right)} is the dichotomous information function with \eqn{ b = b_s } and \eqn{ a = a }.
#' @export
GPCM_ISIFs <- function(t, b, a, D = 1.702) {
  D    <- ptp:::D_value(D)                                                                                               # validate arg
  np   <- ptp::N(t)                                                                                                      # number of persons
  maxX <- ptp::N(b)                                                                                                      # number of non-zero item score categories
  P    <- ptp::GPCM_probs(t, b, a, D = D)                                                                                # item score probabilities matrix
  I    <- base::matrix(0, nrow = np, ncol = maxX)                                                                        # initialize item-score information matrix
  for (x in 1:maxX) {                                                                                                    # FOR each non-zero item score category
    xI <- ptp::XPL_IIF(t, b[x], a = a, D = D)                                                                            # : get the item information function for a 2PL item with b = b[x]
    xP <- P[ , x]                                                                                                        # : get the probability of scoring at that item score
    I[ , x] <- xI * xP                                                                                                   # : store the item category information as the item-score probability times the item-score infromation treated as dichotomous
  }                                                                                                                      # END FOR
  I
}

#' @describeIn GPCM_IRT Calculates a GPCM item score information function for a single non-zero item score value \eqn{ s } as \eqn{ I_s \left( \theta \right) = P \left( X = s \right) I \left( \theta | b_s \right) } where \eqn{ I \left( \theta | b_s \right) } is the dichotomous information function with \eqn{ b = b_s } and \eqn{ a = a }.
#' @export
GPCM_ISIF <- function(t, b, a, x, D = 1.702) {ptp::GPCM_ISIFs(t, b, a, D = D)[ , x]}

#' @describeIn GPCM_IRT Calculates an overall GPCM item information function (IIF) as \eqn{ I \left( \theta \right) = \sum_{ s = 1 }^{ m } I_s \left( \theta \right) }.
#' @export
GPCM_IIF <- function(t, b, a, D = 1.702) {ptp::rsums0(ptp::GPCM_ISIFs(t, b, a, D = D))}
