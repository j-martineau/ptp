#' @encoding UTF-8
#' @family gpcm_functions
#' @title Functions to Calculate ICCCs, ICIFs, ICCs, IIFs, TCCs, TIFs, and CSEMs Under the Generalized Partial Credit Model (GPCM)
#' @description These functions are based on a parameterization of the GPCM model with item category thresholds defined as the location at which the item category characteristic curve for item score \eqn{ s } crosses the item category characteristic curve of the next lower item score.
#'
#' ## The GPCM Model
#'
#' For this parameterization of the GPCM model, the probability of scoring in item category \eqn{ s = 0 } of item \eqn{ i } given \eqn{ \theta } is
#'
#' \deqn{ P_{ i0 } \left( \theta \right) = 1 / \left[ 1 + \sum_{ r = 1 }^{ m_i } e^{ \sum_{ k = 1 }^{ r } a_i \left( \theta - b_{ ik } \right) } \right] }
#'
#' and the probability of scoring in each item score category \eqn{ s > 0 } of item \eqn{ i } given \eqn{ \theta } is
#'
#' \deqn{ P_{ is } \left( \theta \right) = e^{ \sum_{ k = 1 }^{ s } a_i \left( \theta - b_{ ik } \right) } / \left[ 1 + \sum_{ r = 1 }^{ m_i } e^{ \sum_{ k = 1 }^{ r } a_i \left( \theta - b_{ ik } \right) } \right] }
#'
#' where \eqn{ m } is the maximum item score (assuming a score category of 0, meaning that the number of item score categories is \eqn{ m_i + 1 }).
#' \cr
#' \cr The overall item score probability matrix \eqn{ P_i } is an \eqn{ n_{ \theta } } by \eqn{ m + 1 } matrix where column \eqn{ s + 1 } contains the item category characteristic curve (ICCC) for item score category \eqn{ s }.
#'
#' ## Item Category Characteristic Curves (ICCCs)
#'
#' The ICCC for item score category \eqn{ s } of item \eqn{ i } is defined simply as \eqn{ P_{ is } \left( \theta \right) }. The collection of ICCCs is gathered into the \eqn{ n_{ \theta } } by \eqn{ m + 1 } item score probability matrix \eqn{ P_i } where \eqn{ P_{ is } \left( \theta \right) } is located in column \eqn{ s + 1 }.
#'
#' ## Item Characteristic Curve (ICC)
#'
#' The overall ICC for item \eqn{ i } is defined as \eqn{ E_i \left( X | \theta \right ) = \sum_{ s = 1 }^{ m } s P_{ is } \left( \theta \right) }.
#'
#' ## Item Information Function (IIF)
#'
#' The overall IIF for item \eqn{ i } is defined, following Donoghue (1994), as \eqn{ I_i \left( \theta \right) = D^2 a_i^2 \left( \sum_{ s = 0 }^{ m_i } s^2 P_{ is } \left( \theta \right) - \left[ \sum_{ s = 0 }^{ m_i } s P_{ is } \left( \theta \right) \right]^2 \right) }.
#'
#' ## Item Category Information Functions (ICIFs)
#'
#' The ICIF for score category \eqn{ s } of item \eqn{ i } is defined, following Yen & Fitzpatrick (2006), as \eqn{ I_{ is } \left( \theta \right) = P_{ is } \left( \theta \right) I_i \left( \theta \right) }. The collection of ICIFs is gathered into an \eqn{ n_{ \theta } } by \eqn{ m_i + 1 } item score information matrix \eqn{ I_i \left( \theta \right) } where \eqn{ I_{ is } \left( \theta \right) } is located in column \eqn{ s + 1 }.
#'
#' ## Test Characteristic Curve (TCC)
#'
#' The TCC is defined as \eqn{ E \left( x | \theta \right) = \sum_{ i = 1 }^{ n_i } E_i \left( X_i | \theta \right) }.
#'
#' ## Test Information Function (TIF)
#'
#' The TIF is defined as \eqn{ I \left( \theta \right) = \sum_{ i = 1 }^{ n_i } I_i \left( \theta \right) }.
#'
#' ## Conditional Standard Error of Measurement (CSEM)
#'
#' The CSEM is defined as \eqn{ SE \left( \theta \right) = 1 / \sqrt{ I \left( \theta \right) } }.
#'
#' @section References: Donoghue, J., D. (1994). An empirical examination of the IRT information of polytomously scored reading items under the generalized partial credit Model. *Journal of Educational Measurement. 31*(4), pp. 295-311.
#' \cr\cr Yen, W. M, Fitzpatrick, A. R. (2006). Item Response Theory. In R. L. Brennan (Ed.), *Educational Measurement* (4th ed., pp. 111-153). Praeger Publishers: Westport, CT.
#' @param t Numeric vector of \eqn{ n_p } values of \eqn{ \theta }.
#' @param b For the item-level functions `gpcm_probs`, `gpcm_icccs`, `gpcm_iccc`, `gpcm_icc`, `gpcm_icifs`, `gpcm_icif`, and `gpcm_iif`, `b` is a vector of \eqn{ m } item score category thresholds.
#'          \cr\cr For the test-level functions `gpcm_tcc`, `gpcm_tif`, and `gpcm_csem`, `b` is a list of \eqn{ n_i } vectors of item score category thresholds.
#'          \cr\cr For the functions operating on arbitrary groups of \eqn{ n } items (`gpcm_iccs` and `gpcm_iifs`), `b` is a list of \eqn{ n } vectors of item score category thresholds.
#' @param a For the item-level functions `gpcm_probs`, `gpcm_icccs`, `gpcm_iccc`, `gpcm_icc`, `gpcm_icifs`, `gpcm_icif`, and `gpcm_iif`, `a` is a scalar item discrimination value.
#'          \cr\cr For the test-level functions `gpcm_tcc`, `gpcm_tif`, and `gpcm_csem`, `a` is a vector of \eqn{ n_i } item discrimination values.
#'          \cr\cr For the functions operating on arbitrary groups of \eqn{ n } items (`gpcm_iccs` and `gpcm_iifs`), `a` is a vector of \eqn{ n } item discrimination values.
#' @param s Integer scalar item score category (in the interval \eqn{ \left[ 0, m_i \right] }.
#' @param D Scaling constant (default value ensures very close approximate of normal rather than the default logistic IRT).
#' @return See descriptions of each function in this family.
#' @export
gpcm <- function() {utils::help("gpcm", package = "ptp")}

#' @describeIn gpcm Calculates and returns \eqn{ P_i }.
#' @export
gpcm_probs <- function(t, b, a, D = 1.702) {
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

#' @describeIn gpcm An alias for `gpcm_probs`.
#' @export
gpcm_icccs <- function(t, b, a, D = 1.702) {ptp::gpcm_probs(t, b, a, D = D)}

#' @describeIn gpcm Calculates and returns \eqn{ P_{ is } \left( \theta \right) }.
#' @export
gpcm_iccc <- function(t, b, a, s, D = 1.702) {ptp::gpcm_probs(t, b, a, D = D)[ , s + 1]}

#' @describeIn gpcm Calculates and returns \eqn{ E_i \left( X | \theta \right ) }.
#' @export
gpcm_icc <- function(t, b, a, D = 1.702) {
  D      <- ptp:::D_value(D)                                                                                             # validate arg
  np     <- ptp::N(t)                                                                                                    # number of persons
  maxX   <- ptp::N(b)                                                                                                    # number of non-zero item score categories
  prob   <- ptp::gpcm_probs(t, b, a, D = D)                                                                              # item score probability matrix
  scores <- base::matrix(base::rep(0:maxX, each = np), nrow = np)                                                        # corresponding matrix with each possible item score in its own column
  ptp::rsums0(prob * scores)                                                                                             # expected score is row sums of (item scores times their probabilities)
}

#' @describeIn gpcm Calculates and returns \eqn{ I_i }.
#' @export
gpcm_icifs <- function(t, b, a, D = 1.702) {
  nx <- ptp::N(b) + 1                                                                                                    # number of item score categories
  np <- ptp::N(t)                                                                                                        # number of persons
  P  <- ptp::gpcm_probs(t, b, a, D = D)                                                                                  # probability by item category
  I  <- ptp::gpcm_iif(t, b, a, D = D)                                                                                    # item information function
  I  <- base::matrix(base::rep(I, nx), nrow = np, ncol = nx)                                                             # replicate to an [np] by [nx] matrix
  P * I                                                                                                                  # item category information is item category probability times item information
}

#' @describeIn gpcm Calculates and returns \eqn{ I_{ is } \left( \theta \right) }.
#' @export
gpcm_icif <- function(t, b, a, s, D = 1.702) {ptp::gpcm_icifs(t, b, a, D = D)[ , s + 1]}

#' @describeIn gpcm Calculates and returns \eqn{ I_i \left( \theta \right) }.
#' @export
gpcm_iif <- function(t, b, a, D = 1.702) {
  P   <- gpcm_probs(t, b, a, D = D)                                                                                      # item category probability matrix [np x nx]
  m   <- base::ncol(P) - 1                                                                                               # max item score
  s2P <- sP <- P                                                                                                         # init terms of the equation for item information
  for (s in 0:m) {                                                                                                       # FOR each item score [k]
    s2P[ , s + 1] <- s^2 * P[ , s + 1]                                                                                   # : calculate s-squared times the item category probability
    sP[  , s + 1] <- s   * P[ , s + 1]                                                                                   # : calculate s         times the item category probability
  }                                                                                                                      # END FOR
  sum.s2P   <- ptp::rsums0(s2P)                                                                                          # take the sum of the first term
  sq.sum.sP <- ptp::rsums0(sP) ^ 2                                                                                       # take the square of the sum of the second term
  (D ^ 2) * (a ^ 2) * (sum.s2P - sq.sum.sP)                                                                              # calculate the item information a D-squared a-squared times quantity term 1 minus term 2)
}

#' @describeIn gpcm Calculates overall ICCs for an arbitrary number (\eqn{ n }) of items, returning an \eqn{ n_{ \theta } } by \eqn{ n } matrix.
#' @export
gpcm_iccs <- function(t, b, a, D = 1.702) {
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  np <- ptp::N(t)                                                                                                        # number of persons
  ni <- ptp::N(b)                                                                                                        # number of items
  y <- base::matrix(0, nrow = np, ncol = ni)                                                                             # init the return value
  for (i in 1:ni) {y[ , i] <- ptp::gpcm_icc(t, b[[i]], a[i], D = D)}                                                     # FOR each item [i]: populate the ICC into column [i]
  base::colnames(y) <- ptp::p0("item.", 1:ni)                                                                            # name the columns by item number
  y
}

#' @describeIn gpcm Calculates overall IIFs for an arbitrary number (\eqn{ n }) of items, returning an \eqn{ n_{ \theta } } by \eqn{ n } matrix.
#' @export
gpcm_iifs <- function(t, b, a, D = 1.702) {
  np <- ptp::N(t)                                                                                                        # number of person
  ni <- ptp::N(b)                                                                                                        # number of items
  y  <- base::matrix(0, nrow = np, ncol = ni)                                                                            # preallocate result
  for (i in 1:ni) {y[ , i] <- ptp::gpcm_iif(t, b[[i]], a[i], D = D)}                                                     # FOR each item: store its IIF in the corresponding column
  y
}

#' @describeIn gpcm Calculates and returns \eqn{ E \left( x | \theta \right) }.
#' @export
gpcm_tcc <- function(t, b, a, D = 1.702) {ptp::rsums0(ptp::gpcm_iccs(t, b, a, D = D))}

#' @describeIn gpcm Calculates and returns \eqn{ I \left( \theta \right) }.
#' @export
gpcm_tif <- function(t, b, a, D = 1.702) {ptp::rsums0(ptp::gpcm_iifs(t, b, a, D = D))}

#' @describeIn gpcm Calculates and returns \eqn{ SE \left( \theta \right)}.
#' @export
gpcm_csem <- function(t, b, a, D = 1.702) {1 / base::sqrt(ptp::gpcm_tif(t, b, a, D = D))}
