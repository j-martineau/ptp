# gpcm_item ####

#' @encoding UTF-8
#' @name gpcm_item
#' @family gpcm
#' @title Calculate the Probability of Achieving Each Possible Item Score on a Single Item Under the Generalized Partial Credit Models
#' @description Calculates PCM ICCs, IIFs, ICCCs, or ICIFs for test composed solely of constructed response items.
#' \cr\cr Note that this parameterization of the GPCM model is based on item category thresholds defined as the location at which the item score characteristic curve for item score \eqn{ s } crosses the item score characteristic curve of the next lower item score.
#' \cr\cr **References**
#' \cr\cr Donoghue, J., D. (1994). An empirical examination of the IRT information of polytomously scored reading items under the generalized partial credit Model. *Journal of Educational Measurement. 31*(4), pp. 295-311.
#' \cr\cr Yen, W. M, Fitzpatrick, A. R. (2006). Item Response Theory. In R. L. Brennan (Ed.). *Educational Measurement* (4th ed., pp. 111-153). Praeger Publishers: Westport, CT.
#' @param t Numeric vector of \eqn{ n_p } values of \eqn{ \theta }.
#' @param b Numeric vector of \eqn{ n_c - 1 } item category thresholds.
#' @param a Numeric scalar item discrimination (\eqn{ a }).
#' @param s Integer scalar item category value (must be > 0 for `gpcm_ISIF`; may be 0 for `gpcm_ISCC`).
#' @param D Scaling constant (default value ensures very close approximate of normal rather than the default logistic IRT).
#' @return An \eqn{ n_{ p } } by \eqn{ n_{ m + 1 } } matrix of score probabilities.
gpcm_item <- function() {utils::help("gpcm_item", package = "ptp")}

#' @describeIn gpcm_item Calculates an item score probability matrix \eqn{ P } for \eqn{ n_p } persons/test takers and \eqn{ m + 1 } item score categories items (accounting for a zero score category) using the following steps:
#' \enumerate{
#'   \item Calculate an \eqn{ n_p } by \eqn{ 1 } matrix of probabilities of each test taker \eqn{ j } scoring in the zero category (\eqn{ s = 0 }) as \eqn{ P_{ i0j } = 1 / \left( 1 + \sum_{ r = 1 }^{ m } e^{ \sum_{ k = 1 }^{ r } a \left( \theta_j - b_{ k } \right) } \right) }.
#'   \item Calculate an \eqn{ n_p } by \eqn{ m } matrix of probabilities of each test taker \eqn{ j } scoring in each non-zero category \eqn{ s } of each item \eqn{ i } as \eqn{ P_{ isj } = e ^ { \sum_{ k = 1 }^{ s } a \left( \theta_j - b_{ k } \right) } / \left( 1 + \sum_{ r = 1 }^{ m } e^{ \sum_{ k = 1 }^{ r } a \left( \theta_j - b_{ k } \right) } \right) }.
#'   \item Bind the \eqn{ n_p } by \eqn{ m } matrix to the \eqn{ n_p } by \eqn{ 1 } matrix
#' }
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

#' @describeIn gpcm_item Calculates GPCM item category characteristic curves (an alias for `gpcm_probs`, see description).
#' @export
gpcm_icccs <- function(t, b, a, D = 1.702) {ptp::gpcm_probs(t, b, a, D = D)}

#' @describeIn gpcm_item Calculates a GPCM item category characteristic curve for item score \eqn{ x } (see description).
#' @export
gpcm_iccc <- function(t, b, a, k, D = 1.702) {ptp::gpcm_probs(t, b, a, D = D)[ , k + 1]}

#' @describeIn gpcm_item Calculates a overall GPCM item characteristic curve (ICC) as \eqn{ E \left( X | \theta \right ) = \sum_{ s = 1 }^{ m } k P \left( X = s | \theta \right) }.
#' @export
gpcm_icc <- function(t, b, a, D = 1.702) {
  D      <- ptp:::D_value(D)                                                                                             # validate arg
  np     <- ptp::N(t)                                                                                                    # number of persons
  maxX   <- ptp::N(b)                                                                                                    # number of non-zero item score categories
  prob   <- ptp::gpcm_probs(t, b, a, D = D)                                                                              # item score probability matrix
  scores <- base::matrix(base::rep(0:maxX, each = np), nrow = np)                                                        # corresponding matrix with each possible item score in its own column
  ptp::rsums0(prob * scores)                                                                                             # expected score is row sums of (item scores times their probabilities)
}

#' @describeIn gpcm_item Calculates a GPCM item score information function for a single item score category \eqn{ s } as \eqn{ I_s \left( \theta \right) = P \left( X = s | \theta \right) I \left( \theta \right) } following Yen & Fitzpatric (2006).
#' @export
gpcm_icif <- function(t, b, a, s, D = 1.702) {ptp::gpcm_icifs(t, b, a, D = D)[ , s + 1]}

#' @describeIn gpcm_items Calculates ICIFs for each of item score category \eqn{ a } of a GPCM item as as \eqn{ I_a \left( \theta \right) = P \left( X = a | \theta \right) I \left( \theta \right) } following Yen & Fitzpatric (2006).
#' @export
gpcm_icifs <- function(t, b, a, D = 1.702) {
  nx <- ptp::N(b) + 1                                                                                                    # number of item score categories
  np <- ptp::N(t)                                                                                                        # number of persons
  P  <- ptp::gpcm_probs(t, b, a, D = D)                                                                                  # probability by item category
  I  <- ptp::gpcm_iif(t, b, a, D = D)                                                                                    # item information function
  I  <- base::matrix(base::rep(I, nx), nrow = np, ncol = nx)                                                             # replicate to an [np] by [nx] matrix
  P * I                                                                                                                  # item category information is item category probability times item information
}

#' @describeIn gpcm_item Calculates an overall GPCM item information function (IIF) for item \eqn{ i } as \eqn{ I_i \left( \theta \right) = D^2 a_i^2 \left[ \sum_{ s = 0 }^{ m_j } s^2 P_{ is } \left( \theta \right) - \left( \sum){ s = 0 }^{ m_i } s P_{ is } \left( \theta \right)^2 \right] } following Donoghue (1994).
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

# gpcm_items ####

#' @encoding UTF-8
#' @name gpcm_items
#' @family gpcm
#' @title Calculate Generalized Partial Credit Model (GPCM) Item Characteristic Curves (ICCs) and Item Information Functions (IIFs)
#' @description Calculate either ICCs or IIFs for a collection of GPCM item parameters.
#' @inheritParams gpcm_items
#' @return An \eqn{ n_p } by \eqn{ n_i } numeric matrix with the ICC or the IIF for item \eqn{ i } in column \eqn{ i }.
gpcm_items <- function() {utils::help("gpcm_items", package = "ptp")}

#' @describeIn gpcm_items Calculates ICCs for each of multiple items.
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

#' @describeIn gpcm_items Build an IIF for each of multiple items.
#' @export
gpcm_iifs <- function(t, b, a, D = 1.702) {
  np <- ptp::N(t)                                                                                                        # number of person
  ni <- ptp::N(b)                                                                                                        # number of items
  y  <- base::matrix(0, nrow = np, ncol = ni)                                                                            # preallocate result
  for (i in 1:ni) {y[ , i] <- ptp::gpcm_iif(t, b[[i]], a[i], D = D)}                                                     # FOR each item: store its IIF in the corresponding column
  y
}

# gpcm_test ####

#' @encoding UTF-8
#' @name gpcm_test
#' @family gpcm
#' @title Calculate a Test Characteristic Curve (TCC) or Test Information Function (TIF) for a Test Composed Solely of \eqn{ n_i } Constructed Response Items and Modeled Using the Generalized Partial Credit Model (GPCM)
#' @description **`gpcm_TCC`** calculates a GPCM TCC by calculating item characteristic curves (ICCs) for all items and summing across items.
#' \cr\cr  **`gpcm_TIF`** calculates a GPCM TIF by calculating item information functions (IIFs) for all items and summing across items.
#' \cr\cr Note that this parameterization of the GPCM model is based on item category thresholds defined as the location at which the item score characteristic curve for item score \eqn{ s } crosses the item score characteristic curve of the next lower item score.
#' @param t Numeric vector of \eqn{ n_p } person \eqn{ \theta } values.
#' @param b List of \eqn{ n_i } numeric vectors of GPCM item score thresholds (\eqn{ b } values).
#' @param a Numeric vector of \eqn{ n_i } item discriminations (\eqn{ a } values).
#' @return A numeric vector of length \eqn{ n_p }.
#' @export
gpcm_yvv <- function(t, b, a, D = 1.702) {ptp::rsums0(ptp::gpcm_iccs(t, b, a, D = D))}

#' @rdname gpcm_test
#' @export
gpcm_tif <- function(t, b, a, D = 1.702) {ptp::rsums0(ptp::gpcm_iifs(t, b, a, D = D))}


