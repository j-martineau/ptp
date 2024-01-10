#' @encoding UTF-8
#' @family sim_IRT
#' @title Convert Normally-Distributed Values to Approximately Skewnormal
#' @description Adds skewness to values sampled from a normal distribution with mean \eqn{ \mu_x } and standard deviation \eqn{ \sigma_x }, or \eqn{ \pi^{ \ast } }). Skewness is added by:
#' \enumerate{
#'   \item Converting \eqn{ \pi^{ \ast } } values to skewnormal \eqn{ \pi } values as \eqn{ \pi = \psi^{ -1 } \left( \phi \left( \pi^{\ast} , \mu_x , \sigma_x \right), \mu_x, \sigma_x, \gamma_x \right) } where \eqn{ \phi } is the cumulative distribution function for a \eqn{ N \left( \mu_x, \sigma_x \right) } normal distribution and \eqn{ \psi^{ -1 } } is the inverse of the cumulative distribution function for a skewnormal distribution with location \eqn{ \mu_x }, scale \eqn{ \sigma_x }, and skewness of \eqn{ \gamma_x }.
#'   \item Rescaling \eqn{ \pi } values to have mean \eqn{ \mu_x } and standard deviation \eqn{ \sigma_x }.
#' }
#' @param x Numeric vector of values drawn from a normally distributed random variable.
#' @param mx,sx Numeric scalar mean (\eqn{ \mu_x }) and standard deviation (\eqn{ \sigma_x }), respectively, of the normal distribution from which the `x` was drawn.
#' @param gx Numeric scalar degree of skew (\eqn{ \gamma_x }) to be imparted to `x`. `x` is returned unchanged when `gx = 0`.
#' @return The argument `x` with any specified skewness applied.
#' @export
add_skew <- function(x, mx, sx, gx) {
  if (gx == 0) {return(x)}
  pNorm <- stats::pnorm(x, mean = mx, sd = sx)                                                                           # get the probability (area under curve up to) each normal value
  ySkew <- sn::qsn(pNorm, xi = mx, omega = sx, alpha = gx)                                                               # get the associated quantile of the skewnormal distribution
  xMean <- base::mean(x, na.rm = T)                                                                                      # calculate the mean of the originally-sampled values
  xStDv <- stats::sd( x, na.rm = T)                                                                                      # calculate the stdev of the originally sampled values
  yMean <- base::mean(ySkew, na.rm = T)                                                                                  # calculate the mean of the skewed values
  yStDv <- stats::sd( ySkew, na.rm = T)                                                                                  # calculate the stdev of the skewed values
  zSkew <- (ySkew - yMean) / yStDv                                                                                       # calculate z-scores of the skewed values
  xMean + xStDv * zSkew                                                                                                  # rescale the skewed values to have mean [mn] and stdev [sd]
}

#' @encoding UTF-8
#' @family sim_IRT
#' @title Generate Known IRT \eqn{ \theta }-Parameters as Approximately Skewnormal
#' @description Generates Known IRT \eqn{ \theta }-parameter values as \eqn{ \sim N \left( \mu_{ \theta }, \sigma_{ \theta } \right) }.
#' \cr\cr After initial sampling add skewness \eqn{ \gamma_{\theta} } and rescales to have mean \eqn{ \mu_{ \theta } } and standard deviation \eqn{ \sigma_{ \theta } }.
#' @param np Positive whole number scalar count of persons for whom to simulate data.
#' @param mt,st Numeric scalar mean (\eqn{ \mu_{ \theta } }) and standard deviation (\eqn{ \sigma_{ \theta } }) of the normal distribution known values of \eqn{ \theta } are initially drawn from.
#' @param gt Numeric scalar skewness added to known values of \eqn{ \theta }. No skew is added when `gt = 0`.
#' @return A two-element list with the following structure:
#' \tabular{llll}{
#'      \tab `$t`  \tab    \tab vector of known \eqn{ \theta } parameters \cr
#'      \tab `$t0` \tab    \tab `$t` before adding any requested skewness
#' }
#' @export
sim_t <- function(np = 100000, mt = 0, st = 1, gt = 0) {
  base::cat("\nSimulate theta-parameters for", np, "persons")                                                            # update user
  t0 <- base::sort(stats::rnorm(np, mean = mt, sd = st))                                                                 # get a sorted sample drawn from the specified normal distribution
  t <- ptp::add_skew(t0, mt, st, gt)                                                                                     # add skewness to that result
  base::list(t = t, t0 = t0)
}

#' @encoding UTF-8
#' @family sim_IRT
#' @title Generate Correlated IRT \eqn{ \theta }-Estimates as Approximately Skewnormal
#' @description Generates two correlated vectors of IRT \eqn{ \theta }-parameter values as multivariate normal with correlation `rt`, mean vector `mt`, standard deviation `st`, and skewness `gt`.
#' \cr\cr After initial sampling adds skewness to \eqn{ \theta }-values and rescales to have mean `mt` and standard deviation `st`.
#' @param np Positive whole number scalar count of persons for whom to simulate data.
#' @param mt,st Numeric scalar mean (\eqn{ \mu_{ \theta } }) and standard deviation (\eqn{ \sigma_{ \theta } }) of the normal distribution known values of \eqn{ \theta } are initially drawn from.
#' @param gt Numeric scalar skewness added to known values of \eqn{ \theta }. No skew is added when `gt = 0`.
#' @return A two-element list with the following structure:
#' \tabular{llll}{
#'      \tab `$t1` \tab    \tab vector of known \eqn{ \theta } parameters. \cr
#'      \tab `$t2` \tab    \tab correlated vector of known \eqn{ \theta } parameters.
#' }
#' @export
sim_ts <- function(np = 100000, rt = 0.85, mt = c(-0.1, 0.1), st = c(1, 1), gt = c(0, 0)) {
  base::cat("\nSimulate correlated theta-values for", np, "persons")
  cv <- rt * st[1] * st[2]
  sg <- base::matrix(base::c(st[1], cv, cv, st[2]), ncol = 2)
  t  <- MASS::mvrnorm(n = np, mu = mt, Sigma = sg)
  t1 <- ptp::atoms(t[ , 1])
  t2 <- ptp::atoms(t[ , 2])
  t1 <- ptp::add_skew(t1, mt[1], st[1], gt[1])
  t2 <- ptp::add_skew(t2, mt[2], st[2], gt[2])
  rm(t); gc()
  base::list(t1 = t1, t2 = t2)
}

#' @encoding UTF-8
#' @family sim_IRT
#' @title Generate Known 1-PL IRT \eqn{ b }-Parameters as Approximately Skewnormal
#' @description Generates Known IRT item difficulty (\eqn{ b })-parameter values as \eqn{ \sim N \left( \mu_b, \sigma_b \right) }.
#' \cr\cr After initial sampling add skewness \eqn{ \gamma_b } and rescales to have mean \eqn{ \mu_b } and standard deviation \eqn{ \sigma_b }.
#' @param ni Positive whole number scalar count of items for which to simulate data.
#' @param mb,sb Numeric scalar mean (\eqn{ \mu_b }) and standard deviation (\eqn{ \sigma_b }) of the normal distribution known values of \eqn{ b } are initially drawn from.
#' @param gb Numeric scalar skewness added to known values of \eqn{ b }. No skew is added when `gb = 0`.
#' @return A list with the following elements:
#' \tabular{llll}{
#'      \tab `$b`  \tab    \tab vector of known \eqn{ b } parameters \cr
#'      \tab `$b0` \tab    \tab `$b` before adding any requested skewness
#' }
#' @export
sim_b <- function(ni = 100, mb = 0, sb = 0.7, gb = 0) {
  base::cat("\nSimulate b-parameters for", ni, "items")                                                                  # update user
  b0  <- base::sort(stats::rnorm(ni, mean = mb, sd = sb))                                                                # get a sorted sample drawn from the specified normal distribution
  b   <- ptp::add_skew(b0, mb, sb, gb)                                                                                   # add skewness to that result
  ord <- base::order(b0)                                                                                                 # index sorted b0s
  b0  <- b0[ord]                                                                                                         # sort the b0s
  b   <- b[ord]                                                                                                          # sort the bs
  base::list(b = b, b0 = b0)
}

#' @encoding UTF-8
#' @family sim_IRT
#' @title Generate Correlated IRT \eqn{ b }-Estimates as Approximately Skewnormal
#' @description Generates two correlated vectors of IRT \eqn{ b }-parameter values as multivariate normal with correlation `rb`, mean vector `mb`, standard deviation `sb`, and skewness `gb`.
#' \cr\cr After initial sampling adds skewness to \eqn{ b }-values and rescales to have mean `mb` and standard deviation `sb`.
#' @param ni Positive whole number scalar count of items for which to simulate data.
#' @param mb,sb Numeric scalar mean (\eqn{ \mu_{ b } }) and standard deviation (\eqn{ \sigma_{ b } }) of the normal distribution known values of \eqn{ b } are initially drawn from.
#' @param gb Numeric scalar skewness added to known values of \eqn{ b }. No skew is added when `gb = 0`.
#' @return A two-element list with the following structure:
#' \tabular{llll}{
#'      \tab `$b1` \tab    \tab vector of known \eqn{ b } parameters. \cr
#'      \tab `$b2` \tab    \tab correlated vector of known \eqn{ b } parameters.
#' }
#' @export
sim_bs <- function(ni = 100000, rb = 0.85, mb = c(-0.1, 0.1), sb = c(0.7, 0.7), gb = c(0, 0)) {
  base::cat("\nSimulate correlated b-values for", ni, "items")
  cv <- rb * sb[1] * sb[2]
  sg <- base::matrix(base::c(sb[1], cv, cv, sb[2]), ncol = 2)
  b  <- MASS::mvrnorm(n = ni, mu = mb, Sigma = sg)
  b1 <- ptp::atoms(b[ , 1])
  b2 <- ptp::atoms(b[ , 2])
  b1 <- ptp::add_skew(b1, mb[1], sb[1], gb[1])
  b2 <- ptp::add_skew(b2, mb[2], sb[2], gb[2])
  base::list(b1 = b1, b2 = b2)
}

#' @encoding UTF-8
#' @family sim_IRT
#' @title Simulate Known Correlated 2-PL IRT Model \eqn{ a } and \eqn{ b } Item Parameters as Lognormal and Approximately Skewnormal, Respectively
#' @description Conducts simulation using the following steps:
#' \itemize{
#'   \item \eqn{ n_i } known values of \eqn{ a } and \eqn{ b } are sampled as \eqn{ N \sim \left[ \left( { \mu_a } \atop { \mu_b } \right), \left( { { \sigma_a^2 } \atop { \rho_{ ab } \sigma_a \sigma_b } } ~ { { \rho_{ ab } \sigma_a \sigma_b } \atop { \sigma_b^2 } } \right) \right] }.
#'   \item skewness of \eqn{ \gamma_b } is added to known values of \eqn{ b }, and
#'   \item known values of \eqn{ a } are converted to lognormal and rescaled to the interval \eqn{ \left[ 0.4, 1.9 \right] }.
#' }
#' @param ni A positive whole number count of items.
#' @param rab Numeric scalar correlation of \eqn{ a } and \eqn{ b } before transforming \eqn{ a } to lognormal and \eqn{ b } to skewnormal.
#' @param ma,sa Numeric scalar mean and standard deviation of the normal distribution from which to draw values of \eqn{ a } (before transformation to lognormal).
#' @param mb,sb,gb Numeric scalar location/mean, scale/standard deviation, and skewness of the skewnormal distribution from which to dray values of \eqn{ b }. When `gb = 0`, the distribution is the normal distribution with the specified mean and standard deviation.
#' @return A list with the following elements:
#' \tabular{llll}{
#'      \tab `$a`  \tab    \tab vector of known \eqn{ a } parameters              \cr
#'      \tab `$b`  \tab    \tab vector of known \eqn{ b } parameters              \cr
#'      \tab `$a0` \tab    \tab `$a` before conversion to lognormal and rescaling \cr
#'      \tab `$b0` \tab    \tab `$b` before adding any requested skewness
#' }
#' @export
sim_ab <- function(ni = 100, rab = 0.85, ma = 0, sa = 0.2, mb = 0, sb = 0.7, gb = 0) {
  base::cat("\nSimulate a and b parameters for", ni, "items")                                                            # update user
  va  <- sa ^ 2                                                                                                          # population variance of a-values before transformation to lognormal
  vb  <- sb ^ 2                                                                                                          # population variance of b-values
  mab <- base::c(ma, mb)                                                                                                 # vector of variable means
  vab <- rab * sa * sb                                                                                                   # covariance = correlation times the standard deviation of each variable
  cab <- base::c(va, vab, vab, vb)                                                                                       # create a vector of covariances to be placed in a matrix
  cab <- base::matrix(cab, nrow = 2)                                                                                     # place the covariance vector into a covariance matrix
  ab  <- MASS::mvrnorm(n = ni, mu = mab, Sigma = cab)                                                                    # generate a bivariate normal sample matrix with the specific mean vector and covariance matrix
  a0  <- ab[ , 1]                                                                                                        # get the generated a-parameters before transformation to lognormal
  b0  <- ab[ , 2]                                                                                                        # get the generated b-parameters before adding skewness
  ord <- base::order(b0)                                                                                                 # index bs as ordered small to large
  a0  <- a0[ord]                                                                                                         # order [a0] on that index
  b0  <- b0[ord]                                                                                                         # order [b0] on that index
  a   <- base::exp(a0)                                                                                                   # transform a0-values (in column 1) to a (lognormal)
  p   <- (a - base::min(a)) / (base::max(a) - base::min(a))                                                              # proportional distance between min and max a values
  a   <- 0.4 + p * 1.5                                                                                                   # rescale a-values to the interval [0.4, 1.5]
  b   <- ptp::add_skew(b0, mb, sb, gb)                                                                                   # add any requested skew to b-values
  base::list(a = a, b = b, a0 = a0, b0 = b0)
}

#' @encoding UTF-8
#' @family sim_IRT
#' @title Generate a Dichotomous Item Score Matrix \eqn{ X } from Known Person and Item Parameters of a 1-PL or 2-PL IRT model
#' @description Simulates a matrix of dichotomous item scores (\eqn{ X }) based on the 1-PL or 2-PL logistic IRT model \deqn{ P \left( x_{ ij } 1 | \theta_j, a_i, b_i \right) = \left( 1 + e^{ -a_i \left( \theta_j - b_i \right) } \right)^{ -1} } where \eqn{ x_{ ij } } is the score of person \eqn{ j } on item \eqn{ i }, \eqn{ \theta_j } is the trait of person \eqn{ j }, \eqn{ a_i } is the discrimination parameter of item \eqn{ i }, and \eqn{ b_i } is the difficulty parameter of item \eqn{ i }. For the 1-PL model, \eqn{ a_i } is fixed at `1`.
#' @param model Character scalar type of generating model (from `c('CTT', 'Rasch', '2PL')`).
#' @param t Vector of skewnormal \eqn{ \theta }-parameters (e.g., the result of calling \code{\link{sim_t}}).
#' @param b Vector of skewnormal \eqn{ b }-parameters (e.g., the result of calling either \code{\link{sim_b}} or an element in the result of calling \code{\link{sim_ab}}).
#' @param a Optional vector of length-`length(b)` lognormal \eqn{ a }-parameters (e.g., an element in the result of calling \code{\link{sim_ab}}).
#' @return A `length(t)` by `nrow(ip)` matrix of simulated dichotomous item scores.
#' @export
sim_X <- function(model, t, b, a = NULL) {
  base::cat("\nSimulate item score matrix")                                                                              # update user
  ni  <- base::length(b)                                                                                                 # obtain the number of items
  np  <- base::length(t)                                                                                                 # obtain the number of persons
  iid <- base::paste0("item.", 1:ni)                                                                                     # store item IDs
  pid <- base::paste0("person.", 1:np)                                                                                   # store person IDs
  t   <- base::matrix(base::rep(t, ni), ncol = ni)                                                                       # place replicates of the theta vector into each column of an [np] x [ni] matrix
  b   <- base::matrix(base::rep(b, np), ncol = ni, byrow = T)                                                            # place replicates of the b vector into each row of an [np] x [ni] matrix
  if (base::toupper(model) %in% base::c("2PL", "ETX")) {                                                                 # IF model is 2PL
    a <- base::matrix(base::rep(a, np), ncol = ni, byrow = T)                                                            # : place replicates of the b vector into each row of an [np] x [ni] matrix
    z <- a * (t - b)                                                                                                     # : calculate the exponent in the 2PL IRT model for each combination of person and item
  } else {z  <- t - b}                                                                                                   # ELSE calculate the exponent in the Rasch model for each combination of person and item
  p   <- 1 / (1 + base::exp(-z))                                                                                         # calculate the probability of correct response for each combination of person and item
  r   <- base::matrix(stats::runif(np * ni), nrow = np)                                                                  # generate an [np] by ni [matrix] of [0, 1] uniformly distributed random variate
  X   <- (r <= p) / 1                                                                                                    # generate each item score as 1 if a uniform random value is less than its corresponding probability of correct response, 0 otherwise
  base::rownames(X) <- pid                                                                                               # apply the person and item IDs
  base::colnames(X) <- iid
  X
}

#' @encoding UTF-8
#' @family sim_IRT
#' @title Generate Data for a 1-Parameter Logistic Item Response Theory (1PL IRT) Model
#' @description Simulates 1-parameter logistic IRT data following these steps:
#' \enumerate{
#'   \item Generate a sorted vector of \eqn{ n_p } known person \eqn{ \theta }-parameters.
#'   \item Generate a sorted vector of \eqn{ n_i } known item \eqn{ b }-parameters.
#'   \item Generate an \eqn{ n_p } x \eqn{ n_i } matrix of observed dichotomous item scores.
#'   \item Calculate a vector of \eqn{ n_p } total raw scores as the row sums of the item score matrix.
#' }
#' @param np,ni Positive integer scalar counts of persons and items, respectively.
#' @param mt,st Numeric scalar mean and standard deviation of the normal distribution from which to draw known values of \eqn{ \theta } (before adding any requested skewness).
#' @param mb,sb Numeric scalar mean and standard deviation of the normal distribution from which to draw known values of \eqn{ b } (before adding any requested skewness).
#' @param gt Numeric scalar skewness to add to values of \eqn{ \theta } after sampling from a normal distribution.
#' @param gb Numeric scalar skewness to add to values of \eqn{ b } after sampling from a normal distribution.
#' @param ci.b Optional vector of known common-item difficulty parameters.
#' @return A list with the following elements:
#' ```
#'   $t ... Sorted numeric vector of [np] known [theta] values
#'   $b ... Sorted numeric vector of [ni] known [b] values
#'   $X ... Integer vector of [np] x [ni] dichotomous item scores
#'   $x ... Integer vector of [np] total raw scores
#' ```
#' @export
sim_1PL <- function(np = 100000, ni = 100, mt = 0, st = 1, gt = 0, mb = 0, sb = 0.7, gb = 0) {
  base::cat("\nSimulate data for a 1-PL IRT model")                                                                      # update user
  t <- ptp::sim_t(np = np, mt = 0, st = 1, gt = 0)                                                                       # simulate known thetas
  b <- ptp::sim_b(ni = ni, mb = 0, sb = 1, gb = 0)                                                                       # simulate known bs
  X <- ptp::sim_X("1PL", t$t, b$b)                                                                                       # simulate observed score matrix
  x <- ptp::atoms(base::rowSums(X, na.rm = T))                                                                           # calculate observed total raw score vector
  base::list(t = t$t, b = b$b, X = X, x = x, t0 = t$t0, b0 = b$b0)
}

#' @encoding UTF-8
#' @family sim_irt
#' @title Generate Data for a 2-Parameter Logistic Item Response Theory (2PL IRT) Model
#' @description Simulates 1-parameter logistic IRT data following these steps:
#' \enumerate{
#'   \item Generate a sorted vector of \eqn{ n_p } known person \eqn{ \theta }-parameters.
#'   \item Generate a sorted matrix of \eqn{ n_i } correlated known item \eqn{ b }-parameters and \eqn{ a }-parameters, sorted on \eqn{ b }.
#'   \item Generate an \eqn{ n_p } x \eqn{ n_i } matrix of observed dichotomous item scores.
#'   \item Calculate a vector of \eqn{ n_p } total raw scores as the row sums of the item score matrix.
#' }
#' @param np,ni Positive integer scalar count of persons (\eqn{ n_p }) and count of items (\eqn{ n_i }), respectively.
#' @param mt,st Numeric scalar mean and standard deviation of the normal distribution from which to draw known values of \eqn{ \theta } (before adding any requested skewness).
#' @param mb,sb Numeric scalar mean and standard deviation of the normal distribution from which to draw known values of \eqn{ b } (before adding any requested skewness).
#' @param ma,sa Numeric scalar mean and standard deviation of the normal distribution from which to draw known values of \eqn{ a } (before conversion to lognormal and rescaling to the interval \eqn{ \left[ 0.4, 1.9 \right] }).
#' @param gt Numeric scalar skewness to add to values of \eqn{ \theta } after sampling from a normal distribution.
#' @param gb Numeric scalar skewness to add to values of \eqn{ b } after sampling from a normal distribution.
#' @param rab Numeric scalar correlation among \eqn{ a }- and \eqn{ b }-parameters before conversion from normal to lognormal and skewnormal, respectively.
#' @param ci.a Optional vector of known common-item discrimination parameters.
#' @param ci.b Optional vector of known common-item difficulty parameters.
#' @return A list with the following elements:
#' ```
#'   $t ... Sorted numeric vector of [np] known [theta] values
#'   $a ... Sorted* numeric vector of [ni] known [a] values
#'   $b ... Sorted numeric vector of [ni] known [b] values
#'   $X ... Integer vector of [np] x [ni] dichotomous item scores
#'   $x ... Integer vector of [np] total raw scores
#'   $A ... Sorted* numeric vector of [ni] known [a] values
#'          before conversion to lognormal and rescaling
#' ```
#' * Kept alongside associated sorted values of \eqn{b}.
#' @export
sim_2PL <- function(np = 100000, ni = 100, mt = 0, st = 1, gt = 0, rab = 0.85, ma = 0, sa = 0.2, mb = 0, sb = 0.7, gb = 0, ci.a = NULL, ci.b = NULL) {
  base::cat("\nSimulate data for a 2-PL IRT model")                                                                      # update user
  t  <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt)                                                                   # simulate known thetas
  ab <- ptp::sim_ab(ni = ni, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, ci.a = ci.a, ci.b = ci.b)           # simulate known a and b parameters
  X  <- ptp::sim_X("2PL", t$t, ab$b, a = ab$a)                                                                           # simulate observed score matrix
  x  <- ptp::atoms(base::rowSums(X, na.rm = T))                                                                          # calculate observed total raw score vector
  base::list(t = t$t, a = ab$a, b = ab$b, X = X, x = x, t0 = t$t0, a0 = ab$a0, b0 = ab$b0)
}
