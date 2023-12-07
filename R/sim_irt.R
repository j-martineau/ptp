#' @encoding UTF-8
#' @family sim_irt
#' @title Convert Normally-Distributed Values to Skewnormal
#' @description Adds skewness to values sampled from a normal distribution with location `mn` and standard deviation `sd` (or \eqn{\pi^{\ast}}). Skewness is added by:
#' \enumerate{
#'   \item Converting \eqn{\pi^{\ast}} values to skewnormal \eqn{\pi} values as \eqn{\pi=\psi^{-1}\left(\phi\left(\pi^{\ast},mn,sd\right),mn,sd,sk\right)} where \eqn{\phi} is the cumulative distribution function for a \eqn{N\left(mn,sd\right)} normal distribution and \eqn{\psi^{-1}} is the inverse of the cumulative distribution function for a skewnormal distribution with location `mn`, scale `sd`, and skewness of `sk`.
#'   \item Rescaling \eqn{\pi} values to have mean `mn` and standard deviation `sd`.
#' }
#' @param x Numeric vector of values drawn from a normally distributed random variable.
#' @param x.mean,x.sd Numeric scalar mean and standard deviation, respectively, of the normal distribution from which the `x` was drawn.
#' @param x.sk Numeric scalar degree of skew to be imparted to `x`. `x` is returned unchanged when `sk = 0`.
#' @return The argument `x` with any specified skewness applied.
#' @export
add_skew <- function(x, x.mean, x.sd, x.sk) {
  if (x.sk == 0) {return(x)}
  pNorm <- stats::pnorm(x, mean = x.mean, sd = x.sd)                                                                     # get the probability (area under curve up to) each normal value
  ySkew <- sn::qsn(pNorm, xi = x.mean, omega = x.sd, alpha = x.sk)                                                       # get the associated quantile of the skewnormal distribution
  xMean <- base::mean(x, na.rm = T)                                                                                      # calculate the mean of the originally-sampled values
  xStDv <- stats::sd( x, na.rm = T)                                                                                      # calculate the stdev of the originally sampled values
  yMean <- base::mean(ySkew, na.rm = T)                                                                                  # calculate the mean of the skewed values
  yStDv <- stats::sd( ySkew, na.rm = T)                                                                                  # calculate the stdev of the skewed values
  zSkew <- (ySkew - yMean) / yStDv                                                                                       # calculate z-scores of the skewed values
  xMean + xStDv * zSkew                                                                                                  # rescale the skewed values to have mean [mn] and stdev [sd]
}

#' @encoding UTF-8
#' @family sim_irt
#' @title Generate Known IRT \eqn{\theta}-Parameters
#' @description Generates Known IRT \eqn{\theta}-parameter values from the skew normal distribution with location `mn`, scale `sd`, and skewness `sk` and rescales the result to have specified mean and standard deviation. Data generation is conducted by:
#' \enumerate{
#'   \item Sampling \eqn{\theta^{\ast}} values as \eqn{\theta^{\ast}\sim N(mn,sd)}.
#'   \item Converting \eqn{\theta^{\ast}} values to skewnormal \eqn{\theta}-parameters as described for \code{\link{add_skew}}
#' }
#' @param ni Positive whole number scalar count of items
#' @param t.mean,t.sd,t/sk Numeric scalar mean, standard deviation, and skewness (respectively) of the skewnormal distribution from which to draw random \eqn{\theta}-parameter values. When `sk = 0`, values are essentially drawn from a normal distribution.
#' @return A data frame with the variables `$item.id` and `$b`.
#' @export
sim_t <- function(np = 100000, t.mean = 0, t.sd = 1, t.sk = 0) {
  base::cat("\n| Simulate theta-parameters for", np, "persons")
  t <- base::sort(stats::rnorm(np, mean = t.mean, sd = t.sd))
  ptp::add_skew(t, t.mean, t.sd, t.sk)
}

#' @encoding UTF-8
#' @family sim_irt
#' @title Generate Known 1-PL IRT \eqn{b}-Parameters
#' @description Generates Rasch IRT \eqn{b}-parameter values from the skew normal distribution with location `mn`, scale `sd`, and skewness `sk` and rescales the result to have specified mean and standard deviation. Data generation is conducted by:
#' \enumerate{
#'   \item Sampling \eqn{b^{\prime}} values as \eqn{b^{\prime}\sim N\left{(mn, sd)}}.
#'   \item Converting \eqn{b^{\ast}} values to skewnormal \eqn{b}-parameters as described for \code{\link{add_skew}}
#' }
#' @param ni Positive whole number scalar count of items.
#' @param b.mean,b.sd,b.sk Numeric scalar mean, standard deviation, and skewness (respectively) of the skewnormal distribution from which to draw random \eqn{b} values. When `sk = 0`, values are essentially drawn from a normal distribution.
#' @return A data frame with the variables `$item.id` and `$b`.
#' @export
sim_b <- function(ni = 100, b.mean = 0, b.sd = 0.7, b.sk = 0) {
  base::cat("\n| Simulate b-parameters for", ni, "items")
  b <- base::sort(stats::rnorm(ni, mean = b.mean, sd = b.sd))
  ptp::add_skew(b, b.mean, b.sd, b.sk)
}

#' @encoding UTF-8
#' @family sim_irt
#' @title Simulate Known Correlated 2-PL IRT Model \eqn{a} and \eqn{b} Item Parameters as Lognormal and Skewnormal, Respectively
#' @description Conducts simulation using the following steps:
#' \enumerate{
#'   \item Generates multivariate normal vectors of known \eqn{a^\ast} and \eqn{b^{\ast}} values where:
#'         \itemize{
#'           \item \eqn{a^{\ast}} and \eqn{b^{\ast}} are correlated at \eqn{\rho=r_{ab}},
#'           \item \eqn{a^{\ast}\sim N\left(a_{mn},a_{sd}\right)}, and
#'           \item \eqn{b^{\ast}\sim N\left(b_{mn},b_{sd}\right)}.
#'         }
#'   \item Converts \eqn{a^{\ast}} values to lognormal \eqn{a}-parameters as \eqn{a=e^{a^{\ast}}}.
#'   \item Rescales \eqn{a}-parameters to fall in the interval \eqn{[0.4, 1.9]}.
#'   \item Converts \eqn{b^{\ast}} values to skewnormal \eqn{b}-parameters as described for \code{\link{add_skew}}.
#' }
#' @param ni A positive whole number count of items.
#' @param ab.r Numeric scalar correlation of \eqn{a} and \eqn{b} before transforming \eqn{a} to lognormal and \eqn{b} to skewnormal.
#' @param a.mean,a.sd Numeric scalar mean and standard deviation of the normal distribution from which to draw values of \eqn{a} (before transformation to lognormal).
#' @param b.mean,b.sd,b.sk Numeric scalar location/mean, scale/standard deviation, and skewness of the skewnormal distribution from which to dray values of \eqn{b}. When `b.sk = 0`, the distribution is the normal distribution with the specified mean and standard deviation.
#' @return A `2 × n` matrix of item discriminations and item difficulties.
#' @export
sim_ab <- function(ni = 100, ab.r = 0.85, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0) {
  base::cat("\n| Simulate a and b parameters for", ni, "items")                                                          # update user
  aVar   <- a.sd ^ 2                                                                                                     # population variance of a-values before transformation to lognormal
  bVar   <- b.sd ^ 2                                                                                                     # population variance of b-values
  abMean <- base::c(a.mean, b.mean)                                                                                      # vector of variable means
  abCov  <- ab.r * a.sd * b.sd                                                                                           # covariance = correlation times the standard deviation of each variable
  abCov  <- base::c(aVar, abCov, abCov, bVar)                                                                            # create a vector of covariances to be placed in a matrix
  abCov  <- base::matrix(abCov, nrow = 2)                                                                                # place the covariance vector into a covariance matrix
  ab     <- MASS::mvrnorm(n = ni, mu = abMean, Sigma = abCov)                                                            # generate a bivariate normal sample matrix with the specific mean vector and covariance matrix
  a.star <- ab[ , 1]                                                                                                     # get the generated a-parameters before transformation to lognormal
  b      <- ab[ , 2]                                                                                                     # get the generated b-parameters
  ord    <- base::order(b)                                                                                               # index bs as ordered small to large
  a.star <- a.star[ord]                                                                                                  # order [a.star] on that index
  b      <- b[ord]                                                                                                       # order [b] on that index
  a      <- base::exp(a.star)                                                                                            # transform a.star-values (in column 1) to a (lognormal)
  p      <- (a - base::min(a)) / (base::max(a) - base::min(a))                                                           # proportional distance between min and max a values
  a      <- 0.4 + p * 1.5                                                                                                # rescale a-values to the interval [0.4, 1.5]
  b      <- ptp::add_skew(b, b.mean, b.sd, b.sk)                                                                      # add any requested skew to b-values
  base::list(a = a, b = b, a.star = a.star)
}

#' @encoding UTF-8
#' @family sim_irt
#' @title Generate Item Responses from Known Person and Item Parameters of a 1-PL or 2-PL IRT model
#' @description Simulates a matrix of dichotomous (0/1) item scores based on the 1-PL or 2-PL logistic IRT model \deqn{P\left(x_{ij}1|\theta_j,a_i,b_i\right)=\left(1+e^{-a_i\left(\theta_j-b_i\right)}\right)^{-1}} where \eqn{x_{ij}} is the score of person \eqn{j} on item \eqn{i}, \eqn{\theta_j} is the trait of person \eqn{j}, \eqn{a_i} is the discrimination parameter of item \eqn{i}, and \eqn{b_i} is the difficulty parameter of item \eqn{i}. For the 1-PL model, \eqn{a_i} is fixed at `1`.
#' @param model Character scalar type of generating model (from `c('CTT', 'Rasch', '2PL')`).
#' @param t Vector of skewnormal \eqn{\theta}-parameters simulated from the standard normal distribution (e.g., the result of calling `sim_t`).
#' @param ip 1- or 2-column matrix of item parameters (either just skewnormal \eqn{b}-parameters or both lognormal \eqn{a}- and skewnormal \eqn{b}-parameters).
#' @return A `length(t)` by `nrow(ip)` matrix of simulated dichotomous item scores.
#' @export
sim_X <- function(model, t, b, a = NULL) {
  base::cat("\n| Simulate item score matrix")                                                                            # update user
  nI  <- base::length(b)                                                                                                 # obtain the number of items
  nP  <- base::length(t)                                                                                                 # obtain the number of persons
  iID <- base::paste0("item.", 1:nI)                                                                                     # store item IDs
  pID <- base::paste0("person.", 1:nP)                                                                                   # store person IDs
  t   <- base::matrix(base::rep(t, nI), ncol = nI)                                                                       # place replicates of the theta vector into each column of an [n.person] x [n.item] matrix
  b   <- base::matrix(base::rep(b, nP), ncol = nI, byrow = T)                                                            # place replicates of the b vector into each row of an [n.person] x [n.item] matrix
  if (base::toupper(model) == "2PL") {                                                                                   # IF model is 2PL
    a <- base::matrix(base::rep(a, nP), ncol = nI, byrow = T)                                                            # : place replicates of the b vector into each row of an [n.person] x [n.item] matrix
    z <- a * (t - b)                                                                                                     # : calculate the exponent in the 2PL IRT model for each combination of person and item
  } else {z  <- t - b}                                                                                                   # ELSE calculate the exponent in the Rasch model for each combination of person and item
  p   <- 1 / (1 + base::exp(-z))                                                                                         # calculate the probability of correct response for each combination of person and item
  r   <- base::matrix(stats::runif(nP * nI), nrow = nP)                                                                  # generate an [n.person] by n.item [matrix] of [0, 1] uniformly distributed random variate
  X   <- (r <= p) / 1                                                                                                    # generate each item score as 1 if a uniform random value is less than its corresponding probability of correct response, 0 otherwise
  base::rownames(X) <- pID                                                                                               # apply the person and item IDs
  base::colnames(X) <- iID
  X
}

#' @encoding UTF-8
#' @family sim_irt
#' @title Generate Known Item Parameters, an Item Score Matrix, and Total Raw Scores for a 1-PL IRT Model
#' @param np,ni Positive integer scalar counts of persons and items, respectively.
#' @param t.mean,t.sd Numeric scalar mean and standard deviation of the normal distribution from which to draw known values of \eqn{\theta} (before adding any requested skewness).
#' @param b.mean,b.sd Numeric scalar mean and standard deviation of the normal distribution from which to draw known values of \eqn{b} (before adding any requested skewness).
#' @param t.sk Numeric scalar skewness to add to values of \eqn{\theta} after sampling from a normal distribution.
#' @param b.sk Numeric scalar skewness to add to values of \eqn{b} after sampling from a normal distribution.
#' @return A list with the following elements:
#' ```
#'   $t ... Sorted numeric vector of [np] known [theta] values
#'   $b ... Sorted numeric vector of [ni] known [b] values
#'   $X ... Integer vector of [np] x [ni] dichotomous item scores
#'   $x ... Integer vector of [np] total raw scores
#' ```
#' @export
sim_1pl <- function(np = 100000, ni = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0) {
  t <- ptp::sim_t(np = np, t.mean = 0, t.sd = 1, t.sk = 0)
  b <- ptp::sim_b(ni = np, b.mean = 0, b.sd = 1, b.sk = 0)
  X <- ptp::sim_X("1PL", t, b)
  x <- base::rowSums(X, na.rm = T)
  base::list(t = t, b = b, X = X, x = x)
}

#' @encoding UTF-8
#' @family sim_irt
#' @title Generate Known Item Parameters, an Item Score Matrix, and Total Raw Scores for a 1-PL IRT Model
#' @param np,ni Positive integer scalar counts of persons and items, respectively.
#' @param t.mean,t.sd Numeric scalar mean and standard deviation of the normal distribution from which to draw known values of \eqn{\theta} (before adding any requested skewness).
#' @param b.mean,b.sd Numeric scalar mean and standard deviation of the normal distribution from which to draw known values of \eqn{b} (before adding any requested skewness).
#' @param a.mean,a.sd Numeric scalar mean and standard deviation of the normal distribution from which to draw known values of \eqn{a} (before conversion to lognormal and rescaling to the interval `[0.4, 1.9]`).
#' @param t.sk Numeric scalar skewness to add to values of \eqn{\theta} after sampling from a normal distribution.
#' @param b.sk Numeric scalar skewness to add to values of \eqn{b} after sampling from a normal distribution.
#' @return A list with the following elements:
#' ```
#'   $t ... Sorted numeric vector of [np] known [theta] values
#'   $a ... Sorted* numeric vector of [ni] known [a] values
#'   $b ... Sorted* numeric vector of [ni] known [b] values
#'   $X ... Integer vector of [np] x [ni] dichotomous item scores
#'   $x ... Integer vector of [np] total raw scores
#' ```
#' * Sorted on values of \eqn{b}.
#' @export
sim_2pl <- function(np = 100000, ni = 100, t.mn = 0, t.sd = 1, t.sk = 0, ab.r = 0.85, a.mn = 0, a.sd = 0.2, b.mn = 0, b.sd = 0.7, b.sk = 0) {
  t <- ptp::sim_t(np = np, mn = t.mn, sd = t.sd, sk = t.sk)
  B <- ptp::sim_ab(ni = ni, ab.r = ab.r, a.mn = a.mn, a.sd = a.sd, b.mn = b.mn, b.sd = b.sd, b.sk = b.sk)
  X <- ptp::sim_X("2PL", t, B$b, a = B$a)
  x <- base::rowSums(X, na.rm = T)
  base::list(t = t, a = B$a, b = B$b, X = X, x = x)
}
