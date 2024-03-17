# internals ####

#' @encoding UTF-8
#' @family internals
#' @title Internal Function to Validate the D Scaling Constant
#' @param D A numeric scalar in the `c(1, 1.7, 1.702)`.
#' @return Either `1` or `1.702`.
D_value <- function(D) {
  if (ptp::N(D) == 1) {
    if (D != 1) {
      if (!(D %in% base::c(1.7, 1.702))) {
        stop("[D] must be either [1], [1.7], or [1.702].")
      } else {1.702}
    } else {1}
  } else {stop("[D] must be a numeric scalar from c(1, 1.7, 1.702)")}
}

# parameters ####

#' @encoding UTF-8
#' @family sim_irt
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
add_skew <- function(x, mx, sx, gx, quiet = F) {
  if (gx == 0) {return(x)}                                                                                               # IF no skewness is specified: return [x] unchanged
  if (!quiet) {ptp::say(" (and add specified skewness)")}                                                                # update user
  pNorm <- stats::pnorm(x, mean = mx, sd = sx)                                                                           # get the probability (area under curve up to) each normal value
  ySkew <- sn::qsn(pNorm, xi = mx, omega = sx, alpha = gx)                                                               # get the associated quantile of the skewnormal distribution
  xMean <- ptp::mean0(x)                                                                                                 # calculate the mean of the originally-sampled values
  xStDv <- ptp::sd0(x)                                                                                                   # calculate the SD of the originally sampled values
  yMean <- ptp::mean0(ySkew)                                                                                             # calculate the mean of the skewed values
  yStDv <- ptp::sd0(ySkew)                                                                                               # calculate the SD of the skewed values
  zSkew <- (ySkew - yMean) / yStDv                                                                                       # calculate z-scores of the skewed values
  xMean + xStDv * zSkew                                                                                                  # rescale the skewed values to have mean [mn] and stdev [sd]
}

#' @encoding UTF-8
#' @family sim_irt
#' @family xpl
#' @title Generate Known IRT \eqn{ \theta }-Parameters as Approximately Skewnormal
#' @description Generate one or two vectors of known \eqn{ \theta }-parameters
#' @param np Positive whole number scalar count of persons for whom to simulate data.
#' @param rt Numeric scalar correlation (\eqn{ \rho_{ \theta_1 \theta_2 } }) of the two vectors of known \eqn{ \theta }-values to be generated.
#' @param mt For `sim_t`, a numeric scalar mean of the normal distribution from which to draw known \eqn{ \theta } values.
#'           \cr\cr For `sim_ts`, a two-element numeric vector means of the normal distributions from which to draw known \eqn{ \theta } values.
#' @param st For `sim_t`, a numeric scalar standard deviation of the normal distribution from which to draw known \eqn{ \theta } values.
#'           \cr\cr For `sim_ts`, a two-element numeric vector standard deviations of the normal distributions from which to draw known \eqn{ \theta } values.
#' @param gt For `sim_t`, a numeric scalar skewness added to known values of \eqn{ \theta }. No skew is added when `gt = 0`.
#'           \cr\cr For `sim_ts`, a two-element numeric vector of skewness added to known values of \eqn{ \theta }.
#' @param quiet Logical scalar indicating whether to mute progress updates.
#' @return **`sim_t`** returns a two-element list with the following structure:
#' \tabular{llll}{
#'      \tab `$t`  \tab    \tab vector of known \eqn{ \theta } parameters \cr
#'      \tab `$t0` \tab    \tab `$t` before adding any requested skewness
#' }
#' **`sim_ts`** returns a two-element list with the following structure:
#' \tabular{llll}{
#'      \tab `$t1` \tab    \tab vector of known \eqn{ \theta } parameters. \cr
#'      \tab `$t2` \tab    \tab correlated vector of known \eqn{ \theta } parameters.
#' }
sim_theta_vals <- function() {utils::help("sim_theta_vals", package = "ptp")}

#' @describeIn sim_theta_vals Generates Known IRT \eqn{ \theta }-parameter values as \eqn{ \sim N \left( \mu_{ \theta }, \sigma_{ \theta } \right) }. After initial sampling add skewness \eqn{ \gamma_{\theta} } and rescales to have mean \eqn{ \mu_{ \theta } } and standard deviation \eqn{ \sigma_{ \theta } }.
#' @export
sim_t <- function(np = 100000, mt = 0, st = 1, gt = 0, quiet = F) {
  if (!quiet) {ptp::say("Simulate theta-parameters for ", np, " persons")}                                               # update user
  t0 <- base::sort(stats::rnorm(np, mean = mt, sd = st))                                                                 # get a sorted sample drawn from the specified normal distribution
  t  <- ptp::add_skew(t0, mt, st, gt, quiet = quiet)                                                                     # add skewness to that result
  base::list(t = t, t0 = t0)
}

#' @describeIn sim_theta_vals Generates two correlated vectors of IRT \eqn{ \theta }-parameter values as multivariate normal with correlation \eqn{ \rho_{ \theta_1 \theta_2 } }, mean vector `mt`, standard deviation `st`, and skewness `gt`. After initial sampling adds skewness to \eqn{ \theta } values and rescales to have mean `mt` and standard deviation `st`.
#' @export
sim_ts <- function(np = 100000, rt = 0.85, mt = c(-0.1, 0.1), st = c(1, 1), gt = c(0, 0), quiet = F) {
  if (!quiet) {ptp::say("Simulate correlated theta-values for ", np, " persons")}                                        # user update
  t   <- MASS::mvrnorm(n = np, mu = base::c(0, 0), Sigma = base::matrix(base::c(1, rt, rt, 1), nrow = 2))                # simulate correlated thetas with mean 0, sd 1, and correlation rt
  t10 <- mt[1] + st[1] * ptp::atoms(t[ , 1])                                                                             # set the first vector mean and sd
  t20 <- mt[2] + st[2] * ptp::atoms(t[ , 2])                                                                             #      ...second...
  t1  <- ptp::add_skew(t10, mt[1], st[1], gt[1], quiet = quiet)                                                          # add any requested skew to the first vector
  t2  <- ptp::add_skew(t20, mt[2], st[2], gt[2], quiet = T)                                                              #                            ...second...
  ptp::release(t)                                                                                                        # houskeeping
  base::list(t1 = t1, t2 = t2)
}

#' @encoding UTF-8
#' @family sim_irt
#' @family xpl
#' @title Generate Known 1-PL IRT \eqn{ b }-Parameters as Approximately Skewnormal
#' @description Simulate one or two vectors of known \eqn{ b }-parameters.
#' @param ni Positive whole number scalar count of items for which to simulate data.
#' @param rb Numeric scalar correlation (\eqn{ \rho_{ b_{ 1 } b_{ 2 } } }) of the two vectors of known item difficulty parameters to be simulated.
#' @param mb For `sim_b`, a numeric scalar mean of the normal distribution from which to draw known \eqn{ b } values.
#'           \cr\cr For `sim_bs`, a two-element numeric vector means of the normal distributions from which to draw known \eqn{ b } values.
#' @param sb For `sim_b`, a numeric scalar standard deviation of the normal distribution from which to draw known \eqn{ b } values.
#'           \cr\cr For `sim_bs`, a two-element numeric vector standard deviations of the normal distributions from which to draw known \eqn{ b } values.
#' @param gb For `sim_b`, a numeric scalar skewness added to known values of \eqn{ b }. No skew is added when `gb = 0`.
#'           \cr\cr For `sim_bs`, a two-element numeric vector of skewness added to known values of \eqn{ b }.
#' @param quiet Logical scalar indicating whether to mute progress updates.
#' @return **`sim_b`** returns a two-element list with the following structure:
#' \tabular{llll}{
#'      \tab `$b`  \tab    \tab vector of known \eqn{ b } parameters \cr
#'      \tab `$b0` \tab    \tab `$b` before adding any requested skewness
#' }
#' **`sim_bs`** returns a two-element list with the following structure:
#' \tabular{llll}{
#'      \tab `$b1` \tab    \tab vector of known \eqn{ b } parameters. \cr
#'      \tab `$b2` \tab    \tab correlated vector of known \eqn{ b } parameters.
#' }
sim_b_vals <- function() {utils::help("sim_b_vals", package = "ptp")}

#' @describeIn sim_b_vals Generates Known IRT \eqn{ b }-parameter values as \eqn{ \sim N \left( \mu_{ b }, \sigma_{ b } \right) }. After initial sampling add skewness \eqn{ \gamma_{ b } } and rescales to have mean \eqn{ \mu_{ b } } and standard deviation \eqn{ \sigma_{ b } }.
#' @export
sim_b <- function(ni = 100, mb = 0, sb = 0.7, gb = 0, quiet = F) {
  if (!quiet) {ptp::say("Simulate b-parameters for ", ni, " items")}                                                     # update user
  b0  <- base::sort(stats::rnorm(ni, mean = mb, sd = sb))                                                                # get a sorted sample drawn from the specified normal distribution
  b   <- ptp::add_skew(b0, mb, sb, gb, quiet = quiet)                                                                    # add skewness to that result
  ord <- base::order(b0)                                                                                                 # index sorted b0s
  b0  <- b0[ord]                                                                                                         # sort the b0s
  b   <- b[ord]                                                                                                          # sort the bs
  base::list(b = b, b0 = b0)
}

#' @describeIn sim_b_vals Generates two correlated vectors of IRT \eqn{ b }-parameter values as multivariate normal with correlation `rb`, mean vector `mb`, standard deviation `sb`, and skewness `gb`. After initial sampling adds skewness to \eqn{ b } values and rescales to have mean `mb` and standard deviation `sb`.
#' @export
sim_bs <- function(ni = 100, rb = 0.85, mb = c(-0.1, 0.1), sb = c(0.7, 0.7), gb = c(0, 0), quiet = F) {
  if (!quiet) {ptp::say("Simulate correlated b-values for ", ni, " items")}                                              # user update
  b   <- MASS::mvrnorm(n = ni, mu = base::c(0, 0), Sigma = base::matrix(base::c(1, rb, rb, 1), nrow = 2))                # simulate correlated b-params with mean 0, sd 1, and correlation rb
  b10 <- mb[1] + sb[1] * ptp::atoms(b[ , 1])                                                                             # set the first to have specified mean and sd
  b20 <- mb[2] + sb[2] * ptp::atoms(b[ , 2])                                                                             #      ...second...
  b1  <- ptp::add_skew(b10, mb[1], sb[1], gb[1], quiet = quiet)                                                          # add any specified skewness to first vector of b-params
  b2  <- ptp::add_skew(b20, mb[2], sb[2], gb[2], quiet = T)                                                              #                            ...second...
  base::list(b1 = b1, b2 = b2, b10 = b10, b20 = b20)
}

#' @encoding UTF-8
#' @family sim_irt
#' @family xpl
#' @title Simulate Known Correlated 2-PL IRT Model \eqn{ a } and \eqn{ b } Item Parameters as Lognormal and Approximately Skewnormal, Respectively
#' @description Conducts simulation using the following steps:
#' \itemize{
#'   \item \eqn{ n_i } known values of \eqn{ a } and \eqn{ b } are sampled as \eqn{ N \sim \left[ \left( { \mu_a } \atop { \mu_b } \right), \left( { { \sigma_a^2 } \atop { \rho_{ ab } \sigma_a \sigma_b } } ~ { { \rho_{ ab } \sigma_a \sigma_b } \atop { \sigma_b^2 } } \right) \right] }.
#'   \item skewness of \eqn{ \gamma_b } is added to known values of \eqn{ b }, and
#'   \item known values of \eqn{ a } are converted to lognormal and rescaled to the interval \eqn{ \left[ 0.7, 1.9 \right] } (plus a small amount of noise).
#' }
#' @param ni A positive whole number count of items.
#' @param rab Numeric scalar correlation (\eqn{ \rho_{ ab } }) of \eqn{ a } and \eqn{ b } before transforming \eqn{ a } to lognormal and \eqn{ b } to skewnormal.
#' @param ma,sa Numeric scalar mean and standard deviation of the normal distribution from which to draw values of \eqn{ a } (before transformation to lognormal).
#' @param mb,sb,gb Numeric scalar location/mean, scale/standard deviation, and skewness of the skewnormal distribution from which to dray values of \eqn{ b }. When `gb = 0`, the distribution is the normal distribution with the specified mean and standard deviation.
#' @param quiet Logical scalar indicating whether to suppres progress messages.
#' @return A list with the following elements:
#' \tabular{llll}{
#'      \tab `$a`  \tab    \tab vector of known \eqn{ a } parameters              \cr
#'      \tab `$b`  \tab    \tab vector of known \eqn{ b } parameters              \cr
#'      \tab `$a0` \tab    \tab `$a` before conversion to lognormal and rescaling \cr
#'      \tab `$b0` \tab    \tab `$b` before adding any requested skewness
#' }
#' @export
sim_ab <- function(ni = 100, rab = 0.85, mb = 0, sb = 0.7, gb = 0, ma = 0, sa = 0.2, quiet = FALSE) {
  if (!quiet) {ptp::say("Simulate correlated a and b parameters for ", ni, " items")}                                    # update user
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
  if (!quiet) {ptp::say("Convert a-parameters to lognormal")}                                                            # update user
  a   <- base::exp(a0)                                                                                                   # transform a0-values (in column 1) to a (lognormal)
  p   <- (a - base::min(a)) / (base::max(a) - base::min(a))                                                              # proportional distance between min and max a values
  a   <- (0.7 + p * 1.2) - 0.05 + 0.1 * stats::runif(ni)                                                                 # rescale a-values to the interval [0.7, 1.9] plus a very small amount of noise
  if (!quiet) {ptp::say("Finalize b parameters")}                                                                        # update user
  b   <- ptp::add_skew(b0, mb, sb, gb, quiet = quiet)                                                                    # add any requested skew to b-values
  base::list(a = a, b = b, a0 = a0, b0 = b0)
}

#' @encoding UTF-8
#' @family sim_irt
#' @family xpl
#' @title Simulate Known Correlated 2-PL IRT Model \eqn{ a } and \eqn{ b } Item Parameters as Lognormal and Approximately Skewnormal, Respectively
#' @description Conducts simulation using the following steps:
#' \itemize{
#'   \item \eqn{ n_i } known values of \eqn{ a } and \eqn{ b } are sampled as \eqn{ N \sim \left[ \left( { \mu_a } \atop { \mu_b } \right), \left( { { \sigma_a^2 } \atop { \rho_{ ab } \sigma_a \sigma_b } } ~ { { \rho_{ ab } \sigma_a \sigma_b } \atop { \sigma_b^2 } } \right) \right] }.
#'   \item skewness of \eqn{ \gamma_b } is added to known values of \eqn{ b }, and
#'   \item known values of \eqn{ a } are converted to lognormal and rescaled to the interval \eqn{ \left[ 0.7, 1.9 \right] } (plus a small amount of noise).
#' }
#' @param ni A positive whole number count of items.
#' @param ra Numeric scalar correlation (\eqn{ \rho_{ a_1 a_2 } }) of the two vectors of \eqn{ a }-parameters before transformation to lognormal and rescaling.
#' @param rb Numeric scalar correlation (\eqn{ \rho_{ b_1 b_2 } }) of the two vectors of \eqn{ b }-parameters before transformation to skewnormal.
#' @param rab Numeric scalar correlation (\eqn{ \rho_{ a_{ . } b_{ . } } }) of \eqn{ a_{ . } } and \eqn{ b_{ . } } before transforming \eqn{ a }s to lognormal and \eqn{ b }s to skewnormal.
#' @param ma,sa Two-element numeric vectors of means and standard deviations of the normal distribution from which to draw two correlated vectors of \eqn{ a } (before transformation to lognormal).
#' @param mb,sb,gb Two-element numeric vectors of locations/means, scales/standard deviations, and skewnesses of the skewnormal distribution from which to draw two vectors of known \eqn{ b }-parameters. When `gb = c(0, 0)`, the distributions are the normal distribution with the specified means and standard deviations.
#' @param quiet Logical scalar indicating whether to suppres progress messages.
#' @return A list with the following elements:
#' \tabular{llll}{
#'      \tab `$a`  \tab    \tab vector of known \eqn{ a } parameters              \cr
#'      \tab `$b`  \tab    \tab vector of known \eqn{ b } parameters              \cr
#'      \tab `$a0` \tab    \tab `$a` before conversion to lognormal and rescaling \cr
#'      \tab `$b0` \tab    \tab `$b` before adding any requested skewness
#' }
#' @export
sim_abs <- function(ni = 100, rb = 1, ra = 1, rab = 0.85, mb = c(0, 0), sb = c(1, 1), gb = c(0, 0), ma = c(0, 0), sa = c(0.2, 0.2), quiet = FALSE) {
  if (!quiet) {ptp::say("Simulate correlated a and b parameters for 2 forms and ", ni, " items")}                       # update user
  a1a1 <- 1   * sa[1] * sa[1];  a1a2 <- ra  * sa[1] * sa[2];  a1b1 <- rab * sa[1] * sb[1];  a1b2 <- rab * sa[1] * sb[2]  # elements of covariance matrix
  a2a1 <- ra  * sa[2] * sa[1];  a2a2 <- 1   * sa[2] * sa[2];  a2b1 <- rab * sa[2] * sb[1];  a2b2 <- rab * sa[2] * sb[2]  #   ...
  b1a1 <- rab * sb[1] * sa[1];  b1a2 <- rab * sb[1] * sa[1];  b1b1 <- 1   * sb[1] * sb[1];  b1b2 <- rb  * sb[1] * sb[2]  #   ...
  b2a1 <- rab * sb[2] * sa[1];  b2a2 <- rab * sb[2] * sa[2];  b2b1 <- rb  * sb[2] * sa[1];  b2b2 <- 1   * sb[2] * sb[2]  #   ...
  mab  <- base::c(ma, mb)                                                                                                # mean vector (a1, a2, b1, b2)
  cab  <- base::matrix(base::c(a1a1, a1a2, a1b1, a1b2,                                                                   # covariance matrix
                               a2a1, a2a2, a2b1, a2b2,                                                                   #   ...
                               b1a1, b1a2, b1b1, b1b2,                                                                   #   ...
                               b2a1, b2a2, b2b1, b2b2), nrow = 4, ncol = 4)                                              #   ...
  aabb <- MASS::mvrnorm(n = ni, mu = mab, Sigma = cab)                                                                   # random number generation
  ord  <- base::order(aabb[ , 1])                                                                                        # index b1 as ordered small to large
  a10  <- aabb[ord, 1]  ;  a20 <- aabb[ord , 2] ;  b10 <- aabb[ord , 3];  b20  <- aabb[ord , 4]                          # extract values
  a10  <- base::exp(a10);  a10  <- base::exp(a20)                                                                        # convert to lognormal
  p10  <- (a10 - base::min(a10)) / (base::max(a10) - base::min(a10))                                                     # proportional distance2 between min and max a values
  p20  <- (a20 - base::min(a20)) / (base::max(a20) - base::min(a20))                                                     #   ...
  a1   <- (0.7 + p10 * 1.2) - 0.05 + 0.1 * stats::runif(ni)                                                              # rescale a-values to the interval [0.7, 1.9] plus a very small amount of noise
  a2   <- (0.7 + p20 * 1.2) - 0.05 + 0.1 * stats::runif(ni)                                                              #   ...
  b1   <- ptp::add_skew(b10, mb[1], sb[1], gb[1], quiet = T)                                                             # add skewness to b-values
  b2   <- ptp::add_skew(b20, mb[2], sb[2], gb[2], quiet = T)                                                             #   ..
  base::list(a1 = a1, a2 = a2, b1 = b1, b2 = b2, a10 = a10, a20 = a20, b10 = b10, b20 = b20)
}

#' @encoding UTF-8
#' @family sim_irt
#' @family xpl
#' @title Simulate Known Three-Parameter Logistic Item Response Theory Item Guessability (\eqn{ c }) Parameters
#' @description Conducts simulation using the following steps:
#' \itemize{
#'   \item Sample \eqn{ c \sim N \left( \mu_c = \left( 2 n_o \right)^{ -1 }, \sigma_c = \left( 6 n_o \right)^{ -1 } \right) } where \eqn{ n_o } is the number of response options per item. Sets the mean guessability parameter at half of random guessing and minimizes negative and extremely high values.
#'   \item Cap the resulting values at 0.0 on the low end and at 0.4 at the high end.
#' }
#' @param ni Integer scalar number of items.
#' @param no Integer scalar number of response options per item or \eqn{n_o}.
#' @param quiet Logical scalar indicating whether to suppres progress messages.
#' @return A numeric vector of `ni` 3-PL item response theory \eqn{ c }-parameters.
#' @export
sim_c <- function(ni = 100, no = 4, quiet = F) {
  if (!quiet) {ptp::say("Simulate c parameters for ", ni, " items")}                                                     # update user
  mc <- 1 / no / 2                                                                                                       # mean of c parameters
  sc <- mc / 3                                                                                                           # sd of c parameters
  base::pmax(0, base::pmin(0.4, stats::rnorm(ni, mean = mc, sd = sc)))                                                   # bounded and randomly generated
}

#' @encoding UTF-8
#' @family sim_irt
#' @family pcm
#' @title Simulate Partial Credit Model (PCM) \eqn{ b }-Parameter Vectors
#' @description Simulates parameters in the following steps:
#' \enumerate{
#'   \item Sample each item's maximum item score from the interval in `lims.max.x`.
#'   \item Sample \eqn{ n_i } known values of starting \eqn{ b } as \eqn{ b \sim N \left( \mu_b, \sigma_b \right) }.
#'   \item Add any requested skewness \eqn{ \gamma_b } to \eqn{ b }-parameters.
#'   \item Sample \eqn{ b }-parameter delta-values as \eqn{ \Delta b \sim N \left( \mu_{ \Delta b }, \sigma_{ \Delta b } \right) }.
#'   \item Take the cumulative sum of deltas to ensure that ordered \eqn{ b }-parameter values generally increase for any given item.
#'   \item Create the set of \eqn{ b }-values for a given item as its starting value and the starting value plus delta values.
#' }
#' Note that this parameterization of the PCM model is based on item difficulty thresholds defined as the location at which the threshold for non-zero item score { s } is equal to the value of \eqn{ \theta } at which the characteristic curve for item score \eqn{ s } crosses the characteristic curve of the next lower item score.
#' @inheritParams sim_ab_gpcm
#' @return A list of item \eqn{ b }-parameter vectors in `$b`.
#' @export
sim_b_pcm <- function(ni = 12, mb = 0, sb = 0.7, gb = 0, D = 1.702, lims.max.x = c(2, 7), m.db = 0.5, s.db = 0.25, quiet = F) {
  if (!quiet) {ptp::say("Simulate known GPCM item parameters")}                                                          # user update
  D     <- ptp:::D_value(D)                                                                                              # validate [D] arg
  b     <- ptp::sim_b(ni = ni, mb = mb, sb = sb, gb = gb, quiet = quiet)$b                                               # simulate [a]- and starting [b]-values
  maxXs <- base::sample(lims.max.x[1]:lims.max.x[2], ni, replace = T)                                                    # sample maximum item scores
  nb    <- ptp::sum0(maxXs)                                                                                              # total number of b-parameters
  db    <- stats::rnorm(nb, mean = m.db, sd = s.db)                                                                      # simulate b-deltas for additional non-zero item score values
  bs    <- NULL                                                                                                          # initialize result
  for (i in 1:ni) {                                                                                                      # FOR each item
    maxXI  <- maxXs[i]                                                                                                   # : get its max item score
    nAdd   <- maxXI - 1                                                                                                  # : get the number of item score values to add
    bI     <- b[i]                                                                                                       # : get the starting item b-value
    deltas <- db[1:nAdd]                                                                                                 # : gather first [nAdd] b-deltas for additional item score categories
    deltas <- base::cumsum(deltas)                                                                                       # : cumulative sum of deltas so addint to starting value results in generally increasing b's
    db     <- db[-(1:nAdd)]                                                                                              # : remove those b-deltas from those remaining to be sampled
    itemBs <- base::c(bI, bI + deltas)                                                                                   # : get a vector of item b-thresholds
    itemBs <- itemBs + (bI - base::mean(itemBs))                                                                         # : ensure that the mean of the vector equals the mean of the item's starting b-value
    bs     <- base::c(bs, ptp::named_scalar_list(itemBs, "item.", i))                                                    # : store starting and remaining b-thresholds in a scalar named list
  }                                                                                                                      # END FOR
  base::list(b = bs)
}

#' @encoding UTF-8
#' @family sim_irt
#' @family gpcm
#' @title Simulate Generalized Partial Credit Model (GPCM) Item \eqn{ a }-Parameters and \eqn{ b }-Parameter Vectors
#' @description Simulates parameters in the following steps:
#' \enumerate{
#'   \item Sample each item's maximum item score from the interval in `lims.max.x`.
#'   \item Sample \eqn{ n_i } known values of \eqn{ a } and starting \eqn{ b } as \eqn{ \left( a, b \right) \sim N \left[ \left( { \mu_a } \atop { \mu_b } \right), \left( { { \sigma_a^2 } \atop { \rho_{ ab } \sigma_a \sigma_b } } ~ { { \rho_{ ab } \sigma_a \sigma_b } \atop { \sigma_b^2 } } \right) \right] }.
#'   \item Add any requested skewness \eqn{ \gamma_b } to \eqn{ b }-parameters.
#'   \item Sample \eqn{ b }-parameter delta-values as \eqn{ \Delta b \sim N \left( \mu_{ \Delta b }, \sigma_{ \Delta b } \right) }.
#'   \item Take the cumulative sum of deltas to ensure that ordered \eqn{ b }-parameter values generally increase for any given item.
#'   \item Create the set of \eqn{ b }-values for a given item as its starting value and the starting value plus delta values.
#' }
#' Note that this parameterization of the GPCM model is based on item difficulty thresholds defined as the location at which the threshold for non-zero item score { s } is equal to the value of \eqn{ \theta } at which the characteristic curve for item score \eqn{ s } crosses the characteristic curve of the next lower item score.
#' @param ni Integer scalar number of items for which to simulate parameters.
#' @param rab \eqn{ \rho_{ ab } }, or correlation between item \eqn{ a }-parameters and starting item \eqn{ b }-parameters.
#' @param mb \eqn{ \mu_b }, or mean of normal distribution from which to sample starting item \eqn{ b }-parameters.
#' @param sb \eqn{ \sigma_b }, or standard deviation of normal distribution from which to sample starting item \eqn{ b }-parameters.
#' @param gb \eqn{ \gamma_b }, or skewness to add to starting item \eqn{ b }-parameters.
#' @param ma \eqn{ \mu_a }, or mean of normal distribution from which to sample item \eqn{ a }-parameters before converting to lognormal and rescaling.
#' @param sa \eqn{ \sigma_a }, or standard deviation of normal distribution from which to sample item \eqn{ a }-parameters before converting to lognormal and rescaling.
#' @param D Numeric scalar scaling constant (default value closely approximates a normal rather GPCM).
#' @param lims.max.x Vector of two item score values bounding maximum item score values.
#' @param m.db \eqn{ \mu_{ \Delta b } }, or the mean of the normal distribution from which to sample deltas from starting item \eqn{ b }-parameters to create the complete set of item score thresholds.
#' @param s.db \eqn{ \sigma_{ \Delta b } }, or the standard deviation of the normal distribution from which to sample deltas from starting item \eqn{ b }-parameters to create the complete set of item score thresholds.
#' @return A two-element list containing item \eqn{ a }-parameters in `$a` and a list of item \eqn{ b }-parameter vectors in `$b`.
#' @export
sim_ab_gpcm <- function(ni = 12, rab = 0.85, mb = 0, sb = 0.7, gb = 0, ma = 0, sa = 0.2, D = 1.702, lims.max.x = c(2, 7), m.db = 0.5, s.db = 0.25, quiet = F) {
  if (!quiet) {ptp::say("Simulate known GPCM item parameters")}                                                          # user update
  D     <- ptp:::D_value(D)                                                                                              # validate [D] arg
  ab    <- ptp::sim_ab(ni = ni, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, quiet = quiet)                   # simulate [a]- and starting [b]-values
  a     <- ab$a                                                                                                          # extract [a]-values
  b     <- ab$b                                                                                                          # extract starting [b]-values
  maxXs <- base::sample(lims.max.x[1]:lims.max.x[2], ni, replace = T)                                                    # sample maximum item scores
  nb    <- ptp::sum0(maxXs)                                                                                              # total number of b-parameters
  db    <- stats::rnorm(nb, mean = m.db, sd = s.db)                                                                      # simulate b-deltas for additional non-zero item score values
  bs    <- NULL                                                                                                          # initialize result
  for (i in 1:ni) {                                                                                                      # FOR each item
    maxXI  <- maxXs[i]                                                                                                   # : get its max item score
    nAdd   <- maxXI - 1                                                                                                  # : get the number of item score values to add
    bI     <- b[i]                                                                                                       # : get the starting item b-value
    deltas <- db[1:nAdd]                                                                                                 # : gather first [nAdd] b-deltas for additional item score categories
    deltas <- base::cumsum(deltas)                                                                                       # : cumulative sum of deltas so addint to starting value results in generally increasing b's
    db     <- db[-(1:nAdd)]                                                                                              # : remove those b-deltas from those remaining to be sampled
    itemBs <- base::c(bI, bI + deltas)                                                                                   # : get a vector of item b-thresholds
    itemBs <- itemBs + (bI - base::mean(itemBs))                                                                         # : ensure that the mean of the vector equals the mean of the item's starting b-value
    bs     <- base::c(bs, ptp::named_scalar_list(itemBs, "item.", i))                                                    # : store starting and remaining b-thresholds in a scalar named list
  }                                                                                                                      # END FOR
  base::list(b = bs, a = a)
}

# score matrices ####

#' @encoding UTF-8
#' @name simX
#' @family sim_irt
#' @family xpl
#' @title Generate Item Score Matrices from 1PL, 2PL, or 3PL Model Parameters
#' @description Generate one or two dichotomous item score matrices \eqn{ X } from known person and item parameters
#' @param t Vector of skewnormal \eqn{ \theta }-parameters (e.g., the result of calling \code{\link{sim_t}}).
#' @param b Vector of skewnormal \eqn{ b }-parameters (e.g., the result of calling either \code{\link{sim_b}} or an element in the result of calling \code{\link{sim_ab}}).
#' @param a Optional vector of `length(b)` \eqn{ a }-parameters (e.g., an element in the result of calling \code{\link{sim_ab}}).
#' @param c Optional vector of `length(b)` \eqn{ c }-parameters (e.g., the result of calling \code{\link{sim_c}}).
#' @param D Numeric scalar scaling constant (default value closely approximates a normal ogive).
#' @param t1,t2 Numeric vectors containing \eqn{ N_{person} } known \eqn{ \theta }-parameters.
#' @param b1,b2 Numeric vectors containing \eqn{ N_{item} } known \eqn{ b }-parameters.
#' @param a1,a2 Optional numeric vectors containing \eqn{ N_{item} } known \eqn{ a }-parameters.
#' @param c1,c2 Optional numeric vectors containing \eqn{ N_{item} } known \eqn{ c }-parameters.
#' @return `sim_X` returns an \eqn{ n_p } by \eqn{ n_i } item score matrix; `sim_Xs` returns two such matrices.
simX <- function() {utils::help("simX", package = "ptp")}

#' @describeIn simX Simulates a matrix of dichotomous item scores (\eqn{ X }) based on the 1-PL or 2-PL logistic IRT model \deqn{ P \left( x_{ ij } 1 | \theta_j, a_i, b_i \right) = \left( 1 + e^{ -a_i \left( \theta_j - b_i \right) } \right)^{ -1} } where \eqn{ x_{ ij } } is the score of person \eqn{ j } on item \eqn{ i }, \eqn{ \theta_j } is the trait of person \eqn{ j }, \eqn{ a_i } is the discrimination parameter of item \eqn{ i }, and \eqn{ b_i } is the difficulty parameter of item \eqn{ i }. For the 1-PL model, \eqn{ a_i } is fixed at `1`.
#' @export
sim_X <- function(t, b, a = NULL, c = NULL, D = 1.702, quiet = F) {
  if (!quiet) {ptp::say("Simulate item score matrix")}                                                                   # update user
  D   <- ptp:::D_value(D)                                                                                                # validate arg
  ni  <- ptp::N(b)                                                                                                       # obtain the number of items
  np  <- ptp::N(t)                                                                                                       # obtain the number of persons
  iid <- ptp::p0("item.", 1:ni)                                                                                          # store item IDs
  pid <- ptp::p0("person.", 1:np)                                                                                        # store person IDs
  if (base::is.null(a)) {a <- base::rep(1, ni)}                                                                          # replace NULL [a] with vector of 1s
  if (base::is.null(c)) {c <- base::rep(0, ni)}                                                                          # replace NULL [c] with vector of 0s
  t <- base::matrix(base::rep(t, ni), ncol = ni)                                                                         # place replicates of the theta vector into each column of an [np] x [ni] matrix
  b <- base::matrix(base::rep(b, np), ncol = ni, byrow = T)                                                              # place replicates of the b vector into each row of an [np] x [ni] matrix
  a <- base::matrix(base::rep(a, np), ncol = ni, byrow = T)                                                              # place replicates of the a vector into each row of an [np] x [ni] matrix
  c <- base::matrix(base::rep(c, np), ncol = ni, byrow = T)                                                              # place replicates of the c vector into each row of an [np] x [ni] matrix
  z <- D * a * (t - b)                                                                                                   # calculate the exponent of the 2PL IRT model for each combination of person and item
  p <- c + (1 - c) / (1 + base::exp(-z))                                                                                 # calculate correct score probabilities
  r <- base::matrix(stats::runif(np * ni), nrow = np)                                                                    # generate an [np] by ni [matrix] of [0, 1] uniformly distributed random variate
  X <- (r <= p) / 1                                                                                                      # generate each item score as 1 if a uniform random value is less than its corresponding probability of correct response, 0 otherwise
  base::rownames(X) <- pid                                                                                               # apply the person IDs
  base::colnames(X) <- iid                                                                                               # apply the item IDs
  X
}

#' @describeIn simX Simulates two matrices of dichotomous item scores, each from their own known IRT parameter values.
#' @export
sim_Xs <- function(t1, t2, b1, b2, a1 = NULL, a2 = NULL, c1 = NULL, c2 = NULL, D = 1.702, quiet = T) {
  X1 <- ptp::sim_X(t1, b1, a = a1, c = c1, D = D, quiet = quiet)                                                         # simulate first item score matrix
  X2 <- ptp::sim_X(t2, b2, a = a2, c = c2, D = D, quiet = quiet)                                                         # simulate second item score matrix
  base::list(X1 = X1, X2 = X2)
}

#' @encoding UTF-8
#' @family sim_irt
#' @family pcm
#' @title Simulate an Item Score Matrix from Partial Credit Model (PCM) Person and Item Parameters
#' @description Simulates an item score matrix \eqn{ X } for \eqn{ n_p } persons/test takers and \eqn{ n_i } constructed response (CR) items using the following steps:
#' \enumerate{
#'   \item Calculate the probability of each test taker \eqn{ j } scoring in the zero category of each item \eqn{ i } as \eqn{ P_{ i0j } = 1 / \left( 1 + \sum_{ r = 1 }^{ m_i } e^{ \sum_{ k = 1 }^{ r } a_i \left( \theta_j - b_{ ik } \right) } \right) }.
#'   \item Calculate the probability of each test taker \eqn{ j } scoring in each non-zero category \eqn{ s } of each item \eqn{ i } as \eqn{ P_{ isj } \left( \theta_{ j } \right) = e^{ \sum_{ k = 1 }^{ s } \left( \theta - b_{ ik } \right) } / \left[ 1 + \sum_{ r = 1 }^{ m_i } e^{ \sum_{ k = 1 }^{ r } \left( \theta_{ j } - b_{ ik } \right) } \right] }.
#'   \item Calculate the cumulative probability of scoring at or below each item score category as \eqn{ P( x_{ isj } \leq K ) = \sum_{ k = 0 }^{ s } P_{ isj } }.
#'   \item Sample \eqn{ n_p } uniform random numbers in the interval \eqn{ \left[ 0, 1 \right] }.
#'   \item Assign all item scores to the zero category.
#'   \item For each person and item combination where the corresponding uniform random number is greater than the probability of scoring in the zero category, assign the item score as 1 + the greatest item score where the uniform random score is greater than the probability of scoring lower than the next lowest item score.
#' }
#' Note that this parameterization of the PCM model is based on item difficulty thresholds defined as the location at which the threshold for non-zero item score { s } is equal to the value of \eqn{ \theta } at which the characteristic curve for item score \eqn{ s } crosses the characteristic curve of the next lower item score.
#' @inheritParams sim_2pl
#' @param b List of \eqn{ n_i } numeric vectors of item-specific on-zero item score score thresholds (item \eqn{ b }s), where the vector for item \eqn{ i } contains \eqn{ m_i - 1 } thresholds where \eqn{ m_i } is the number of score categories (accounting for the zero category).
#' @return An \eqn{ n_p } by \eqn{ n_i } matrix of item scores.
#' @export
sim_X_pcm <- function(t, b, D = 1.702, quiet = F) {
  if (!quiet) {ptp::say("Calculate GPCM score probabilities")}                                                           # user update
  D  <- ptp:::D_value(D)                                                                                                 # validate [D] arg
  np <- ptp::N(t)                                                                                                        # number of persons
  ni <- ptp::N(b)                                                                                                        # number of items
  X  <- base::matrix(0, nrow = np, ncol = ni)                                                                            # initialize item score matrix
  for (i in 1:ni) {                                                                                                      # FOR each item
    B    <- b[[i]]                                                                                                       # : get its vector of non-zero item score threshold parameters
    maxS <- ptp::N(B)                                                                                                    # : get its maximum possible item score
    P    <- ptp::pcm_probs(t, B, D = D)                                                                                  # : calculate matrix of item score probabilities
    cumP <- P                                                                                                            # : initialize cumulative probability matrix
    for (s in 2:maxS) {cumP[ , s] <- ptp::rsums0(P[ , 1:s])}                                                             # : FOR each score category greater than 0: cumulate probabilities at or below
    p    <- stats::runif(np)                                                                                             # : generate vector of [np] from the uniform distribution in the interval [0, 1]
    S    <- base::rep(0, np)                                                                                             # : initialize an item score vector
    for (s in 1:maxS) {                                                                                                  # : FOR each item score value below the max item score value, assign the current item score value if the random uniform value is greater than the probability of scoring at least the next lower item score value
      j    <- p > cumP[ , s]                                                                                             # : : get cumulative probs of scoring lower than current item score value
      S[j] <- s                                                                                                          # : : store the item score for persons whose item-score cum prob is less than the random uniform prob
    }                                                                                                                    # : END FOR
    X[ , i] <- S                                                                                                         # : store the item score vector in the corresponding column of the item score matrix
  }                                                                                                                      # END FOR
  X
}

#' @encoding UTF-8
#' @family sim_irt
#' @family pcm
#' @title Simulate a Reference CR Item Score Matrix and a New Item Score Matrix with Some Scoring Changes
#' @inheritParams sim_2pl
#' @param b.ref List of \eqn{ n_i } numeric vectors of item-specific non-zero item score score thresholds (item \eqn{ b }s), where the vector for item \eqn{ i } contains \eqn{ m_i - 1 } thresholds where \eqn{ m_i } is the number of score categories (accounting for the zero category).
#' @param b.new List of \eqn{ n_i } numeric vectors of item-specific non-zero item score score thresholds (item \eqn{ b }s), where the vector for item \eqn{ i } contains \eqn{ m_i - 1 } thresholds where \eqn{ m_i } is the number of score categories (accounting for the zero category).
#' @param max.dp The maximum absolute value of the probability delta for generating scores from the reference and new scoring approaches.
#' @return An \eqn{ n_p } by \eqn{ n_i } matrix of item scores.
#' @export
sim_X_score_change_pcm <- function(t, b.ref, b.new, D = 1.702, max.dp = 0.05, quiet = F) {
  if (!quiet) {ptp::say("Calculate GPCM score probabilities")}                                                           # user update
  D    <- ptp:::D_value(D)                                                                                               # validate [D] arg
  np   <- ptp::N(t)                                                                                                      # number of persons
  ni   <- ptp::N(b.ref)                                                                                                  # number of items
  refX <- newX <- base::matrix(0, nrow = np, ncol = ni)                                                                  # initialize item score matrix
  for (i in 1:ni) {                                                                                                      # FOR each item
    bRef    <- b.ref[[i]]                                                                                                # : get its vector of non-zero item score threshold parameters
    bNew    <- b.new[[i]]                                                                                                # : get its vector of non-zero item score threshold parameters
    sMaxRef <- ptp::N(bRef)                                                                                              # : get its maximum possible item score
    sMaxNew <- ptp::N(bNew)                                                                                              # : get its maximum possible item score
    pRef    <- ptp::pcm_probs(t, bRef, D = D)                                                                            # : calculate matrix of item score probabilities
    pNew    <- ptp::pcm_probs(t, bRef, D = D)                                                                            # : calculate matrix of item score probabilities
    pCumRef <- pRef                                                                                                      # : initialize cumulative probability matrix
    pCumNew <- pNew                                                                                                      # : initialize cumulative probability matrix
    for (s in 2:sMaxRef) {pCumRef[ , s] <- ptp::rsums0(pCumRef[ , 1:s])}                                                 # : FOR each item score category greater than 0: accumulate probabilities at or below
    for (s in 2:sMaxNew) {pCumNew[ , s] <- ptp::rsums0(pCumNew[ , 1:s])}                                                 # : FOR each item score category greater than 0: accumulate probabilities at or below
    pRef <- stats::runif(np)                                                                                             # : generate vector of [np] from the uniform distribution in the interval [0, 1]
    pNew <- base::pmax(0, base::pmin(1, pRef + 2 * max.dp * stats::runif(np) - max.dp))                                  # : add random deviates to the probabilities
    sRef <- base::rep(0, np)                                                                                             # : initialize an item score vector
    sNew <- base::rep(0, np)                                                                                             # : initialize an item score vector
    for (s in 1:sMaxRef) {sRef[pRef > pCumRef[ , s]] <- s}                                                               # : FOR each possible item score category store the highest category whose cum prob is less than random prob
    for (s in 1:sMaxNew) {sNew[pNew > pCumNew[ , s]] <- s}                                                               # :   ... same for new form
    refX[ , i] <- sRef                                                                                                   # : store the item score vector in the corresponding column of the item score matrix
    newX[ , i] <- sNew                                                                                                   # : store the item score vector in the corresponding column of the item score matrix
  }                                                                                                                      # END FOR
  base::list(X.ref = refX, X.new = newX)
}

#' @encoding UTF-8
#' @family sim_irt
#' @family gpcm
#' @title Simulate an Item Score Matrix from Known Generalized Partial Credit Model (GPCM) Person and Item Parameters
#' @description Simulates an item score matrix \eqn{ X } for \eqn{ n_p } persons/test takers and \eqn{ n_i } constructed response (CR) items using the following steps:
#' \enumerate{
#'   \item Calculate the probability of each test taker \eqn{ j } scoring in the zero category of each item \eqn{ i } as \eqn{ P_{ i0j } = 1 / \left( 1 + \sum_{ r = 1 }^{ m_i } e^{ \sum_{ k = 1 }^{ r } a_i \left( \theta_j - b_{ ik } \right) } \right) }.
#'   \item Calculate the probability of each test taker \eqn{ j } scoring in each non-zero category \eqn{ s } of each item \eqn{ i } as \eqn{ P_{ isj } \left( \theta_{ j } \right) = e^{ \sum_{ k = 1 }^{ s } a_{ i } \left( \theta - b_{ ik } \right) } / \left[ 1 + \sum_{ r = 1 }^{ m_i } e^{ \sum_{ k = 1 }^{ r } a_{ i } \left( \theta_{ j } - b_{ ik } \right) } \right] }.
#'   \item Calculate the cumulative probability of scoring at or below each item score category as \eqn{ P( x_{ isj } \leq K ) = \sum_{ k = 0 }^{ s } P_{ isj } }.
#'   \item Sample \eqn{ n_p } uniform random numbers in the interval \eqn{ \left[ 0, 1 \right] }.
#'   \item Assign all item scores to the zero category.
#'   \item For each person and item combination where the corresponding uniform random number is greater than the probability of scoring in the zero category, assign the item score as 1 + the greatest item score where the uniform random score is greater than the probability of scoring lower than the next lowest item score.
#' }
#' Note that this parameterization of the GPCM model is based on item difficulty thresholds defined as the location at which the threshold for non-zero item score { s } is equal to the value of \eqn{ \theta } at which the characteristic curve for item score \eqn{ s } crosses the characteristic curve of the next lower item score.
#' @inheritParams sim_2pl
#' @param b List of \eqn{ n_i } numeric vectors of item-specific on-zero item score score thresholds (item \eqn{ b }s), where the vector for item \eqn{ i } contains \eqn{ m_i - 1 } thresholds where \eqn{ m_i } is the number of score categories (accounting for the zero category).
#' @return An \eqn{ n_p } by \eqn{ n_i } matrix of item scores.
#' @export
sim_X_gpcm <- function(t, b, a, D = 1.702, quiet = F) {
  if (!quiet) {ptp::say("Calculate GPCM score probabilities")}                                                           # user update
  D  <- ptp:::D_value(D)                                                                                                 # validate [D] arg
  np <- ptp::N(t)                                                                                                        # number of persons
  ni <- ptp::N(a)                                                                                                        # number of items
  X  <- base::matrix(0, nrow = np, ncol = ni)                                                                            # initialize item score matrix
  for (i in 1:ni) {                                                                                                      # FOR each item
    B    <- b[[i]]                                                                                                       # : get its vector of non-zero item score threshold parameters
    A    <- a[i]                                                                                                         # : get its item discrimination parameter
    maxS <- ptp::N(B)                                                                                                    # : get its maximum possible item score
    P    <- ptp::gpcm_probs(t, B, A, D = D)                                                                              # : calculate matrix of item score probabilities
    cumP <- P                                                                                                            # : initialize cumulative probability matrix
    for (s in 2:maxS) {cumP[ , s] <- ptp::rsums0(P[ , 1:s])}                                                             # : FOR each score category greater than 0: cumulate probabilities at or below
    p       <- stats::runif(np)                                                                                          # : generate vector of [np] from the uniform distribution in the interval [0, 1]
    S       <- base::rep(0, np)                                                                                          # : initialize an item score vector
    for (s in 1:maxS) {                                                                                                  # : FOR each item score value below the max item score value, assign the current item score value if the random uniform value is greater than the probability of scoring at least the next lower item score value
      j    <- p > cumP[ , s]                                                                                             # : : get cumulative probs of scoring lower than current item score value
      S[j] <- s                                                                                                          # : : store the item score for persons whose item-score cum prob is less than the random uniform prob
    }                                                                                                                    # : END FOR
    X[ , i] <- S                                                                                                         # : store the item score vector in the corresponding column of the item score matrix
  }                                                                                                                      # END FOR
  X
}

#' @encoding UTF-8
#' @family sim_irt
#' @family pcm
#' @title Simulate a Reference CR Item Score Matrix and a New Item Score Matrix with Some Scoring Changes
#' @inheritParams sim_2pl
#' @param b.ref List of \eqn{ n_i } reference numeric vectors of item-specific non-zero item score score thresholds (item \eqn{ b }s), where the vector for item \eqn{ i } contains \eqn{ m_i - 1 } thresholds where \eqn{ m_i } is the number of score categories (accounting for the zero category).
#' @param b.new List of \eqn{ n_i } new numeric vectors of item-specific non-zero item score score thresholds (item \eqn{ b }s), where the vector for item \eqn{ i } contains \eqn{ m_i - 1 } thresholds where \eqn{ m_i } is the number of score categories (accounting for the zero category).
#' @param a.ref Numeric vector of \eqn{ n_i } reference item discrimination parameters.
#' @param a.ref Numeric vector of \eqn{ n_i } new item discrimination parameters.
#' @param max.dp The maximum absolute value of the probability delta for generating scores from the reference and new scoring approaches.
#' @return A list with two \eqn{ n_i } by \eqn{ n_p } item score matrices
#' @export
sim_X_score_change_gpcm <- function(t, b.ref, b.new, a.ref, a.new, D = 1.702, max.dp = 0.05, quiet = F) {
  if (!quiet) {ptp::say("Calculate GPCM score probabilities")}                                                           # user update
  D    <- ptp:::D_value(D)                                                                                               # validate [D] arg
  np   <- ptp::N(t)                                                                                                      # number of persons
  ni   <- ptp::N(b.ref)                                                                                                  # number of items
  refX <- newX <- base::matrix(0, nrow = np, ncol = ni)                                                                  # initialize item score matrix
  for (i in 1:ni) {                                                                                                      # FOR each item
    bRef    <- b.ref[[i]]                                                                                                # : get its vector of non-zero item score threshold parameters
    bNew    <- b.new[[i]]                                                                                                # : get its vector of non-zero item score threshold parameters
    sMaxRef <- ptp::N(bRef)                                                                                              # : get its maximum possible item score
    sMaxNew <- ptp::N(bNew)                                                                                              # : get its maximum possible item score
    pRef    <- ptp::gpcm_probs(t, bRef, a.ref[i], D = D)                                                                 # : calculate matrix of item score probabilities
    pNew    <- ptp::gpcm_probs(t, bNew, a.new[i], D = D)                                                                 # : calculate matrix of item score probabilities
    pCumRef <- pRef                                                                                                      # : initialize cumulative probability matrix
    pCumNew <- pNew                                                                                                      # : initialize cumulative probability matrix
    for (s in 2:sMaxRef) {pCumRef[ , s] <- ptp::rsums0(pCumRef[ , 1:s])}                                                 # : FOR each item score category greater than 0: accumulate probabilities at or below
    for (s in 2:sMaxNew) {pCumNew[ , s] <- ptp::rsums0(pCumNew[ , 1:s])}                                                 # : FOR each item score category greater than 0: accumulate probabilities at or below
    pRef <- stats::runif(np)                                                                                             # : generate vector of [np] from the uniform distribution in the interval [0, 1]
    pNew <- base::pmax(0, base::pmin(1, pRef + 2 * max.dp * stats::runif(np) - max.dp))                                  # : add random deviates to the probabilities
    sRef <- base::rep(0, np)                                                                                             # : initialize an item score vector
    sNew <- base::rep(0, np)                                                                                             # : initialize an item score vector
    for (s in 1:sMaxRef) {sRef[pRef > pCumRef[ , s]] <- s}                                                               # : FOR each possible item score category store the highest category whose cum prob is less than random prob
    for (s in 1:sMaxNew) {sNew[pNew > pCumNew[ , s]] <- s}                                                               # :   ... same for new form
    refX[ , i] <- sRef                                                                                                   # : store the item score vector in the corresponding column of the item score matrix
    newX[ , i] <- sNew                                                                                                   # : store the item score vector in the corresponding column of the item score matrix
  }                                                                                                                      # END FOR
  base::list(X.ref = refX, X.new = newX)
}

# total raw scores ####

#' @encoding UTF-8
#' @family sim_irt
#' @family xpl
#' @title Calculate Total Raw Scores from Dichotomous Item Score Matrices Generated from Known Person and Item Parameters of a 1-PL or 2-PL IRT Model
#' @description Simulate one or two item score matrices to calculate total raw scores.
#' @inheritParams simX
#' @param ni Integer scalar number of items for which to simulate known \eqn{ b } parameters.
#' @param np Integer scalar number of persons for which to simulate known \eqn{ \theta } parameters.
#' @param rt Numeric scalar \eqn{ \rho_{ \theta_1 \theta_2 } }.
#' @param ra Numeric scalar \eqn{ \rho_{ a_1 a_2 } }.
#' @param rb Numeric scalar \eqn{ \rho_{ b_1 b_2 } }.
#' @param rab Numeric scalar \eqn{ \rho_{ a_{ . } b_{ . } } }.
#' @param mt Two-element numeric vector \eqn{ \mu_{ \theta } }.
#' @param st Two-element numeric vector \eqn{ \sigma_{ \theta } }.
#' @param gt Two-element numeric vector \eqn{ \gamma_{ \theta } }.
#' @param mb Two-element numeric vector \eqn{ \mu_b }.
#' @param sb Two-element numeric vector \eqn{ \sigma_b }.
#' @param gb Two-element numeric vector \eqn{ \gamma_b }.
#' @param D Numeric scalar scaling constant (default value closely approximates a normal ogive).
#' @param quiet Logical scalar indicating whether to suppress user update messages.
#' @return **`sim_x`** returns a `length(t)` vector of non-negative integer total raw scores.
#' **`sim_xs`** returns a two-element list of the structure
#' ```
#'   $ x1  A vector of [np] total raw scores
#'   $ x2  A vector of [np] total raw scores
#' ```
sim_x_vals <- function() {utils::help("sim_x_vals", package = "ptp")}

#' @describeIn sim_x_vals Simulates a single dichotomous item score matrix using the following steps:
#' \enumerate{
#'   \item Simulate a matrix of dichotomous item scores (\eqn{ X }) based on the 1-PL or 2-PL logistic IRT model \deqn{ P \left( x_{ ij } 1 | \theta_j, a_i, b_i \right) = \left( 1 + e^{ -a_i \left( \theta_j - b_i \right) } \right)^{ -1} } where \eqn{ x_{ ij } } is the score of person \eqn{ j } on item \eqn{ i }, \eqn{ \theta_j } is the trait of person \eqn{ j }, \eqn{ a_i } is the discrimination parameter of item \eqn{ i }, and \eqn{ b_i } is the difficulty parameter of item \eqn{ i }. For the 1-PL model, \eqn{ a_i } is fixed at `1`.
#'   \item Calculates total raw scores (\eqn{ x }) from the item score matrix (\eqn{ X }) and returns those total raw scores.
#' }
#' @export
sim_x <- function(t, b, a = NULL, c = NULL, D = 1.702, quiet = F) {
  if (!quiet) {ptp::say("Calculate total raw scores from item score matrix")}                                            # user update
  D <- ptp:::D_value(D)                                                                                                  # validate param
  X <- ptp::sim_X(t, b, a = a, c = c, D = D, quiet = quiet)                                                              # simulate a matrix of item scores
  ptp::rsums0(X)                                                                                                         # calculate total raw score vector
}

#' @describeIn sim_x_vals Simulates two dichotomous item score matrices, each from a set of known IRT parameters using the following steps:
#' \enumerate{
#'   \item Simulate correlated vectors of `ni` known item difficulty parameters (\eqn{ b_1 } and \eqn{ b_2 }) with correlation \eqn{ \rho_{ b_{ 1 } b_{ 2 } } }, mean vector \eqn{ \mu_b }, standard deviation vector \eqn{ \sigma_b }, and skewness vector \eqn{ \gamma_b }.
#'   \item Simulate correlated vectors of `np` known person trait parameters (\eqn{ \theta_{1} and \theta{ 2 }}) with correlation \eqn{ \rho_{ \theta_{ 1 } \theta_{ 2 } } }, mean vector \eqn{ \mu_{ \theta } }, standard deviation vector \eqn{ \sigma_{ \theta } }, and skewness vector \eqn{ \gamma_{ \theta } }.
#'   \item Simulate \eqn{ n_p } by \eqn{ n_i } matrices of item scores (\eqn{ X_1 } simulated from \eqn{ b_1 } and \eqn{ \theta_1 } using a 1-PL IRT model; \eqn{ X_2 } simulated from \eqn{ b_2 } and \eqn{ \theta_2 } using a 1-PL IRT model.)
#'   \item Calculates total raw scores \eqn{ x_1 } and \eqn{ x_2 } as row sums of \eqn{ X_1 } and \eqn{ X_2 }, respectively.
#' }
#' @export
sim_xs <- function(ni = 50, np = 10000, rt = 1, ra = 1, rb = 1, rab = 0.85, mt = c(0, 0), st = c(1, 1), gt = c(0, 0), mb = c(0, 0), sb = c(1, 1), gb = c(0, 0), ma = c(0, 0), sa = c(0.2, 0.2), D = 1.702, quiet = F) {
  if (!quiet) {ptp::say("Simulate total raw scores for two forms")}                                                      # user update
  D  <- ptp:::D_value(D)                                                                                                 # validate param
  t  <- ptp::sim_ts(np = np, rt = rt, mt = mt, st = st, gt = gt, quiet = quiet)                                          # simulate a singe vector of thetas
  ab <- ptp::sim_abs(ni = ni, ra = ra, rb = rb, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, quiet = quiet)   # simulate matrix with two columns for p-params and two for a-params
  X  <- ptp::sim_Xs(t$t1, t$t2, ab$b1, ab$b2, a1 = ab$a1, a2 = ab$a2, D = D, quiet = T)                                  # simulate a list with two item score matrices
  base::list(x1 = ptp::rsums0(X$X1), x2 = ptp::rsums0(X$X2))                                                             # convert to two vectors of total raw score
}

# Full models ####

#' @encoding UTF-8
#' @family sim_irt
#' @family xpl
#' @title Generate Data for a Test Based on a 1-Parameter Logistic Item Response Theory (1PL IRT) Model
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
#' @param D Numeric scalar scaling constant (default value closely approximates a normal ogive).
#' @param quiet Logical scalar indicating whether to suppress user update messages.
#' @return A list with the following elements:
#' ```
#'   $ t             Sorted numeric vector of [np] known [theta] values
#'   $ b             Sorted numeric vector of [ni] known [b] values
#'   $ D             Value of the argument [D]
#'   $ X             Integer vector of [np] x [ni] dichotomous item scores
#'   $ x             Integer vector of [np] total raw scores
#'   $ t0            Sorted values of [t] before adding any skewness (†)
#'   $ b0            Sorted values of [b] before adding any skewness (*)
#'   $ sim.settings  A named list containing the numeric arguments to this function)
#' ```
#' (†) Kept alongside associated sorted values of \eqn{ t }.
#' (*) Kept alongside associated sorted values of \eqn{ b }.
#' @export
sim_1pl <- function(np = 100000, ni = 100, mt = 0, st = 1, gt = 0, mb = 0, sb = 0.7, gb = 0, D = 1.702, quiet = F) {
  if (!quiet) {ptp::say("Simulate test data for a 1-PL IRT model")}                                                      # update user
  D <- ptp:::D_value(D)                                                                                                  # validate param
  t <- ptp::sim_t(np = np, mt = 0, st = 1, gt = 0, quiet = quiet)                                                        # simulate known thetas
  b <- ptp::sim_b(ni = ni, mb = 0, sb = 1, gb = 0, quiet = quiet)                                                        # simulate known bs
  X <- ptp::sim_X(t$t, b$b, D = D, quiet = quiet)                                                                        # simulate observed score matrix
  x <- ptp::rsums0(X)                                                                                                    # calculate observed total raw score vector
  base::list(t = t$t, b = b$b, D = D, X = X, x = x, t0 = t$t0, b0 = b$b0, sim.settings = base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D))
}

#' @encoding UTF-8
#' @family sim_irt
#' @family xpl
#' @title Generate Data for a 2-Parameter Logistic Item Response Theory (2PL IRT) Model
#' @description Simulates 2-parameter logistic IRT data following these steps:
#' \enumerate{
#'   \item Generate a sorted vector of \eqn{ n_p } known person \eqn{ \theta }-parameters.
#'   \item Generate a sorted matrix of \eqn{ n_i } correlated known item \eqn{ b }-parameters and \eqn{ a }-parameters, sorted on \eqn{ b }.
#'   \item Generate an \eqn{ n_p } x \eqn{ n_i } matrix of observed dichotomous item scores.
#'   \item Calculate a vector of \eqn{ n_p } total raw scores as the row sums of the item score matrix.
#' }
#' @inheritParams sim_1pl
#' @param ma,sa Numeric scalar mean and standard deviation of the normal distribution from which to draw known values of \eqn{ a } (before conversion to lognormal and rescaling to the interval \eqn{ \left[ 0.7, 1.9 \right] }).
#' @param rab Numeric scalar correlation among \eqn{ a }- and \eqn{ b }-parameters before conversion from normal to lognormal and skewnormal, respectively.
#' @return A list with the following elements:
#' ```
#'   $ t             Sorted numeric vector of [np] known [theta] values
#'   $ a             Sorted* numeric vector of [ni] known [a] values
#'   $ b             Sorted numeric vector of [ni] known [b] values
#'   $ D             Value of the argument [D]
#'   $ X             Integer vector of [np] x [ni] dichotomous item scores
#'   $ x             Integer vector of [np] total raw scores
#'   $ t0            Sorted† numeric vector of [np] known [theta] values before adding any skewness
#'   $ b0            Sorted* numeric vector of [ni] known [b] values before adding any skewness
#'   $ a0            Sorted* numeric vector of [ni] known [a] values before conversion to lognormal and rescaling
#'   $ sim.settings  A named list containing the numeric arguments to this function
#' ```
#' † Kept alongside associated sorted values of \eqn{ t }.
#' * Kept alongside associated sorted values of \eqn{ b }.
#'
#' `sim_2pl_from_pars` omits the last three elements of the list described above.
#' @export
sim_2pl <- function(np = 100000, ni = 100, mt = 0, st = 1, gt = 0, rab = 0.85, mb = 0, sb = 0.7, gb = 0, ma = 0, sa = 0.2, D = 1.702, quiet = F) {
  if (!quiet) {ptp::say("Simulate test data for a 2-PL IRT model")}                                                      # update user
  D <- ptp:::D_value(D)                                                                                                  # validate param
  t <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)                                                     # simulate known thetas, if not supplied
  B <- ptp::sim_ab(ni = ni, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, quiet = T)                           # simulate known a and b parameters
  X <- ptp::sim_X(t$t, B$b, a = B$a, D = D, quiet = quiet)                                                               # simulate observed score matrix
  x <- ptp::rsums0(X)                                                                                                    # calculate observed total raw score vector
  base::list(t = t$t, b = B$b, a = B$a, D = D, X = X, x = x, t0 = t$t0, a0 = B$a0, b0 = B$b0, sim.settings = base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, D = D))
}

#' @encoding UTF-8
#' @family sim_irt
#' @family xpl
#' @title Generate Data for a 2-Parameter Logistic Item Response Theory (2PL IRT) Model
#' @description Simulates all data for a 1-parameter logistic IRT-based test using following these steps:
#' \enumerate{
#'   \item Generate a sorted vector of \eqn{ n_p } known person \eqn{ \theta }-parameters.
#'   \item Generate a sorted matrix of \eqn{ n_i } correlated known item \eqn{ b }-parameters and \eqn{ a }-parameters, sorted on \eqn{ b }.
#'   \item Generate a vector of \eqn{ n_i } known item \eqn{ c } parameters.
#'   \item Generate an \eqn{ n_p } x \eqn{ n_i } matrix of observed dichotomous item scores from the known parameters.
#'   \item Calculate a vector of \eqn{ n_p } total raw scores as the row sums of the item score matrix.
#' }
#' @inheritParams sim_2pl
#' @param no Number of response options per item.
#' @return A list with the following elements:
#' ```
#'   $ t             Sorted numeric vector of [np] known [theta] values
#'   $ b             Sorted numeric vector of [ni] known [b] values
#'   $ a             Sorted(*) numeric vector of [ni] known [a] values
#'   $ c             Sorted(*) numeric vector of [ni] known [c] values
#'   $ X             Integer vector of [np] x [ni] dichotomous item scores
#'   $ x             Integer vector of [np] total raw scores
#'   $ t0            Sorted(†) numeric vector of [np] known [theta] values before adding any skewness
#'   $ b0            Sorted(*) numeric vector of [ni] known [b] values before adding any skewness
#'   $ a0            Sorted(*) numeric vector of [ni] known [a] values before conversion to lognormal and rescaling
#'   $ sim.settings  A named list containing the numeric arguments to this function
#' ```
#' (†) Kept alongside associated sorted values of `t`.
#' \cr (*) Kept alongside associated sorted values of `b`.
#' @export
sim_3pl <- function(np = 100000, ni = 100, mt = 0, st = 1, gt = 0, rab = 0.85, mb = 0, sb = 0.7, gb = 0, ma = 0, sa = 0.2, no = 4, D = 1.702, quiet = F) {
  if (!quiet) {ptp::say("Simulate test data for a 3-PL IRT model")}                                                      # update user
  D <- ptp:::D_value(D)                                                                                                  # validate param
  t <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)                                                     # simulate known thetas, if not supplied
  c <- ptp::sim_c(ni = ni, no = no                  , quiet = quiet)                                                     # simulate known c's, if not supplied
  B <- ptp::sim_ab(ni = ni, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, quiet = quiet)                       # simulate known a and b parameters
  X <- ptp::sim_X(t$t, B$b, a = B$a, c = c, D = D, quiet = quiet)                                                        # simulate observed score matrix
  x <- ptp::rsums0(X)                                                                                                    # calculate observed total raw score vector
  base::list(t = t$t, a = B$a, b = B$b, c = c, D = D, X = X, x = x, t0 = t$t0, a0 = B$a0, b0 = B$b0, D = D, sim.settings = base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, no - no, D = D))
}

#' @encoding UTF-8
#' @family sim_irt
#' @family pcm
#' @title Simulate Data for a Partial Credit Model (PCM) Test Based Solely on Constructed Response Items
#' @description Simulates test data for a constructed response test from known PCM person and item parameters.
#' \cr\cr Note that this parameterization of the PCM model is based on item difficulty thresholds defined as the location at which the threshold for non-zero item score { s } is equal to the value of \eqn{ \theta } at which the characteristic curve for item score \eqn{ s } crosses the characteristic curve of the next lower item score.
#' @inheritParams sim_t
#' @inheritParams sim_b_pcm
#' @return `sim_pcm()` returns a list with the following structure:
#' ```
#'   $ t             A vector of [np] theta parameters.
#'   $ b             A list of [ni] vectors of PCM item [b] parameters.
#'   $ X             An [np] by [ni] matrix of item scores.
#'   $ x             A vector of [np] total raw scores
#'   $ sim.settings  A named list containing all numeric arguments to this function.
#' ```
#' `sim_pcm_from_pars()` returns a list with the following structure:
#' ```
#'   $ t  A vector of [np] theta parameters.
#'   $ b  A list of [ni] vectors of PCM item [b] parameters.
#'   $ X  An [np] by [ni] matrix of item scores.
#'   $ x  A vector of [np] total raw scores
#' ```
sim_pcms <- function() {utils::help("sim_gpcms", package = "ptp")}

#' @describeIn sim_pcms Simulates PCM data using these steps:
#' \enumerate{
#'   \item Generates \eqn{ n_p } known person parameters by calling \code{\link{sim_t}}.
#'   \item Generates \eqn{ n_i } known \eqn{ b }-parameters vectors by calling \code{\link{sim_b_pcm}}.
#'   \item Generates an \eqn{ n_p } by \eqn{ n_i } item score matrix \eqn{ X } from the known parameters by calling \code{\link{sim_X_pcm}}.
#'   \item Calculates \eqn{ n_p } total raw scores as the row sums of \eqn{ X }.
#'   \item Stores the results along with a list of settings containing arguments of this function.
#' }
#' @export
sim_pcm <- function(np = 10000, ni = 12, mt = 0, st = 1, gt = 0, mb = 0, sb = 0.7, gb = 0, D = 1.702, lims.max.x = c(2, 7), m.db = 0.3, s.db = 0.15, test = NULL, quiet = F) {
  if (!quiet) {ptp::say("Simulate PCM Person and Item Parameters, Item Score Matrix, and Total Raw Score Vector")}       # user update
  t <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)$t                                                   # generate thetas
  B <- ptp::sim_b_pcm(ni = ni, mb = mb, sb = sb, gb = gb, D = D,                                                         # generate b parameters
                      lims.max.x = lims.max.x, m.db = m.db, s.db = s.db, quiet = quiet)                                  #   ...
  X <- ptp::sim_X_pcm(t, B$b, D = D, quiet = quiet)                                                                      # generate item score matrix
  x <- ptp::rsums0(X)                                                                                                    # calculate total raw score vector
  base::list(t = t, b = B$b, D = D, X = X, x = x, sim.settings = base::list(np = np, ni = ni, mt = mt, gt = gt, mb = mb, sb = sb, gb = gb, lims.max.x = lims.max.x, m.db = m.db, s.db = s.db))
}

#' @encoding UTF-8
#' @family sim_irt
#' @family gpcm
#' @title Simulate Data for a Generalized Partial Credit Model (GPCM) Test Based Solely on Constructed Response Items
#' \cr\cr Note that this parameterization of the GPCM model is based on item difficulty thresholds defined as the location at which the threshold for non-zero item score { s } is equal to the value of \eqn{ \theta } at which the characteristic curve for item score \eqn{ s } crosses the characteristic curve of the next lower item score.
#' @description Simulates test data for a constructed response test from known GPCM person and item parameters.
#' @inheritParams sim_t
#' @inheritParams sim_ab_gpcm
#' @return `sim_gpcm()` returns a list with the following structure:
#' ```
#'   $ t             A vector of [np] theta parameters.
#'   $ b             A list of [ni] vectors of GPCMM item [b] parameters.
#'   $ a             A numeric scalar item [a] parameter
#'   $ X             An [np] by [ni] matrix of item scores.
#'   $ x             A vector of [np] total raw scores
#'   $ sim.settings  A named list containing numeric arguments of this function
#' ```
#' `sim_gpcm_from_pars()` returns a list with the following structure:
#' ```
#'   $ t  A vector of [np] theta parameters.
#'   $ b  A list of [ni] vectors of GPCMM item [b] parameters.
#'   $ a  A numeric scalar item [a] parameter
#'   $ X  An [np] by [ni] matrix of item scores.
#'   $ x  A vector of [np] total raw scores
#' ```
sim_gpcms <- function() {utils::help("sim_gpcms", package = "ptp")}

#' @describeIn sim_gpcms Simulates GPCM data using these steps:
#' \enumerate{
#'   \item Generates \eqn{ n_p } known person parameters by calling \code{\link{sim_t}}.
#'   \item Generates \eqn{ n_i } known \eqn{ b }-parameters vectors and known \eqn{ a }-parameters by calling \code{\link{sim_ab_gpcm}}.
#'   \item Generates an \eqn{ n_p } by \eqn{ n_i } item score matrix \eqn{ X } from the known parameters by calling \code{\link{sim_X_gpcm}}.
#'   \item Calculates \eqn{ n_p } total raw scores as the row sums of \eqn{ X }.
#'   \item Stores the results along with a list of settings containing arguments of this function.
#' }
#' @export
sim_gpcm <- function(np = 10000, ni = 12, mt = 0, st = 1, gt = 0, rab = 0.85, mb = 0, sb = 0.7, gb = 0, ma = 0, sa = 0.2, D = 1.702, lims.max.x = c(2, 7), m.db = 0.3, s.db = 0.15, quiet = F) {
  if (!quiet) {ptp::say("Simulate GPCM Person and Item Parameters, Item Score Matrix, and Total Raw Score Vector")}      # user update
  t <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)$t                                                   # generate thetas
  B <- ptp::sim_ab_gpcm(ni = ni, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, D = D,                          # generate b and a parameters
                        lims.max.x = lims.max.x, m.db = m.db, s.db = s.db, quiet = quiet)                                #   ...
  X <- ptp::sim_X_gpcm(t, B$b, B$a, D = D, quiet = quiet)                                                                # generate item score matrix
  x <- ptp::rsums0(X)                                                                                                    # calculate total raw score vector
  base::list(t = t, b = B$b, a = B$a, D = D, X = X, x = x, sim.settings = base::list(np = np, ni = ni, mt = mt, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, lims.max.x = lims.max.x, m.db = m.db, s.db = s.db))
}

#' @encoding UTF-8
#' @family sim_irt
#' @family xpl
#' @title Generate Data for a 1PL, 2PL, or 3PL IRT Model from Supplied, Known Person and Item Paramters
#' @description When `a` and `c` are both supplied, simulates all data for a 1-parameter logistic IRT-based test using following these steps:
#' \enumerate{
#'   \item Generate a sorted vector of \eqn{ n_p } known person \eqn{ \theta }-parameters.
#'   \item Generate a sorted matrix of \eqn{ n_i } correlated known item \eqn{ b }-parameters and \eqn{ a }-parameters, sorted on \eqn{ b }.
#'   \item Generate a vector of \eqn{ n_i } known item \eqn{ c } parameters.
#'   \item Generate an \eqn{ n_p } x \eqn{ n_i } matrix of observed dichotomous item scores from the known parameters.
#'   \item Calculate a vector of \eqn{ n_p } total raw scores as the row sums of the item score matrix.
#' }
#' \cr When `a` is supplied but `c` is not, simulates 2-parameter logistic IRT data following these steps:
#' \enumerate{
#'   \item Generate a sorted vector of \eqn{ n_p } known person \eqn{ \theta }-parameters.
#'   \item Generate a sorted matrix of \eqn{ n_i } correlated known item \eqn{ b }-parameters and \eqn{ a }-parameters, sorted on \eqn{ b }.
#'   \item Generate an \eqn{ n_p } x \eqn{ n_i } matrix of observed dichotomous item scores.
#'   \item Calculate a vector of \eqn{ n_p } total raw scores as the row sums of the item score matrix.
#' }
#' \cr When neither `a` nor `c` is provided, simulates 1-parameter logistic IRT data following these steps:
#' \enumerate{
#'   \item Generate a sorted vector of \eqn{ n_p } known person \eqn{ \theta }-parameters.
#'   \item Generate a sorted vector of \eqn{ n_i } known item \eqn{ b }-parameters.
#'   \item Generate an \eqn{ n_p } x \eqn{ n_i } matrix of observed dichotomous item scores.
#'   \item Calculate a vector of \eqn{ n_p } total raw scores as the row sums of the item score matrix.
#' }
#' @param t Numeric vector of person \eqn{ \theta }-parameters.
#' @param b Numeric vector of item \eqn{ b }-parameters.
#' @param a Optional numeric vector of item \eqn{ a }-parameters of length `length(b)`.
#' @param c Optional numeric vector of item \eqn{ c }-parameters of length `length(b)`.
#' @param no Number of response options per item.
#' @param quiet Logical scalar indicating whether to suppress progress updates.
#' @return When both `a` and `c` are supplied, a list with the following elements:
#' ```
#'   $ t      ... Sorted numeric vector of [np] known [theta] values
#'   $ b      ... Sorted numeric vector of [ni] known [b] values
#'   $ a      ... Sorted* numeric vector of [ni] known [a] values
#'   $ c      ... Sorted* numeric vector of [ni] known [c] values
#'   $ X      ... Integer vector of [np] x [ni] dichotomous item scores
#'   $ x      ... Integer vector of [np] total raw scores
#'   $ t0     ... Sorted† numeric vector of [np] known [theta] values before adding any skewness
#'   $ b0     ... Sorted* numeric vector of [ni] known [b] values before adding any skewness
#'   $ a0     ... Sorted* numeric vector of [ni] known [a] values before conversion to lognormal and rescaling
#' ```
#' † Kept alongside associated sorted values of \eqn{ t }.
#' * Kept alongside associated sorted values of \eqn{ b }.
#' \cr\cr
#' When `a` is supplied, but `c` is not, a list with the following elements:
#' ```
#'   $ t      ... Sorted numeric vector of [np] known [theta] values
#'   $ b      ... Sorted numeric vector of [ni] known [b] values
#'   $ a      ... Sorted* numeric vector of [ni] known [a] values
#'   $ X      ... Integer vector of [np] x [ni] dichotomous item scores
#'   $ x      ... Integer vector of [np] total raw scores
#'   $ t0     ... Sorted† numeric vector of [np] known [theta] values before adding any skewness
#'   $ b0     ... Sorted* numeric vector of [ni] known [b] values before adding any skewness
#'   $ a0     ... Sorted* numeric vector of [ni] known [a] values before conversion to lognormal and rescaling
#' ```
#' † Kept alongside associated sorted values of \eqn{ t }.
#' * Kept alongside associated sorted values of \eqn{ b }.
#' \cr\cr
#' When neither `a` nor `c` is supplied, a list with the following elements:
#' ```
#'   $ t      ... Sorted numeric vector of [np] known [theta] values
#'   $ b      ... Sorted numeric vector of [ni] known [b] values
#'   $ X      ... Integer vector of [np] x [ni] dichotomous item scores
#'   $ x      ... Integer vector of [np] total raw scores
#'   $ t0     ... Sorted† numeric vector of [np] known [theta] values before adding any skewness
#'   $ b0     ... Sorted* numeric vector of [ni] known [b] values before adding any skewness
#' ```
#' † Kept alongside associated sorted values of \eqn{ t }.
#' * Kept alongside associated sorted values of \eqn{ b }.
#' @export
sim_xpl_from_pars <- function(t, b, a = NULL, c = NULL, D = 1.702, no = 4, quiet = quiet) {
  if (!quiet) {ptp::say("Simulate item score and total raw scores for a 3-PL IRT model")}                                # update user
  D <- ptp:::D_value(D)                                                                                                  # validate param
  X <- ptp::sim_X(t, b, a = a, c = c, D = D, quiet = quiet)                                                              # simulate observed score matrix
  x <- ptp::rsums0(X)                                                                                                    # calculate observed total raw score vector
  ptp::fork(!base::is.null(c), base::list(t = t, b = b, a = a, c = c, X = X, x = x, D = D),
  ptp::fork(!base::is.null(a), base::list(t = t, b = b, a = a, X = X, x = x, D = D),
                               base::list(t = t, b = b, X = X, x = x, D = D)))
}

#' @describeIn sim_pcms Takes supplied, known PCM parameters, simulates an item score matrix, calculates a total raw score vector, and stores and returns the results. \cr\cr Note that this parameterization of the PCM model is based on item difficulty thresholds defined as the location at which the threshold for non-zero item score { s } is equal to the value of \eqn{ \theta } at which the characteristic curve for item score \eqn{ s } crosses the characteristic curve of the next lower item score.
#' @export
sim_pcm_from_pars <- function(t, b, D = 1.702, quiet = F) {
  if (!quiet) {ptp::say("Simulate PCM Item Score Matrix and Total Raw Score Vector from Supplied Item Parameters")}      # user update
  X <- ptp::sim_X_pcm(t, b, D = D, quiet = quiet)                                                                        # generate item score matrix
  x <- ptp::rsums0(X)                                                                                                    # calculate total raw score vector
  base::list(t = t, b = b, D = D, X = X, x = x)
}

#' @describeIn sim_gpcms Takes supplied, known GPCM parameters, simulates an item score matrix, calculates a total raw score vector, and stores and returns the results. \cr\cr Note that this parameterization of the GPCM model is based on item difficulty thresholds defined as the location at which the threshold for non-zero item score { s } is equal to the value of \eqn{ \theta } at which the characteristic curve for item score \eqn{ s } crosses the characteristic curve of the next lower item score.
#' @export
sim_gpcm_from_pars <- function(t, b, a, D = 1.702, quiet = F) {
  if (!quiet) {ptp::say("Simulate GPCM Item Score Matrix and Total Raw Score Vector from Supplied Item Parameters")}     # user update
  X <- ptp::sim_X_gpcm(t, b, a, D = D, quiet = quiet)                                                                    # generate item score matrix
  x <- ptp::rsums0(X)                                                                                                    # calculate total raw score vector
  base::list(t = t, b = b, a = a, D = D, X = X, x = x)
}
