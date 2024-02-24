#' @encoding UTF-8
#' @family scaling
#' @title Infer Scaling Method from Supplied Arguments and Scale \eqn{ \tau } Using that Method
#' @description Infers scaling method from supplied arguments, which must have the required values for each method shown in the following table where
#' \tabular{lrll}{
#'      \tab `lh`  \tab    \tab indicates the loss-hoss method,          \cr
#'      \tab `pw`  \tab    \tab indicates the piecewise method,          \cr
#'      \tab `pp`  \tab    \tab indicates the point-point method,        \cr
#'      \tab `pm`  \tab    \tab indicates the point-mean method,         \cr
#'      \tab `ps`  \tab    \tab indicates the point-sd method,           \cr
#'      \tab `ms`  \tab    \tab indicates the mean-sd method,            \cr
#'      \tab `arc` \tab    \tab indicates the arcsine method,            \cr
#'      \tab req   \tab    \tab indicates that the argument is required, \cr
#'      \tab opt   \tab    \tab indicates the argument is optional, and  \cr
#'      \tab .     \tab    \tab indicates the argument must be `NULL`.
#' }
#' **TABLE OF ARGUMENTS BY SCALING FUNCTION**
#' \tabular{llllllllllllllll}{
#'      \tab **Argument** \tab    \tab **`lh`**      \tab    \tab **`pw`**      \tab    \tab **`pp`**      \tab    \tab **`pm`**      \tab    \tab **`ps`**      \tab    \tab **`ms`**      \tab    \tab **`arc`**     \cr
#'      \tab `tau`        \tab    \tab req\eqn{ ^1 } \tab    \tab req\eqn{ ^1 } \tab    \tab req\eqn{ ^1 } \tab    \tab req\eqn{ ^1 } \tab    \tab req\eqn{ ^1 } \tab    \tab req\eqn{ ^1 } \tab    \tab req\eqn{ ^3 } \cr
#'      \tab `tau.lab`    \tab    \tab req\eqn{ ^2 } \tab    \tab req\eqn{ ^2 } \tab    \tab req\eqn{ ^2 } \tab    \tab req\eqn{ ^2 } \tab    \tab req\eqn{ ^2 } \tab    \tab req\eqn{ ^2 } \tab    \tab req\eqn{ ^4 } \cr
#'      \tab `loss`       \tab    \tab req           \tab    \tab req           \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \cr
#'      \tab `hoss`       \tab    \tab req           \tab    \tab req           \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \cr
#'      \tab `p.loss`     \tab    \tab req           \tab    \tab req           \tab    \tab req           \tab    \tab req           \tab    \tab req           \tab    \tab .             \tab    \tab .             \cr
#'      \tab `p.loss`     \tab    \tab req           \tab    \tab req           \tab    \tab req           \tab    \tab req           \tab    \tab req           \tab    \tab .             \tab    \tab .             \cr
#'      \tab `tau.min`    \tab    \tab opt           \tab    \tab opt           \tab    \tab opt           \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \cr
#'      \tab `tau.max`    \tab    \tab opt           \tab    \tab opt           \tab    \tab opt           \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \cr
#'      \tab `tau0`       \tab    \tab .             \tab    \tab req\eqn{ ^5 } \tab    \tab .             \tab    \tab req\eqn{ ^6 } \tab    \tab req\eqn{ ^6 } \tab    \tab .             \tab    \tab req\eqn{ ^6 } \cr
#'      \tab `s0`         \tab    \tab .             \tab    \tab req\eqn{ ^5 } \tab    \tab .             \tab    \tab req\eqn{ ^6 } \tab    \tab req\eqn{ ^6 } \tab    \tab .             \tab    \tab req\eqn{ ^6 } \cr
#'      \tab `tau1`       \tab    \tab .             \tab    \tab .             \tab    \tab req           \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \cr
#'      \tab `tau2`       \tab    \tab .             \tab    \tab .             \tab    \tab req           \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \cr
#'      \tab `s1`         \tab    \tab .             \tab    \tab .             \tab    \tab req           \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \cr
#'      \tab `s2`         \tab    \tab .             \tab    \tab .             \tab    \tab req           \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \cr
#'      \tab `s.mn`       \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab req           \tab    \tab .             \tab    \tab req           \tab    \tab .             \cr
#'      \tab `s.sd`       \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab req           \tab    \tab req           \tab    \tab .             \cr
#'      \tab `n.sd.loss`  \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab req           \tab    \tab .             \cr
#'      \tab `n.sd.hoss`  \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab req           \tab    \tab .             \cr
#'      \tab `s.sem`      \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab req           \cr
#'      \tab `K`          \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab .             \tab    \tab req
#' }
#'    \eqn{ ^{ 1. } } Must contain values of either \eqn{ x }, \eqn{ \hat{ \theta } }, or \eqn{ E \left( \hat{ \theta } | x \right) }.
#' \cr\eqn{ ^{ 2. } } Must be a value in `c('x', 't', 'e')` for \eqn{ x }, \eqn{ \hat{ \theta } }, or \eqn{ E \left( \hat{ \theta } | x \right) }.
#' \cr\eqn{ ^{ 3. } } Must contain values of \eqn{ x }.
#' \cr\eqn{ ^{ 4. } } Must be the value `'x'`.
#' \cr\eqn{ ^{ 5. } } Must be numeric vectors of the same length.
#' \cr\eqn{ ^{ 6. } } Must be numeric scalars.
#' @param tau Numeric vector of values on the underlying score scale, or \eqn{ \tau }. Must be on the total raw score scale for the `'arcsine'` scaling method.
#' @param tau.lab Character scalar name of the variable used as \eqn{ \tau }. Must be a value from from `c('x', 't', 'e')` for \eqn{ x } (total raw score), theta-hat \eqn{ \hat{ \theta } }, or \eqn{ E \left( \hat{ \theta } | x \right) }, respectively. Must be `'x'` for the `'arcsine'` scaling method.
#' @param loss,hoss For the `'loss-hoss'` and `'piecewise'` scaling methods, the lowest and highest observable scaled score values on the reporting scale, respectively. Must be `NULL` for all other methods.
#' @param p.loss,p.hoss For the `'loss-hoss'`, `'piecewise'`, `'point-point'`, `'point-mean'`, and, `'point-sd'` scaling methods, proportional degree for capping and/or expanding reportable scaled score values on the low and top end, respectively. Must be `NULL` for all other methods. See the sections *mapping `loss` onto \eqn{ \tau }* and *mapping `hoss` onto \eqn{ \tau }* for details.
#' @param tau.min,tau.max For the `'loss-hoss'`, `'piecewise'`, and `'point-point'` scaling methods, may be `NULL` or may be supplied to specify the theoretical minimum and maximum values of underlying scores. Must be `NULL` for all other methods.
#' @param tau0,s0 For the `'piecewise'` scaling method, numeric vector of scale anchoring points on the underlying score scale and the reporting scale, respectively (must be of the same length). For the `'point-mean'` and `'point-sd'` scaling methods, numeric scalar anchoring point on the underlying score scale and the reporting score scale, respectively. Must be `NULL` for all other methods.
#' @param tau1,tau2 For the `'point-point'` scaling method, numeric scalar anchoring points on the underlying score scale (`tau1` and `tau2`) or the reporting scale (`s1` and `s2`). Must be `NULL` for all other methods.
#' @param s.mn For the `'point-mean'` and `'mean-sd'` scaling methods, the target mean of the reporting scale. Must be `NULL` for all other methods.
#' @param s.sd For the `'point-sd'` and `'mean-sd'` scaling methods, the target standard deviation of the reporting scale. Must be `NULL` for all other methods.
#' @param n.sd.loss,n.sd.hoss For the `'mean-sd'` scaling method, the numbers of standard deviations below and above the mean where the LOSS and HOSS should be located. Must be `NULL` for all other methods.
#' @param s.sem For the `'arcsine'` scaling method, the target standard error of measurement on the reporting scale. Must be `NULL` for all other methods.
#' @param K For the `'arcsine'` scaling method, the maximum total raw score. Must be `NULL` for all other methods.
#' @inheritSection tau_loss Mapping `loss` onto `tau`
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return The return value of the inferred scaling method. See \code{\link{scale_loss_hoss}},  \code{\link{scale_piecewise}},  \code{\link{scale_point_point}},  \code{\link{scale_point_mean}},  \code{\link{scale_point_sd}},  \code{\link{scale_mean_sd}},  \code{\link{scale_arcsin}}.
#' @export
scale_tau <- function(tau, tau.lab, loss = NULL, hoss = NULL, p.loss = NULL, p.hoss = NULL, tau.min = NULL, tau.max = NULL, tau0 = NULL, tau1 = NULL, tau2 = NULL, s0 = NULL, s1 = NULL, s2 = NULL, s.mn = NULL, s.sd = NULL, s.sem = NULL, n.sd.loss = NULL, n.sd.hoss = n.sd.loss, K = NULL) {
  mets <- base::list(lh = ptp::lh, pw = ptp::pw, pp = ptp::pp, pm = ptp::pm, ps = ptp::ps, ms = ptp::ms, arc = ptp::arc) # list of functions for calculating scaling parameters
  met  <- NULL                                                                                                           # set the scaling method to NULL to start
  for (i in 1:ptp::N(mets)) {                                                                                            # FOR each scaling method
    fun   <- mets[[i]]                                                                                                   # : get its scaling function
    args  <- base::formals(fun)                                                                                          # : get its arguments
    match <- T                                                                                                           # : set match to TRUE to start
    for (j in 1:ptp::N(args)) {if (base::missingArg(args[[i]])) {match <- F; break}}                                     # : FOR each argument: IF it is missing, not a match and break out of loop
    if (match) {met <- base::names(mets)[i]; break}                                                                      # : IF a matching method has been found, break out of the loop
  }                                                                                                                      # END FOR
  ptp::fork(!base::is.null(met), base::do.call(fun, args), stop("Supplied arguments do not match any scaling method."))  # call the scaling function with the arguments that match its argument requirements
}

#' @encoding UTF-8
#' @family scaling
#' @title Create a Reporting Scale Anchored by `loss` and `hoss`
#' @description Functions for calcualting scaling parameters and conducting scaling using the LOSS-HOSS scaling method.
#' @inheritParams tau_loss
#' @param loss,hoss Positive integer scalars less giving the lower and upper bounds on reportable scaled scores, respectively (`loss` must be less than `hoss`).
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return A list of the following values
#' ```
#'   $ method    'loss-hoss'
#'   $ tau       underlying score scale
#'   $ A         slope scaling constant
#'   $ B         intercept scaling constant.
#'   $ loss      value of argument [loss]
#'   $ hoss      value of argument [hoss]
#'   $ p.loss    value of argument [p.loss]
#'   $ p.hoss    value of argument [p.hoss]
#'   $ tau.min   value of argument [tau.min]
#'   $ tau.max   value of argument [tau.max]
#'   $ tau.loss  calculated value of [tau.loss]
#'   $ tau.hoss  calculated value of [tau.hoss]
#' ```
#' @export
loss_hoss_scaling_method <- function() {utils::help("loss_hoss_scaling_method", package = "ptp")}

#' @describeIn loss_hoss_scaling_method Calculates simple linear scaling constants based on specification of lowest and highest observable (reportable) scaled score values (`loss` and `hoss`, respectively).
#' \cr\cr The slope and intercept scaling constants are calculated as
#' ```
#'   A = (hoss-loss) / (tau.hoss - tau.loss)
#'   B = loss - A * tau.loss`
#' ```
#' where `tau.loss` and `tau.hoss` are calculated as described in the *mapping* `loss` *onto* `tau` and the *mapping* `hoss` *onto* `tau` sections.
#' @export
params_loss_hoss <- function(tau, tau.lab, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}                            # if no [tau.min] was supplied, make it the observed minimum
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}                            # if no [tau.max] was supplied, make it the observed maximum
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)                                                               # calculate value of [tau] to map to [loss]
  tau.hoss <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)                                                               # calculate value of [tau] to map to [hoss]
  A <- (hoss - loss) / (tau.hoss - tau.loss)                                                                             # calculate scaling constants
  B <- loss - A * tau.loss                                                                                               #   ...
  base::list(method = "loss-hoss", tau = tau.lab, A = A, B = B, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss)
}

#' @describeIn loss_hoss_scaling_method Scales `tau` by calling `params_loss_hoss` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_loss_hoss <- function(tau, tau.lab, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  params <- ptp::params_loss_hoss(tau, tau.lab, loss, hoss, p.loss, p.hoss, tau.min, tau.max)                            # get scaling parameters
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @describeIn loss_hoss_scaling_method An alias for `params_loss_hoss`.
#' @export
lh <- params_loss_hoss

#' @encoding UTF-8
#' @family scaling
#' @title Create a Reporting Scale with More than Two Anchor Points
#' @description Functions for calculating scaling parameters and conducting scaling using the point-point scaling method.
#' @inheritParams tau_loss
#' @param tau0 Vector of `N` values on the underlying score scale (\eqn{\tau}) to be mapped to the scaled score values in the corresponding elements of `s0`.
#' @param s0 Vector of `N` values on the scaled score scale mapped onto by the corresponding values of `tau0`.
#' @inheritSection tau_loss Mapping `loss` onto `tau`
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return A list of the following values
#' ```
#'   $ method      'piecewise'
#'   $ tau         underlying score scale
#'   $ L           vector of [N+1] left-edge values of tau (by segment)
#'   $ R           vector of [N+1] right-edge values of tau (by segment)
#'   $ A           vector of [N+1] slope scaling constants
#'   $ B           vector of [N+1] intercept scaling constants
#'   $ s0          value of argument [s0]
#'   $ tau0        value of argument [tau0]
#'   $ loss        value of argument [loss]
#'   $ hoss        value of argument [hoss]
#'   $ p.loss      value of argument [p.loss]
#'   $ p.hoss      value of argument [p.hoss]
#'   $ tau.min     value of argument [tau.min]
#'   $ tau.max     value of argument [tau.max]
#'   $ tau.loss    calculated value of [tau.loss]
#'   $ tau.hoss    calculated value of [tau.hoss]
#' ```
#' @export
piecewise_scaling_method <- function() {utils::help("piecewise_scaling_method", package = "ptp")}

#' @describeIn piecewise_scaling_method Creates scaling parameters for converting underlying scores to scaled scores resulting in `N+1` joined line segments bounded by `loss`, `hoss`, and `N` anchor points between them.
#' \cr\cr The starting point of the `i`\eqn{^{th}} segment is the `(x, y)` pair `(tau0[i-1], s0[i-1])` and its ending point is the `(x, y)` pair `(tau0[i], s0[i])`.
#' \cr\cr Note that for the `1`\eqn{^{st}} segment, the starting point is the `(x, y)` pair `(tau0[0], s0[0])`, which is defined as `(tau.loss, loss)` where `tau.loss` is calculated as described in the section *mapping* `loss` *onto* `tau`.
#' \cr\cr Note also that for the `(N + 1)`\eqn{^{th}} segment, the ending point is the `(x, y)` pair `(tau0[N+1], s0[N+1])` which is defined as `(tau.hoss, hoss)` where `tau.hoss` is calculated as described in the section *mapping* `hoss` *onto* `tau`.
#' \cr\cr The slope and intercept scaling constants for arbitrary segment `i` are calculated as:
#' ```
#'   A = (s0[i] - s0[i-1]) / (tau0[i] - tau0[i-1])
#'   B = s0[i-1] - A * tau0[i - 1]
#' ```
#' Therefore, for a hypothetical piecewise scaling with `5` anchor points (not including `loss` and `hoss`), the calculation of `A` and `B` scaling constaints for each of the `N + 1` resulting segments is as follows:
#' \tabular{cll}{
#'     SEGMENT   \tab                                                 \tab                              \cr
#'     NUMBER    \tab   SLOPE SCALING CONSTANT                        \tab   INTERCEPT SCALING CONSTANT \cr
#'     `1`       \tab   `A = (s0[1] - loss ) / (tau0[1]  - tau.loss)` \tab   `B = loss  - A * tau.loss` \cr
#'     `2`       \tab   `A = (s0[2] - s0[1]) / (tau0[2]  - tau0[1] )` \tab   `B = s0[1] - A * tau0[1]`  \cr
#'     `3`       \tab   `A = (s0[3] - s0[2]) / (tau0[3]  - tau0[2] )` \tab   `B = s0[2] - A * tau0[2]`  \cr
#'     `4`       \tab   `A = (s0[4] - s0[3]) / (tau0[4]  - tau0[3] )` \tab   `B = s0[3] - A * tau0[3]`  \cr
#'     `5`       \tab   `A = (s0[5] - s0[4]) / (tau0[5]  - tau0[4] )` \tab   `B = s0[4] - A * tau0[4]`  \cr
#'     `6`       \tab   `A = (hoss  - s0[5]) / (tau.hoss - tau0[5] )` \tab   `B = s0[5] - A * tau0[5]`
#' }
#' where, in turn, `tau.loss` and `tau.hoss` are calculated as described in the *mapping* `loss` *onto* `tau` and the *mapping* `hoss` *onto* `tau` sections.
#' @export
params_piecewise <- function(tau, tau.lab, tau0, s0, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- ptp::min0(tau[!base::is.infinite(tau)])}                                       # if min value of [tau] is not supplied, make it the min observed value
  if (base::is.null(tau.max)) {tau.max <- ptp::max0(tau[!base::is.infinite(tau)])}                                       # if max value of [tau] is not supplied, make it the max observed value
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)                                                               # calculate the value of [tau] to map to [loss]
  tau.hoss <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)                                                               # calculate the value of [tau] to map to [hoss]
  N        <- ptp::N(tau0)                                                                                               # get the number of anchor points (one less than the number of segments)
  A        <- B <- L <- R <- base::rep(NA_real_, N + 1)                                                                  # pre-allocate values to be calculated
  floor    <- base::min(tau.min, tau.loss)                                                                               # absolute floor of tau scale
  ceiling  <- base::max(tau.max, tau.hoss)                                                                               # absolute ceiling of tau scale
  for (i in 1:(N + 1)) {                                                                                                 # FOR each segment
    sL    <- ptp::fork(i == 1, loss ,   s0[i - 1])  ;  sR   <- ptp::fork(i == N + 1,    hoss,   s0[i])                   # : get its left and right edges in the reportable scaled score metric
    tauL  <- ptp::fork(i == 1, floor, tau0[i - 1])  ;  tauR <- ptp::fork(i == N + 1, ceiling, tau0[i])                   # : get its left and right edges in the tau metric
    A[i] <- (sR - sL) / (tauR - tauL)                                                                                    # : calculate and store its slope scaling constant
    B[i] <- sL - A[i] * tauL                                                                                             # : calculate and store its intercept scaling constant
    L[i]  <- tauL                                                                                                        # : store its left edge in the tau metric
    R[i]  <- tauR                                                                                                        # : store its right edge in the tau metric
  }                                                                                                                      # END FOR
  base::list(method = "piecewise", tau = tau.lab, A = A, B = B, s0 = s0, tau0 = tau0, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss, L = L, R = R)
}

#' @describeIn piecewise_scaling_method Scales `tau` by calling `params_piecewise` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_piecewise <- function(tau, tau.lab, tau0, s0, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  params <- ptp::params_piecewise(tau, tau.lab, tau0, s0, loss, hoss, p.loss, p.hoss, tau.min, tau.max)                  # get scaling parameters
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @describeIn piecewise_scaling_method An alias for `params_piecewise`.
#' @export
pw <- params_piecewise

#' @encoding UTF-8
#' @family scaling
#' @title Create a Reporting Scale for Two Anchor Points
#' @description Functions for calculating scaling parameters and conducting scaling using the point-point scaling method.
#' @inheritParams tau_loss
#' @param tau1,tau2 Numeric scalar values on the underlying score scale (\eqn{\tau}) to be mapped to the scaled score values in the corresponding elements of `s1` and `s2`.
#' @param s1,s2 Numeric scalar values on the scaled score scale mapped onto by the corresponding values of `tau1` and `tau2`.
#' @inheritSection tau_loss Mapping `loss` onto `tau`
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return A list of the following values
#' ```
#'   $ method    'point-point'
#'   $ tau       underlying score scale
#'   $ A         scalar slope scaling constant
#'   $ B         scalar intercept scaling constant
#'   $ s1        value of argument [s1]
#'   $ s2        value of argument [s2]
#'   $ tau1      value of argument [tau1]
#'   $ tau2      value of argument [tau2]
#'   $ loss      calculated value of [loss]
#'   $ hoss      calculated value of [hoss]
#'   $ p.loss    value of argument [p.loss]
#'   $ p.hoss    value of argument [p.hoss]
#'   $ tau.min   value of argument [tau.min]
#'   $ tau.max   value of argument [tau.max]
#'   $ tau.loss  calculated value of [tau.loss]
#'   $ tau.hoss  calculated value of [tau.hoss]
#' ```
#' \cr `scale_point_mean(.)` returns a list of the following values:
#' ```
#'   $ s       Numeric vector of reportable scaled values of [tau]
#'   $ u       Numeric vector of unprocessed scaled values of [tau]
#'   $ params  The list of scaling parameters returned by params_point_point(.)
#' ```
#' ```
#' @export
point_point_scaling_method <- function() {utils::help("point_point_scaling_method", package = "ptp")}

#' @describeIn point_point_scaling_method Creates scaling parameters for converting underlying scores to scaled scores such that two given points on the underlying score scale map to two given points on the reporting score scale.
#' \cr\cr Slope and intercept scaling constants are calculated as
#' ```
#'   A = (s2 - s1) / (tau2 - tau1)
#'   B = s1 - A * tau1
#' ```
#' where the lowest and highest observable scaled scores (`loss` and `hoss`, respectively) are calculated as
#' ```
#'   loss = B + A * tau.loss
#'   hoss = B + A * tau.hoss
#' ```
#' where, in turn, `tau.loss` and `tau.hoss` are calculated as described in the *mapping* `loss` *onto* `tau` and the *mapping* `hoss` *onto* `tau` sections.
#' @export
params_point_point <- function(tau, tau.lab, tau1, tau2, s1, s2, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- ptp::min0(tau[!base::is.infinite(tau)])}                                       # if min value of [tau] is not supplied, make it the min observed value
  if (base::is.null(tau.max)) {tau.max <- ptp::max0(tau[!base::is.infinite(tau)])}                                       # if max value of [tau] is not supplied, make it the max observed value
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)                                                               # calculate value of [tau] to be mapped to [loss]
  tau.hoss <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)                                                               # calculate value of [tau] to be mapped to [hoss]
  A <- (s2 - s1) / (tau2 - tau1)                                                                                         # calculate slope scaling constant
  B <- s1 - A * tau1                                                                                                     # calculate intercept scaling constant
  loss <- base::round(B + A * tau.loss)                                                                                  # calculate the value of [loss]
  hoss <- base::round(B + A * tau.hoss)                                                                                  # calculate the value of [hoss]
  base::list(method = "point-point", tau = tau.lab, A = A, B = B, s1 = s1, s2 = s2, tau1 = tau1, tau2 = tau2, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss)
}

#' @describeIn point_point_scaling_method Scales `tau` by calling `params_point_point(.)` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_point_point <- function(tau, tau.lab, tau1, tau2, s1, s2, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  params <- ptp::params_point_point(tau, tau.lab, tau1, tau2, s1, s2, p.loss, p.hoss, tau.min, tau.max)                  # get scaling parameters
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @describeIn point_point_scaling_method An alias for `params_point_point`.
#' @export
pp <- params_point_point

#' @encoding UTF-8
#' @family scaling
#' @title Create a Reporting Scale for a Specified Anchor Point and a Specified Mean
#' @description Functions for calculating scaling parameters and conducting scaling using the point-mean scaling method.
#' @param tau A vector of scores on the underlying score scale.
#' @param s.mn Numeric scalar mean the reporting score scale should have *for the population of students who took the base form*.
#' @param s0 Numeric scalar value of the reporting score scale to anchor the other point on the scale (besides the mean).
#' @param tau0 Numeric scalar value of the underlying score scale to anchor the other point on the scale (besides the mean).
#' @inheritParams loss_hoss_scaling_method
#' @inheritSection tau_loss Mapping `loss` onto `tau`
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return A list of the following values
#' ```
#'   $ method    'point-mean'
#'   $ tau       underlying score scale
#'   $ A         slope scaling constant
#'   $ B         intercept scaling constant
#'   $ s0        value of argument [s0]
#'   $ tau0      value of argument [tau0]
#'   $ loss      calculated value [s.mn + A * (tau.loss - tau.mn)]
#'   $ hoss      calculated value [s.mn + A * (tau.hoss - tau.mn)]
#'   $ s.mn      value of argument [s.mn]
#'   $ tau.mn    observed mean of [tau]
#'   $ p.loss    value of argument [p.loss]
#'   $ p.hoss    value of argument [p.hoss]
#'   $ tau.min   calculated value of [tau.min]
#'   $ tau.max   calculated value of [tau.max]
#'   $ tau.loss  calculated value of [tau.loss]
#'   $ tau.hoss  calculated value of [tau.hoss]
#' ```
#' \cr `scale_point_mean(.)` returns a list of the following values:
#' ```
#'   $ s       Numeric vector of reportable scaled values of [tau]
#'   $ u       Numeric vector of unprocessed scaled values of [tau]
#'   $ params  The list of scaling parameters returned by params_point_mean(.)
#' ```
#' @export
point_mean_scaling_method <- function() {utils::help("point_mean_scaling_method", package = "ptp")}

#' @describeIn point_mean_scaling_method Calculates scaling parameters for a reporting scale anchored by a specified scaled score value mapped to a specified underlying score value and a specified mean of the reporting scale.
#' Scaling constants are calculated as
#' ```
#'   A = |s0 - s.mn| / |tau0 - mean(tau)|
#'
#'   B = s.mn - A * mean(tau)   WHEN  tau0 > mean(tau)
#'   B = s0   - A * tau0        WHEN  tau0 ≥ mean(tau)
#' ```
#' @export
params_point_mean <- function(tau, tau.lab, s.mn, s0, tau0, p.loss, p.hoss) {
  tau.mn   <- ptp::mean0(tau[!base::is.infinite(tau)])                                                                   # observed mean of non-infinite values of tau
  tau.min  <- ptp::min0( tau[!base::is.infinite(tau)])                                                                   # observed minimum non-infinite value of tau
  tau.max  <- ptp::max0( tau[!base::is.infinite(tau)])                                                                   # observed maximum non-infinite value of tau
  A        <- base::abs(s0 - s.mn) / base::abs(tau0 - tau.mn)                                                            # calculate slope scaling constant
  B        <- ptp::fork(tau0 > tau.mn, s.mn - A * tau.mn, s0 - A * tau0)                                                 # calculate intercept scaling constant
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)                                                               # calculate value of [tau] to map to [loss]
  tau.hoss <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)                                                               # calculate value of [tau] to map to [hoss]
  loss     <- base::round(B + A * tau.loss)                                                                              # calculate value of [loss]
  hoss     <- base::round(B + A * tau.hoss)                                                                              # calculate value of [hoss]
  base::list(method = "point-mean", tau = tau.lab, A = A, B = B, s0 = s0, tau0 = tau0, loss = loss, hoss = hoss, s.mn = s.mn, tau.mn = tau.mn, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss)
}

#' @describeIn point_mean_scaling_method Scales `tau` by calling `params_point_mean` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_point_mean <- function(tau, tau.lab, s.mn, s0, tau0, p.loss, p.hoss) {
  params <- ptp::params_point_mean(tau, tau.lab, s.mn, s0, tau0, p.loss, p.hoss)                                         # get scaling parameters
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @describeIn point_mean_scaling_method An alias for `params_point_mean`.
#' @export
pm <- params_point_mean

#' @encoding UTF-8
#' @family scaling
#' @title Create a Reporting Scale for a Specified Anchor Point and a Specified Standard Deviation
#' @description Functions for calculating scaling parameters and conducting scaling using the point-sd scaling method.
#' @param tau A vector of scores on the underlying score scale.
#' @param s.sd Numeric scalar mean the reporting score scale should have *for the population of students who took the base form*.
#' @param tau0 Numeric scalar value of the underlying score scale to anchor a other point on the scale other than the mean.
#' @param s0 Numeric scalar value of the reporting score scale to anchor a other point on the scale other than the mean.
#' @inheritParams loss_hoss_scaling_method
#' @inheritSection tau_loss Mapping `loss` onto `tau`
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return A list of the following values:
#' ```
#'   $ method      'point-sd'
#'   $ tau         underlying score scale
#'   $ A           calculated slope scaling constant
#'   $ B           calculated intercept scaling constant
#'   $ s0          value of argument [s0]
#'   $ tau0        value of argument [tau0]
#'   $ s.sd        value of argument [s.sd]
#'   $ loss        calculated value [B + A * tau.loss]
#'   $ hoss        calculated value [B + A * tau.hoss]
#'   $ p.loss      value of argument [p.loss]
#'   $ p.hoss      value of argument [p.hoss]
#'   $ tau.sd      observed standard deviation of [tau]
#'   $ tau.min     calculated value of [tau.min]
#'   $ tau.max     calculated value of [tau.max]
#'   $ tau.loss    calculated value of [tau.loss]
#'   $ tau.hoss    calculated value of [tau.hoss]
#' ```
#' \cr `scale_point_sd(.)` returns a list of the following values:
#' ```
#'   $ s       Numeric vector of reportable scaled values of [tau]
#'   $ u       Numeric vector of unprocessed scaled values of [tau]
#'   $ params  The list of scaling parameters returned by params_point_sd(.)
#' ```
#' @export
point_sd_scaling_method <- function() {utils::help("point_sd_scaling_method", package = "ptp")}

#' @describeIn point_sd_scaling_method Calculates scaling parameters for a reporting scale anchored by a specified scaled score value mapped to a specified underlying score value and a specified standard deviation of the reporting scale.
#' \cr\cr Scaling constants are calculated as
#' ```
#'   A = s.sd / sd(tau)
#'   B = (s0 - s.sd) - A * (tau0 - sd(tau))
#' ```
#' @export
params_point_sd <- function(tau, tau.lab, s.sd, tau0, s0, p.loss, p.hoss) {
  tau.sd      <- ptp::sd0( tau[!base::is.infinite(tau)])                                                                 # sd, min, and max of finite values of [tau]
  tau.min     <- ptp::min0(tau[!base::is.infinite(tau)])
  tau.max     <- ptp::max0(tau[!base::is.infinite(tau)])
  A           <- s.sd / tau.sd                                                                                           # calculate scaling constants
  B           <- (s0 - s.sd) - A * (tau0 - tau.sd)
  tau.loss    <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)                                                            # calculate values of [tau] to map to loss and hoss
  tau.hoss    <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)
  loss        <- base::round(tau.loss * A + B)                                                                           # calculate values of [loss] and [hoss]
  hoss        <- base::round(tau.hoss * A + B)
  base::list(method = "point-sd", tau = tau.lab, A = A, B = B, s0 = s0, tau0 = tau0, s.sd = s.sd, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.sd = tau.sd, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss)
}

#' @describeIn point_sd_scaling_method Scales `tau` by calling `params_point_sd(.)` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_point_sd <- function(tau, tau.lab, s.sd, tau0, s0, p.loss, p.hoss) {
  params <- ptp::params_point_sd(tau, tau.lab, s.sd, tau0, s0, p.loss, p.hoss)                                           # get scaling parameters for given values
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @describeIn point_sd_scaling_method An alias for `params_point_sd`.
#' @export
ps <- params_point_sd

#' @encoding UTF-8
#' @family scaling
#' @title Create a Reporting Scale for a Specified Mean and a Specified Standard Deviation
#' @description Functions for calculating scaling parameters and conducting scaling using the mean-sd scaling method.
#' @param tau A vector of scores on the underlying score scale.
#' @param s.mn,s.sd The mean and standard deviation (respectively) the scaled scores should have *for the population of students who took the base form*.
#' @param n.sd.loss,n.sd.hoss The number of standard deviations below and above the mean where the lowest and highest observable scaled score values (`loss` and `hoss`) should be located, respectively.
#' @return `params_mean_sd(.) and ms(.) return a list of the following values:
#' ```
#'   $ method     'mean_sd'
#'   $ tau        underlying score scale
#'   $ A          slope scaling constant (s.sd / sd(tau))
#'   $ B          intercept scaling constant (s.mn - s.sd) - A * (tau.mn - tau.sd)
#'   $ loss       calculated value [s.mn - n.sd.loss * s.sd]
#'   $ hoss       calculated value [s.mn + n.sd.hoss * s.sd]
#'   $ s.mn       value of argument [s.mn]
#'   $ s.sd       value of argument [s.sd]
#'   $ tau.sd     observed sd of [tau]
#'   $ tau.mn     observed mean of [tau]
#'   $ tau.loss   calculated value [tau.mn - n.sd.loss * tau.sd]
#'   $ tau.hoss   calculated value [tau.mn + n.sd.hoss * tau.sd]
#'   $ n.sd.loss  value of argument [n.sd.loss]
#'   $ n.sd.hoss  value of argument [n.sd.hoss]
#' ```
#' \cr `scale_mean_sd(.)` returns a list of the following values:
#' ```
#'   $ s       Numeric vector of reportable scaled values of [tau]
#'   $ u       Numeric vector of unprocessed scaled values of [tau]
#'   $ params  The list of scaling parameters returned by params_mean_sd(.)
#' ```
#' @export
mean_sd_scaling_method <- function() {utils::help("mean_sd_scaling_method", package = "ptp")}

#' @describeIn mean_sd_scaling_method Calculates scaling parameters for a reporting scale anchored by a specified reporting scale mean and a specified reporting scale standard deviation. Scaling constants are calculated as
#' ```
#'   A = s.sd / sd(tau)
#'   B = (s.mn - s.sd) - A * (mean(tau) - sd(tau))
#' ```
#' @export
params_mean_sd <- function(tau, tau.lab, s.mn, s.sd, n.sd.loss, n.sd.hoss = n.sd.loss) {
  loss     <- base::round(s.mn - n.sd.loss * s.sd)                                                                       # calculate loss and hoss
  hoss     <- base::round(s.mn + n.sd.hoss * s.sd)                                                                       #   ...
  tau.mn   <- ptp::mean0(tau)                                                                                            # calculate mean and sd of tau
  tau.sd   <- ptp::sd0(tau)                                                                                              #   ...
  tau.loss <- tau.mn - n.sd.loss * tau.sd                                                                                # calculate values of tau mapping onto loss and hoss
  tau.hoss <- tau.mn + n.sd.hoss * tau.sd                                                                                #   ...
  A        <- s.sd / tau.sd                                                                                              #   ...
  B        <- (s.mn - s.sd) - A * (tau.mn - tau.sd)                                                                                                       # calculate scaling constants
  base::list(method = "mean-sd", tau = tau.lab, A = A, B = B, loss = loss, hoss = hoss, s.mn = s.mn, s.sd = s.sd, tau.sd = tau.sd, tau.mn = tau.mn, tau.loss = tau.loss, tau.hoss = tau.hoss, n.sd.loss = n.sd.loss, n.sd.hoss = n.sd.hoss)
}

#' @describeIn mean_sd_scaling_method Scales `tau` by calling `params_mean_sd(.)` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_mean_sd <- function(tau, tau.lab, s.mn, s.sd, n.sd.loss, n.sd.hoss = n.sd.loss) {
  params <- ptp::params_mean_sd(tau, tau.lab, s.mn, s.sd, n.sd.loss, n.sd.hoss = n.sd.loss)                              # get scaling parameters for the given values
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @describeIn mean_sd_scaling_method An alias for `params_mean_sd`.
#' @export
ms <- params_mean_sd

#' @encoding UTF-8
#' @family scaling
#' @title Create a Reporting Scale for a Specified Anchor Point and Specified Standard Error of Measurement Using the Arcsin Variance Equalizing Transformation Scaling Method
#' @description Functions for calculating scaling parameters and conducting scaling using the arcsine scaling method.
#' @param tau A vector of underlying total raw scores (i.e., \eqn{ \tau = x }).
#' @param tau0 Numeric scalar underlying score mapped to `s0` (\eqn{ \tau_0 }).
#' @param s.sem Numeric scalar desired standard error of measurement of reported scores (\eqn{ sem_s }).
#' @param s0 Integer scalar reportable scaled score used to anchor the scale (\eqn{ s_0 }).
#' @section References: Jarjoura, D. (1985). Tolerance intervals for true scores. *Journal of Educational Statistics*, *10*(1), 1-17.
#' \cr\cr               Kolen, M. J. (2006). Scaling and Norming. In R. L. Brennan (Ed.), *Educational Measurement*, 155-196.
#' @return `params_arcsin(.)` and `arc(.)` return a list of the following values:
#' ```
#'   $ method    'arcsin'
#'   $ tau       'x' (total raw score)
#'   $ A         slope scaling constant
#'   $ B         slope scaling constant
#'   $ K         number of items
#'   $ tau0      value of argument [tau0]
#'   $ s0        value of argument [s0]
#'   $ g0        anchor point on the intermediate scale [g(tau0)]
#'   $ loss      reporting scale value mapped onto by total raw score of 0
#'   $ hoss      reporting scale value mapped onto by total raw score of K
#'   $ s.sem     desired SEM of reported scores [s]
#'   $ g.sem     estimated SEM of intermediate scale [g(tau)]
#'   $ tau.min   0
#'   $ tau.max   K
#'   $ tau.loss  0
#'   $ tau.hoss  K
#' ```
#' \cr `scale_arcsin(.)` returns a list of the following values:
#' ```
#'   $ s       Numeric vector of reportable scaled values of [tau]
#'   $ u       Numeric vector of unprocessed scaled values of [tau]
#'   $ params  The list of scaling parameters returned by params_arcsin(.)
#' ```
#' @export
arcin_scaling_method <- function() {utils::help("arcsin_scaling_method", package = "ptp")}

#' @describeIn arcin_scaling_method Calculates parameters used to conduct an arcsin variance equalizing scaling transformation of total raw scores.
#' \cr\cr The arcsin variance equalizing transformation method  of scaling uses an intermediate step between total raw scores (\eqn{ x }) and unprocessed scaled scores (\eqn{ u }) as \deqn{ g( x ) = \frac{ 1 }{ 2 } \left( \sqrt{ \sin^{ -1 } \frac{ x }{ K + 1 }} + \sqrt{ \sin^{ -1 } \frac{ x + 1 }{ K + 1 }} \right)} where \eqn{ K } is the maximum total raw score.
#' \cr\cr In this transformation, \eqn{ g( x ) } conditional on true (total raw) score (or \eqn{ x^{ \prime } }) is distributed \deqn{ g( x ) | x^{ \prime } \sim N \left( \sin^{ -1 } x^{ \prime }, \frac{ 1 }{ 4K + 2  } \right) } and the standard error of measurement for \eqn{ g( x ) } is \deqn{ sem_{ g( x ) } = \left( 1 -  \frac{ 1 }{ \sigma_G^2 \left( 4K + 2 \right) } \right) / \sqrt{ 4K + 2 } } where \eqn{ \sigma_G^2 } is the variance of the random variable \eqn{G} instantiated as \eqn{ g( x ) } and can be estimated as the sample variance of \eqn{ g( x ) }.
#' \cr\cr Finally, \eqn{ g(x) } is transformed to unprocessed scaled scores (\eqn{ u }) as \eqn{ u = A g( x ) + B } with \eqn{ A = sem_s / sem_{ g( x ) } } and \eqn{ B = s_0 - A g( x_0 ) } where
#' \tabular{lrll}{
#'      \tab \eqn{ sem_s }    \tab    \tab is the desired standard error of measurement on the reporting scale (supplied in the argument `sem.s`), \cr
#'      \tab                  \tab    \tab                                                                                                         \cr
#'      \tab \eqn{ s_0 }      \tab    \tab is a fixed value on the reporting scale (supplied in the argument s0), and                              \cr
#'      \tab                  \tab    \tab                                                                                                         \cr
#'      \tab \eqn{ g( X_0 ) } \tab    \tab is the arcsin transformed value of a fixed value of total raw score (supplied in the argument `x0`).
#' }
#' @export
params_arcsin <- function(tau, tau.lab, K, tau0, s0, s.sem) {
  g      <- ptp::g_of_tau(tau, K)                                                                                        # calculate the intermediate step
  vg     <- ptp::var0(g)                                                                                                 # get the variance of the result
  K2     <- 4 * K + 2                                                                                                    # transformation of K used to calculate the SEM of g
  g.sem  <- (1 - (1 / (vg * K2))) / base::sqrt(K2)                                                                       # SEM of g as given in Jarjoura (1985)
  g0     <- ptp::g_of_tau(tau0, K)                                                                                       # intermediate form of the scale anchor point
  A      <- s.sem / g.sem                                                                                                # slope scaling constant is the ratio of desired SEM to observed SEM
  B      <- s0 - A * g0                                                                                                  # intercept scaling constant is the reportable scaled score anchor point
  params <- base::list(method = "arcsin", tau = tau.lab, A = A, B = B, K = K, tau0 = tau0, s0 = s0, g0 = g0,             # store scaling parameters
                       loss = NULL, hoss = NULL, s.sem = s.sem, g.sem = g.sem, tau.min = 0, tau.max = K, tau.loss = 0,   #   ...
                       tau.hoss = K)                                                                                     #   ...
  params$loss <- base::round(ptp::tau2u(0, params))                                                                      # transform the reportable scaled score loss
  params$hoss <- base::round(ptp::tau2u(K, params))                                                                      # transform the reportable scaled score hoss
  params
}

#' @describeIn arcin_scaling_method Scales `tau` / \eqn{ \tau } by calling `params_arcsin(.)` and using the resulting scaling parameters to calculate unprocessed scaled scores (\eqn{ u }) and reportable scaled scores (\eqn{ s }).
#' @export
scale_arcsin <- function(tau, tau.lab, K, tau0, s0, s.sem) {
  params <- ptp::params_arcsin(tau, tau.lab, K, tau0, s0, s.sem)                                                         # get the arcsin scaling parameters for the given values
  u <- ptp::tau2u(tau, params)                                                                                           # convert total raw score to unprocessed scale score
  s <- ptp::u2s(u, params)                                                                                               # convert unprocessed scaled scores to reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @describeIn arcin_scaling_method An alias for `params_arcsin`.
#' @export
arc <- params_arcsin
