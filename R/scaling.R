#' @encoding UTF-8
#' @family scaling
#' @title Calculate g(x) for the Arcsin Variance Equalizing Scaling Method
#' @description The arcsin variance equalizing transformation method of scaling uses an intermediate step between total raw scores (\eqn{ x }) and unprocessed scaled scores (\eqn{ u }) as
#' \deqn{ g( x ) = \frac{ 1 }{ 2 } \left( \sqrt{ \sin^{ -1 } \frac{ x }{ K + 1 }} + \sqrt{ \sin^{ -1 } \frac{ x + 1 }{ K + 1 }} \right)}
#' where \eqn{ K } is the maximum total raw score.
#' @section References: Jarjoura, D. (1985). Tolerance intervals for true scores. *Journal of Educational Statistics*, *10*(1), 1-17.
#' \cr\cr               Kolen, M. J. (2006). Scaling and Norming. In R. L. Brennan (Ed.), *Educational Measurement*, 155-196.
#' @param x The result of call to \code{\link{sim_scale}} or \code{\link{sim_twin_scale}}.
#' @param K The maximum total raw score.
#' @return g(x)
#' @export
g_of_x <- function(x, K) {
  term1 <- base::sqrt(base::asin( x      / (K + 1)))
  term2 <- base::sqrt(base::asin((x + 1) / (K + 1)))
  0.5 * (term1 + term2)
}

#' @encoding UTF-8
#' @family scaling
#' @family lookup
#' @title Copy the Complete Lookup Table or an Extract of the Lookup Table
#' @param x The result of call to \code{\link{sim_scale}} or \code{\link{sim_twin_scale}}.
#' @param excerpt Logical scalar indicating whether to copy the entire lookup table (`FALSE`) vs. the first nine lines of the lookup table, a row consisting of vertical ellipsis characters, and the last nine rows of the lookup table (`TRUE`).
#' @return `NULL` (called for side effect of copying a value to the clipboard).
clip_lookup <- function(scale, excerpt = TRUE) {
  lookup <- scale$lookup                                                                                                 # get the lookup table
  if (excerpt) {                                                                                                         # IF only an excerpt should be returned
    nr <- base::nrow(lookup)                                                                                             # : get the number of rows
    nc <- base::ncol(lookup)                                                                                             # : get the number of columns
    top <- lookup[       1:9 , ]                                                                                         # : get the first nine rows
    bot <- lookup[(nr - 8):nr, ]                                                                                         # : get the last nine rows
    dots <- lookup[1, ]                                                                                                  # : get a single row
    dots[1, 1:nc] <- "⋮"                                                                                                 # : and replace its values with a vertical ellipsis
    lookup <- rbind(top, dots, bot)                                                                                      # : row bind the first nine rows, the row of vertical dots, and the last nine rows
  }                                                                                                                      # END IF
  clipr::write_clip(lookup)                                                                                              # write the result to the clipboard
}

#' @encoding UTF-8
#' @family scaling
#' @title Linearly Transform Underlying Score Values to Unprocessed Scaled Scores
#' @description Transforms underlying score values (\eqn{ \tau }) to unprocessed scaled score values (\eqn{ u }).
#' @param tau Numeric vector of underlying score values (\eqn{ \tau })
#' @param params List resulting from a call to \code{\link{params_loss_hoss}}, \code{\link{params_piecewise}}, \code{\link{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, \code{\link{params_mean_sd}}, or \code{\link{params_asin_vet}}.
#' @return A numeric vector of length `length(tau)`.
#' @export
tau2u <- function(tau, params) {
  method <- params$method                                                                                                # extract the scaling method
  tau <- ptp::atoms(tau)                                                                                                 # reduce tau to a naked atomic vector
  if (method == "piecewise") {                                                                                           # IF method is piecewise
    u <- base::rep(NA_real_, base::length(tau))                                                                          # : preallocate unprocessed scaled score vector
    nSegs <- base::length(params$tau0) + 1                                                                               # : get the number of segments to be scaled piecewise
    for (i in 1:nSegs) {                                                                                                 # : FOR each segment
      L <- params$L[i]                                                                                                   # : : get the lower bound of the segment in the tau metric
      R <- params$R[i]                                                                                                   # : : get the upper bound of the segment in the tau metric
      A <- params$A[i]                                                                                                   # : : get the slope scaling constant for the segment
      B <- params$B[i]                                                                                                   # : : get the intercept scaling constant for the segment
      j <- tau >= L & tau <= R                                                                                           # : : index values of tau the lie within the segment
      j[base::is.na(j)] <- F                                                                                             # : : unindex any missing values
      u[j] <- B + A * tau[j]                                                                                             # : : store the unprocessed scaled score values for the indexed values of tau
    }                                                                                                                    # : END FOR
  } else if (method == "arcsin") {                                                                                       # ELSE if method is arcsin
    g <- ptp::g_of_x(tau, params$K)                                                                                      # : calculate intermediate step g(x)
    u <- params$B + params$A * (g - params$g0)                                                                           # : calculate unprocessed scaled scores using formula in Jarjoura
  } else {u <- params$B + params$A * tau}                                                                                # ELSE transform tau directly
  u                                                                                                                      # return the result
}

#' @encoding UTF-8
#' @family scaling
#' @title Transform Unprocessed Scaled Scores to Reportable Scaled Scores
#' @description Transforms unprocessed scaled scores (\eqn{ u }) to reportable scaled scores (\eqn{s}) as `s = round(min(hoss, max(loss, u)))`.
#' @param u Numeric vector of unprocessed scaled scores \eqn{ u }.
#' @param params List resulting from a call to \code{\link{params_loss_hoss}}, \code{\link{params_piecewise}}, \code{\link{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, \code{\link{params_mean_sd}}.
#' @return An integer vector of length `length(u)`.
#' @export
u2s <- function(u, params) {base::as.integer(base::round(base::pmax(params$loss, base::pmin(params$hoss, u))))}

#' @encoding UTF-8
#' @title Calculate Values of `tau` to Be Mapped to `hoss` and `loss`
#' @section Mapping `loss` onto `tau`: `t.loss` is the score on the underlying score scale (`tau`) that is mapped to `loss`. It is calculated as described in the following table:
#' \tabular{ll}{
#'      CONDITION      \tab CALCULATION                                     \cr
#'      `p.loss < 0`   \tab `tau.loss = quantile(tau, abs(p.loss))`         \cr
#'      `p.loss > 0`   \tab `tau.loss = tau.min - p.loss * (tau.max - tau.min)`
#' }
#' This means the following *on the test form for which* `tau.min` *and* `tau.max` *were defined*:
#' \itemize{
#'   \item When `p.loss < 0`, the bottom of the range of reportable scaled scores is capped, ensuring that approximately `(100 * abs(p.loss))` percent of scores will be equal to `loss`.
#'   \item When `p.loss > 0`, the bottom of the range of reportable scaled scores is expanded by `(100 * p.loss)` percent of its original range, ensuring that all scaled scores will be greater than `loss`.
#' }
#' @section Mapping `hoss` onto `tau`: `t.hoss` is the score on the underlying score scale (`tau`) that is mapped to `hoss`. It is calculated as described in the following table:
#' \tabular{ll}{
#'      CONDITION      \tab CALCULATION                                     \cr
#'      `p.hoss < 0`   \tab `tau.hoss = quantile(tau, 1 - abs(p.hoss))`     \cr
#'      `p.hoss > 0`   \tab `tau.hoss = tau.max + p.hoss * (tau.max - tau.min)`
#' }
#' This means the following *on the test form for which* `tau.min` *and* `tau.max` *were defined*:
#' \itemize{
#'   \item When `p.hoss < 0`, the top of the range of reportable scaled scores is capped, ensuring that approximately `(100 * (1 - abs(p.hoss)))` percent of scores will be equal to `hoss`.
#'   \item When `p.hoss > 0`, the top of the range of reportable scaled scores is expanded by `(100 * p.hoss)` percent of its original range, ensuring that all scaled scores will be less than `hoss`.
#' }
#' @param tau Numeric vector of underlying score scale values (\eqn{ \tau }).
#' @param loss,hoss Positive integer scalars less giving the lower and upper bounds on reportable scaled scores, respectively (`loss` must be less than `hoss`).
#' @param p.loss,p.hoss Numeric scalar proportions specifying the degree of capping (`p.loss < 0`, `p.hoss < 0`) or expansion (`p.loss > 0`, `p.hoss > 0`) of the reportable score scale on the bottom and top ends, respectively.
#' @param tau.min,tau.max Numeric scalar minimum and maximum underlying score scale values, respectively. `t.max` and `t.max` are ignored when `p.loss < 0` and `p.hoss < 0`, respectively. Default values are the minimum and maximum non-infinite observed scores on the underlying score scale. However, the observed values may not give enough range. For example, it may be desirable to anchor the scale to a score of zero on the bottom end and/or a perfect score on the top end, but it is possible that those scores are not observed.
#' @export
tau_loss <- function(tau, p.loss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}                            # if no value of tau has been specified as the minimum, make it the minimum observed value
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}                            # if no value of tau has been specified as the maximum, make it the maximum observed value
  if (p.loss < 0) {ptp::atoms(stats::quantile(tau, base::abs(p.loss)))} else {tau.min - p.loss * (tau.max - tau.min)}    # if [p.loss] specifies capping at a quantile, do it, otherwise decrease by [p.loss] times the range of tau
}

#' @rdname tau_loss
#' @export
tau_hoss <- function(tau, p.hoss, tau.min, tau.max) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}                             # if no value of tau has been specified as the minimum, make it the minimum observed value
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}                             # if no value of tau has been specified as the maximum, make it the maximum observed value
  if (p.hoss < 0) {ptp::atoms(stats::quantile(tau, 1 - base::abs(p.hoss)))} else {tau.max + p.hoss * (tau.max - tau.min)} # if [p.hoss] specifies capping at a quantile, do it, otherwise increase by [p.hoss] times the range of tau
}

#' @encoding UTF-8
#' @name loss_hoss
#' @family scaling
#' @title Create a Reporting Scale Anchored by `loss` and `hoss`
#' @description **`params_loss_hoss`** calculates simple linear scaling constants based on specification of lowest and highest observable (reportable) scaled score values (`loss` and `hoss`, respectively).
#' \cr\cr The slope and intercept scaling constants are calculated as
#' ```
#'   A = (hoss-loss) / (tau.hoss - tau.loss)
#'
#'   B = loss - A * tau.loss`
#' ```
#' Where `tau.loss` and `tau.hoss` are calculated as described in the *mapping* `loss` *onto* `tau` and the *mapping* `hoss` *onto* `tau` sections.
#' \cr\cr **`ls`** is an alias for `params_loss_hoss`.
#' \cr\cr **`scale_loss_hoss`** scales `tau` by calling `params_loss_hoss` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @inheritParams tau_loss
#' @param tau.lab Character scalar name of the variable used as \eqn{ \tau } (from `c('x', 't', 'e')` for total raw score \eqn{ x }, theta-hat \eqn{ \hat{ \theta } }, and expected theta-hat at total raw score \eqn{ E \left( \hat{ \theta } | x \right) }, respectively.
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
params_loss_hoss <- function(tau, tau.lab, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}                            # if no [tau.min] was supplied, make it the observed minimum
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}                            # if no [tau.max] was supplied, make it the observed maximum
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)                                                               # calculate value of [tau] to map to [loss]
  tau.hoss <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)                                                               # calculate value of [tau] to map to [hoss]
  A <- (hoss - loss) / (tau.hoss - tau.loss)                                                                             # calculate scaling constants
  B <- loss - A * tau.loss
  base::list(method = "loss-hoss", tau = tau.lab, A = A, B = B, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss)
}

#' @rdname loss_hoss
#' @export
scale_loss_hoss <- function(tau, tau.lab, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  params <- ptp::params_loss_hoss(tau, tau.lab, loss, hoss, p.loss, p.hoss, tau.min, tau.max)                            # get scaling parameters
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @rdname loss_hoss
#' @export
lh <- params_loss_hoss

#' @encoding UTF-8
#' @family scaling
#' @name piecewise
#' @title Create a Reporting Scale with More than Two Anchor Points
#' @description **`params_piecewise`** creates scaling parameters for converting underlying scores to scaled scores resulting in `N+1` joined line segments bounded by `loss`, `hoss`, and `N` anchor points between them.
#' \cr\cr The starting point of the `i`\eqn{^{th}} segment is the `(x, y)` pair `(tau0[i-1], s0[i-1])` and its ending point is the `(x, y)` pair `(tau0[i], s0[i])`.
#' \cr\cr Note that for the `1`\eqn{^{st}} segment, the starting point is the `(x, y)` pair `(tau0[0], s0[0])`, which is defined as `(tau.loss, loss)` where `tau.loss` is calculated as described in the section *mapping* `loss` *onto* `tau`.
#' \cr\cr Note also that for the `(N+1)`\eqn{^{th}} segment, the ending point is the `(x, y)` pair `(tau0[N+1], s0[N+1])` which is defined as `(tau.hoss, hoss)` where `tau.hoss` is calculated as described in the section *mapping* `hoss` *onto* `tau`.
#' \cr\cr The slope and intercept scaling constants for arbitrary segment [i] are calculated as:
#' ```
#'   A = (s0[i] - s0[i-1]) / (tau0[i] - tau0[i-1])
#'
#'   B = s0[i-1] - A * tau0[i - 1]
#' ```
#' Therefore, for a hypothetical piecewise scaling with `5` anchor points (not including `loss` and `hoss`), the calculation of `A` and `B` scaling constaints for each of the `N+1` resulting segments is as follows:
#' \tabular{cll}{
#'     SEGMENT   \tab                                               \tab                              \cr
#'     NUMBER    \tab   SLOPE SCALING CONSTANT                      \tab   INTERCEPT SCALING CONSTANT \cr
#'     `1`       \tab   `A = (s0[1] - loss) / (tau0[1] - tau.loss)` \tab   `B = loss - A * tau.loss`  \cr
#'     `2`       \tab   `A = (s0[2] - s0[1]) / (tau0[2] - tau0[1])` \tab   `B = s0[1] - A * tau0[1]`  \cr
#'     `3`       \tab   `A = (s0[3] - s0[2]) / (tau0[3] - tau0[2])` \tab   `B = s0[2] - A * tau0[2]`  \cr
#'     `4`       \tab   `A = (s0[4] - s0[3]) / (tau0[4] - tau0[3])` \tab   `B = s0[3] - A * tau0[3]`  \cr
#'     `5`       \tab   `A = (s0[5] - s0[4]) / (tau0[5] - tau0[4])` \tab   `B = s0[4] - A * tau0[4]`  \cr
#'     `6`       \tab   `A = (hoss - s0[5]) / (tau.hoss - tau0[5])` \tab   `B = s0[5] - A * tau0[5]`
#' }
#' Where `tau.loss` and `tau.hoss` are calculated as described in the *mapping* `loss` *onto* `tau` and the *mapping* `hoss` *onto* `tau` sections.
#' \cr\cr **`pw`** is an alias for `params_piecewise`.
#' \cr\cr **`scale_piecewise`** scales `tau` by calling `params_piecewise` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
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
params_piecewise <- function(tau, tau.lab, tau0, s0, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}                            # if min value of [tau] is not supplied, make it the min observed value
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}                            # if max value of [tau] is not supplied, make it the max observed value
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)                                                               # calculate the value of [tau] to map to [loss]
  tau.hoss <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)                                                               # calculate the value of [tau] to map to [hoss]
  N        <- base::length(tau0)                                                                                         # get the number of anchor points (one less than the number of segments)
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

#' @rdname piecewise
#' @export
scale_piecewise <- function(tau, tau.lab, tau0, s0, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  params <- ptp::params_piecewise(tau, tau.lab, tau0, s0, loss, hoss, p.loss, p.hoss, tau.min, tau.max)                  # get scaling parameters
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @rdname piecewise
#' @export
pw <- params_piecewise

#' @encoding UTF-8
#' @name point_point
#' @family scaling
#' @title Create a Reporting Scale for Two Anchor Points
#' @description **`params_point_point`** creates scaling parameters for converting underlying scores to scaled scores such that two given points on the underlying score scale map to two given points on the reporting score scale.
#' \cr\cr Slope and intercept scaling constants are calculated as
#' ```
#'   A = (s2 - s1) / (tau2 - tau1)
#'
#'   B = s1 - A * tau1
#' ```
#' where the lowest and highest observable scaled scores (`loss` and `hoss`, respectively) are calculated as
#' ```
#'   loss = B + A * tau.loss
#'
#'   hoss = B + A * tau.hoss
#' ```
#' Where `tau.loss` and `tau.hoss` are calculated as described in the *mapping* `loss` *onto* `tau` and the *mapping* `hoss` *onto* `tau` sections.
#' \cr\cr **`pp`** is an alias for `params_point_point`.
#' \cr\cr **`scale_point_point`** scales `tau` by calling `params_point_point` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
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
#' @export
params_point_point <- function(tau, tau.lab, tau1, tau2, s1, s2, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}                            # if min value of [tau] is not supplied, make it the min observed value
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}                            # if max value of [tau] is not supplied, make it the max observed value
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)                                                               # calculate value of [tau] to be mapped to [loss]
  tau.hoss <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)                                                               # calculate value of [tau] to be mapped to [hoss]
  A <- (s2 - s1) / (tau2 - tau1)                                                                                         # calculate slope scaling constant
  B <- s1 - A * tau1                                                                                                     # calculate intercept scaling constant
  loss <- base::round(B + A * tau.loss)                                                                                  # calculate the value of [loss]
  hoss <- base::round(B + A * tau.hoss)                                                                                  # calculate the value of [hoss]
  base::list(method = "point-point", tau = tau.lab, A = A, B = B, s1 = s1, s2 = s2, tau1 = tau1, tau2 = tau2, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss)
}

#' @rdname point_point
#' @export
scale_point_point <- function(tau, tau.lab, tau1, tau2, s1, s2, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  params <- ptp::params_point_point(tau, tau.lab, tau1, tau2, s1, s2, p.loss, p.hoss, tau.min, tau.max)                  # get scaling parameters
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @rdname point_point
#' @export
pp <- params_point_point

#' @encoding UTF-8
#' @family scaling
#' @name point_mean
#' @title Create a Reporting Scale for a Specified Anchor Point and a Specified Mean
#' @description **`params_point_mean`** calculates scaling parameters for a reporting scale anchored by a specified scaled score value mapped to a specified underlying score value and a specified mean of the reporting scale.
#' Scaling constants are calculated as
#' ```
#'   A = |s0 - s.mn| / |tau0 - mean(tau)|
#'
#'   B = s.mn - A * mean(tau)   WHEN  tau0 > mean(tau)
#'   B = s0   - A * tau0        WHEN  tau0 ≥ mean(tau)
#' ```
#' \cr\cr **`pm`** is an alias for `params_point_mean`.
#' \cr\cr **`scale_point_mean`** scales `tau` by calling `params_point_mean` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @param tau A vector of scores on the underlying score scale.
#' @param s.mn Numeric scalar mean the reporting score scale should have *for the population of students who took the base form*.
#' @param s0 Numeric scalar value of the reporting score scale to anchor the other point on the scale (besides the mean).
#' @param tau0 Numeric scalar value of the underlying score scale to anchor the other point on the scale (besides the mean).
#' @inheritParams loss_hoss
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
#' @export
params_point_mean <- function(tau, tau.lab, s.mn, s0, tau0, p.loss, p.hoss) {
  tau.mn   <- base::mean(tau[!base::is.infinite(tau)], na.rm = T)                                                        # observed mean of non-infinite values of tau
  tau.min  <- base::min( tau[!base::is.infinite(tau)], na.rm = T)                                                        # observed minimum non-infinite value of tau
  tau.max  <- base::max( tau[!base::is.infinite(tau)], na.rm = T)                                                        # observed maximum non-infinite value of tau
  A        <- base::abs(s0 - s.mn) / base::abs(tau0 - tau.mn)                                                            # calculate slope scaling constant
  B        <- ptp::fork(tau0 > tau.mn, s.mn - A * tau.mn, s0 - A * tau0)                                                 # calculate intercept scaling constant
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)                                                               # calculate value of [tau] to map to [loss]
  tau.hoss <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)                                                               # calculate value of [tau] to map to [hoss]
  loss     <- base::round(B + A * tau.loss)                                                                              # calculate value of [loss]
  hoss     <- base::round(B + A * tau.hoss)                                                                              # calculate value of [hoss]
  base::list(method = "point-mean", tau = tau.lab, A = A, B = B, s0 = s0, tau0 = tau0, loss = loss, hoss = hoss, s.mn = s.mn, tau.mn = tau.mn, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss)
}

#' @rdname point_mean
#' @export
scale_point_mean <- function(tau, tau.lab, s.mn, s0, tau0, p.loss, p.hoss) {
  params <- ptp::params_point_mean(tau, tau.lab, s.mn, s0, tau0, p.loss, p.hoss)                                         # get scaling parameters
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @rdname point_mean
#' @export
pm <- params_point_mean

#' @encoding UTF-8
#' @family scaling
#' @name point_sd
#' @title Create a Reporting Scale for a Specified Anchor Point and a Specified Standard Deviation
#' @description **`params_point_sd`** calculates scaling parameters for a reporting scale anchored by a specified scaled score value mapped to a specified underlying score value and a specified standard deviation of the reporting scale.
#' \cr\cr Scaling constants are calculated as
#' ```
#'   A = s.sd / sd(tau)
#'
#'   B = (s0 - s.sd) - A * (tau0 - sd(tau))
#' ```
#' \cr\cr **`ps`** is an alias for `params_point_sd`.
#' \cr\cr **`scale_point_sd`** scales `tau` by calling `params_point_sd` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @param tau A vector of scores on the underlying score scale.
#' @param s.sd Numeric scalar mean the reporting score scale should have *for the population of students who took the base form*.
#' @param tau0 Numeric scalar value of the underlying score scale to anchor a other point on the scale other than the mean.
#' @param s0 Numeric scalar value of the reporting score scale to anchor a other point on the scale other than the mean.
#' @inheritParams loss_hoss
#' @inheritSection tau_loss Mapping `loss` onto `tau`
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return A list of the following values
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
#' @export
params_point_sd <- function(tau, tau.lab, s.sd, tau0, s0, p.loss, p.hoss) {
  tau.sd      <- stats::sd( tau[!base::is.infinite(tau)], na.rm = T)                                                     # sd, min, and max of finite values of [tau]
  tau.min     <- base::min( tau[!base::is.infinite(tau)], na.rm = T)
  tau.max     <- base::max( tau[!base::is.infinite(tau)], na.rm = T)
  A           <- s.sd / tau.sd                                                                                           # calculate scaling constants
  B           <- (s0 - s.sd) - A * (tau0 - tau.sd)
  tau.loss    <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)                                                            # calculate values of [tau] to map to loss and hoss
  tau.hoss    <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)
  loss        <- base::round(tau.loss * A + B)                                                                           # calculate values of [loss] and [hoss]
  hoss        <- base::round(tau.hoss * A + B)
  base::list(method = "point-sd", tau = tau.lab, A = A, B = B, s0 = s0, tau0 = tau0, s.sd = s.sd, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.sd = tau.sd, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss)
}

#' @rdname point_sd
#' @export
scale_point_sd <- function(tau, tau.lab, s.sd, tau0, s0, p.loss, p.hoss) {
  params <- ptp::params_point_sd(tau, tau.lab, s.sd, tau0, s0, p.loss, p.hoss)                                           # get scaling parameters for given values
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @rdname point_sd
#' @export
ps <- params_point_sd

#' @encoding UTF-8
#' @family scaling
#' @name mean_sd
#' @title Create a Reporting Scale for a Specified Mean and a Specified Standard Deviation
#' @description **`params_mean_sd`** calculates scaling parameters for a reporting scale anchored by a specified reporting scale mean and a specified reporting scale standard deviation.
#' \cr\cr Scaling constants are calculated as
#' ```
#'   A = s.sd / sd(tau)
#'
#'   B = (s.mn - s.sd) - A * (mean(tau) - sd(tau))
#' ```
#' \cr\cr **`ms`** is an alias for `params_mean_sd`.
#' \cr\cr **`scale_mean_sd`** scales `tau` by calling `params_mean_sd` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @param tau A vector of scores on the underlying score scale.
#' @param s.mn,s.sd The mean and standard deviation (respectively) the scaled scores should have *for the population of students who took the base form*.
#' @param n.sd.loss,n.sd.hoss The number of standard deviations below and above the mean where the lowest and highest observable scaled score values (`loss` and `hoss`) should be located, respectively.
#' @return A list of the following values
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
#' @export
params_mean_sd <- function(tau, tau.lab, s.mn, s.sd, n.sd.loss, n.sd.hoss = n.sd.loss) {
  loss     <- base::round(s.mn - n.sd.loss * s.sd)                                                                       # calculate loss and hoss
  hoss     <- base::round(s.mn + n.sd.hoss * s.sd)                                                                       #   ...
  tau.mn   <- base::mean(tau, na.rm = T)                                                                                 # calculate mean and sd of tau
  tau.sd   <- stats::sd(tau, na.rm = T)                                                                                  #   ...
  tau.loss <- tau.mn - n.sd.loss * tau.sd                                                                                # calculate values of tau mapping onto loss and hoss
  tau.hoss <- tau.mn + n.sd.hoss * tau.sd                                                                                #   ...
  A        <- s.sd / tau.sd                                                                                              #   ...
  B        <- (s.mn - s.sd) - A * (tau.mn - tau.sd)                                                                                                       # calculate scaling constants
  base::list(method = "mean-sd", tau = tau.lab, A = A, B = B, loss = loss, hoss = hoss, s.mn = s.mn, s.sd = s.sd, tau.sd = tau.sd, tau.mn = tau.mn, tau.loss = tau.loss, tau.hoss = tau.hoss, n.sd.loss = n.sd.loss, n.sd.hoss = n.sd.hoss)
}

#' @rdname mean_sd
#' @export
scale_mean_sd <- function(tau, tau.lab, s.mn, s.sd, n.sd.loss, n.sd.hoss = n.sd.loss) {
  params <- ptp::params_mean_sd(tau, tau.lab, s.mn, s.sd, n.sd.loss, n.sd.hoss = n.sd.loss)                              # get scaling parameters for the given values
  u <- ptp::tau2u(tau, params)                                                                                           # calculate and store unprocessed scaled scores
  s <- ptp::u2s(u, params)                                                                                               # calculate and store reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @rdname mean_sd
#' @export
ms <- params_mean_sd

#' @encoding UTF-8
#' @family scaling
#' @name arcsin
#' @title Calculate Scaling Parameters for a Reporting Scale Based on an arcsine Variance-Equalizing Transformation of Total Raw Scores
#' @description **`params_arcsin`** calculates parameters used to conduct an arcsin variance equalizing scaling transformation of total raw scores.
#' \cr\cr The arcsin variance equalizing transformation method of scaling uses an intermediate step between total raw scores (\eqn{ x }) and unprocessed scaled scores (\eqn{ u }) as
#' \deqn{ g( x ) = \frac{ 1 }{ 2 } \left( \sqrt{ \sin^{ -1 } \frac{ x }{ K + 1 }} + \sqrt{ \sin^{ -1 } \frac{ x + 1 }{ K + 1 }} \right)}
#' where \eqn{ K } is the maximum total raw score.
#' \cr\cr In this transformation, \eqn{ g( x ) } conditional on true (total raw) score (or \eqn{ x^{ \prime } }) is distributed
#' \deqn{ g( x ) | x^{ \prime } \sim N \left( \sin^{ -1 } x^{ \prime }, \frac{ 1 }{ 4K + 2  } \right) }
#' and the standard error of measurement for \eqn{ g( x ) } is
#' \deqn{ sem_{ g( x ) } = \left( 1 -  \frac{ 1 }{ \sigma_G^2 \left( 4K + 2 \right) } \right) / \sqrt{ 4K + 2 } }
#' where \eqn{ \sigma_G^2 } is the variance of the random variable \eqn{G} instantiated as \eqn{ g( x ) } and can be estimated as the sample variance of \eqn{ g( x ) }.
#' \cr\cr Finally, \eqn{ g(x) } is transformed to unprocessed scaled scores (\eqn{ u }) as
#' \deqn{ u = A g( x ) + B }
#' with
#' \deqn{ A = sem_s / sem_{ g( x ) } }
#' and
#' \deqn{ B = s_0 - A g( x_0 ) }
#' where
#' \tabular{lrll}{
#'      \tab \eqn{ sem_s }    \tab    \tab is the desired standard error of measurement on the reporting scale (supplied in the argument `sem.s`), \cr
#'      \tab                  \tab    \tab                                                                                                         \cr
#'      \tab \eqn{ s_0 }      \tab    \tab is a fixed value on the reporting scale (supplied in the argument s0), and                              \cr
#'      \tab                  \tab    \tab                                                                                                         \cr
#'      \tab \eqn{ g( X_0 ) } \tab    \tab is the arcsin transformed value of a fixed value of total raw score (supplied in the argument `x0`).
#' }
#' \cr **`arc`** is an alias for `params_arcsin`.
#' \cr\cr **`scale_arcsin`** scales `tau` / \eqn{ \tau } by calling `params_arcsin` and using the resulting scaling parameters to calculate unprocessed scaled scores (\eqn{ u }) and reportable scaled scores (\eqn{ s }).
#' @section References: Jarjoura, D. (1985). Tolerance intervals for true scores. *Journal of Educational Statistics*, *10*(1), 1-17.
#' \cr\cr               Kolen, M. J. (2006). Scaling and Norming. In R. L. Brennan (Ed.), *Educational Measurement*, 155-196.
#' @param x A vector of total raw scores (\eqn{ x }).
#' @param s.sem Numeric scalar desired standard error of measurement of reported scores (\eqn{ sem_s }).
#' @param s0 Integer scalar reportable scaled score used to anchor the scale (\eqn{ s_0 }).
#' @param x0 Integer scalar total raw score mapped to `s0` (\eqn{ x_0 }).
#' @return A list of the following values
#' ```
#'   $ method    'arcsin'
#'   $ tau       'x' (underlying score scale)
#'   $ A         slope scaling constant
#'   $ B         slope scaling constant
#'   $ K         number of items
#'   $ x0        value of argument [x0]
#'   $ s0        value of argument [s0]
#'   $ g0        anchor point on the intermediate scale [g(x0)]
#'   $ loss      reporting scale value mapped onto by total raw score of 0
#'   $ hoss      reporting scale value mapped onto by total raw score of K
#'   $ s.sem     desired SEM of reported scores [s]
#'   $ g.sem     estimated SEM of intermediate scale [g(x)]
#'   $ tau.min   0
#'   $ tau.max   K
#'   $ tau.loss  0
#'   $ tau.hoss  K
#' ```
#' @export
params_arcsin <- function(x, tau.lab, K, x0, s0, s.sem) {
  g      <- ptp::g_of_x(x, K)                                                                                            # calculate the intermediate step
  vg     <- stats::var(g, na.rm = TRUE)                                                                                  # get the variance of the result
  K2     <- 4 * K + 2                                                                                                    # transformation of K used to calculate the SEM of g
  g.sem  <- (1 - (1 / (vg * K2))) / base::sqrt(K2)                                                                       # SEM of g as given in Jarjoura (1985)
  g0     <- ptp::g_of_x(x0, K)                                                                                           # intermediate form of the scale anchor point
  A      <- s.sem / g.sem                                                                                                # slope scaling constant is the ratio of desired SEM to observed SEM
  B      <- s0 - A * g0                                                                                                  # intercept scaling constant is the reportable scaled score anchor point
  params <- base::list(method = "arcsin", tau = tau.lab, A = A, B = B, K = K, x0 = x0, s0 = s0, g0 = g0, loss = NULL, hoss = NULL, s.sem = s.sem, g.sem = g.sem, tau.min = 0, tau.max = K, tau.loss = 0, tau.hoss = K)
  params$loss <- base::round(ptp::tau2u(0, params))                                                                      # transform the reportable scaled score loss
  params$hoss <- base::round(ptp::tau2u(K, params))                                                                      # transform the reportable scaled score hoss
  params
}

#' @rdname arcsin
#' @export
scale_arcsin <- function(x, tau.lab, K, x0, s0, s.sem) {
  params <- ptp::params_arcsin(x, tau.lab, K, x0, s0, s.sem)                                                             # get the arcsin scaling parameters for the given values
  u <- ptp::tau2u(x, params)                                                                                             # convert total raw score to unprocessed scale score
  s <- ptp::u2s(u, params)                                                                                               # convert unprocessed scaled scores to reportable scaled scores
  base::list(s = s, u = u, params = params)
}

#' @rdname arcsin
#' @export
arc <- params_arcsin


