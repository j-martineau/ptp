#' @encoding UTF-8
#' @family scaling
#' @title Copy the Complete Lookup Table or an Extract of the Lookup Table
#' @param x The result of call to \code{\link{sim_ideal}}, \code{\link{sim_spikes}}, or \code{\link{sim_gaps}}.
#' @param except Logical scalar indicating whether to copy the entire lookup table (`FALSE`) vs. the first nine lines of the lookup table, a row consisting of vertical ellipsis characters, and the last nine rows of the lookup table (`TRUE`).
#' @return `NULL` (called for side effect of copying a value to the clipboard).
clip_lookup <- function(scale, excerpt = TRUE) {
  lookup <- scale$lookup                                                                                                 # get the lookup table
  nr <- base::nrow(lookup)                                                                                               # get the number of rows
  nc <- base::ncol(lookup)                                                                                               # get the number of columns
  top <- lookup[       1:9 , ]                                                                                           # get the first nine rows
  bot <- lookup[(nr - 8):nr, ]                                                                                           # get the last nine rows
  dots <- lookup[1, ]                                                                                                    # get a single row
  dots[1, 1:nc] <- "⋮"                                                                                                   # and replace its values with a vertical ellipsis
  lookup <- rbind(top, dots, bot)                                                                                        # row bind the first nine rows, the row of vertical dots, and the last nine rows
  clipr::write_clip(lookup)                                                                                              # write the result to the clipboard
}

#' @encoding UTF-8
#' @family scaling
#' @title Linearly Transform Underlying Score Scale Values to Unfinished (Unrounded, Unbounded) Scaled Score Values
#' @description Linearly transforms underlying score scale values (\eqn{\tau}) to unfinished (unrounded, unbounded) scaled score values (\eqn{u}) as \eqn{u=A\tau+B} where the value of \eqn{A} is `AB$A` and the value of \eqn{B} is `AB$B`.
#' @param tau Numeric vector of underlying score scale values (\eqn{tau})
#' @param params List resulting from a call to \code{\link{params_loss_hoss}}, \code{\link{params_piecewise}}, \code{\link{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, \code{\link{params_mean_sd}}.
#' @return A numeric vector of length `length(tau)`.
#' @export
tau2u <- function(tau, params) {
  if (params$type != "piecewise") {
    if      (params$type == "mean_sd"   ) {u <- params$s.mn + params$s.sd * (tau - params$tau.mn) / params$tau.sd}
    else if (params$type == "point_mean") {u <- params$s.mn + params$A * (tau - params$tau.mn)}
    else                                  {u <- params$B + params$A * tau}
  } else {
    u <- base::rep(NA_real_, base::length(tau))
    N <- base::length(params$tau.anchors)
    for (i in 1:N) {
      j <- tau >= params$tau.lefts[i] & tau <= params$tau.rights[i]
      j[base::is.na(j)] <- F
      u[j] <- params$Bs[i] + params$As[i] * tau[j]
    }
  }
  u
}

#' @encoding UTF-8
#' @family scaling
#' @title Transform Unfinished (Unrounded, Unbounded) Scaled Score Values to Reportable Scaled Score Values
#' @description Transforms unfinished (unrounded, unbounded) scaled score values (\eqn{u}) to reportable scaled score values (\eqn{s}) as `s = round(min(hoss, (loss, u)))`.
#' @param u Numeric vector of unfinished (unrounded, unbounded) score values \eqn{t}.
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
#' @param tau Numeric vector of underlying score scale values (\eqn{\tau}).
#' @param loss,hoss Positive integer scalars less giving the lower and upper bounds on reportable scaled scores, respectively (`loss` must be less than `hoss`).
#' @param p.loss,p.hoss Numeric scalar proportions specifying the degree of capping (`p.loss < 0`, `p.hoss < 0`) or expansion (`p.loss > 0`, `p.hoss > 0`) of the reportable score scale on the bottom and top ends, respectively.
#' @param tau.min,tau.max Numeric scalar minimum and maximum underlying score scale value, respectively. `t.max` and `t.max` are ignored when `p.loss < 0` and `p.hoss < 0`, respectively. Default values are the minimum and maximum non-infinite observed scores on the underlying score scale. However, the observed values may not give enough range. For example, it may be desirable to anchor the scale to a score of zero on the bottom end and/or a perfect score on the top end, but it is possible that those scores are not observed.
#' @export
tau_loss <- function(tau, p.loss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}
  if (p.loss < 0) {stats::quantile(tau, base::abs(p.loss))} else {tau.min - p.loss * (tau.max - tau.min)}
}

#' @rdname tau_loss
#' @export
tau_hoss <- function(tau, p.hoss, tau.min, tau.max) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}
  if (p.hoss < 0) {stats::quantile(tau, 1 - base::abs(p.hoss))} else {tau.max + p.hoss * (tau.max - tau.min)}
}

#' @encoding UTF-8
#' @name loss_hoss
#' @family scaling
#' @title Calculate Simple `loss`- and `hoss`-Based Linear Scaling Parameters
#' @description Calculates simple linear scaling constants based on specification of lowest and highest observable (reportable) scaled score values (`loss` and `hoss`, respectively).
#' \cr\cr The slope and intercept scaling constants are calculated as
#' ```
#'   A = (hoss-loss) / (tau.hoss - tau.loss)
#'
#'   B = loss - A * tau.loss`
#' ```
#' Where `tau.loss` and `tau.hoss` are calculated as described in the *mapping* `loss` *onto* `tau` and the *mapping* `hoss` *onto* `tau` sections.
#' @inheritParams tau_loss
#' @param loss,hoss Positive integer scalars less giving the lower and upper bounds on reportable scaled scores, respectively (`loss` must be less than `hoss`).
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return A list of the following values
#' ```
#'   $type     ... type of scaling ('loss_hoss')
#'   $A        ... slope scaling constant
#'   $B        ... intercept scaling constant.
#'   $loss     ... value of argument [loss]
#'   $hoss     ... value of argument [hoss]
#'   $p.loss   ... value of argument [p.loss]
#'   $p.hoss   ... value of argument [p.hoss]
#'   $tau.min  ... value of argument [tau.min]
#'   $tau.max  ... value of argument [tau.max]
#'   $tau.loss ... calculated value of [tau.loss]
#'   $tau.hoss ... calculated value of [tau.hoss]
#' ```
#' @export
params_loss_hoss <- function(tau, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)
  tau.hoss <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)
  A <- (hoss - loss) / (tau.hoss - tau.loss)
  B <- loss - A * tau.loss
  base::list(type = "loss_hoss", A = A, B = B, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss)
}

#' @describeIn loss_hoss Scales `tau` by calling `params_loss_hoss` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_loss_hoss <- function(tau, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  params <- ptp::params_loss_hoss(tau, loss, hoss, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  u      <- ptp::tau2u(tau, params)
  s      <- ptp::u2s(u, params)
  base::list(s = s, u = u, params = params)
}

#' @encoding UTF-8
#' @family scaling
#' @name piecewise
#' @title Calculate Piecewise Scaling Parameters
#' @description Create scaling parameters for converting underlying scores to scaled scores resulting in `N+1` joined line segments bounded by `loss`, `hoss`, and `N` anchor points between them.
#' \cr\cr The starting point of the `i`\eqn{^{th}} segment is the `(x, y)` pair `(tau.anchors[i-1], s.anchors[i-1])` and its ending point is the `(x, y)` pair `(tau.anchors[i], s.anchors[i])`.
#' \cr\cr Note that for the `1`\eqn{^{st}} segment, the starting point is the `(x, y)` pair `(tau.anchors[0], s.anchors[0])`, which is defined as `(tau.loss, loss)` where `tau.loss` is calculated as described in the section *mapping* `loss` *onto* `tau`.
#' \cr\cr Note also that for the `(N+1)`\eqn{^{th}} segment, the ending point is the `(x, y)` pair `(tau.anchors[N+1], s.anchors[N+1])` which is defined as `(tau.hoss, hoss)` where `tau.hoss` is calculated as described in the section *mapping* `hoss` *onto* `tau`.
#' \cr\cr The slope and intercept scaling constants for arbitrary segment [i] are calculated as:
#' ```
#'   A = (s.anchors[i] - s.anchors[i-1]) / (t.anchors[i] - t.anchors[i-1])
#'
#'   B = s.anchors[i-1] - A * t.anchors[i - 1]
#' ```
#' Therefore, for a hypothetical piecewise scaling with `5` anchor points (not including `loss` and `hoss`), the calculation of `A` and `B` scaling constaints for each of the `N+1` resulting segments is as follows:
#' \tabular{cccll}{
#'     SEGMENT   \tab                                                                           \tab                                         \cr
#'     NUMBER    \tab   SLOPE SCALING CONSTANT                                                  \tab   INTERCEPT SCALING CONSTANT            \cr
#'     `1`       \tab   `A = (s.anchors[1] - loss) / (tau.anchors[1] - tau.loss)`               \tab   `B = loss - A * tau.loss`             \cr
#'     `2`       \tab   `A = (s.anchors[2] - s.anchors[1]) / (tau.anchors[2] - tau.anchors[1])` \tab   `B = s.anchors[1] - A * t.anchors[1]` \cr
#'     `3`       \tab   `A = (s.anchors[3] - s.anchors[2]) / (tau.anchors[3] - tau.anchors[2])` \tab   `B = s.anchors[2] - A * t.anchors[2]` \cr
#'     `4`       \tab   `A = (s.anchors[4] - s.anchors[3]) / (tau.anchors[4] - tau.anchors[3])` \tab   `B = s.anchors[3] - A * t.anchors[3]` \cr
#'     `5`       \tab   `A = (s.anchors[5] - s.anchors[4]) / (tau.anchors[5] - tau.anchors[4])` \tab   `B = s.anchors[4] - A * t.anchors[4]` \cr
#'     `6`       \tab   `A = (hoss - s.anchors[5]) / (tau.hoss - tau.anchors[5])`               \tab   `B = s.anchors[5] - A * t.anchors[5]`
#' }
#' Where `tau.loss` and `tau.hoss` are calculated as described in the *mapping* `loss` *onto* `tau` and the *mapping* `hoss` *onto* `tau` sections.
#' @inheritParams tau_loss
#' @param t.anchors Vector of `N` values on the underlying score scale (\eqn{\tau}) to be mapped to the scaled score values in the corresponding elements of `s`.
#' @param s.anchors Vector of `N` values on the scaled score scale mapped onto by the corresponding values of `t`.
#' @inheritSection tau_loss Mapping `loss` onto `tau`
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return A list of the following values
#' ```
#'   $type        ... type of scaling ('piecewise')
#'   $As          ... vector of [N+1] slope scaling constants
#'   $Bs          ... vector of [N+1] intercept scaling constants
#'   $loss        ... value of argument [loss]
#'   $hoss        ... value of argument [hoss]
#'   $p.loss      ... value of argument [p.loss]
#'   $p.hoss      ... value of argument [p.hoss]
#'   $tau.min     ... value of argument [tau.min]
#'   $tau.max     ... value of argument [tau.max]
#'   $tau.loss    ... calculated value of [tau.loss]
#'   $tau.hoss    ... calculated value of [tau.hoss]
#'   $s.anchors   ... value of argument [s.anchors]
#'   $tau.lefts   ... vector of [N+1] left-edge values of tau (by segment)
#'   $tau.rights  ... vector of [N+1] right-edge values of tau (by segment)
#'   $tau.anchors ... value of argument [tau.anchors]
#' ```
#' @export
params_piecewise <- function(tau, tau.anchors, s.anchors, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)
  tau.hoss <- ptp::calc_tau_hoss(tau, p.hoss, tau.min, tau.max)
  N        <- base::length(tau.anchors)
  As       <- Bs <- tau.lefts <- tau.rights <- base::rep(NA_real_, N + 1)
  for (i in 1:(N + 1)) {
    sLeft         <- ptp::fork(i == 1,     loss,   s.anchors[i - 1])  ;  sRight   <- ptp::fork(i == N + 1,     hoss,   s.anchors[i])
    tauLeft       <- ptp::fork(i == 1, tau.loss, tau.anchors[i - 1])  ;  tauRight <- ptp::fork(i == N + 1, tau.hoss, tau.anchors[i])
    As[i]         <- (sRight - sLeft) / (tauRight - tauLeft)
    Bs[i]         <- sLeft - As[i] * tauLeft
    tau.lefts[i]  <- tauLeft
    tau.rights[i] <- tauRight
  }
  base::list(type = "piecewise", As = As, Bs = Bs, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss, s.anchors = s.anchors, tau.lefts = tau.lefts, tau.rights = tau.rights, tau.anchors = tau.anchors)
}

#' @describeIn piecewise Scales `tau` by calling `params_piecewise` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_piecewise <- function(tau, tau.anchors, s.anchors, loss, hoss, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  params <- ptp::params_piecewise(tau, tau.anchors, s.anchors, loss, hoss, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  u      <- ptp::tau2u(tau, params)
  s      <- ptp::u2s(u, params)
  base::list(s = s, u = u, params = params)
}

#' @encoding UTF-8
#' @name point_point
#' @family scaling
#' @title Calculate Linear Scaling Parameters for Two Anchor Points
#' @description Create scaling parameters for converting underlying scores to scaled scores such that two given points on the underlying score scale map to two given points on the reporting score scale.
#' \cr\cr Slope and intercept scaling constants are calculated as
#' ```
#'   A = (s.anchors[2] - s.anchors[1]) / (tau.anchors[2] - tau.anchors[1])
#'
#'   B = s.anchors[1] - A * tau.anchors[1]
#' ```
#' where the lowest and highest observable scaled scores (`loss` and `hoss`, respectively) are calculated as
#' ```
#'   loss = B + A * tau.loss
#'
#'   hoss = B + A * tau.hoss
#' ```
#' Where `tau.loss` and `tau.hoss` are calculated as described in the *mapping* `loss` *onto* `tau` and the *mapping* `hoss` *onto* `tau` sections.
#' @inheritParams tau_loss
#' @param tau.anchors Vector of `2` values on the underlying score scale (\eqn{\tau}) to be mapped to the scaled score values in the corresponding elements of `s.anchors`.
#' @param s.anchors Vector of `2` values on the scaled score scale mapped onto by the corresponding values of `tau.anchors`.
#' @inheritSection tau_loss Mapping `loss` onto `tau`
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return A list of the following values
#' ```
#'   $type        ... type of scaling ('point_point')
#'   $A           ... scalar slope scaling constant
#'   $B           ... scalar intercept scaling constant
#'   $loss        ... calculated value of [loss]
#'   $hoss        ... calculated value of [hoss]
#'   $p.loss      ... value of argument [p.loss]
#'   $p.hoss      ... value of argument [p.hoss]
#'   $tau.min     ... value of argument [tau.min]
#'   $tau.max     ... value of argument [tau.max]
#'   $tau.loss    ... calculated value of [tau.loss]
#'   $tau.hoss    ... calculated value of [tau.hoss]
#'   $s.anchors   ... value of argument [s.anchors]
#'   $tau.anchors ... value of argument [tau.anchors]
#' ```
#' @export
params_point_point <- function(tau, tau.anchors, s.anchors, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)
  tau.hoss <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)
  A <- (s.anchors[2] - s.anchors[1]) / (tau.anchors[2] - tau.anchors[1])
  B <- s.anchors[1] - A * tau.anchors[1]
  loss <- B + A * tau.loss
  hoss <- B + A * tau.hoss
  base::list(type = "point_point", A = A, B = B, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss, s.anchors = s.anchors, tau.anchors = tau.anchors)
}

#' @describeIn point_point Scales `tau` by calling `params_point_point` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_point_point <- function(tau, s.anchors, tau.anchors, p.loss, p.hoss, tau.min = NULL, tau.max = NULL) {
  params <- ptp::params_point_point(tau, s.anchors, tau.anchors, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  u      <- ptp::tau2u(tau, params)
  s      <- ptp::u2s(u, params)
  base::list(s = s, u = u, params = params)
}

#' @encoding UTF-8
#' @family scaling
#' @name point_mean
#' @title Calculate Scaling Parameters for a Reporting Scale with a Specified Mean and an Anchor Point
#' @param tau A vector of scores on the underlying score scale.
#' @param s.mean Numeric scalar mean the reporting score scale should have *for the population of students who took the base form*.
#' @param s.anchor Numeric scalar value of the reporting score scale to anchor the other point on the scale (besides the mean).
#' @param tau.anchor Numeric scalar value of the underlying score scale to anchor the other point on the scale (besides the mean).
#' @inheritParams loss_hoss
#' @inheritSection tau_loss Mapping `loss` onto `tau`
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return A list of the following values
#' ```
#'   $type       ... type of scaling ('point_mean')
#'   $A          ... calculated slope scaling constant
#'   $loss       ... calculated value [s.mean + A * (tau.loss - tau.mean)]
#'   $hoss       ... calculated value [s.mean + A * (tau.hoss - tau.mean)]
#'   $p.loss     ... value of argument [p.loss]
#'   $p.hoss     ... value of argument [p.hoss]
#'   $s.mean     ... value of argument [s.mean]
#'   $tau.min    ... calculated value of [tau.min]
#'   $tau.max    ... calculated value of [tau.max]
#'   $tau.mean   ... observed mean of [tau]
#'   $tau.loss   ... calculated value of [tau.loss]
#'   $tau.hoss   ... calculated value of [tau.hoss]
#'   $s.anchor   ... value of argument [s.anchor]
#'   $tau.anchor ... value of argument [tau.anchor]
#' ```
#' @export
params_point_mean <- function(tau, s.mean, s.anchor, tau.anchor, p.loss, p.hoss) {
  tau.mean <- base::mean(tau[!base::is.infinite(tau)], na.rm = T)
  tau.min  <- base::min( tau[!base::is.infinite(tau)], na.rm = T)
  tau.max  <- base::max( tau[!base::is.infinite(tau)], na.rm = T)
  tau.dist <- tau.anchor - tau.mean
  s.dist   <-   s.anchor -   s.mean
  A        <- s.dist / tau.dist
  tau.loss <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)
  tau.hoss <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)
  loss     <- s.mean + A * (tau.loss - tau.mean)
  hoss     <- s.mean + A * (tau.hoss - tau.mean)
  base::list(type = "point_mean", A = A, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max, tau.mean = tau.mean, tau.loss = tau.loss, tau.hoss - tau.hoss, s.anchor = s.anchor, tau.anchor = tau.anchor)
}

#' @describeIn point_point Scales `tau` by calling `params_point_mean` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_point_mean <- function(tau, s.mean, s.anchor, tau.anchor, p.loss, p.hoss) {
  params <- ptp::params_point_mean(tau, s.mean, s.anchor, tau.anchor, p.loss, p.hoss)
  u      <- ptp::tau2u(tau, params)
  s      <- ptp::u2s(u, params)
  base::list(s = s, u = u, params = params)
}

#' @encoding UTF-8
#' @family scaling
#' @name point_sd
#' @title Calculate Scaling Parameters for a Reporting Scale with a Specified Anchor Point and Standard Deviation
#' @param tau A vector of scores on the underlying score scale.
#' @param s.sd Numeric scalar mean the reporting score scale should have *for the population of students who took the base form*.
#' @param t Numeric scalar value of the underlying score scale to anchor the other point on the scale (besides the mean).
#' @param s Numeric scalar value of the reporting score scale to anchor the other point on the scale (besides the mean).
#' @inheritParams loss_hoss
#' @inheritSection tau_loss Mapping `loss` onto `tau`
#' @inheritSection tau_loss Mapping `hoss` onto `tau`
#' @return A list of the following values
#' ```
#'   $type       ... type of scaling ('point_sd')
#'   $A          ... calculated slope scaling constant
#'   $B          ... calculated intercept scaling constant
#'   $loss       ... calculated value [B + A * tau.loss]
#'   $hoss       ... calculated value [B + A * tau.hoss]
#'   $p.loss     ... value of argument [p.loss]
#'   $p.hoss     ... value of argument [p.hoss]
#'   $tau.sd     ... observed standard deviation of [tau]
#'   $tau.min    ... calculated value of [tau.min]
#'   $tau.max    ... calculated value of [tau.max]
#'   $tau.loss   ... calculated value of [tau.loss]
#'   $tau.hoss   ... calculated value of [tau.hoss]
#'   $s.anchor   ... value of argument [s.anchor]
#'   $tau.anchor ... value of argument [t.anchor]
#' ```
#' @export
params_point_sd <- function(tau, s.sd, tau.anchor, s.anchor, p.loss, p.hoss) {
  tau.sd      <- stats::sd( tau[!base::is.infinite(tau)], na.rm = T)
  tau.min     <- base::min( tau[!base::is.infinite(tau)], na.rm = T)
  tau.max     <- base::max( tau[!base::is.infinite(tau)], na.rm = T)
  tau.0       <- tau.anchor - tau.sd
  s.0         <-   s.anchor -   s.sd
  tau.anchors <- base::c(tau.0, tau.anchor)
  s.anchors   <- base::c(s.0, s.anchor)
  A           <- (s.anchors[2] - s.anchors[1]) / (tau.anchors[2] - tau.anchors[1])
  B           <- s.anchors[1] - A * tau.anchors[1]
  tau.loss    <- ptp::tau_loss(tau, p.loss, tau.min, tau.max)
  tau.hoss    <- ptp::tau_hoss(tau, p.hoss, tau.min, tau.max)
  loss        <- tau.loss * A + B
  hoss        <- tau.hoss * A + B
  base::list(type = "point_sd", A = A, B = B, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.sd = tau.sd, tau.min = tau.min, tau.max = tau.max, tau.loss = tau.loss, tau.hoss = tau.hoss, s.anchor = s.anchor, tau.anchor = tau.anchor)
}

#' @describeIn point_sd Scales `tau` by calling `params_point_sd` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_point_sd <- function(tau, s.sd, tau.anchor, s.anchor, p.loss, p.hoss) {
  params <- ptp::params_point_sd(tau, s.sd, tau.anchor, s.anchor, p.loss, p.hoss)
  u      <- ptp::tau2u(tau, params)
  s      <- ptp::u2s(u, params)
  base::list(s = s, u = u, params = params)
}

#' @encoding UTF-8
#' @family scaling
#' @name mean_sd
#' @title Calculate Scaling Parameters for a Reporting Scale with a Specified Mean and Standard Deviation
#' @param tau A vector of scores on the underlying score scale.
#' @param s.mn,s.sd The mean and standard deviation (respectively) the scaled scores should have *for the population of students who took the base form*.
#' @param n.sd.loss,n.sd.hoss The number of standard deviations below and above the mean where the lowest and highest observable scaled score values (`loss` and `hoss`) should be located, respectively.
#' @return A list of the following values
#' ```
#'   $type      ... type of scaling ('mean_sd')
#'   $loss      ... calculated value [s.mean - n.sd.loss * s.sd]
#'   $hoss      ... calculated value [s.mean + n.sd.hoss * s.sd]
#'   $s.sd      ... value of argument [s.sd]
#'   $s.mean    ... value of argument [s.mean]
#'   $tau.sd    ... observed sd of [tau]
#'   $tau.mean  ... observed mean of [tau]
#'   $n.sd.loss ... value of argument [n.sd.loss]
#'   $n.sd.hoss ... value of argument [n.sd.hoss]
#' ```
#' @export
params_mean_sd <- function(tau, s.mean, s.sd, n.sd.loss, n.sd.hoss = n.sd.loss) {
  loss     <- s.mean - n.sd.loss * s.sd
  hoss     <- s.mean + n.sd.hoss * s.sd
  tau.mean <- base::mean(tau, na.rm = T)
  tau.sd   <- stats::sd(tau, na.rm = T)
  base::list(type = "mean_sd", loss = loss, hoss = hoss, s.sd = s.sd, s.mean = s.mean, tau.sd = tau.sd, tau.mean = tau.mean, n.sd.loss = n.sd.loss, n.sd.hoss = n.sd.hoss)
}

#' @describeIn mean_sd Scales `tau` by calling `params_mean_sd` and using the resulting scaling parameters to calculate unprocessed scaled scores (`u`) and reportable scaled scores (`s`).
#' @export
scale_mean_sd <- function(tau, s.mean, s.sd, n.sd.loss, n.sd.hoss = n.sd.loss) {
  params <- ptp::params_mean_sd(tau, s.mean, s.sd, n.sd.loss, n.sd.hoss = n.sd.loss)
  u      <- ptp::tau2u(tau, params)
  s      <- ptp::u2s(u, params)
  base::list(s = s, u = u, params = params)
}
