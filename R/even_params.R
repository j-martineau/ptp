#' @encoding UTF-8
#' @family sim_irt
#' @family xpl_helpers
#' @title Generate Evenly Spaced Known IRT Parameter Values
#' @description Simulates even spaced \eqn{ \theta }-, \eqn{ b }-, \eqn{ a }-, or \eqn{ c }-parameters.
#' @param D IRT scaling constant (default causes an XPL ICC to closely approximates a normal ogive ICC; the other common value is `1`).
#' @param n Number of evenly spaced values to produce.
#' @param max.t The maximum value of \eqn{ \theta } to generate (generated values are evenly spaced in the interval `[-max.t, max.t]`).
#' @param max.b The maximum value of \eqn{ b } to generate (generated values are evenly spaced in the interval `[-max.b, max.b]`).
#' @param min.a,max.a The minimum and maximum values of \eqn{ a } to generate evenly spaced in the interval `[min.a, max.a]`.
#' @param min.c,max.c The minimum and maximum values of \eqn{ c } to generate evenly spaced in the interval `[min.c, max.c]`.
even_params <- function() {utils::help("even_pars", package = "ptp")}

#' @describeIn even_params Generates `n` evenly spaced values in the interval `[-max.t, max.t]`. Defaults to `[-4, 4]` when `D = 1.702` vs. `[-6, 6]` when `D = 1`.
#' @export
even_ts <- function(D = 1.702, n = 10000, max.t = NULL) {
  D     <- ptp:::D_value(D)                                                                                              # validate arg
  max.t <- ptp::fork(base::is.null(max.t), ptp::fork(D == 1, 6, 4), max.t)                                               # IF [max.t] is supplied: take it ELSE IF [D = 1] set to 6 ELSE set to 4 (to account for effect of [D])
  base::seq(from = -max.t, to = max.t, length.out = n)                                                                   # return evenly spaced thetas in the range [-max.t, max.t]
}

#' @describeIn even_params Generates `n` evenly spaced values in the interval `[-max.b, max.b]`. Defaults to `[-2, 2]` when `D = 1.702` vs. `[-3, 3]` when `D = 1`.
#' @export
even_bs <- function(D = 1.702, n = 7, max.b = NULL) {
  D     <- ptp:::D_value(D)                                                                                              # validate arg
  max.b <- ptp::fork(base::is.null(max.b), ptp::fork(D == 1, 3, 2), max.b)                                               # IF [max.b] is supplied: take it ELSE IF [D = 1] set to 3 ELSE set to 2 (to account for effect of [D])
  base::seq(from = -max.b, to = max.b, length.out = n)                                                                   # return evenly spaced [b]s in the range [-max.b, max.b]
}

#' @describeIn even_params Generates `n` evenly spaced values in the interval `[min.a, max.a]`. Defaults to `[0.5, 2.75]` when `D = 1.702` vs. `[0.75, 3]` when `D = 1`.
#' @export
even_as <- function(D = 1.702, n = 7, min.a = NULL, max.a = NULL) {
  D     <- ptp:::D_value(D)                                                                                              # validate arg
  min.a <- ptp::fork(base::is.null(min.a) | base::is.null(max.a), ptp::fork(D == 1, 0.75, 0.50), min.a)                  # IF [min.a] is supplied: take it ELSE IF [D = 1] set to 0.75 ELSE set to 0.50 (to account for effect of [D])
  max.a <- ptp::fork(base::is.null(max.a) | base::is.null(max.a), ptp::fork(D == 1, 3.00, 2.75), max.a)                  # IF [min.a] is supplied: take it ELSE IF [D = 1] set to 3.00 ELSE set to 2.75 (to account for effect of [D])
  base::seq(from = min.a, to = max.a, length.out = n)                                                                    # return evenly spaced [a]s in the range [min.a, max.a]
}

#' @describeIn even_params Generates `n` evenly spaced values in the interval `[min.c, max.c]`.
#' @export
even_cs <- function(n = 7, min.c = 0, max.c = 0.4) {base::seq(from = min.c, to = max.c, length.out = n)}
