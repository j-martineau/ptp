#' @encoding UTF-8
#' @family sim_irt
#' @family xpl
#' @title Generate IRT Data for an Arbitrary Number of Items to Demonstrate the Effects of Item Parameters in Dichotomous IRT Models
#' @description Includes an annotated 1PL, 2PL, and 3PL ICC plot for a random item, a TIF, a CSEM curve, plots demonstrating the effects of differences in item parameters, non-annotated ICCs for all items, and IIFs for all items.
#' @param max.t Optional numeric scalar maximum \eqn{ \theta } value for generating evenly-spaced values in the interval `[-max.t, max.t]`.
#' @param max.b Optional numeric scalar maximum \eqn{ b } value for generating evenly-spaced values in the interval `[-max.b, max.b]`.
#' @param min.a,max.a Optional numeric scalar minimum and maximum \eqn{ a } value for generating evenly-spaced values in the interval `[min.a, max.a]`.
#' @param min.c,max.c Numeric scalar minimum and maximum \eqn{ c } value for generating evenly-spaced values in the interval `[min.c, max.c]`.
#' @inheritParams sim_1pl
#' @inheritParams plotting_args
#' @return A named list containing all arguments necessary to replicate all plots produced by the call to this function.
#' @export
sim_xpl_param_effects <- function(np = 10000, ni = 7, max.t = 4, max.b = 2.5, min.a = 0.5, max.a = 2, min.c = 0, max.c = 0.4, D = 1.702, quiet = F, plot = T, dir = getwd(), sub.dir = "XPL_Param_Effects", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {ptp::say("Simulate 1PL, 2PL, and 3PL Item Parameter Effects")}                                                                                      # user update
  D  <- ptp:::D_value(D)                                                                                                                                           # validate arg
  t  <- ptp::even_ts(D = D, n = np, max.t = max.t)                                                                                                                 # generate evenly spaced thetas, if needed
  b  <- ptp::even_bs(D = D, n = ni, max.b = max.b)                                                                                                                 # generate evenly spaced b values, if needed
  a  <- base::sample(ptp::even_as(D = D, n = ni, min.a = min.a, max.a = max.a), ni)                                                                                # generate evenly spaced a values (and scramble), if needed
  c  <- base::sample(ptp::even_cs(n = ni, min.c = min.c, max.c = max.c), ni)                                                                                       # generate evenly spaced a values (and scramble), if needed
  if (plot) {ptp::plot_xpl_param_effects(max.t, b, a, c, D = 1.702, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)} # if requested, plot the results
  base::list(t = t, b = b, a = a, c = c, D = D)
}
