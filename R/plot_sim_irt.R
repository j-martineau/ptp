#' @encoding UTF-8
#' @family xpl
#' @family pcm
#' @family gpcm
#' @family sim_irt
#' @title Simulate IRT Data and Plot Item and Test Curves
#' @inheritParams sim_pcm
#' @inheritParams plotting_args
#' @export
plot_irt <- function() {utils::help("plot_irt", package = "ptp")}

#' @describeIn plot_irt Simulate 3-Parameter Logistic IRT Data and Build Associated Plots
#' @export
plot_sim_xpl_all <- function(max.t = 4, np = 100000, ni = 40, mt = 0, st = 1, gt = 0, rab = 0.85, mb = 0, sb = 0.7, gb = 0, ma = 0, sa = 0.2, no = 4, D = 1.702, dir = getwd(), border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, quiet = F) {
  test <- ptp::p0("CR Test with ", ni, " Items")
  abb  <- ptp::p0("CR test with ", ni, " items")
  x    <- ptp::sim_3pl(np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, no = no, D = D, quiet = quiet)
  ptp::plot_xpl_all(test, abb, max.t, x$b, x$a, x$c, D = D, quiet = quiet, dir = dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
}

#' @describeIn plot_irt Simulate Partial Credit Model Data and Build Associated Plots
#' @export
plot_sim_pcm_all <- function(max.t = 4, np = 10000, ni = 12, mt = 0, st = 1, gt = 0, mb = -1, sb = 0.7, gb = 0, D = 1.702, lims.max.x = c(2, 7), m.db = 0.5, s.db = 0.15, inc.overall = T, dir = getwd(), border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, quiet = F) {
  test <- ptp::p0("CR Test with ", ni, " Items (simulated via PCM)")
  abb  <- ptp::p0("CR test with ", ni, " items (sim via PCM)"      )
  x    <- ptp::sim_gpcm(np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, lims.max.x = lims.max.x, m.db = m.db, s.db = s.db, quiet = quiet)
  ptp::plot_pcm_all(test, abb, max.t, x$b, D = D, inc.overall = inc.overall, quiet = quiet, dir = dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
}

#' @describeIn plot_irt Simulate Generalized Partial Credit Model Data and Build Associated Plots
#' @export
plot_sim_gpcm_all <- function(max.t = 4, np = 10000, ni = 12, mt = 0, st = 1, gt = 0, rab = 0.85, mb = -1, sb = 0.7, gb = 0, ma = 0, sa = 0.2, D = 1.702, lims.max.x = c(2, 7), m.db = 0.5, s.db = 0.15, inc.overall = T, dir = getwd(), border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, quiet = F) {
  test <- ptp::p0("CR Test with ", ni, " Items (simulated via GPCM)")
  abb  <- ptp::p0("CR test with ", ni, " items (sim via GPCM)"      )
  x    <- ptp::sim_gpcm(np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, D = D, lims.max.x = lims.max.x, m.db = m.db, s.db = s.db, quiet = quiet)
  ptp::plot_gpcm_all(test, abb, max.t, x$b, x$a, D = D, inc.overall = inc.overall, quiet = quiet, dir = dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
}
