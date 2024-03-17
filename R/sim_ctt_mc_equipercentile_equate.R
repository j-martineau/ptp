#' @encoding UTF-8
#' @family ctt_mc
#' @family equating
#' @family equipercentile_equating
#' @title Conduct Equivalent Groups Equipercentile Equating of Total Raw Scores with Non-presmoothed an Loglinear-Presmoothed Frequency Distributions and Linear Interpolation of Percentile Ranks
#' @inheritParams sim_xs
#' @inheritParams ctt_equipercentile_equate
#' @return The return value of \code{\link{eqp_equate}} plus another list element containing the simulate settings specified in this function's arguments/
#' @export
sim_ctt_mc_equipercentile_equate <- function(ni = 50, np = 10000, rt = 1, mt = c(0, 0), st = c(1, 1), gt = c(0, 0), rb = 0.95, mb = c(-0.1, 0.1), sb = c(1, 1), gb = c(-0.1, 0.1), D = 1.702, m = 3, quiet = F, plot = T, dir = getwd(), sub.dir = "Equipercentile_Equating", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  ptp::say("Generate IRT parameters, generate item responses, and perform an equipercentile equating")                                                                                   # user update
  D  <- ptp:::D_value(D)                                                                                                                                                                 # validate arg
  xs <- ptp::sim_xs(ni = ni, np = np, rt = rt, mt = mt, st = st, gt = gt, rb = rb, mb = mb, sb = sb, gb = gb, D = D, quiet = quiet)                                                      # simulate total raw scores
  xr <- ptp::atoms(xs$x1)                                                                                                                                                                # extract ref-form total raw scores
  xn <- ptp::atoms(xs$x2)                                                                                                                                                                # extract new-form total raw scores
  y  <- ptp::ctt_equipercentile_equate(xr, xn, m = m, plot = plot, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi, ni = ni) # conduct the equating
  base::c(y, base::list(sim.settings = base::list(ni = ni, np = np, rt = rt, mt = mt, st = st, gt = gt, rb = rb, mb = mb, sb = sb, gb = gb, D = D, m = m)))                              # store the results and the simulation settings
}
