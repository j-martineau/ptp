#' @encoding UTF-8
#' @family ctt
#' @family mc
#' @family xpl
#' @family sim
#' @family ctt_vs_2pl
#' @title Comparison of Basic CTT and 2PL Values
#' @description Simulates 2PL model data, estimates a 2PL model, calculates item statistics, builds parameter recovery and item-statistics scatterplots, and returns the resulting data if requested.
#' @inheritParams sim_2pl
#' @inheritParams plotting_args
#' @param return Logical scalar indicating whether to return the resulting data.
#' @return `NULL` when `return = F`. Otherwise, returns a list of two data frames with the following structure:
#' ```
#'   $ X          [np] by [ni] dichotomous item score matrix
#'   $ persons    Data frame of person values
#'     $ t          known person theta-parameter
#'     $ t.hat      estimated person theta-parameter
#'     $ x          person total raw score
#'   $ items      Data frame of item statistics
#'     $ b          known item b-parameter
#'     $ a          known item a-parameter
#'     $ b.hat      estimated item b-parameter
#'     $ a.hat      estimated item a-parameter
#'     $ p          item p-value
#'     $ r.pbis     item-total point-biserial correlation
#'     $ r.bis      item-total biserial correlation
#' ```
#' @export
sim_ctt_vs_2pl <- function(np = 20000, ni = 200, mt = 0, st = 1, gt = 0, rab = 0.85, mb = 0, sb = 1.25, gb = 0, ma = 0, sa = 0.2, D = 1.702, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "CTT vs 2PL", h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {ptp::say("SIMULATE 2PL DATA FOR ", np, " PERSONS AND ", ni, " ITEMS")}
  pars <- ptp::sim_2pl(np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, D = D, quiet = quiet)
  X <- pars$X
  x <- pars$x
  e <- ptp::est_2pl(X, D = D, quiet = quiet)
  y <- base::list(
    X       = X,
    persons = tibble::tibble(t = pars$t, t.hat = e$t, x = x),
    items   = tibble::tibble(b = pars$b, a = pars$a, b.hat = e$b, a.hat = e$a, p = NA, r.pbis = NA, r.bis = NA)
  )
  if (!quiet) {ptp::say("Calculate item statistics")}
  for (i in 1:ni) {
    if (!quiet & i %% 10 == 1) {ptp::say(".")}
    ix <- X[ , i]
    y$items$p[i]      <- base::mean(ix)
    y$items$r.bis[i]  <- polycor::polyserial(x, ix)
    y$items$r.pbis[i] <- stats::cor(x, ix)
  }
  if (plot) {
    test <- ptp::p0("MC Test with ", ni, " Items (simulated via 2PL)")
    abb <- ptp::p0("MC test with ", ni, " items (sim via 2PL)")
    ptp::plot_ctt_vs_2pl(test, abb, y, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)
  }
  y
}


