#' @encoding UTF-8
#' @family ctt_mc
#' @family ctt_vs_2pl
#' @title Comparison of Basic CTT and 2PL Values
#' @description Simulates 2PL model data, estimates a 2PL model, calculates item statistics, builds parameter recovery and item-statistics scatterplots, and returns the resulting data if requested.
#' @inheritParams sim_2pl
#' @inheritParams plotting_args
#' @param return Logical scalar indicating whether to return the resulting data.
#' @return `NULL` when `return = F`. Otherwise, returns a list of two data frames with the following structure:
#' ```
#'   $ X             [np] by [ni] dichotomous item score matrix
#'   $ persons       Data frame of person values
#'     $ t             known person theta-parameter
#'     $ t.hat         estimated person theta-parameter
#'     $ x             person total raw score
#'   $ items         Data frame of item statistics
#'     $ b             known item b-parameter
#'     $ a             known item a-parameter
#'     $ b.hat         estimated item b-parameter
#'     $ a.hat         estimated item a-parameter
#'     $ p             item p-value
#'     $ r.pbis        item-total point-biserial correlation
#'     $ r.bis         item-total biserial correlation
#'   $ sim.settings  A named list of simulation settings (arguments `np` through `D`)
#' ```
#' @export
sim_ctt_vs_2pl <- function(np = 20000, ni = 200, mt = 0, st = 1, gt = 0, rab = 0.85, mb = 0, sb = 1.25, gb = 0, ma = 0, sa = 0.2, D = 1.702, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "CTT vs 2PL", h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {ptp::say("SIMULATE 2PL DATA FOR ", np, " PERSONS AND ", ni, " ITEMS")}                                                            # user update
  dat <- ptp::sim_2pl(np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, D = D, quiet = quiet) # simulate known values
  X   <- dat$X                                                                                                                                   # extract the item score matrix
  x   <- dat$x                                                                                                                                   # ...and the total raw score vector
  est <- ptp::est_2pl(X, D = D, quiet = quiet)                                                                                                   # estimate the
  y <- base::list(                                                                                                                               # store results...
    X            = X,                                                                                                                            #   ...item score matrix
    persons      = tibble::tibble(t = dat$t, t.hat = est$t, x = x),                                                                              #   ...persons tibble
    items        = tibble::tibble(b = dat$b, a = dat$a, b.hat = est$b, a.hat = est$a, p = NA, r.pbis = NA, r.bis = NA),                          #   ...items tibble
    sim.settings = dat$sim.settings                                                                                                              #   ...simulation settings list
  )                                                                                                                                              #   ...
  if (!quiet) {ptp::say("Calculate item statistics")}                                                                                            # user update
  for (i in 1:ni) {                                                                                                                              # FOR each item
    if (!quiet & i %% 10 == 1) {ptp::say()}                                                                                                      # : user update
    ix <- X[ , i]                                                                                                                                # : get the i-th item score vector
    y$items$p[i]      <- base::mean(ix)                                                                                                          # : calculate and store its p-value
    y$items$r.bis[i]  <- polycor::polyserial(x, ix)                                                                                              # : calculate and store its item-total biserial correlation
    y$items$r.pbis[i] <- stats::cor(x, ix)                                                                                                       # : calculate and store its item-total point-biserial location
  }                                                                                                                                              # END FOR
  if (plot) {                                                                                                                                    # IF a plot is requested
    test <- ptp::p0("MC Test with ", ni, " Items (simulated via 2PL)")                                                                           # : build the plot title
    abb <- ptp::p0("MC test with ", ni, " items (sim via 2PL)")                                                                                  # : build the plot file name prefix
    ptp::plot_ctt_vs_2pl(test, abb, y, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)             # : plot the results
  }                                                                                                                                              # END IF
  y
}


