#' @encoding UTF-8
#' @family ctt
#' @family xpl
#' @family ctt_vs_2pl
#' @title Comparison of Basic CTT and 2PL Values
#' @description Simulates 2PL model data, estimates a 2PL model, calculates item statistics, builds parameter recovery and item-statistics scatterplots, and returns the resulting data if requested.
#' @param x The result of calling \code{\link{sim_ctt_vs_2pl}}.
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
plot_ctt_vs_2pl <- function(test, abb, x, dir = getwd(), sub.dir = "ctt_vs_2pl", border = "black", shape = 1, size = 0.4, cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, quiet = F) {
  if (!quiet) {ptp::say("BUILD PLOTS COMPARING CTT AND 2PL IRT")}                                                        # user udpate
  ni <- base::ncol(x$X)                                                                                                  # number of items for seting axis scales
  p <- base::list(                                                                                                       # build a named list of plots
    `scatter(t, t-hat)`      = ptp::plot_busy( test, x$persons$t    , x$persons$t.hat, "known θ"         , "θ-hat"           , title = "Known vs. Estimated θ-parameters"                      , border = border, cex = cex,                             quiet = quiet, identity = T),
    `scatter(b, b-hat)`      = ptp::plot_clean(test, x$items$b      , x$items$b.hat  , "known b"         , "b-hat"           , title = "Known vs. Estimated b-parameters"                      , border = border, cex = cex, shape = shape, size = size, quiet = quiet, identity = T),
    `scatter(a, a-hat)`      = ptp::plot_clean(test, x$items$a      , x$items$a.hat  , "known a"         , "a-hat"           , title = "Known vs. Estimated a-parameters"                      , border = border, cex = cex, shape = shape, size = size, quiet = quiet, identity = T),
    `scatter(t, x)`          = ptp::plot_busy( test, x$persons$t    , x$persons$x    , "known θ"         , "x"               , title = "Known θ-parameters vs. Total Raw Scores"               , border = border, cex = cex,                             quiet = quiet, y.lims = base::c(0, ni)),
    `scatter(b, a)`          = ptp::plot_clean(test, x$items$b      , x$items$a      , "known b"         , "known a"         , title = "Known b-parameters vs. Known a-parameters"             , border = border, cex = cex, shape = shape, size = size, quiet = quiet),
    `scatter(t-hat, x)`      = ptp::plot_busy( test, x$persons$t.hat, x$persons$x    , "θ-hat"           , "x"               , title = "Estimated θ-parameters vs. Total Raw Scores"           , border = border, cex = cex,                             quiet = quiet, y.lims = base::c(0, ni)),
    `scatter(b-hat, a-hat)`  = ptp::plot_clean(test, x$items$b.hat  , x$items$a.hat  , "b-hat"           , "a-hat"           , title = "Estimated b-parameters vs. Estimated a-parameters"     , border = border, cex = cex, shape = shape, size = size, quiet = quiet),
    `scatter(p-val, r-pbis)` = ptp::plot_clean(test, x$items$p      , x$items$r.pbis , "p-value"         , "r point-biserial", title = "Item p-values vs. Point-Biserial Correlations"         , border = border, cex = cex, shape = shape, size = size, quiet = quiet, x.lims = 0:1, y.lims = 0:1),
    `scatter(p-val, r-bis)`  = ptp::plot_clean(test, x$items$p      , x$items$r.bis  , "p-value"         , "r biserial"      , title = "Item p-values vs. Biserial Correlations"               , border = border, cex = cex, shape = shape, size = size, quiet = quiet, x.lims = 0:1, y.lims = 0:1),
    `scatter(p-val, b-hat)`  = ptp::plot_clean(test, x$items$p      , x$items$b.hat  , "p-value"         , "b-hat"           , title = "Item p-values vs. Estimated b-parameters"              , border = border, cex = cex, shape = shape, size = size, quiet = quiet, x.lims = 0:1),
    `scatter(r-pbis, r-bis)` = ptp::plot_clean(test, x$items$r.pbis , x$items$r.bis  , "r point-biserial", "r biserial"      , title = "Point-Biserial vs. Biserial Correlations"              , border = border, cex = cex, shape = shape, size = size, quiet = quiet, x.lims = 0:1, y.lims = 0:1),
    `scatter(r-pbis, a-hat)` = ptp::plot_clean(test, x$items$r.pbis , x$items$a.hat  , "r point-biserial", "a-hat"           , title = "Point-Biserial Correlations vs. Estimated a-oarameters", border = border, cex = cex, shape = shape, size = size, quiet = quiet, x.lims = 0:1),
    `scatter(r-bis, a-hat)`  = ptp::plot_clean(test, x$items$r.bis  , x$items$a.hat  , "r biserial"      , "a-hat"           , title = "Biserial Correlations vs. Estimated a-parameters"      , border = border, cex = cex, shape = shape, size = size, quiet = quiet, x.lims = 0:1)
  )
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)      # and process them
}
