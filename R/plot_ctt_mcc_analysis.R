#' @encoding UTF-8
#' @family ctt
#' @family mc
#' @title Plot and Save/Render Simulated Classical Test Theory Analysis Results
#' @description Plot the results of CTT statistical analysis
#' @param x The result of calling \code{\link{analyze_ctt_mc}}.
#' @details Default values of the arguments `h` and `w` assume plots should fit on the left half of a widescreen PowerPoint slide with room for 0.1" margins around the plot.
#' @inheritParams plot_freq_smooth
#' @inheritParams sim_ctt_mc_problems
#' @inheritParams analyze_ctt_mc
#' @inheritParams process_plots
#' @return `NULL`. Called for side effects of building and saving/rendering plots.
#' @export
plot_ctt_mc_analysis <- function(x, m = 4, border = "black", cex = 1, save = T, print = F, h = 7.3, w = 6.515, dir = getwd(), sub.dir = "ctt_mc_analysis_plots", dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {ptp::say("Build, render, and/or save analysis plots")}                                                                           # major user update
  test     <- x$x$test                                                                                                                           # test name
  prefix   <- x$x$prefix                                                                                                                         # plot file name prefix
  cap      <- ptp::.cap(test)                                                                                                                    # build a plot caption
  smooths  <- x$smooths                                                                                                                          # list of smoothed option-response frequency curves
  opts     <- x$x$options                                                                                                                        # vector of response options
  alpha    <- ptp::spf("%0.3f", x$alpha)                                                                                                         # Cronbach's alpha formatted to 3 decimals
  SEM      <- ptp::spf("%0.3f", x$SEM)                                                                                                           # testwide standard error of measurement to 3 decimals
  ni       <- x$x$settings$ni                                                                                                                    # number of items
  sub      <- ptp::.sub(Alpha = alpha, SEM = SEM)                                                                                                # subtitle for the testwide analysis plot
  lab      <- ptp::.title(x.dist.smooth)                                                                                                         # title for the testwide analysis plot
  xlab     <- ptp::.lab(x)                                                                                                                       # x-axis title for testwide analysis plot
  if (!.quiet) {ptp::say("| Build raw and smoothed frequency distribution plot")}                                                                # major user update
  p        <- ptp::plot_freq_smooth(x$n$x, x$n$n, lab, xlab, m = m, sub = sub, cap = cap, border = border, cex = cex, .quiet = T)                # build the testwide analysis plot
  p        <- ptp::named_scalar_list(p, prefix, "testwide")                                                                                      # place it in a named scalar list for processing
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)         # process it quietly
  base::rm(p); base::gc()                                                                                                                        # housekeeping to avoid bogging down
  xlab     <- ptp::.lab(pct.max.x)                                                                                                               # x-axis title for item-level plots
  ylab     <- ptp::.lab(pct.smooth)                                                                                                              # y-axis title for item-level plots
  nCase    <- ni + 1                                                                                                                             # the number of cases in the item-level plot data frames
  nOpts    <- ptp::N(opts) + 2                                                                                                                   # add two options (omit and not reached)
  OPTS     <- base::c(opts, "o"  , "n" )                                                                                                         # add additional two option labels
  OPTS     <- base::factor(OPTS, OPTS, ordered = T)                                                                                              # make an ordered factor to ensure it displays in correct order
  opts     <- base::c(opts, "Omt", "NR")                                                                                                         # add additional two option labels without single-letter abbreviation
  interval <- base::floor((ni - 4) / 4)                                                                                                          # the number of cases between response labels superimposed on response frequency curves
  cases0   <- 4 + interval * 0:ni                                                                                                                # way too many cases at the right intervals
  maxCase  <- ni - 4                                                                                                                             # the maximum allowable case (avoids printing on the panel)
  cases0   <- cases0[cases0 <= maxCase]                                                                                                          # get just the cases that exist
  colors   <- ptp::ptp_colors(nOpts)                                                                                                             # color palette
  if (!.quiet) {ptp::say("| Build item analysis plots")}                                                                                         # major user update
  for (i in 1:ni) {                                                                                                                              # FOR each item
    if (!.quiet) {ptp::say(".")}                                                                                                                 # : minor user update
    lab <- ptp::p0("Item Analysis for Item ", i)                                                                                                 # : plot title
    sub <- ptp::ctt_mc_subtitles(x, i)                                                                                                           # : generate the plot subtitle
    x1  <- smooths[[i]]                                                                                                                          # : extract the item's smoothed response frequency curves
    xs  <- 100 * base::rep(x1$x, nOpts) / ni                                                                                                     # : x-axis values (rescaled to 0 through 100 percent), one section per response option
    ys  <- 100 * ptp::atoms(x1[ , 2:base::ncol(x1)])                                                                                             # : y-axis values
    os  <- base::rep(OPTS, each = nCase)                                                                                                         # : response-option case identifiers/labels
    x1  <- tibble::tibble(x = xs, y = ys, Response = os)                                                                                         # : data frame for plotting the response-frequency curves
    for (o in 1:nOpts) {                                                                                                                         # : FOR each response option (to build curve-labeling data frame)
      subX1 <- x1[x1$Response == OPTS[o], ]                                                                                                      # : : get the relevant subset of the response option curves data frame
      cases <- 2 * (o - 1) + cases0                                                                                                              # : : get the cases at which to extract curve labels, offset so different option-labels don't overlap
      cases <- cases[cases <= maxCase]                                                                                                           # : : remove any cases that go beyond the maximum possible case
      subX1 <- subX1[cases, ]                                                                                                                    # : : extract just the selected cases from the data frame subset
      x2    <- ptp::fork(o == 1, subX1, base::rbind(x2, subX1))                                                                                  # : : store the subset of rows in the response-curve labeling data frame
    }                                                                                                                                            # : END FOR
    x1   <- x1[!base::is.na(x1$y), ]                                                                                                             # : remove cases with missing values from the response-curve data frame
    x2   <- x2[!base::is.na(x2$y), ]                                                                                                             # : remove cases with missing values from the response-curve labeling data frame
    brks <- base::seq(0, 100, by = 10)                                                                                                           # : x- and y-axis breaks
    lims <- base::c(0, 100)                                                                                                                      # : x- and y-axis limits
    exps <- ggplot2::expansion(0.03, 0)                                                                                                          # : x- and y-axis expansion (multiplicative, additive)
    p    <- ggplot2::ggplot(data = x1, mapping = ggplot2::aes(x = x, y = y, color = Response, linetype = Response))                              # : initialize the plot with color and line type dependent on response option
    p    <- p + ggplot2::geom_line(linewidth = 0.4, na.rm = T)                                                                                   # : apply lines to the plot to draw the response-frequency curves
    p    <- p + ggplot2::annotate(geom = "label", x = x2$x, y = x2$y, label = x2$Response, hjust = 0.5, vjust = 0.5, color = "white",            # : annotate the plot using the labeling data frame, but in white serve as a background for the colored labels
                                  label.padding = grid::unit(0.05, "lines"), label.r = grid::unit(0.05, "lines")   , na.rm = T      )            # :   ...
    for (o in 1:nOpts) {                                                                                                                         # : FOR each response option (to label the curves)
      x3 <- x2[x2$Response == OPTS[o], ]                                                                                                         # : : get just the applicable section of the response-curve labeling data frame
      p <- p + ggplot2::annotate(geom = "text", x = x3$x, y = x3$y, label = x3$Response, hjust = 0.5, vjust = 0.5, color = colors[o], na.rm = T) # : : annotate the plot to place the labels on the response-frequency curves
    }                                                                                                                                            # : END FOR
    p <- p + ggplot2::scale_color_manual(values = colors)                                                                                        # : set the color palette
    p <- p + ggplot2::scale_linetype_manual(values = ptp::ptp_linetypes(nOpts))                                                                  # : set the line type palette
    p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = brks, limits = lims, expand = exps)                                               # : set the properties of the x-axis (0 to 100 by 10s, expanded by 2% on each end)
    p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = brks, limits = lims, expand = exps)                                               # : set the properties of the y-axis (ditto)
    p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, panel = T, border = border, cex = cex)                                             # : polish the plot appearance
    p <- ptp::named_scalar_list(p, prefix, "ia.item.", i)                                                                                        # : place it in a named scalar list for processing
    ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)       # : process the plot quietly (done here to avoid building a massive list of plots for processing at the end)
    base::rm(p); base::gc()                                                                                                                      # : housekeeping to avoid bogging down with uncollected garbage of large plot objects
  }                                                                                                                                              # END FOR
  if (!.quiet) {ptp::say("Done!")}                                                                                                               # major user update
}

#' @describeIn plot_ctt_mc_analysis Simulate, analyze, and plot the results of analysis of a multiple choice (MC) test analyzed via classical test theory (CTT). See \code{\link{sim_ctt_mc}}.
#' @export
sim_plot_ctt_mc_analysis <- function(test = NULL, prefix = NULL, np = 20000, ni = 50, no = 4, mt = 0, st = 1, gt = 0, rab = 0.85, ma = 0, sa = 0.2, mb = 0, sb = 1, gb = 0, D = 1.702, m = 4, border = "black", cex = 1, save = T, print = F, h = 7.3, w = 6.515, dir = getwd(), sub.dir = "ctt_mc_analysis", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "xpl", npar = 2)
  test <- ptp::.test(test, "xpl", npar = 2)
  x <- ptp::sim_ctt_mc(test = test, prefix = prefix, np = np, ni = ni, no = no, mt = mt, st = st, gt = gt, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, D = D, .quiet = .quiet)
  x <- ptp::analyze_ctt_mc(x, m = m, .quiet = .quiet)
  ptp::plot_ctt_mc_analysis(x, m = m, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet)
}

#' @describeIn plot_ctt_mc_analysis Simulate, analyze, and plot the results of analysis of a multiple choice (MC) test with problem items, analyzed via classical test theory (CTT). See \code{\link{sim_ctt_mc_problems}}.
#' @export
sim_plot_ctt_mc_problems <- function(test = NULL, prefix = NULL, np = 20000, ni = 50, no = 4, mt = 0, st = 1, gt = 0, rab = 0.85, ma = 0, sa = 0.2, mb = 0, sb = 1, gb = 0, D = 1.702, m = 4, border = "black", cex = 1, save = T, print = F, h = 7.3, w = 6.515, dir = getwd(), sub.dir = "ctt_mc_problems", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "xpl", npar = 2)
  test <- ptp::.test(test, "xpl", npar = 2)
  x <- ptp::sim_ctt_mc_problems(test = test, prefix = prefix, np = np, ni = ni, no = no, mt = mt, st = st, gt = gt, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, D = D, .quiet = .quiet)
  x <- ptp::analyze_ctt_mc(x, m = m, .quiet = .quiet)
  ptp::plot_ctt_mc_analysis(x, m = m, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet)
}
