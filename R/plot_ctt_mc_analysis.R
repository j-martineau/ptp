#' @encoding UTF-8
#' @family ctt_mc
#' @title Plot and Save/Render Simulated Classical Test Theory Analysis Results
#' @description Plot the results of CTT statistical analysis
#' @param x The result of calling \code{\link{analyze_ctt_mc}}.
#' @details Default values of the arguments `h` and `w` assume plots should fit on the left half of a widescreen PowerPoint slide with room for 0.1" margins around the plot.
#' @inheritParams sim_ctt_mc
#' @inheritParams analyze_ctt_mc
#' @inheritParams plotting_args
#' @return `NULL`. Called for side effects of building and saving/rendering plots.
#' @export
plot_ctt_mc_analysis <- function(test, abb, x, m = 4, quiet = F, dir = getwd(), sub.dir = "CTT_MC_Analysis", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {ptp::say("Build, render, and/or save analysis plots")}                                                                             # major user update
  smooths   <- x$smooths                                                                                                                          # list of smoothed option-response frequency curves
  opts      <- x$x$options                                                                                                                        # vector of response options
  alpha     <- ptp::spf("%0.3f", x$alpha)                                                                                                         # Cronbach's alpha formatted to 3 decimals
  SEM       <- ptp::spf("%0.3f", x$SEM)                                                                                                           # testwide standard error of measurement to 3 decimals
  ni        <- x$x$sim.settings$ni                                                                                                                # number of items
  sub       <- ptp::p0("Alpha = ", alpha, "\n  SEM = ", SEM = SEM)                                                                                # subtitle for the testwide analysis plot
  if (!quiet) {ptp::say("| Build raw and smoothed frequency distribution plot")}                                                                  # major user update
  p <- ptp::plot_freq_smooth(test, x$n$x, x$n$n, "x", m = m, quiet = quiet, border = border, cex = cex)                                           # build the testwide frequency plot
  p <- ptp::named_scalar_list(p, "raw_smooth_freqs")                                                                                              # store it in a named scalar list
  ptp::process_plots(p, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi, quiet = T)                                   # for processing
  xlab      <- "percent of maximum x (total raw score)"                                                                                           # x-axis title for item-level plots
  ylab      <- "percent choosing"                                                                                                                 # y-axis title for item-level plots
  nCase     <- ni + 1                                                                                                                             # the number of cases in the item-level plot data frames
  nOpts     <- ptp::N(opts) + 2                                                                                                                   # add two options (omit and not reached)
  OPTS      <- base::c(opts, "o"  , "n" )                                                                                                         # add additional two option labels
  OPTS      <- base::factor(OPTS, OPTS, ordered = T)                                                                                              # make an ordered factor to ensure it displays in correct order
  opts      <- base::c(opts, "Omt", "NR")                                                                                                         # add additional two option labels without single-letter abbreviation
  interval  <- base::floor((ni - 4) / 4)                                                                                                          # the number of cases between response labels superimposed on response frequency curves
  cases0    <- 4 + interval * 0:ni                                                                                                                # way too many cases at the right intervals
  maxCase   <- ni - 4                                                                                                                             # the maximum allowable case (avoids printing on the panel)
  cases0    <- cases0[cases0 <= maxCase]                                                                                                          # get just the cases that exist
  colors    <- ptp::ptp_colors(nOpts)                                                                                                             # color palette
  if (!quiet) {ptp::say("| Build item analysis plots")}                                                                                           # major user update
  for (i in 1:ni) {                                                                                                                               # FOR each item
    if (!quiet) {ptp::say()}                                                                                                                      # : minor user update
    title <- ptp::p0("Item-", i, " CTT Item Analysis")                                                                                            # : build the plot title
    sub <- ptp::.sub_ctt_mc(x, i)                                                                                                                 # : generate the plot subtitle
    x1  <- smooths[[i]]                                                                                                                           # : extract the item's smoothed response frequency curves
    xs  <- 100 * base::rep(x1$x, nOpts) / ni                                                                                                      # : x-axis values (rescaled to 0 through 100 percent), one section per response option
    ys  <- 100 * ptp::atoms(x1[ , 2:base::ncol(x1)])                                                                                              # : y-axis values
    os  <- base::rep(OPTS, each = nCase)                                                                                                          # : response-option case identifiers/labels
    x1  <- tibble::tibble(x = xs, y = ys, Response = os)                                                                                          # : data frame for plotting the response-frequency curves
    for (o in 1:nOpts) {                                                                                                                          # : FOR each response option (to build curve-labeling data frame)
      subX1 <- x1[x1$Response == OPTS[o], ]                                                                                                       # : : get the relevant subset of the response option curves data frame
      cases <- 2 * (o - 1) + cases0                                                                                                               # : : get the cases at which to extract curve labels, offset so different option-labels don't overlap
      cases <- cases[cases <= maxCase]                                                                                                            # : : remove any cases that go beyond the maximum possible case
      subX1 <- subX1[cases, ]                                                                                                                     # : : extract just the selected cases from the data frame subset
      x2    <- ptp::fork(o == 1, subX1, base::rbind(x2, subX1))                                                                                   # : : store the subset of rows in the response-curve labeling data frame
    }                                                                                                                                             # : END FOR
    x1   <- x1[!base::is.na(x1$y), ]                                                                                                              # : remove cases with missing values from the response-curve data frame
    x2   <- x2[!base::is.na(x2$y), ]                                                                                                              # : remove cases with missing values from the response-curve labeling data frame
    brks <- base::seq(0, 100, by = 10)                                                                                                            # : x- and y-axis breaks
    lims <- base::c(0, 100)                                                                                                                       # : x- and y-axis limits
    exps <- ggplot2::expansion(0.03, 0)                                                                                                           # : x- and y-axis expansion (multiplicative, additive)
    p    <- ggplot2::ggplot(data = x1, mapping = ggplot2::aes(x = x, y = y, color = Response, linetype = Response))                               # : initialize the plot with color and line type dependent on response option
    p    <- p + ggplot2::geom_line(linewidth = 0.4, na.rm = T)                                                                                    # : apply lines to the plot to draw the response-frequency curves
    p    <- p + ggplot2::annotate(geom = "label", x = x2$x, y = x2$y, label = x2$Response, hjust = 0.5, vjust = 0.5, color = "white",             # : annotate the plot using the labeling data frame, but in white serve as a background for the colored labels
                                  label.padding = grid::unit(0.05, "lines"), label.r = grid::unit(0.05, "lines")    , na.rm = T     )             # :   ...
    for (o in 1:nOpts) {                                                                                                                          # : FOR each response option (to label the curves)
      x3 <- x2[x2$Response == OPTS[o], ]                                                                                                          # : : get just the applicable section of the response-curve labeling data frame
      p <- p + ggplot2::annotate(geom = "text", x = x3$x, y = x3$y, label = x3$Response, hjust = 0.5, vjust = 0.5, color = colors[o], na.rm = T)  # : : annotate the plot to place the labels on the response-frequency curves
    }                                                                                                                                             # : END FOR
    p <- p + ggplot2::scale_color_manual(values = colors)                                                                                         # : set the color palette
    p <- p + ggplot2::scale_linetype_manual(values = ptp::ptp_linetypes(nOpts))                                                                   # : set the line type palette
    p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = brks, limits = lims, expand = exps)                                                # : set the properties of the x-axis (0 to 100 by 10s, expanded by 2% on each end)
    p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = brks, limits = lims, expand = exps)                                                # : set the properties of the y-axis (ditto)
    p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, x.lab = xlab, y.lab = ylab, border = border, cex = cex)        # : polish the plot appearance
    p <- ptp::named_scalar_list(p, "Item.", i, "_Item_Analysis")                                                                                  # : place it in a named scalar list for processing
    if (!quiet) {ptp::say()}                                                                                                                      # : minor user update
    ptp::process_plots(p, quiet = T, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                                 # : process the plot
    base::rm(p); base::gc()                                                                                                                       # : housekeeping to avoid bogging down with uncollected garbage of large plot objects
  }                                                                                                                                               # END FOR
}

