#' @encoding UTF-8
#' @family xpl
#' @title Plot One or More Item Characteristic Curve (TCC), Item Information Function (IIF), Test Characteristic Curve (TCC), Test Information Function (TIF) for an XPL IRT Model (1PL, 2PL, 3PL)
#' @description Builds an ICC or TIF for one or more items given person and item parameters and saves and/or renders the plot to the current device.
#' @inheritParams xpl
#' @param max.t Numeric scalar maximum value of \eqn{ \theta } to plot.
#' @param b Numeric vector of \eqn{ n_i } \eqn{ b }-values
#' @param a Optional numeric vector of \eqn{ n_i } \eqn{ a }-values
#' @param c Optional numeric vector of \eqn{ n_i } \eqn{ c }-values
#' @param item Optional integer scalar item number for which to produce a plot.
#' @param items Logical scalar indicating whether to include individual item contribution curves on the resulting plot.
#' @param across Logical scalar indicating whether to include a curve summing information across items.
#' @param ann Logical scalar indicating whether to annotate the plot with item parameter values.
#' @inheritParams sim_3pl
#' @inheritParams plotting_args
#' @return `NULL`. Called for the side effect of building and saving/rendering a plot.
#' @export
plot_xpl <- function() {utils::help("plot_xpl", package = "ptp")}

#' @describeIn plot_xpl Builds an IIF plot for a single item (with annotation when `.annotate = T`).
#' @export
plot_xpl_icc <- function(test, abb, max.t, b, a = NULL, c = NULL, D = 1.702, ann = F, item = NULL, quiet = F, dir = getwd(), sub.dir = "XPL", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  dot    <- ptp::caller() == "plot_each_xpl_icc"                                                                                             # whether the user update should be just a dot
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                    # infer the xpl IRT model
  npar   <- base::as.integer(base::substr(mod, 1, 1))                                                                                        # number of parameters
  if (!quiet) {if (dot) {ptp::say()} else {ptp::say("Build a ", mod, " item characteristic curve plot")}}                                    # user update
  D      <- ptp:::D_value(D)                                                                                                                 # validate arg
  t      <- ptp::even_ts(max.t = max.t, n = 5000)                                                                                            # generate evenly spaced thetas
  sub    <- ptp:::.sub_xpl_item(b, a = a, c = c, D = D)                                                                                      # build the subtitle
  prob   <- ptp::xpl_icc(t, b, a = a, c = c, D = D)                                                                                          # expected total raw score [x] given theta
  minT   <- ptp::min0(t)                                                                                                                     # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                     # maximum theta value
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                         # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                         # y-axis expansion controls for ggplot2
  data   <- tibble::tibble(x = t, y = prob)                                                                                                  # data tibble needs only x and y
  col    <- ptp::ptp_colors(3)                                                                                                               # get the first 3 ptp-package colors
  p      <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                               # initialize a ggplot
  p      <- p + ggplot2::geom_hline(yintercept = 0:1, color = "grey60", linetype = "22", linewidth = 0.35)                                   # add light grey dashed horizontal reference lines at y = 0 and y = 1
  if (ann) {                                                                                                                                 # IF annotation is specified
    a    <- ptp::fork(ptp::N(a) == 0, 1, a)                                                                                                  # : ensure there is an a-param
    c    <- ptp::fork(ptp::N(c) == 0, 0, c)                                                                                                  # : ensure there is a c-param
    xPad <- 0.01 * (maxT - minT)                                                                                                             # : padding for shifting labels horizontally
    yPad <- 0.01                                                                                                                             # : padding for shifting labels vertically
    x0   <- b                                                                                                                                # : : horz midpoint of a-parameter reference line
    y0   <- (1 + c) / 2                                                                                                                      # : inflection point (vertically)
    yL   <- (c + y0) / 2                                                                                                                     # : midway between c-value and inflection point
    BL   <- ptp::spf("b = %0.3f", b)                                                                                                         # : b-parameter label formatted to 3 decimals
    y1   <- 0  ;  y2 <- y0 - 1.4 * yPad                                                                                                      # : vert start & end points for b-parameter reference line
    x1   <- b  ;  x2 <- b                                                                                                                    # : horz start & end points for b-parameter reference line
    p    <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[2])                                    # : add the b-parameter reference line
    p    <- p + ggplot2::annotate(geom = "text"   , x = x1 + xPad, y = yL, label = BL, color = col[2], hjust = 0, vjust = 0.5)               # : add the b-parameter reference line label
    if (mod != "1PL") {                                                                                                                      # : IF there is an a-parameter
      AL <- ptp::spf("a = %0.3f", a)                                                                                                         # : : a-parameter label to 3 decimals
      y1 <- c + 0.05                                                                                                                         # : : vert start of a-parameter reference line
      y2 <- 0.95                                                                                                                             # : : vert end of a-parameter reference line
      m  <- D * a / 4                                                                                                                        # : : slope of a-paramter reference line
      x1 <- x0 + (y1 - y0) / m                                                                                                               # : : horz start of a-parameter reference line
      x2 <- x0 + (y2 - y0) / m                                                                                                               # : : horz end of a-parameter reference line
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[1])                                    # : : add the a-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - 2.5 * xPad, y = y2 - yPad, label = AL, hjust = 1, vjust = 1, color = col[1])    # : : add the a-parameter label
    }                                                                                                                                        # : END IF
    if (mod == "3PL") {                                                                                                                      # : IF there is a c-parameter
      CL <- ptp::spf("c = %0.3f", c)                                                                                                         # : : c-parameter label to 3 decimals
      y1 <- c  ;  x1 <- minT                                                                                                                 # : : vert and horz start of c-parameter reference line
      y2 <- c  ;  x2 <- b                                                                                                                    # : : vert and horz end of c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[3])                                    # : : add the c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - xPad, y = y1 + yPad, label = CL, hjust = 1, vjust = 0, color = col[3])          # : : add the c-parameter label
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[3])                                    # : : add the c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - xPad, y = y1 + yPad, label = CL, hjust = 1, vjust = 0, color = col[3])          # : : add the c-parameter label
    }                                                                                                                                        # : END IF
  }                                                                                                                                          # END IF
  ipLab <- "inflection\npoint"                                                                                                               # inflection point label
  eqLab <- ptp::fork(mod == "3PL", "P = (1 + c) / 2", "P = 0.5")                                                                             # label for P(x = 1 | theta = b)
  p <- p + ggplot2::geom_line(na.rm = T, color = "black")                                                                                    # add the ICC line
  if (ann) {                                                                                                                                 # IF annotation is specified
    p <- p + ggplot2::annotate(geom = "point", x = x0, y = y0, shape = 1, size = 4, color = "red")                                           # : add the inflection point
    p <- p + ggplot2::annotate(geom = "segment", x = x0 + xPad, y = y0, xend = x0 + 1, yend = y0 - 0.05, color = "red")                      # : add a leader line to the inflection point
    p <- p + ggplot2::annotate(geom = "segment", x = minT, y = y0, xend = x0 - xPad, yend = y0, color = "red")                               # : add a leader line to the inflection point
    p <- p + ggplot2::annotate(geom = "text", x = x0 + 1 + xPad, y = y0 - 0.05, label = ipLab, color = "red", hjust = 0, vjust = 0.5)        # : add the inflection point label
    p <- p + ggplot2::annotate(geom = "text", x = minT + xPad, y = y0 + yPad, label = eqLab, color = "red", hjust = 0, vjust = 0)            # : add the label for P(x = 1 | theta = b)
  }                                                                                                                                          # END IF
  xlab  <- "θ"                                                                                                                               # x-axis label
  ylab  <- "P(X = 1)"                                                                                                                        # y-axis label
  file  <- ptp::p0(ptp::fork(base::is.null(item), "", ptp::p0("Item ", item, " ")), "ICC (", npar, "PL)")                                    # plot file name suffix
  file  <- ptp::p0(ptp::fork(ann, "Annotated ", ""), file)                                                                                   # if annotated, prepend to file name prefix
  item  <- ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " "))                                                                   # item label
  title <- ptp::p0(item, npar, " PL IRT Item Characteristic Curve")                                                                          # plot title
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)            # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::pbrks(          ), limits = base::c(0   , 1   ), expand = exY)            # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, x.lab = xlab, y.lab = ylab, border = border, cex = cex)     # polish plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                       # place it in a 1-element named list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)
}

#' @describeIn plot_xpl Builds an IIF plot for a single item
#' @export
plot_xpl_iif <- function(test, abb, max.t, b, a = NULL, c = NULL, D = 1.702, item = NULL, quiet = F, dir = getwd(), sub.dir = "XPL", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  dot    <- ptp::caller() == "plot_each_xpl_iif"                                                                                         # whether the user update should be just a dot
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                # infer the xpl IRT model
  npar   <- base::as.integer(base::substr(mod, 1, 1))                                                                                    # number of parameters
  if (!quiet) {if (dot) {ptp::say()} else {ptp::say("Build a ", mod, " item information function plot")}}                                # user update
  D      <- ptp:::D_value(D)                                                                                                             # validate arg
  t      <- ptp::even_ts(max.t = max.t, n = 5000)                                                                                        # generate evenly spaced thetas
  sub    <- ptp:::.sub_xpl_item(b, a = a, c = c, D = D)                                                                                  # build the subtitle
  info   <- ptp::xpl_iif(t, b, a = a, c = c, D = D)                                                                                      # expected total raw score [x] given theta
  minT   <- ptp::min0(t)                                                                                                                 # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                 # maximum theta value
  maxI   <- 1.05 * ptp::max0(info)                                                                                                       # maximum y-axis value
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                     # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                     # y-axis expansion controls for ggplot2
  data   <- tibble::tibble(x = t, y = info)                                                                                              # data tibble needs only x and y
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                                # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                      # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                 # add a line geometry to the data
  xlab  <- "θ"                                                                                                                           # x-axis title
  ylab  <- "I(θ)"                                                                                                                        # y-axis title
  file  <- ptp::p0(ptp::fork(base::is.null(item), "", ptp::p0("Item ", item, " ")), "IIF (", npar, "PL)")                                # plot file name suffix
  item  <- ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " "))                                                               # item label
  title <- ptp::p0(item, npar, " PL IRT Item Information Function")                                                                      # plot title
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)        # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::ibrks(maxI      ), limits = base::c(0   , maxI), expand = exY)        # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, x.lab = xlab, y.lab = ylab, border = border, cex = cex) # polish the plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                   # store in a named scalar list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                      # ...for processing
}

#' @describeIn plot_xpl Builds a multi-item ICC plot.
#' @export
plot_xpl_iccs <- function(test, abb, max.t, b, a = NULL, c = NULL, D = 1.702, quiet = F, dir = getwd(), sub.dir = "XPL", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, .title = NULL, .file = NULL) {
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                                          # infer the xpl IRT model
  if (!quiet) {ptp::say("Build a plot with multiple ", mod, " item characteristics curves")}                                                                       # user update
  npar   <- base::as.integer(base::substr(mod, 1, 1))                                                                                                              # number of parameters
  D      <- ptp:::D_value(D)                                                                                                                                       # validate arg
  t      <- ptp::even_ts(max.t = max.t, n = 5000)                                                                                                                  # generate evenly spaced thetas
  sub    <- ptp::.sub_xpl_items(b, a = a, c = c, D = D)                                                                                                            # build the subtitle
  ni     <- ptp:::ni_xpl(b, a = a, c = c)                                                                                                                          # number of items
  np     <- ptp::N(t)                                                                                                                                              # the number of persons
  labs   <- ptp:::.labs_xpl_items(b, a = a, c = c, d = 2)                                                                                                          # build item labels
  nr     <- base::ceiling(ptp::N(labs) / 3)                                                                                                                        # number of legend rows (default width can only handle 3)
  prob   <- ptp::xpl_icc(t, b, a = a, c = c, D = D)                                                                                                                # expected total raw score [x] given theta
  minT   <- ptp::min0(t)                                                                                                                                           # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                                           # maximum theta value
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                                               # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                                               # y-axis expansion controls for ggplot2
  data   <- tibble::tibble(x = base::rep(t, ni), y = ptp::atoms(prob), item = base::rep(labs, each = np))                                                          # data tibble needs only x and y
  col    <- ptp::ptp_colors(ni)                                                                                                                                    # get the first [ni] ptp-package colors
  lty    <- ptp::ptp_linetypes(ni)                                                                                                                                 # get the first [ni] ptp-package linetypes
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = item, linetype = item))                                                           # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0:1, color = "grey60", linetype = "22", linewidth = 0.35)                                                              # add light grey dashed horizontal reference lines at y = 0 and y = 1
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                                           # add the ICC line
  p <- p + ggplot2::scale_color_manual(values = col)                                                                                                               # set the color values
  p <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                                            # set the linetype values
  p <- p + ggplot2::guides(colour = ggplot2::guide_legend(nrow = nr))                                                                                              # ensure legend has right number of rows
  xlab  <- "θ"                                                                                                                                                     # x-axis title
  ylab  <- "P(X = 1)"                                                                                                                                              # y-axis title
  file  <- ptp::p0("ICCs for ", ni, " Items (", npar, "PL)")                                                                                                       # file name suffix
  title <- ptp::p0(npar, "PL IRT Item Characteristic Curves for ", ni, " Items")                                                                                   # plot title
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)                                  # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::pbrks(          ), limits = base::c(0   , 1   ), expand = exY)                                  # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, x.lab = xlab, y.lab = ylab, border = border, cex = cex, pos = "bottom", hide = T) # polish the plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                                             # place it in a 1-element named list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                                                # ...for processing
}

#' @describeIn plot_xpl Builds a multi-item IIF plot.
#' @export
plot_xpl_iifs <- function(test, abb, max.t, b, a = NULL, c = NULL, D = 1.702, across = T, quiet = F, dir = getwd(), sub.dir = "XPL", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, .title = NULL, .file = NULL) {
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                                          # infer the xpl IRT model
  npar   <- base::as.integer(base::substr(mod, 1, 1))                                                                                                              # number of parameters
  if (!quiet) {ptp::say("Build a plot with multiple ", mod, " item information functions")}                                                                        # user update
  D      <- ptp:::D_value(D)                                                                                                                                       # validate arg
  t      <- ptp::even_ts(max.t = max.t, n = 5000)                                                                                                                  # generate evenly spaced thetas
  sub    <- ptp::.sub_xpl_items(b, a = a, c = c, D = D)                                                                                                            # build the subtitle
  ni     <- ptp:::ni_xpl(b, a = a, c = c)                                                                                                                          # number of items
  np     <- ptp::N(t)                                                                                                                                              # the number of persons
  labs   <- ptp:::.labs_xpl_items(b, a = a, c = c, d = 2, extra = ptp::fork(across, "Across Items", NULL))                                                         # item identifiers (a, b, c values)
  nr     <- base::ceiling(ptp::N(labs) / 3)                                                                                                                        # number of legend rows (default width can only handle 3)
  info   <- ptp::xpl_iif(t, b, a = a, c = c, D = D)                                                                                                                # expected total raw score [x] given theta
  if (across) {info <- base::cbind(info, base::matrix(ptp::rsums0(info), ncol = 1))}                                                                               # add a column for sum across items if indicated
  minT   <- ptp::min0(t)                                                                                                                                           # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                                           # maximum theta value
  maxI   <- 1.05 * ptp::max0(ptp::atoms(info))                                                                                                                     # maximum y-axis value
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                                               # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                                               # y-axis expansion controls for ggplot2
  data   <- tibble::tibble(x = base::rep(t, ni + across / 1), y = ptp::atoms(info), item = base::rep(labs, each = np))                                             # data tibble needs x, y, and label
  col    <- ptp::ptp_colors(ni + across / 1)                                                                                                                       # get the first [ni] ptp-package colors
  lty    <- ptp::ptp_linetypes(ni + across / 1)                                                                                                                    # get the first [ni] ptp-package linetypes
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = item, linetype = item))                                                           # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                                                # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                                           # add the ICC line
  p <- p + ggplot2::scale_color_manual(values = col)                                                                                                               # set the color values
  p <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                                            # set the linetype values
  p <- p + ggplot2::guides(colour = ggplot2::guide_legend(nrow = nr))                                                                                              # ensure right number of rows in legend
  xlab  <- "θ"                                                                                                                                                     # x-axis title
  ylab  <- "I(θ)"                                                                                                                                                  # y-axis title
  file  <- ptp::p0("IIFs for ", ni, " Items (", npar, "PL)")                                                                                                       # filename suffix
  title <- ptp::p0(npar, "PL IRT Item Information Functions for ", ni, " Items")                                                                                   # plot title
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)                                  # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::ibrks(maxI      ), limits = base::c(0   , maxI), expand = exY)                                  # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, x.lab = xlab, y.lab = ylab, border = border, cex = cex, pos = "bottom", hide = T) # polish the plot
  p <- ptp::named_scalar_list(p, file)                                                                                                                             # place it in a 1-element named list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                                                # ...for processing
}

#' @describeIn plot_xpl Builds an ICC plot for each item of a test.
#' @export
plot_each_xpl_icc <- function(test, abb, max.t, b, a = NULL, c = NULL, D = 1.702, quiet = F, dir = getwd(), sub.dir = "XPL", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet & ptp::caller() != "plot_xpl_all") {ptp::say("Build an item characteristic curve plot for each item")}
  for (i in 1:base::length(b)) {ptp::plot_xpl_icc(test, abb, max.t, b[i], a = a[i], c = c[i], D = D, item = i, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)}
}

#' @describeIn plot_xpl Builds an IIF plot for each item of a test.
#' @export
plot_each_xpl_iif <- function(test, abb, max.t, b, a = NULL, c = NULL, D = 1.702, quiet = F, dir = getwd(), sub.dir = "XPL", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet & ptp::caller() != "plot_xpl_all") {ptp::say("Build an item information function plot for each item")}
  for (i in 1:base::length(b)) {ptp::plot_xpl_iif(test, abb, max.t, b[i], a = a[i], c = c[i], D = D, item = i, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)}
}

#' @describeIn plot_xpl Builds a TCC plot for a collection of items.
#' @export
plot_xpl_tcc <- function(test, abb, max.t, b, a = NULL, c = NULL, D = 1.702, items = T, quiet = F, dir = getwd(), sub.dir = "XPL", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                                          # infer the xpl IRT model
  npar   <- base::as.integer(base::substr(mod, 1, 1))                                                                                                              # number of parameters
  if (!quiet) {ptp::say("Build a ", mod, " test characteristic curve")}                                                                                            # user update
  D      <- ptp:::D_value(D)                                                                                                                                       # validate arg
  t      <- ptp::even_ts(max.t = max.t, n = 5000)                                                                                                                  # generate evenly spaced thetas
  sub    <- ptp::.sub_xpl_test(b, a = a, c = c, D = D)                                                                                                             # build the subtitle
  ni     <- ptp::N(b)                                                                                                                                              # number of items
  np     <- ptp::N(t)                                                                                                                                              # number of persons
  minT   <- ptp::min0(t)                                                                                                                                           # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                                           # maximum theta value
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                                               # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                                               # y-axis expansion controls for ggplot2
  etx    <- ptp::xpl_tcc(t, b, a = a, c = c, D = D)                                                                                                                # expected total raw score [x] given theta
  if (items) {                                                                                                                                                     # IF item contributions are to be shown
    IIC  <- "individual item contribution"                                                                                                                         # : label for item contribution curves
    TCC  <- "test characteristic curve"                                                                                                                            # : label for TCC
    data <- tibble::tibble(x = NA_real_, y = NA_real_, i = NA_integer_, type = NA_character_, .rows = 0)                                                           # : zero-row data running tibble
    prob <- ptp::xpl_prob(t, b, a = a, c = c, D = D)                                                                                                               # : [np] by [ni] matrix of correct-response probabilities
    prev <- base::rep(0, np)                                                                                                                                       # : baseline expected total raw score
    for (i in 1:ni) {                                                                                                                                              # : FOR each item
      curr <- prev + prob[ , i]                                                                                                                                    # : : add its vector of probabilities to the running expected total raw score vector
      prev <- curr                                                                                                                                                 # : : store it as the new baseline
      data <- base::rbind(data, tibble::tibble(x = t, y = curr, i = i, type = IIC))                                                                                # : : append a tibble to the running tibble
    }                                                                                                                                                              # : END FOR
    data      <- base::rbind(data, tibble::tibble(x = t, y = etx, i = i + 1, type = TCC))                                                                          # : append the test characteristic curve sub tibble to the running tibble
    data$type <- base::factor(data$type, levels = base::c(IIC, TCC), ordered = T)                                                                                  # : set the order so the TCC prints on top of the last item contribution curve
    colors    <- ptp::ptp_colors(2)                                                                                                                                # : need 2 colors (one for TCC, one for item contribution curves)
    colors[2] <- scales::alpha(colors[2], alpha = 0.25)                                                                                                            # : set the opacity of the secondary color
    colors    <- base::rev(colors)                                                                                                                                 # : reverse the colors so that the primary color is for the TCC, the secondary for item contribution curves
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = type, group = i))                                                               # : initialize ggplot mapping color to type and group to item
    p <- p + ggplot2::geom_hline(yintercept = base::c(0, ni), color = "grey60", linetype = "22", linewidth = 0.35)                                                 # : add light grey dashed horizontal reference lines at y = 0 and y = ni
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                                         # : add a line geometry for the data
    p <- p + ggplot2::scale_color_manual(values = colors)                                                                                                          # : specify colors to map to type
    p <- p + ggplot2::guides(color = ggplot2::guide_legend(override.aes = base::list(alpha = 1)))                                                                  # : override the alpha = 0.25 so the secondary color is fully opaque in the legend
  } else {                                                                                                                                                         # ELSE
    data <- tibble::tibble(x = t, y = etx)                                                                                                                         # : data tibble needs only x and y
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                                                        # : initialize a ggplot
    p <- p + ggplot2::geom_hline(yintercept = base::c(0, ni), color = "grey60", linetype = "22", linewidth = 0.35)                                                 # : add light grey dashed horizontal reference lines at y = 0 and y = ni
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                                         # : add a line geometry to the data
  }                                                                                                                                                                # END IF
  xlab  <- "θ"                                                                                                                                                     # x-axis title
  ylab  <- "E(X | θ)"                                                                                                                                              # y-axis title
  file  <- ptp::p0("TCC", ptp::fork(items, " with item contributions", ""), " (", npar, "PL)")                                                                     # filename suffix
  title <- ptp::p0(npar, "PL IRT Test Characteristic Curve", ptp::fork(items, " (with item contributions)", ""))                                                   # plot title
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)                                  # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::xbrks(ni        ), limits = base::c(0   , ni  ), expand = exY)                                  # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, x.lab = xlab, y.lab = ylab, border = border, cex = cex, pos = "bottom", hide = T) # polish the plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                                             # place it in a 1-element named list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                                                # ...for processing
}

#' @describeIn plot_xpl Builds a TIF plot for a collection of items.
#' @export
plot_xpl_tif <- function(test, abb, max.t, b, a = NULL, c = NULL, D = 1.702, items = T, quiet = F, dir = getwd(), sub.dir = "XPL", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                                          # infer the xpl IRT model
  npar   <- base::as.integer(base::substr(mod, 1, 1))                                                                                                              # number of parameters
  if (!quiet) {ptp::say("Build a ", mod, " test characteristic curve")}                                                                                            # user update
  D      <- ptp:::D_value(D)                                                                                                                                       # validate arg
  t      <- ptp::even_ts(max.t = max.t, n = 5000)                                                                                                                  # generate evenly spaced thetas
  sub    <- ptp::.sub_xpl_test(b, a = a, c = c, D = D)                                                                                                             # build the subtitle
  tif    <- ptp::xpl_tif(t = t, b = b, a = a, c = c, D = D)                                                                                                        # expected total raw score [x] given theta
  minT   <- ptp::min0(t)                                                                                                                                           # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                                           # maximum theta value
  maxI   <- 1.05 * ptp::max0(tif)                                                                                                                                  # y-axis (information) upper bound
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                                               # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                                               # y-axis expansion controls for ggplot2
  np     <- ptp::N(t)                                                                                                                                              # number of persons
  ni     <- ptp::N(b)                                                                                                                                              # number of items
  if (items) {                                                                                                                                                     # IF item contributions are to be shown
    labI <- "individual item contribution"                                                                                                                         # : label for item contribution curves
    labT <- "test information function"                                                                                                                            # : label for TIF
    data <- tibble::tibble(x = NA_real_, y = NA_real_, i = NA_integer_, type = NA_character_, .rows = 0)                                                           # : zero-row data running tibble
    IIF  <- ptp::xpl_iif(t, b, a = a, c = c, D = D)                                                                                                                # : [np] by [ni] matrix of item information values
    prev <- base::rep(0, np)                                                                                                                                       # : baseline expected total raw score
    for (i in 1:ni) {                                                                                                                                              # : FOR each item
      curr <- prev + IIF[ , i]                                                                                                                                     # : : add its vector of probabilities to the running expected total raw score vector
      prev <- curr                                                                                                                                                 # : : store it as the new baseline
      data <- base::rbind(data, tibble::tibble(x = t, y = curr, i = i, type = labI))                                                                               # : : append a tibble to the running tibble
    }                                                                                                                                                              # : END FOR
    data      <- base::rbind(data, tibble::tibble(x = t, y = tif, i = i + 1, type = labT))                                                                         # : append the test characteristic curve sub tibble to the running tibble
    data$type <- base::factor(data$type, levels = base::c(labI, labT), ordered = T)                                                                                # : set the order so the TIF prints on top of the last item contribution curve
    colors    <- ptp::ptp_colors(2)                                                                                                                                # : need 2 colors (one for TIF, one for item contribution curves)
    colors[2] <- scales::alpha(colors[2], alpha = 0.25)                                                                                                            # : set the opacity of the secondary color
    colors    <- base::rev(colors)                                                                                                                                 # : reverse the colors so that the primary color is for the TIF, the secondary for item contribution curves
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = type, group = i))                                                               # : initialize ggplot mapping color to type and group to item
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                                              # : add light grey dashed horizontal reference lines at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                                         # : add a line geometry for the data
    p <- p + ggplot2::scale_color_manual(values = colors)                                                                                                          # : specify colors to map to type
    p <- p + ggplot2::guides(color = ggplot2::guide_legend(override.aes = base::list(alpha = 1)))                                                                  # : override the alpha = 0.25 so the secondary color is fully opaque in the legend
  } else {                                                                                                                                                         # ELSE
    data <- tibble::tibble(x = t, y = tif)                                                                                                                         # : data tibble needs only x and y
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                                                        # : initialize a ggplot
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                                              # : add light grey dashed horizontal reference lines at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                                         # : add a line geometry to the data
  }                                                                                                                                                                # END IF
  xlab  <- "θ"                                                                                                                                                     # x-axis title
  ylab  <- "I(θ)"                                                                                                                                                  # y-axis title
  file  <- ptp::p0("TIF", ptp::fork(items, " with item contributions", ""), " (", npar, "PL)")                                                                     # filename suffix
  title <- ptp::p0(npar, "PL IRT Test Information Function", ptp::fork(items, " (with item contributions)", ""))                                                   # plot title
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)                                  # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::xbrks(maxI      ), limits = base::c(0   , maxI), expand = exY)                                  # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, x.lab = xlab, y.lab = ylab, border = border, cex = cex, pos = "bottom", hide = T) # polish the plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                                             # place it in a 1-element named list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                                                # ...for processing
}

#' @describeIn plot_xpl Builds a CSEM plot for a collection of items
#' @export
plot_xpl_csem <- function(test, abb, max.t, b, a = NULL, c = NULL, D = 1.702, quiet = F, dir = getwd(), sub.dir = "XPL", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                # infer the xpl IRT model
  npar   <- base::as.integer(base::substr(mod, 1, 1))                                                                                    # number of parameters
  if (!quiet) {ptp::say("Build a ", mod, " CSEM curve")}                                                                                 # user update
  D      <- ptp:::D_value(D)                                                                                                             # validate arg
  t      <- ptp::even_ts(max.t = max.t, n = 5000)                                                                                        # generate evenly-spaced thetas
  sub    <- ptp::.sub_xpl_test(b, a = a, c = c, D = D)                                                                                   # build the subtitle
  csem   <- ptp::xpl_csem(t, b, a = a, c = c, D = D)                                                                                     # expected total raw score [x] given theta
  minT   <- ptp::min0(t)                                                                                                                 # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                 # maximum theta value
  maxE   <- 1.05 * ptp::max0(csem)                                                                                                       # y-axis (CSEM) upper bound
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                     # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                     # y-axis expansion controls for ggplot2
  data   <- tibble::tibble(x = t, y = csem)                                                                                              # data tibble needs only x and y
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                                # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                      # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                 # add a line geometry to the data
  xlab  <- "θ"                                                                                                                           # x-axis title
  ylab  <- "SE(θ)"                                                                                                                       # y-axis title
  file  <- ptp::p0("CSEM Curve (", npar, "PL)")                                                                                          # filename suffix
  title <- ptp::p0(npar, "PL Conditional Standard Error of Measurement Curve")                                                           # plot title
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)        # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::ebrks(maxE      ), limits = base::c(0   , maxE), expand = exY)        # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, x.lab = xlab, y.lab = ylab, border = border, cex = cex) # polish the plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                   # place it in a 1-element named list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                      # ...for processing
}

#' @encoding UTF-8
#' @family xpl_plots
#' @family xpl
#' @family sim
#' @title Generate IRT Data and/or Build All XPL IRT Plots (1PL, 2PL, and 3PL)
#' @description Includes an annotated 1PL, 2PL, and 3PL ICC plot for a random item, a TCC, a TIF, a CSEM curve, non-annotated ICCs for all items, and IIFs for all items.
#' @param t Vector of person \eqn{ \theta } values.
#' @param b Vector of item \eqn{ b } values.
#' @param a Vector of item \eqn{ a } values.
#' @param c Vector of item \eqn{ c } values.
#' @param D IRT scaling constant.
#' @inheritParams plotting_args
#' @return A named list containing all arguments necessary to replicate all plots produced by the call to this function.
#' @export
plot_xpl_all <- function(test, abb, max.t, b, a, c, D = 1.702, quiet = F, dir = getwd(), sub.dir = "XPL", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {ptp::say("BUILD AND SAVE/RENDER 1PL, 2PL, AND 3PL PLOTS")}                                                # user update
  D <- ptp:::D_value(D)                                                                                                  # validate arg
  i <- base::which(base::abs(b) <= 1.5)                                                                                  # index items with b params in interval [-1.5, 1.5]
  i <- base::sample(i, 1)                                                                                                # sample one of those items
  sep <- base::.Platform$file.sep

  subs <- base::list(iccs = ptp::p0(sub.dir, sep, "ICCs"), iifs = ptp::p0(sub.dir, sep, "IIFs"))

  if (!quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TCCs WITH ITEM CONTRIBUTIONS")}
  ptp::plot_xpl_tcc(test, abb, max.t, b,               D = D, items = T, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_xpl_tcc(test, abb, max.t, b, a = a,        D = D, items = T, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_xpl_tcc(test, abb, max.t, b, a = a, c = c, D = D, items = T, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)

  if (!quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TCCs WITHOUT ITEM CONTRIBUTIONS")}
  ptp::plot_xpl_tcc(test, abb, max.t, b,               D = D, items = F, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_xpl_tcc(test, abb, max.t, b, a = a,        D = D, items = F, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_xpl_tcc(test, abb, max.t, b, a = a, c = c, D = D, items = F, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)

  if (!quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TIFs WITH ITEM CONTRIBUTIONS")}
  ptp::plot_xpl_tif(test, abb, max.t, b,               D = D, items = T, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_xpl_tif(test, abb, max.t, b, a = a,        D = D, items = T, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_xpl_tif(test, abb, max.t, b, a = a, c = c, D = D, items = T, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)

  if (!quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TIFs WITHOUT ITEM CONTRIBUTIONS")}
  ptp::plot_xpl_tif(test, abb, max.t, b,               D = D, items = F, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_xpl_tif(test, abb, max.t, b, a = a,        D = D, items = F, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_xpl_tif(test, abb, max.t, b, a = a, c = c, D = D, items = F, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)

  if (!quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL CSEM")}
  ptp::plot_xpl_csem(test, abb, max.t, b,               D = D, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_xpl_csem(test, abb, max.t, b, a = a,        D = D, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_xpl_csem(test, abb, max.t, b, a = a, c = c, D = D, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)

  if (!quiet) {ptp::say("ANNOTATED ITEM CHARACTERISTIC CURVES (ICCs)")}
  ptp::plot_xpl_icc(test, abb, max.t, b[i],                     D = D, quiet = quiet, item = i, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi, ann = T)
  ptp::plot_xpl_icc(test, abb, max.t, b[i], a = a[i],           D = D, quiet = quiet, item = i, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi, ann = T)
  ptp::plot_xpl_icc(test, abb, max.t, b[i], a = a[i], c = c[i], D = D, quiet = quiet, item = i, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi, ann = T)

  if (!quiet) {ptp::say("NON-ANNOTATED ICCs")}
  if (!quiet) {ptp::say("1PL item characteristic curves")};  ptp::plot_each_xpl_icc(test, abb, max.t, b,               D = D, quiet = quiet, dir = dir, sub.dir = subs$iccs, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  if (!quiet) {ptp::say("2PL item characteristic curves")};  ptp::plot_each_xpl_icc(test, abb, max.t, b, a = a,        D = D, quiet = quiet, dir = dir, sub.dir = subs$iccs, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  if (!quiet) {ptp::say("3PL item characteristic curves")};  ptp::plot_each_xpl_icc(test, abb, max.t, b, a = a, c = c, D = D, quiet = quiet, dir = dir, sub.dir = subs$iccs, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)

  if (!quiet) {ptp::say("ITEM INFORMATION FUNCTIONS (IIFs)")}
  if (!quiet) {ptp::say("1PL item information functions")};  ptp::plot_each_xpl_iif(test, abb, max.t, b,               D = D, quiet = quiet, dir = dir, sub.dir = subs$iifs, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  if (!quiet) {ptp::say("2PL item information functions")};  ptp::plot_each_xpl_iif(test, abb, max.t, b, a = a,        D = D, quiet = quiet, dir = dir, sub.dir = subs$iifs, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  if (!quiet) {ptp::say("3PL item information functions")};  ptp::plot_each_xpl_iif(test, abb, max.t, b, a = a, c = c, D = D, quiet = quiet, dir = dir, sub.dir = subs$iifs, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)

  base::cat("")
}
