#' @encoding UTF-8
#' @name plot_xpl_items
#' @family xpl_plots
#' @family xpl
#' @title Plot One or More Item Characteristic Curve (TCC) or Item Information Function (IIF) for an XPL IRT Model (1PL, 2PL, 3PL)
#' @description Builds an ICC or TIF for one or more items given person and item parameters and saves and/or renders the plot to the current device.
#' \cr\cr **`plot_xpl_icc`** plots a single item's ICC.
#' \cr\cr **`plot_xpl_iccs`** plots ICCs for multiple items on the same plot.
#' \cr\cr **`plot_each_xpl_icc`** plots all item ICCs separately.
#' \cr\cr **`plot_xpl_iif`** plots a single item's IIF.
#' \cr\cr **`plot_xpl_iifs`** plots IIFs for multiple items on the same plot.
#' \cr\cr **`plot_each_xpl_iif`** plots all item IIFs.
#' @inheritParams xpl
#' @param t Numeric scalar vector of \eqn{ N_p } \eqn{ \theta } parameters.
#' @param b Numeric scalar vector of \eqn{ N_i } \eqn{ b } parameters.
#' @param item Optional integer scalar item number for which to produce a plot.
#' @param test Optional character scalar test name.
#' @param prefix Optional character scalar prefix for plot file names.
#' @param across Logical scalar indicating whether to include a curve summing information across items.
#' @param np Integer scalar numbers of evenly-spaced \eqn{ \theta }-parameters to generate.
#' @param .annotate Logical scalar indicating whether to annotate the plot with item parameter values.
#' @param .title Optional character scalar plot title.
#' @param .name Optional character scalar plot file name.
#' @inheritParams process_plots
#' @return `NULL`. Called for the side effect of building and saving/rendering a plot.
#' @export
plot_xpl_icc <- function(t, b, a = NULL, c = NULL, D = 1.702, item = NULL, test = NULL, prefix = NULL, sub = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_plots", dev = "png", dpi = 300, .annotate = F, .quiet = T) {
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                  # infer the xpl IRT model
  npar   <- base::.integer(base::substr(mod, 1, 1))                                                                                        # number of parameters
  prefix <- ptp::fork(base::is.null(prefix), ptp::.prefix(mc_xpl, npar), prefix)
  test   <- ptp::fork(base::is.null(test), ptp::.test(mc_xpl, npar), test)
  dot    <- ptp::caller() == "plot_each_xpl_icc"                                                                                           # whether the user update should be just a dot
  if (!.quiet) {if (dot) {ptp::say(".")} else {ptp::say("Build a ", mod, " item characteristic curve plot")}}                              # user update
  cap    <- ptp::.cap(test)                                                                                                                # plot caption
  name   <- ptp::xpl_item_name("icc", npar, item = item)                                                                                   # plot file name suffix
  lab    <- ptp::xpl_item_title("icc", npar, item = item)                                                                                  # plot title
  test   <- base::gsub("XPL", ptp::p0(npar, "PL"), test  , fixed = T)                                                                      # replace "X" in "XPL"
  prefix <- base::gsub("xpl", ptp::p0(npar, "pl"), prefix, fixed = T)                                                                      # replace "x" in "xpl"
  D      <- ptp:::D_value(D)                                                                                                               # validate arg
  sub    <- ptp:::xpl_item_subtitle(b, a = a, c = c, D = D, sub = sub)                                                                     # build the subtitle
  prob   <- ptp::xpl_icc(t, b, a = a, c = c, D = D)                                                                                        # expected total raw score [x] given theta
  minT   <- ptp::min0(t)                                                                                                                   # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                   # maximum theta value
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                       # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                       # y-axis expansion controls for ggplot2
  lab    <- base::paste0(test, "\n", item, mod, " IRT Item Characteristic Curve")                                                          # plot title
  data   <- tibble::tibble(x = t, y = prob)                                                                                                # data tibble needs only x and y
  col    <- ptp::ptp_colors(3)                                                                                                             # get the first 3 ptp-package colors
  p      <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                             # initialize a ggplot
  p      <- p + ggplot2::geom_hline(yintercept = 0:1, color = "grey60", linetype = "22", linewidth = 0.35)                                 # add light grey dashed horizontal reference lines at y = 0 and y = 1
  if (.annotate) {                                                                                                                         # IF annotation is specified
    a    <- ptp::fork(ptp::N(a) == 0, 1, a)                                                                                                # : ensure there is an a-param
    c    <- ptp::fork(ptp::N(c) == 0, 0, c)                                                                                                # : ensure there is a c-param
    xPad <- 0.01 * (maxT - minT)                                                                                                           # : padding for shifting labels horizontally
    yPad <- 0.01                                                                                                                           # : padding for shifting labels vertically
    x0   <- b                                                                                                                              # : : horz midpoint of a-parameter reference line
    y0   <- (1 + c) / 2                                                                                                                    # : inflection point (vertically)
    yL   <- (c + y0) / 2                                                                                                                   # : midway between c-value and inflection point
    BL   <- ptp::spf("b = %0.3f", b)                                                                                                       # : b-parameter label formatted to 3 decimals
    y1   <- 0  ;  y2 <- y0 - 1.4 * yPad                                                                                                    # : vert start & end points for b-parameter reference line
    x1   <- b  ;  x2 <- b                                                                                                                  # : horz start & end points for b-parameter reference line
    p    <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[2])                                  # : add the b-parameter reference line
    p    <- p + ggplot2::annotate(geom = "text"   , x = x1 + xPad, y = yL, label = BL, color = col[2], hjust = 0, vjust = 0.5)             # : add the b-parameter reference line label
    if (mod != "1PL") {                                                                                                                    # : IF there is an a-parameter
      AL <- ptp::spf("a = %0.3f", a)                                                                                                       # : : a-parameter label to 3 decimals
      y1 <- c + 0.05                                                                                                                       # : : vert start of a-parameter reference line
      y2 <- 0.95                                                                                                                           # : : vert end of a-parameter reference line
      m  <- D * a / 4                                                                                                                      # : : slope of a-paramter reference line
      x1 <- x0 + (y1 - y0) / m                                                                                                             # : : horz start of a-parameter reference line
      x2 <- x0 + (y2 - y0) / m                                                                                                             # : : horz end of a-parameter reference line
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[1])                                  # : : add the a-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - 2.5 * xPad, y = y2 - yPad, label = AL, hjust = 1, vjust = 1, color = col[1])  # : : add the a-parameter label
    }                                                                                                                                      # : END IF
    if (mod == "3PL") {                                                                                                                    # : IF there is a c-parameter
      CL <- ptp::spf("c = %0.3f", c)                                                                                                       # : : c-parameter label to 3 decimals
      y1 <- c  ;  x1 <- minT                                                                                                               # : : vert and horz start of c-parameter reference line
      y2 <- c  ;  x2 <- b                                                                                                                  # : : vert and horz end of c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[3])                                  # : : add the c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - xPad, y = y1 + yPad, label = CL, hjust = 1, vjust = 0, color = col[3])        # : : add the c-parameter label
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[3])                                  # : : add the c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - xPad, y = y1 + yPad, label = CL, hjust = 1, vjust = 0, color = col[3])        # : : add the c-parameter label
    }                                                                                                                                      # : END IF
  }                                                                                                                                        # END IF
  ipLab <- "inflection\npoint"                                                                                                             # inflection point label
  eqLab <- ptp::fork(mod == "3PL", "P = (1 + c) / 2", "P = 0.5")                                                                           # label for P(x = 1 | theta = b)
  p <- p + ggplot2::geom_line(na.rm = T, color = "black")                                                                                  # add the ICC line
  if (.annotate) {                                                                                                                         # IF annotation is specified
    p <- p + ggplot2::annotate(geom = "point", x = x0, y = y0, shape = 1, size = 4, color = "red")                                         # : add the inflection point
    p <- p + ggplot2::annotate(geom = "segment", x = x0 + xPad, y = y0, xend = x0 + 1, yend = y0 - 0.05, color = "red")                    # : add a leader line to the inflection point
    p <- p + ggplot2::annotate(geom = "segment", x = minT, y = y0, xend = x0 - xPad, yend = y0, color = "red")                             # : add a leader line to the inflection point
    p <- p + ggplot2::annotate(geom = "text", x = x0 + 1 + xPad, y = y0 - 0.05, label = ipLab, color = "red", hjust = 0, vjust = 0.5)      # : add the inflection point label
    p <- p + ggplot2::annotate(geom = "text", x = minT + xPad, y = y0 + yPad, label = eqLab, color = "red", hjust = 0, vjust = 0)          # : add the label for P(x = 1 | theta = b)
  }                                                                                                                                        # END IF
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t ), breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX) # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(px), breaks = ptp:::pbrks(          ), limits = base::c(0   , 1   ), expand = exY) # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T, .quiet = .quiet)                 # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                     # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)   # process the plot
}

#' @rdname plot_xpl_items
#' @export
plot_xpl_iif <- function(t, b, a = NULL, c = NULL, D = 1.702, np = 10000, item = NULL, test = NULL, prefix = NULL, sub = sub, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_plots", dev = "png", dpi = 300, .quiet = F) {
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                    # infer the xpl IRT model
  npar   <- base::.integer(base::substr(mod, 1, 1))                                                                                          # number of parameters
  prefix <- ptp::fork(base::is.null(prefix), ptp::.prefix(mc_xpl, npar), prefix)
  test   <- ptp::fork(base::is.null(test), ptp::.test(mc_xpl, npar), test)
  dot    <- ptp::caller() == "plot_each_xpl_ICC"                                                                                             # whether the user update should be just a dot
  if (!.quiet) {if (dot) {ptp::say(".")} else {ptp::say("Build a ", mod, " item characteristic curve plot")}}                                # user update
  cap    <- ptp::.cap(test)                                                                                                                  # plot caption
  name   <- ptp::xpl_item_name("icc", npar, item = item)                                                                                     # plot file name suffix
  lab    <- ptp::xpl_item_title("icc", npar, item = item)                                                                                    # plot title
  test   <- base::gsub("XPL", ptp::p0(npar, "PL"), test  , fixed = T)                                                                        # replace "X" in "XPL"
  prefix <- base::gsub("xpl", ptp::p0(npar, "pl"), prefix, fixed = T)                                                                        # replace "x" in "xpl"
  D      <- ptp:::D_value(D)                                                                                                                 # validate arg
  sub    <- ptp:::xpl_item_subtitle(b, a = a, c = c, D = D, sub = sub)                                                                       # build the subtitle
  info   <- ptp::xpl_iif(t, b, a = a, c = c, D = D)                                                                                          # expected total raw score [x] given theta
  minT   <- ptp::min0(t)                                                                                                                     # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                     # maximum theta value
  maxI   <- 1.05 * ptp::max0(info)                                                                                                           # maximum y-axis value
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                         # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                         # y-axis expansion controls for ggplot2
  data   <- tibble::tibble(x = t, y = info)                                                                                                  # data tibble needs only x and y
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                                    # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                          # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # add a line geometry to the data
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t)   , breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX) # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(info), breaks = ptp:::ibrks(maxI      ), limits = base::c(0   , maxI), expand = exY) # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, hide.leg.lab = T, .quiet = .quiet)                   # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                       # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)     # process the plot
}

#' @rdname plot_xpl_items
#' @export
plot_xpl_iccs <- function(t, b, a = NULL, c = NULL, D = 1.702, test = NULL, prefix = NULL, sub = sub, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_plots", dev = "png", dpi = 300, .quiet = F, .title = NULL, .name = NULL) {
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                      # infer the xpl IRT model
  npar   <- base::.integer(base::substr(mod, 1, 1))                                                                                            # number of parameters
  prefix <- ptp::fork(base::is.null(prefix), ptp::.prefix(mc_xpl, npar), prefix)
  test   <- ptp::fork(base::is.null(test), ptp::.test(mc_xpl, npar), test)
  dot    <- ptp::caller() == "plot_xpl_param_effects"                                                                                          # whether the user update should be just a dot
  if (!.quiet) {ptp::say(ptp::fork(dot, ".", base::c("Build a ", mod, " plot with multiple item characteristic curves")))}                     # user update
  XPL    <- ptp::p0(npar, "PL")                                                                                                                # replacement for "XPL"
  xpl    <- ptp::p0(npar, "pl")                                                                                                                # replacement for "xPL"
  prefix <- ptp::fork(!base::is.null(.name ), ""    , base::gsub("xpl", xpl, prefix, fixed = T))                                               # replace "x" in "xpl"
  .name  <- ptp::fork( base::is.null(.name ), .name , base::gsub("xpl", xpl, .title, fixed = T))                                               # replace "x" in "xpl"
  .title <- ptp::fork( base::is.null(.title), .title, base::gsub("XPL", XPL, .title, fixed = T))                                               # replace "X" in "XPL":
  test   <- base::gsub("XPL", XPL, test, fixed = T)                                                                                            # replace "X" in "XPL"
  name   <- ptp::fork(!base::is.null(.name ), .name , ptp::xpl_items_name( "icc", npar))                                                       # plot file name suffix
  lab    <- ptp::fork(!base::is.null(.title), .title, ptp::xpl_items_title("icc", npar))                                                       # plot title
  cap    <- ptp::.cap(test)                                                                                                                    # plot caption
  sub    <- ptp:::xpl_items_subtitle(b, a = a, c = c, D = D, sub = sub)                                                                        # build the subtitle
  D      <- ptp:::D_value(D)                                                                                                                   # validate arg
  ni     <- ptp:::ni_xpl(b, a = a, c = c)                                                                                                      # number of items
  np     <- ptp::N(t)                                                                                                                          # the number of persons
  labs   <- ptp:::xpl_item_labels(b, a = a, c = c, d = 2)                                                                                      # build item labels
  nr     <- base::ceiling(ptp::N(labs) / 3)                                                                                                    # number of legend rows (default width can only handle 3)
  prob   <- ptp::xpl_icc(t, b, a = a, c = c, D = D)                                                                                            # expected total raw score [x] given theta
  minT   <- ptp::min0(t)                                                                                                                       # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                       # maximum theta value
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                           # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                           # y-axis expansion controls for ggplot2
  data   <- tibble::tibble(x = base::rep(t, ni), y = ptp::atoms(prob), item = base::rep(labs, each = np))                                      # data tibble needs only x and y
  col    <- ptp::ptp_colors(ni)                                                                                                                # get the first [ni] ptp-package colors
  lty    <- ptp::ptp_linetypes(ni)                                                                                                             # get the first [ni] ptp-package linetypes
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = item, linetype = item))                                       # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0:1, color = "grey60", linetype = "22", linewidth = 0.35)                                          # add light grey dashed horizontal reference lines at y = 0 and y = 1
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                       # add the ICC line
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t ), breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)     # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(px), breaks = ptp:::pbrks(          ), limits = base::c(0   , 1   ), expand = exY)     # set the y-axis scale
  p <- p + ggplot2::scale_color_manual(values = col)                                                                                           # set the color values
  p <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                        # set the linetype values
  p <- p + ggplot2::guides(colour = ggplot2::guide_legend(nrow = nr))                                                                          # ensure legend has right number of rows
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, leg.pos = "bottom", hide.leg.lab = T, .quiet = .quiet) # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                         # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)       # process the plot
}

#' @rdname plot_xpl_items
#' @export
plot_xpl_iifs <- function(t, b, a = NULL, c = NULL, D = 1.702, across = F, test = NULL, prefix = NULL, sub = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_plots", dev = "png", dpi = 300, .quiet = F, .title = NULL, .name = NULL) {
  prefix <- ptp::fork(base::is.null(prefix), ptp::.prefix(mc), prefix)
  test   <- ptp::fork(base::is.null(test), ptp::.test(mc), test)
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                      # infer the xpl IRT model
  dot    <- ptp::caller() == "plot_xpl_param_effects"                                                                                          # whether the user update should be just a dot
  if (!.quiet) {ptp::say(ptp::fork(dot, ".", base::c("Build a ", mod, " plot with multiple item information functions")))}                     # user update
  npar   <- base::.integer(base::substr(mod, 1, 1))                                                                                            # number of parameters
  XPL    <- ptp::p0(npar, "PL")                                                                                                                # replacement for "XPL"
  xpl    <- ptp::p0(npar, "pl")                                                                                                                # replacement for "xPL"
  prefix <- ptp::fork(!base::is.null(.name ), ""    , base::gsub("xpl", xpl, prefix, fixed = T))                                               # replace "x" in "xpl"
  .name  <- ptp::fork( base::is.null(.name ), .name , base::gsub("xpl", xpl, .title, fixed = T))                                               # replace "x" in "xpl"
  .title <- ptp::fork( base::is.null(.title), .title, base::gsub("XPL", XPL, .title, fixed = T))                                               # replace "X" in "XPL":
  test   <- base::gsub("XPL", XPL, test, fixed = T)                                                                                            # replace "X" in "XPL"
  name   <- ptp::fork(!base::is.null(.name ), .name , ptp::xpl_items_name( "iif", npar))                                                       # plot file name suffix
  lab    <- ptp::fork(!base::is.null(.title), .title, ptp::xpl_items_title("iif", npar))                                                       # plot title
  cap    <- ptp::.cap(test)                                                                                                                    # plot caption
  sub    <- ptp:::xpl_items_subtitle(b, a = a, c = c, D = D, sub = sub)                                                                        # build the subtitle
  D      <- ptp:::D_value(D)                                                                                                                   # validate arg
  ni     <- ptp:::ni_xpl(b, a = a, c = c)                                                                                                      # number of items
  np     <- ptp::N(t)                                                                                                                          # the number of persons
  labs   <- ptp:::xpl_item_labels(b, a = a, c = c, d = 2, extra = ptp::fork(across, "Across Items", NULL))                                     # item identifiers (a, b, c values)
  nr     <- base::ceiling(ptp::N(labs) / 3)                                                                                                    # number of legend rows (default width can only handle 3)
  info   <- ptp::xpl_iif(t, b, a = a, c = c, D = D)                                                                                            # expected total raw score [x] given theta
  if (across) {info <- base::cbind(info, base::matrix(ptp::rsums0(info), ncol = 1))}                                                           # add a column for sum across items if indicated
  minT   <- ptp::min0(t)                                                                                                                       # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                       # maximum theta value
  maxI   <- 1.05 * ptp::max0(ptp::atoms(info))                                                                                                 # maximum y-axis value
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                           # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                           # y-axis expansion controls for ggplot2
  data   <- tibble::tibble(x = base::rep(t, ni + across / 1), y = ptp::atoms(info), item = base::rep(labs, each = np))                         # data tibble needs x, y, and label
  col    <- ptp::ptp_colors(ni + across / 1)                                                                                                   # get the first [ni] ptp-package colors
  lty    <- ptp::ptp_linetypes(ni + across / 1)                                                                                                # get the first [ni] ptp-package linetypes
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = item, linetype = item))                                       # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                            # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                       # add the ICC line
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t   ), breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)   # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(info), breaks = ptp:::ibrks(maxI      ), limits = base::c(0   , maxI), expand = exY)   # set the y-axis scale
  p <- p + ggplot2::scale_color_manual(values = col)                                                                                           # set the color values
  p <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                        # set the linetype values
  p <- p + ggplot2::guides(colour = ggplot2::guide_legend(nrow = nr))                                                                          # ensure right number of rows in legend
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, leg.pos = "bottom", hide.leg.lab = T, .quiet = .quiet) # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                         # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)       # process the plot
}

#' @rdname plot_xpl_items
#' @export
plot_each_xpl_icc <- function(t, b, a = NULL, c = NULL, D = 1.702, test = NULL, prefix = NULL, sub = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::fork(base::is.null(prefix), ptp::.prefix(mc), prefix)
  test   <- ptp::fork(base::is.null(test), ptp::.test(mc), test)
  D <- ptp:::D_value(D)
  if (!.quiet & ptp::caller() != "plot_xpl_all") {ptp::say("Build an item characteristic curve plot for each item")}
  for (i in 1:base::length(b)) {ptp::say("."); ptp::plot_xpl_icc(t, b[i], a = a[i], c = c[i], D = D, item = i, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = T)}
}

#' @rdname plot_xpl_items
#' @export
plot_each_xpl_iif <- function(t, b, a = NULL, c = NULL, D = 1.702, test = NULL, prefix = NULL, sub = sub, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::fork(base::is.null(prefix), ptp::.prefix(mc), prefix)
  test   <- ptp::fork(base::is.null(test), ptp::.test(mc), test)
  D <- ptp:::D_value(D)
  if (!.quiet & ptp::caller() != "plot_xpl_all") {ptp::say("Build an item information function plot for each item")}
  for (i in 1:ptp::N(b)) {ptp::say("."); ptp::plot_xpl_iif(t, b[i], item = i, a = a[i], c = c[i], D = D, item = i, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = T)}
}

#' @encoding UTF-8
#' @name plot_xpl_test
#' @family xpl_plots
#' @family xpl
#' @title Plot a Test Characteristic Curve (TCC), Test Information Function (TIF), or the Conditional Standard Error of Measurement (CSEM) for an XPL IRT Model (1PL, 2PL, 3PL)
#' @description Builds a TCC, TIF, or CSEM plot for a test given person and item parameters and saves and/or renders the plot to the current device.
#' \cr\cr **`plot_xpl_tcc`** plots a TCC, with optional curves for item contributions.
#' \cr\cr **`plot_xpl_tif`** plots a TIF, with optional curves for item contributions.
#' \cr\cr **`plot_xpl_csem`** plots a CSEM curve.
#' @inheritParams plot_xpl_items
#' @param items Logical scalar indicating whether to include individual item contribution curves on the resulting plot.
#' @inheritParams process_plots
#' @return `NULL`. Called for the side effect of building and saving/rendering a plot.
#' @export
plot_xpl_tcc <- function(t, b, a = NULL, c = NULL, D = 1.702, items = T, test = NULL, prefix = NULL, sub = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::fork(base::is.null(prefix), ptp::.prefix(mc), prefix)
  test   <- ptp::fork(base::is.null(test), ptp::.test(mc), test)
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                      # infer the xpl IRT model
  if (!.quiet) {ptp::say("Build a ", mod, " test characteristic curve plot")}                                                                  # user update
  D      <- ptp:::D_value(D)                                                                                                                   # ensure valid value of [D]
  ni     <- ptp::N(b)                                                                                                                          # number of items
  np     <- ptp::N(t)                                                                                                                          # number of persons
  sub    <- ptp::xpl_test_subtitle(b, a = a, c = c, D = D, sub = sub, d = 2)                                                                   # build subtitle
  cap    <- ptp::.cap(test)                                                                                                                    # plot caption
  npar   <- base::.integer(base::substr(mod, 1, 1))                                                                                            # number of parameters
  prefix <- base::gsub("xpl", ptp::p0(npar, "pl"), prefix, fixed = T)                                                                          # replace "x" in "xpl"
  test   <- base::gsub("XPL", ptp::p0(npar, "PL"), test  , fixed = T)                                                                          # replace "X" in "XPL"
  minT   <- ptp::min0(t)                                                                                                                       # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                       # maximum theta value
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                           # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                           # y-axis expansion controls for ggplot2
  etx    <- ptp::xpl_tcc(t, b, a = a, c = c, D = D)                                                                                            # expected total raw score [x] given theta
  if (items) {                                                                                                                                 # IF item contributions are to be shown
    lab  <- ptp::p0(test, "\n", mod, " Test Characteristic Curve with Individual Item Contributions")                                          # : plot title
    IIC  <- "individual item contribution"                                                                                                     # : label for item contribution curves
    TCC  <- "test characteristic curve"                                                                                                        # : label for TCC
    data <- tibble::tibble(x = NA_real_, y = NA_real_, i = NA_integer_, type = NA_character_, .rows = 0)                                       # : zero-row data running tibble
    prob <- ptp::xpl_prob(t, b, a = a, c = c, D = D)                                                                                           # : [np] by [ni] matrix of correct-response probabilities
    prev <- base::rep(0, np)                                                                                                                   # : baseline expected total raw score
    for (i in 1:ni) {                                                                                                                          # : FOR each item
      curr <- prev + prob[ , i]                                                                                                                # : : add its vector of probabilities to the running expected total raw score vector
      prev <- curr                                                                                                                             # : : store it as the new baseline
      data <- base::rbind(data, tibble::tibble(x = t, y = curr, i = i, type = IIC))                                                            # : : append a tibble to the running tibble
    }                                                                                                                                          # : END FOR
    data      <- base::rbind(data, tibble::tibble(x = t, y = etx, i = i + 1, type = TCC))                                                      # : append the test characteristic curve sub tibble to the running tibble
    data$type <- base::factor(data$type, levels = base::c(IIC, TCC), ordered = T)                                                              # : set the order so the TCC prints on top of the last item contribution curve
    colors    <- ptp::ptp_colors(2)                                                                                                            # : need 2 colors (one for TCC, one for item contribution curves)
    colors[2] <- scales::alpha(colors[2], alpha = 0.25)                                                                                        # : set the opacity of the secondary color
    colors    <- base::rev(colors)                                                                                                             # : reverse the colors so that the primary color is for the TCC, the secondary for item contribution curves
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = type, group = i))                                           # : initialize ggplot mapping color to type and group to item
    p <- p + ggplot2::geom_hline(yintercept = base::c(0, ni), color = "grey60", linetype = "22", linewidth = 0.35)                             # : add light grey dashed horizontal reference lines at y = 0 and y = ni
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # : add a line geometry for the data
    p <- p + ggplot2::scale_color_manual(values = colors)                                                                                      # : specify colors to map to type
    p <- p + ggplot2::guides(color = ggplot2::guide_legend(override.aes = base::list(alpha = 1)))                                              # : override the alpha = 0.25 so the secondary color is fully opaque in the legend
  } else {                                                                                                                                     # ELSE
    lab  <- ptp::p0(mod, " Test Characteristic Curve")                                                                                         # : plot title
    data <- tibble::tibble(x = t, y = etx)                                                                                                     # : data tibble needs only x and y
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                                    # : initialize a ggplot
    p <- p + ggplot2::geom_hline(yintercept = base::c(0, ni), color = "grey60", linetype = "22", linewidth = 0.35)                             # : add light grey dashed horizontal reference lines at y = 0 and y = ni
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # : add a line geometry to the data
  }                                                                                                                                            # END IF
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t), breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)      # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(e), breaks = ptp:::xbrks(ni        ), limits = base::c(0   , ni  ), expand = exY)      # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T, leg.pos = "bottom", .quiet = .quiet) # polish the plot appearance
  p <- ptp::named_scalar_list(p, mod, ptp::fork(items, "_tcc_with_items", "_tcc"))                                                             # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)       # process the plot
}

#' @rdname plot_xpl_test
#' @export
plot_xpl_tif <- function(t, b, a = NULL, c = NULL, D = 1.702, items = T, test = NULL, prefix = NULL, sub = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::fork(base::is.null(prefix), ptp::.prefix(mc), prefix)
  test   <- ptp::fork(base::is.null(test), ptp::.test(mc), test)
  mod    <- ptp:::infer_mod(a = a, c = c)                                                                                                      # infer the xpl IRT model
  if (!.quiet) {ptp::say("Build a ", mod, " test information function plot")}                                                                  # user update
  D      <- ptp:::D_value(D)                                                                                                                   # validate arg
  ni     <- ptp:::ni_xpl(b, a = a, c = c)                                                                                                      # number of items
  np     <- ptp::N(t)                                                                                                                          # number of persons
  sub    <- ptp:::xpl_test_subtitle(b, a = a, c = c, D = D, sub = sub, d = 2)                                                                  # build subtitle
  cap    <- ptp::.cap(test)                                                                                                                    # plot caption
  npar   <- base::.integer(base::substr(mod, 1, 1))                                                                                            # number of parameters
  prefix <- base::gsub("xpl", ptp::p0(npar, "pl"), prefix, fixed = T)                                                                          # replace "x" in "xpl"
  test   <- base::gsub("XPL", ptp::p0(npar, "PL"), test  , fixed = T)                                                                          # replace "X" in "XPL"
  tif    <- ptp::xpl_tif(t = t, b = b, a = a, c = c, D = D)                                                                                    # expected total raw score [x] given theta
  minT   <- ptp::min0(t)                                                                                                                       # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                       # maximum theta value
  maxI   <- 1.05 * ptp::max0(tif)                                                                                                              # y-axis (information) upper bound
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                           # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                           # y-axis expansion controls for ggplot2
  if (items) {                                                                                                                                 # IF item contributions are to be shown
    lab  <- ptp::p0(test, "\n", mod, " Test Information Function with Individual Item Contributions")                                          # : plot title
    labI <- "individual item contribution"                                                                                                     # : label for item contribution curves
    labT <- "test information function"                                                                                                        # : label for TIF
    data <- tibble::tibble(x = NA_real_, y = NA_real_, i = NA_integer_, type = NA_character_, .rows = 0)                                       # : zero-row data running tibble
    IIF  <- ptp::xpl_iif(t, b, a = a, c = c, D = D)                                                                                            # : [np] by [ni] matrix of item information values
    prev <- base::rep(0, np)                                                                                                                   # : baseline expected total raw score
    for (i in 1:ni) {                                                                                                                          # : FOR each item
      curr <- prev + IIF[ , i]                                                                                                                 # : : add its vector of probabilities to the running expected total raw score vector
      prev <- curr                                                                                                                             # : : store it as the new baseline
      data <- base::rbind(data, tibble::tibble(x = t, y = curr, i = i, type = labI))                                                           # : : append a tibble to the running tibble
    }                                                                                                                                          # : END FOR
    data      <- base::rbind(data, tibble::tibble(x = t, y = tif, i = i + 1, type = labT))                                                     # : append the test characteristic curve sub tibble to the running tibble
    data$type <- base::factor(data$type, levels = base::c(labI, labT), ordered = T)                                                            # : set the order so the TIF prints on top of the last item contribution curve
    colors    <- ptp::ptp_colors(2)                                                                                                            # : need 2 colors (one for TIF, one for item contribution curves)
    colors[2] <- scales::alpha(colors[2], alpha = 0.25)                                                                                        # : set the opacity of the secondary color
    colors    <- base::rev(colors)                                                                                                             # : reverse the colors so that the primary color is for the TIF, the secondary for item contribution curves
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = type, group = i))                                           # : initialize ggplot mapping color to type and group to item
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                          # : add light grey dashed horizontal reference lines at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # : add a line geometry for the data
    p <- p + ggplot2::scale_color_manual(values = colors)                                                                                      # : specify colors to map to type
    p <- p + ggplot2::guides(color = ggplot2::guide_legend(override.aes = base::list(alpha = 1)))                                              # : override the alpha = 0.25 so the secondary color is fully opaque in the legend
  } else {                                                                                                                                     # ELSE
    lab  <- ptp::p0(mod, " Test Information Function")                                                                                         # : plot title
    data <- tibble::tibble(x = t, y = tif)                                                                                                     # : data tibble needs only x and y
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                                    # : initialize a ggplot
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                          # : add light grey dashed horizontal reference lines at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # : add a line geometry to the data
  }                                                                                                                                            # END IF
  p <- p + ggplot2::geom_hline(yintercept = 0, linewidth = 0.25)                                                                               # add a horizontal reference line at 0
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t   ), breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)   # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(info), breaks = ptp:::ibrks(maxI      ), limits = base::c(0   , maxI), expand = exY)   # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T, leg.pos = "bottom", .quiet = .quiet) # polish the plot appearance
  p <- ptp::named_scalar_list(p, mod, ptp::fork(items, "_tif_with_items", "_tif"))                                                             # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)       # process the plot
}

#' @rdname plot_xpl_test
#' @export
plot_xpl_csem <- function(t, b, a = NULL, c = NULL, D = 1.702, test = NULL, prefix = NULL, sub = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::fork(base::is.null(prefix), ptp::.prefix(mc), prefix)
  test   <- ptp::fork(base::is.null(test), ptp::.test(mc), test)
  mod    <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                    # what xpl model this is for
  if (!.quiet) {ptp::say("Build a ", mod, " test CSEM plot")}                                                                            # user update
  D      <- ptp:::D_value(D)                                                                                                             # ensure valid value of [D]
  sub    <- ptp:::xpl_test_subtitle(b, a = a, c = c, D = D, sub = sub, d = 2)                                                            # build subtitle
  mod    <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                    # what xpl model this is for
  cap    <- ptp::.cap(test)                                                                                                              # plot caption
  npar   <- base::.integer(base::substr(mod, 1, 1))                                                                                      # number of parameters
  prefix <- base::gsub("xpl", ptp::p0(npar, "pl"), prefix, fixed = T)                                                                    # replace "x" in "xpl"
  test   <- base::gsub("XPL", ptp::p0(npar, "PL"), test  , fixed = T)                                                                    # replace "X" in "XPL"
  csem   <- ptp::xpl_csem(t, b, a = a, c = c, D = D)                                                                                     # expected total raw score [x] given theta
  minT   <- ptp::min0(t)                                                                                                                 # minimum theta value
  maxT   <- ptp::max0(t)                                                                                                                 # maximum theta value
  maxC   <- 1.05 * ptp::max0(csem)                                                                                                       # y-axis (CSEM) upper bound
  exX    <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                     # x-axis expansion controls for ggplot2
  exY    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                     # y-axis expansion controls for ggplot2
  lab    <- ptp::p0(test, "\n", mod, " Conditional Standard Error of Measurement (CSEM)")                                                # plot title
  data   <- tibble::tibble(x = t, y = csem)                                                                                              # data tibble needs only x and y
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                                # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                      # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                 # add a line geometry to the data
  p <- p + ggplot2::scale_x_continuous(name = "θ"    , breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)     # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "SE(θ)", breaks = ptp:::ibrks(maxC      ), limits = base::c(0   , maxC), expand = exY)     # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T, .quiet = .quiet)               # polish the plot appearance
  p <- ptp::named_scalar_list(p, base::lower(mod), "_csem")                                                                              # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet) # process the plot
}

#' @encoding UTF-8
#' @family xpl_plots
#' @family xpl
#' @family sim
#' @title Generate IRT Data and Build All XPL IRT Plots (1PL, 2PL, and 3PL)
#' @description Includes an annotated 1PL, 2PL, and 3PL ICC plot for a random item, a TIF, a CSEM curve, non-annotated ICCs for all items, and IIFs for all items.
#' @inheritParams sim_3pl
#' @inheritParams polish_plot
#' @inheritParams process_plots
#' @return A named list containing all arguments necessary to replicate all plots produced by the call to this function.
#' @export
plot_xpl_all <- function(t, b, a, c, D = 1.702, test = NULL, prefix = NULL, sub = NULL, border = "black", cex = 1, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::fork(base::is.null(prefix), ptp::.prefix(mc), prefix)
  test   <- ptp::fork(base::is.null(test), ptp::.test(mc), test)
  if (!.quiet) {ptp::say("BUILD AND SAVE/RENDER 1PL, 2PL, AND 3PL PLOTS")}                                               # user update
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  i  <- base::which(base::abs(b) <= 1.5)                                                                                 # index items with b params in interval [-1.5, 1.5]
  i  <- base::sample(i, 1)                                                                                               # sample one of those items

  if (!.quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TCCs WITH ITEM CONTRIBUTIONS")}
  ptp::plot_xpl_tcc(t, b,               D = D, items = T, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_xpl_tcc(t, b, a = a,        D = D, items = T, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_xpl_tcc(t, b, a = a, c = c, D = D, items = T, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)

  if (!.quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TCCs WITHOUT ITEM CONTRIBUTIONS")}
  ptp::plot_xpl_tcc(t, b,               D = D, items = F, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_xpl_tcc(t, b, a = a,        D = D, items = F, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_xpl_tcc(t, b, a = a, c = c, D = D, items = F, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)

  if (!.quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TIFs WITH ITEM CONTRIBUTIONS")}
  ptp::plot_xpl_tif(t, b,               D = D, items = T, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_xpl_tif(t, b, a = a,        D = D, items = T, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_xpl_tif(t, b, a = a, c = c, D = D, items = T, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)

  if (!.quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TIFs WITHOUT ITEM CONTRIBUTIONS")}
  ptp::plot_xpl_tif(t, b,               D = D, items = F, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_xpl_tif(t, b, a = a,        D = D, items = F ,test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_xpl_tif(t, b, a = a, c = c, D = D, items = F, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)

  if (!.quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL CSEM")}
  ptp::plot_xpl_csem(t, b,               D = D, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_xpl_csem(t, b, a = a,        D = D, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_xpl_csem(t, b, a = a, c = c, D = D, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)

  if (!.quiet) {ptp::say("ANNOTATED ITEM CHARACTERISTIC CURVES (ICCs)")}
  ptp::plot_xpl_icc(t, b[i],                     D = D, item = i, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, .quiet = .quiet)
  ptp::plot_xpl_icc(t, b[i], a = a[i],           D = D, item = i, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, .quiet = .quiet)
  ptp::plot_xpl_icc(t, b[i], a = a[i], c = c[i], D = D, item = i, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, .quiet = .quiet)

  if (!.quiet) {ptp::say("NON-ANNOTATED ICCs")}
  if (!.quiet) {ptp::say("1PL item characteristic curves")};  ptp::plot_each_xpl_icc(t, b,               D = D, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "1PL ICCs"), dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("2PL item characteristic curves")};  ptp::plot_each_xpl_icc(t, b, a = a,        D = D, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "2PL ICCs"), dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("3PL item characteristic curves")};  ptp::plot_each_xpl_icc(t, b, a = a, c = c, D = D, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "3PL ICCs"), dev = dev, dpi = dpi, .quiet = .quiet)

  if (!.quiet) {ptp::say("ITEM INFORMATION FUNCTIONS (IIFs)")}
  if (!.quiet) {ptp::say("1PL item information functions")};  ptp::plot_each_xpl_iif(t, b,               D = D, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "1PL IIFs"), dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("2PL item information functions")};  ptp::plot_each_xpl_iif(t, b, a = a,        D = D, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "2PL IIFs"), dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("3PL item information functions")};  ptp::plot_each_xpl_iif(t, b, a = a, c = c, D = D, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "3PL IIFs"), dev = dev, dpi = dpi, .quiet = .quiet)
}

#' @describeIn plot_xpl_all Calls \code{\link{sim_3pl}}, uses the result to call \code{\link{plot_xpl_all}} to build, render, and/or store all possible 1PL, 2PL, and 3PL plots for the simulated test, and returns the result of the call to \code{\link{sim_3pl}}.
#' @export
plot_sim_xpl_all <- function(test = NULL, prefix = NULL, np = 100000, ni = 100, mt = 0, st = 1, gt = 0, rab = 0.85, ma = 0, sa = 0.2, mb = 0, sb = 0.7, gb = 0, no = 4, D = 1.702, sub = NULL, border = "black", cex = 1, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::fork(base::is.null(prefix), ptp::.prefix(mc), prefix)
  test   <- ptp::fork(base::is.null(test), ptp::.test(mc), test)
  x <- ptp::sim_3pl(test, prefix, np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, no = no, D = D, .quiet = .quiet)
  ptp::plot_xpl_all(x$t, x$b, x$a, x$c, D = D, test = test, prefix = prefix, sub = sub, border = border, cex = cex, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet)
  x
}
