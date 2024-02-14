# internals ####

# internal function to calculate the number of dichotomous items
ni_XPL <- function(b, a = NULL, c = NULL) {
  uni <- base::unique(base::c(ptp::N(b), ptp::N(a), ptp::N(c)))                                                          # unique numbers of item params
  nu  <- ptp::N(uni)                                                                                                     # length of the vector
  if (nu > 1) {                                                                                                          # IF there is more than one
    uni <- uni[uni != 0]                                                                                                 # : remove any zero lengths
    if (ptp::N(uni) > 1) {                                                                                               # : IF there are still more than one
      uni <- uni[uni != 1]                                                                                               # : : remove any one lengths
      if (ptp::N(uni) > 1) {base::stop("Inconsistent lengths among [a], [b], and [c] item parameters.")}                 # : : IF there are still more than one, lengths mismatch
  }}                                                                                                                     # END IF : END IF
  uni
}

# internal function to fill out item parameters into an [np] by [ni] matrix
par_mat <- function(x, np, ni) {
  if      (ptp::N(x) == ni) {base::matrix(base::rep(x, each  = np     ), nrow = np, ncol = ni)}                          # IF length matches number of items, rep each np times
  else if (ptp::N(x) == np) {base::matrix(base::rep(x, times = ni     ), nrow = np, ncol = ni)}                          # ELSE IF length matches number of persons, rep the vector ni times
  else if (ptp::N(x) == 1 ) {base::matrix(base::rep(x, times = ni * np), nrow = np, ncol = ni)}                          # ELSE IF length one, fill the whole matrix with the value
  else {stop("Invalid argument length of [x]")}
}

# internal function to infer the dichotomous IRT model
infer_mod <- function(a = NULL, c = NULL) {
  customA <- ptp::fork(ptp::N(a) == 1, a != 1, ptp::N(a) != 0) # whether there is any custom a param (i.e., not the default = 1)
  customC <- ptp::fork(ptp::N(c) == 1, c != 0, ptp::N(c) != 0) # whether there is any custom c param (i.e., not the default = 0)
  ptp::fork(customC, "3PL", ptp::fork(customA, "2PL", "1PL"))
}

# exported ####

#' @encoding UTF-8
#' @name plot_XPL_items
#' @family plots
#' @family IRT
#' @title Plot One or More Item Characteristic Curve (TCC) or Item Information Function (IIF) for an XPL IRT Model (1PL, 2PL, 3PL)
#' @description Builds an ICC or TIF for one or more items given person and item parameters and saves and/or renders the plot to the current device.
#' \cr\cr **`plot_XPL_ICC`** plots a single item's ICC.
#' \cr\cr **`plot_XPL_ICCs`** plots ICCs for multiple items on the same plot.
#' \cr\cr **`plot_each_XPL_ICC`** plots all item ICCs separately.
#' \cr\cr **`plot_XPL_IIF`** plots a single item's IIF.
#' \cr\cr **`plot_XPL_IIFs`** plots IIFs for multiple items on the same plot.
#' \cr\cr **`plot_each_XPL_IIF`** plots all item IIFs.
#' \cr\cr **`plot_XPL_abc`** Plots effects of difference in 1-, 2-, and 3-PL IRT item parameters on ICCs and Item Information Functions (IIFs). Plot titles are dependent on characteristics of the `a`, `b`, an `c` arguments, which are identified to determine whether the plot is for a 1PL, 2PL, or 3PL IRT model and to determine which item parameters are variable.
#' @inheritParams XPL_IRT
#' @param t Numeric scalar vector of \eqn{ N_p } \eqn{ \theta } parameters.
#' @param b Numeric scalar vector of \eqn{ N_i } \eqn{ b } parameters.
#' @param item Optional integer scalar item number for which to produce a plot.
#' @param across Logical scalar indicating whether to include a curve summing information across items.
#' @param name Optional character scalar file name.
#' @param lab Optional plot title.
#' @param np Integer scalar numbers of evenly-spaced \eqn{ \theta }-parameters to generate.
#' @param .annotate Logical scalar indicating whether to annotate the plot with item parameter values.
#' @inheritParams process_plots
#' @return `NULL`. Called for the side effect of building and saving/rendering a plot.
#' @export
plot_XPL_ICC <- function(t, b, a = NULL, c = NULL, D = 1.702, item = NULL, name = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_irt_plots", prefix = NULL, dev = "png", dpi = 300, .annotate = F, .quiet = T) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                                   # infer the XPL IRT model
  dot  <- ptp::caller() == "plot_each_XPL_ICC"                                                                                            # whether the user update should be just a dot
  if (!.quiet) {if (dot) {ptp::say(".")} else {ptp::say("Build a", mod, "item characteristic curve plot")}}                               # user update
  item <- ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " "))                                                                 # item label updated
  name <- ptp::fork(base::is.null(name),  ptp::p0(base::tolower(item), mod, " ICC", ptp::fork(.annotate, " (annotated)", "")), name)      # if no file name is provided, build a default one
  D    <- ptp:::D_value(D)                                                                                                                # validate arg
  sub  <- ptp:::XPL_item_subtitle(b, a = a, c = c, D = D, sub = sub)                                                                      # build the subtitle
  prob <- ptp::XPL_ICC(t, b, a = a, c = c, D = D)                                                                                         # expected total raw score [x] given theta
  minT <- ptp::min0(t)                                                                                                                    # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                    # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                        # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                        # y-axis expansion controls for ggplot2
  lab  <- base::paste0(item, mod, " IRT Item Characteristic Curve")                                                                       # plot title
  data <- tibble::tibble(x = t, y = prob)                                                                                                 # data tibble needs only x and y
  col  <- ptp::ptp_colors(3)                                                                                                              # get the first 3 ptp-package colors
  p    <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                              # initialize a ggplot
  p    <- p + ggplot2::geom_hline(yintercept = 0:1, color = "grey60", linetype = "22", linewidth = 0.35)                                  # add light grey dashed horizontal reference lines at y = 0 and y = 1
  if (.annotate) {                                                                                                                        # IF annotation is specified
    a    <- ptp::fork(ptp::N(a) == 0, 1, a)                                                                                               # : ensure there is an a-param
    c    <- ptp::fork(ptp::N(c) == 0, 0, c)                                                                                               # : ensure there is a c-param
    xPad <- 0.01 * (maxT - minT)                                                                                                          # : padding for shifting labels horizontally
    yPad <- 0.01                                                                                                                          # : padding for shifting labels vertically
    x0   <- b                                                                                                                             # : : horz midpoint of a-parameter reference line
    y0   <- (1 + c) / 2                                                                                                                   # : inflection point (vertically)
    yL   <- (c + y0) / 2                                                                                                                  # : midway between c-value and inflection point
    BL   <- ptp::spf("b = %0.3f", b)                                                                                                      # : b-parameter label formatted to 3 decimals
    y1   <- 0  ;  y2 <- y0 - 1.4 * yPad                                                                                                   # : vert start & end points for b-parameter reference line
    x1   <- b  ;  x2 <- b                                                                                                                 # : horz start & end points for b-parameter reference line
    p    <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[2])                                 # : add the b-parameter reference line
    p    <- p + ggplot2::annotate(geom = "text"   , x = x1 + xPad, y = yL, label = BL, color = col[2], hjust = 0, vjust = 0.5)            # : add the b-parameter reference line label
    if (mod != "1PL") {                                                                                                                   # : IF there is an a-parameter
      AL <- ptp::spf("a = %0.3f", a)                                                                                                      # : : a-parameter label to 3 decimals
      y1 <- c + 0.05                                                                                                                      # : : vert start of a-parameter reference line
      y2 <- 0.95                                                                                                                          # : : vert end of a-parameter reference line
      m  <- D * a / 4                                                                                                                     # : : slope of a-paramter reference line
      x1 <- x0 + (y1 - y0) / m                                                                                                            # : : horz start of a-parameter reference line
      x2 <- x0 + (y2 - y0) / m                                                                                                            # : : horz end of a-parameter reference line
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[1])                                 # : : add the a-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - 2.5 * xPad, y = y2 - yPad, label = AL, hjust = 1, vjust = 1, color = col[1]) # : : add the a-parameter label
    }                                                                                                                                     # : END IF
    if (mod == "3PL") {                                                                                                                   # : IF there is a c-parameter
      CL <- ptp::spf("c = %0.3f", c)                                                                                                      # : : c-parameter label to 3 decimals
      y1 <- c  ;  x1 <- minT                                                                                                              # : : vert and horz start of c-parameter reference line
      y2 <- c  ;  x2 <- b                                                                                                                 # : : vert and horz end of c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[3])                                 # : : add the c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - xPad, y = y1 + yPad, label = CL, hjust = 1, vjust = 0, color = col[3])       # : : add the c-parameter label
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[3])                                 # : : add the c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - xPad, y = y1 + yPad, label = CL, hjust = 1, vjust = 0, color = col[3])       # : : add the c-parameter label
    }                                                                                                                                     # : END IF
  }                                                                                                                                       # END IF
  ipLab <- "inflection\npoint"                                                                                                            # inflection point label
  eqLab <- ptp::fork(mod == "3PL", "P = (1 + c) / 2", "P = 0.5")                                                                          # label for P(x = 1 | theta = b)
  p <- p + ggplot2::geom_line(na.rm = T, color = "black")                                                                                 # add the ICC line
  if (.annotate) {                                                                                                                        # IF annotation is specified
    p <- p + ggplot2::annotate(geom = "point", x = x0, y = y0, shape = 1, size = 4, color = "red")                                        # : add the inflection point
    p <- p + ggplot2::annotate(geom = "segment", x = x0 + xPad, y = y0, xend = x0 + 1, yend = y0 - 0.05, color = "red")                   # : add a leader line to the inflection point
    p <- p + ggplot2::annotate(geom = "segment", x = minT, y = y0, xend = x0 - xPad, yend = y0, color = "red")                            # : add a leader line to the inflection point
    p <- p + ggplot2::annotate(geom = "text", x = x0 + 1 + xPad, y = y0 - 0.05, label = ipLab, color = "red", hjust = 0, vjust = 0.5)     # : add the inflection point label
    p <- p + ggplot2::annotate(geom = "text", x = minT + xPad, y = y0 + yPad, label = eqLab, color = "red", hjust = 0, vjust = 0)         # : add the label for P(x = 1 | theta = b)
  }                                                                                                                                       # END IF
  p <- p + ggplot2::scale_x_continuous(name = "θ"       , breaks = ptp:::tbrks(t), limits = base::c(minT, maxT), expand = exX)            # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "P(x = 1)", breaks = ptp:::pbrks( ), limits = base::c(0   , 1   ), expand = exY)            # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T, .quiet = .quiet)                # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                    # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)  # process the plot
}

#' @rdname plot_XPL_items
#' @export
plot_XPL_IIF <- function(item, t, b, a = NULL, c = NULL, D = 1.702, np = 10000, name = NULL, sub = sub, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                       # infer the XPL IRT model
  dot  <- ptp::caller() == "plot_each_XPL_ICC"                                                                                # whether the user update should be just a dot
  if (!.quiet) {if (dot) {ptp::say(".")} else {ptp::say("Build a", mod, "item characteristic curve plot")}}                   # user update
  item <- ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " "))                                                     # item label updated
  name <- ptp::fork(base::is.null(name),  ptp::p0(item, mod, " IIF"), name)                                                   # if no file name is provided, build a default one
  lab  <- ptp::p0(item, mod, " IRT Item Information Function")                                                                # plot title
  D    <- ptp:::D_value(D)                                                                                                    # validate arg
  sub  <- ptp:::XPL_item_subtitle(b, a = a, c = c, D = D, sub = sub)                                                          # build the subtitle
  info <- ptp::XPL_IIF(t, b, a = a, c = c, D = D)                                                                             # expected total raw score [x] given theta
  minT <- ptp::min0(t)                                                                                                        # minimum theta value
  maxT <- ptp::max0(t)                                                                                                        # maximum theta value
  maxI <- 1.05 * ptp::max0(info)                                                                                              # maximum y-axis value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                            # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                            # y-axis expansion controls for ggplot2
  data <- tibble::tibble(x = t, y = info)                                                                                     # data tibble needs only x and y
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                     # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                           # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                      # add a line geometry to the data
  p <- p + ggplot2::scale_x_continuous(name = "θ"   , breaks = ptp:::tbrks(t   ), limits = base::c(minT, maxT), expand = exX) # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "I(θ)", breaks = ptp:::ibrks(maxI), limits = base::c(0   , maxI), expand = exY) # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, hide.leg.lab = T, .quiet = .quiet)    # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                        # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
}

#' @rdname plot_XPL_items
#' @export
plot_XPL_ICCs <- function(t, b, a = NULL, c = NULL, D = 1.702, lab = NULL, name = NULL, sub = sub, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                                           # infer the XPL IRT model
  dot  <- ptp::caller() == "plot_XPL_abc"                                                                                                         # whether the user update should be just a dot
  if (!.quiet) {ptp::say(ptp::fork(dot, ".", base::c("Build a", mod, "plot with multiple item characteristic curves")))}                          # user update
  sub  <- ptp:::XPL_items_subtitle(b, a = a, c = c, D = D, sub = sub)                                                                             # build the subtitle
  name <- ptp::fork(base::is.null(name), ptp::p0("multi-item ", mod, " ICCs"), name)                                                              # IF no name is provided, use the default
  lab  <- ptp::fork(base::is.null(lab ), ptp::p0("Multiple "  , mod, " ICCs"), lab )                                                              # IF no plot title is provided, use the default
  D    <- ptp:::D_value(D)                                                                                                                        # validate arg
  ni   <- ptp:::ni_XPL(b, a = a, c = c)                                                                                                           # number of items
  np   <- ptp::N(t)                                                                                                                               # the number of persons
  labs <- ptp:::XPL_item_labels(b, a = a, c = c, d = 2)                                                                                           # build item labels
  nr   <- base::ceiling(ptp::N(labs) / 3)                                                                                                         # number of legend rows (default width can only handle 3)
  prob <- ptp::XPL_ICC(t, b, a = a, c = c, D = D)                                                                                                 # expected total raw score [x] given theta
  minT <- ptp::min0(t)                                                                                                                            # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                            # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                                # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                                # y-axis expansion controls for ggplot2
  data <- tibble::tibble(x = base::rep(t, ni), y = ptp::atoms(prob), item = base::rep(labs, each = np))                                           # data tibble needs only x and y
  col  <- ptp::ptp_colors(ni)                                                                                                                     # get the first [ni] ptp-package colors
  lty  <- ptp::ptp_linetypes(ni)                                                                                                                  # get the first [ni] ptp-package linetypes
  p    <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = item, linetype = item))                                       # initialize a ggplot
  p    <- p + ggplot2::geom_hline(yintercept = 0:1, color = "grey60", linetype = "22", linewidth = 0.35)                                          # add light grey dashed horizontal reference lines at y = 0 and y = 1
  p    <- p + ggplot2::geom_line(na.rm = T)                                                                                                       # add the ICC line
  p    <- p + ggplot2::scale_x_continuous(name = "θ"     , breaks = ptp:::tbrks(t), limits = base::c(minT, maxT), expand = exX)                   # set the x-axis scale
  p    <- p + ggplot2::scale_y_continuous(name = "P(x=1)", breaks = ptp:::pbrks( ), limits = base::c(0   , 1   ), expand = exY)                   # set the y-axis scale
  p    <- p + ggplot2::scale_color_manual(values = col)                                                                                           # set the color values
  p    <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                        # set the linetype values
  p    <- p + ggplot2::guides(colour = ggplot2::guide_legend(nrow = nr))                                                                          # ensure legend has right number of rows
  p    <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, leg.pos = "bottom", hide.leg.lab = T, .quiet = .quiet) # polish the plot appearance
  p    <- ptp::named_scalar_list(p, name)                                                                                                         # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)          # process the plot
}

#' @rdname plot_XPL_items
#' @export
plot_XPL_IIFs <- function(t, b, a = NULL, c = NULL, D = 1.702, across = F, lab = NULL, name = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                                           # infer the XPL IRT model
  dot  <- ptp::caller() == "plot_XPL_abc"                                                                                                         # whether the user update should be just a dot
  if (!.quiet) {ptp::say(ptp::fork(dot, ".", base::c("Build a", mod, "plot with multiple item information functions")))}                          # user update
  sub  <- ptp:::XPL_items_subtitle(b, a = a, c = c, D = D, sub = sub)                                                                             # build the subtitle
  name <- ptp::fork(base::is.null(name), ptp::p0("multi-item ", mod, " IIFs"), name)                                                              # IF no name is provided, use the default
  lab  <- ptp::fork(base::is.null(lab ), ptp::p0("Multiple "  , mod, " IIFs"), lab )                                                              # IF no plot title is provided, use the default
  D    <- ptp:::D_value(D)                                                                                                                        # validate arg
  ni   <- ptp:::ni_XPL(b, a = a, c = c)                                                                                                           # number of items
  np   <- ptp::N(t)                                                                                                                               # the number of persons
  labs <- ptp:::XPL_item_labels(b, a = a, c = c, d = 2, extra = ptp::fork(across, "Across Items", NULL))                                          # item identifiers (a, b, c values)
  nr   <- base::ceiling(ptp::N(labs) / 3)                                                                                                         # number of legend rows (default width can only handle 3)
  info <- ptp::XPL_IIF(t, b, a = a, c = c, D = D)                                                                                                 # expected total raw score [x] given theta
  if (across) {info <- base::cbind(info, base::matrix(ptp::rsums0(info), ncol = 1))}                                                              # add a column for sum across items if indicated
  minT <- ptp::min0(t)                                                                                                                            # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                            # maximum theta value
  maxI <- 1.05 * ptp::max0(ptp::atoms(info))                                                                                                      # maximum y-axis value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                                # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                                # y-axis expansion controls for ggplot2
  data <- tibble::tibble(x = base::rep(t, ni + across / 1), y = ptp::atoms(info), item = base::rep(labs, each = np))                              # data tibble needs x, y, and label
  col  <- ptp::ptp_colors(ni + across / 1)                                                                                                        # get the first [ni] ptp-package colors
  lty  <- ptp::ptp_linetypes(ni + across / 1)                                                                                                     # get the first [ni] ptp-package linetypes
  p    <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = item, linetype = item))                                       # initialize a ggplot
  p    <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                            # add light grey dashed horizontal reference lines at y = 0
  p    <- p + ggplot2::geom_line(na.rm = T)                                                                                                       # add the ICC line
  p    <- p + ggplot2::scale_x_continuous(name = "θ"   , breaks = ptp:::tbrks(t   ), limits = base::c(minT, maxT), expand = exX)                  # set the x-axis scale
  p    <- p + ggplot2::scale_y_continuous(name = "I(θ)", breaks = ptp:::ibrks(maxI), limits = base::c(0   , maxI), expand = exY)                  # set the y-axis scale
  p    <- p + ggplot2::scale_color_manual(values = col)                                                                                           # set the color values
  p    <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                        # set the linetype values
  p    <- p + ggplot2::guides(colour = ggplot2::guide_legend(nrow = nr))                                                                          # ensure right number of rows in legend
  p    <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, leg.pos = "bottom", hide.leg.lab = T, .quiet = .quiet) # polish the plot appearance
  p    <- ptp::named_scalar_list(p, name)                                                                                                         # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)          # process the plot
}

#' @rdname plot_XPL_items
#' @export
plot_each_XPL_ICC <- function(t, b, a = NULL, c = NULL, D = 1.702, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  D <- ptp:::D_value(D)
  if (!.quiet & ptp::caller() != "plot_XPL_all") {ptp::say("Build an item characteristic curve plot for each item")}
  for (i in 1:base::length(b)) {ptp::say("."); ptp::plot_XPL_ICC(t, b[i], a = a[i], c = c[i], item = i, D = D, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = T)}
}

#' @rdname plot_XPL_items
#' @export
plot_each_XPL_IIF <- function(t, b, a = NULL, c = NULL, D = 1.702, sub = sub, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  D <- ptp:::D_value(D)
  if (!.quiet & ptp::caller() != "plot_XPL_all") {ptp::say("Build an item information function plot for each item")}
  for (i in 1:ptp::N(b)) {ptp::say("."); ptp::plot_XPL_IIF(t, b[i], item = i, a = a[i], c = c[i], D = D, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = T)}
}

#' @rdname plot_XPL_items
#' @export
plot_XPL_abc <- function(t, b, a = NULL, c = NULL, D = 1.702, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  D       <- ptp:::D_value(D)                                                                                            # validate
  zeroA   <- ptp::N(a) == 0         ;  zeroC <- ptp::N(c) == 0                                                           # whether there are 0 a and c values
  oneB    <- ptp::N(b) == 1         ;  oneA  <- ptp::N(a) == 1         ;  oneC  <- ptp::N(c) == 1                        # whether there are 1 a, b, and c values
  multB   <- ptp::N(b) >= 2         ;  multA <- ptp::N(a) >= 2         ;  multC <- ptp::N(c) >= 2                        # whether there are 2+ a, b, and c values
  B1      <- multB & zeroA & zeroC  ;  B2    <- multB & oneA  & zeroC  ;  B3    <- multB & oneA  & oneC                  # whether only b varies by 1, 2, and 3PL model
  A2      <- oneB  & multA & zeroC  ;  A3    <- oneB  & multA & oneC   ;  C3    <- oneB  & oneA  & multC                 # whether only a varies by 2 and 3PL model, and whether only c varies for 3 PL
  BA3     <- multB & multA & oneC   ;  BC3   <- multB & oneA  & multC  ;  AC3   <- oneB  & multA & multC                 # whether only b and a, b and c, or a and c vary for 3PL
  All2    <- multB & multA & zeroC  ;  All3  <- multB & multA & multC                                                    # whether all params vary for 2PL and 3PL
  defB    <- ptp::fork(oneB, b == 0, F)                                                                                  # whether b and a params are the default values
  defA    <- ptp::fork(oneA, a == 1, F)
  labICC  <- ptp::fork(B1  , "Effect of b-Parameters on 1PL ICCs",                                                       # ICC plot label depends on what params vary and what model
             ptp::fork(B2  , "Effect of b-Parameters on 2PL ICCs",
             ptp::fork(B3  , "Effect of b-Parameters on 3PL ICCs",
             ptp::fork(A2  , "Effect of a-Parameters on 2PL ICCs",
             ptp::fork(A3  , "Effect of a-Parameters on 3PL ICCs",
             ptp::fork(C3  , "Effect of c-Parameters on 3PL ICCs",
             ptp::fork(BA3 , "Effect of b- and a-Parameters on 3PL ICCs",
             ptp::fork(BC3 , "Effect of b- and c-Parameters on 3PL ICCs",
             ptp::fork(AC3 , "Effect of a- and c-Parameters on 3PL ICCs",
             ptp::fork(All2, "Effect of b- and a-Parameters on 2PL ICCs",
             ptp::fork(All3, "Effect of b-, a-, and c-Parameters on 3PL ICCs",
                             stop("Unrecognized combination of a, b, and c parameters."))))))))))))
  with    <- ptp::fork(B2 & defA       , ""                      ,                                                       # suffix if there is are non-default, single params
             ptp::fork(A2 & defB       , ""                      ,
             ptp::fork(C3 & defA & defB, ""                      ,
             ptp::fork(B2 | BC3        , " with constant a"      ,
             ptp::fork(A2 | AC3        , " with constant b"      ,
             ptp::fork(BA3             , " with constant c"      ,
             ptp::fork(B3              , " with constant a and c",
             ptp::fork(A3              , " with constant b and c",
             ptp::fork(C3              , " with constant a and b", "")))))))))
  labIIF  <- base::gsub("ICCs"       , "IIFs"       , labICC , fixed = T)                                                # replace ICC with IIF for IIF plot titles
  nameICC <- base::gsub("Parameters ", ""           , labICC , fixed = T)                                                # create ICC plot file name
  nameICC <- base::gsub("- "         , " "          , nameICC, fixed = T)
  nameICC <- base::gsub("-,"         , ","          , nameICC, fixed = T)
  nameICC <- base::gsub("-"          , " "          , nameICC, fixed = T)
  nameICC <- ptp::p0(nameICC, with)
  nameIIF <- base::gsub("Parameters ", ""           , labIIF , fixed = T)                                                # create IIF plot file name
  nameIIF <- base::gsub("- "         , " "          , nameIIF, fixed = T)
  nameIIF <- base::gsub("-,"         , ","          , nameIIF, fixed = T)
  nameIIF <- base::gsub("-"          , " "          , nameIIF, fixed = T)
  nameIIF <- ptp::p0(nameIIF, with)
  update  <- base::gsub("ICCs"       , "ICCs & IIFs", labICC , fixed = T)                                                # create user update message
  update  <- base::gsub("Parameters ", ""           , update , fixed = T)
  update  <- base::gsub("- "         , " "          , update , fixed = T)
  update  <- base::gsub("-,"         , ","          , update , fixed = T)
  update  <- base::gsub("-"          , " "          , update , fixed = T)
  if (!.quiet) {ptp::say(update)}                                                                                        # update if specified
  ptp::plot_XPL_ICCs(t, b, a = a, c = c, D = D, lab = labICC, name = nameICC, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_IIFs(t, b, a = a, c = c, D = D, lab = labIIF, name = nameIIF, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
}

#' @encoding UTF-8
#' @name plot_XPL_test
#' @family plots
#' @family IRT
#' @title Plot a Test Characteristic Curve (TCC), Test Information Function (TIF), or the Conditional Standard Error of Measurement (CSEM) for an XPL IRT Model (1PL, 2PL, 3PL)
#' @description Builds a TCC, TIF, or CSEM plot for a test given person and item parameters and saves and/or renders the plot to the current device.
#' \cr\cr **`plot_XPL_TCC`** plots a TCC, with optional curves for item contributions.
#' \cr\cr **`plot_XPL_TIF`** plots a TIF, with optional curves for item contributions.
#' \cr\cr **`plot_XPL_CSEM`** plots a CSEM curve.
#' @inheritParams plot_XPL_items
#' @param items Logical scalar indicating whether to include individual item contribution curves on the resulting plot.
#' @inheritParams process_plots
#' @return `NULL`. Called for the side effect of building and saving/rendering a plot.
#' @export
plot_XPL_TCC <- function(t, b, a = NULL, c = NULL, D = 1.702, items = T, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                                        # infer the XPL IRT model
  if (!.quiet) {ptp::say("Build a", mod, "test characteristic curve plot")}                                                                    # user update
  D    <- ptp:::D_value(D)                                                                                                                     # ensure valid value of [D]
  ni   <- ptp::N(b)                                                                                                                            # number of items
  np   <- ptp::N(t)                                                                                                                            # number of persons
  sub  <- ptp:::XPL_test_subtitle(b, a = a, c = c, D = D, sub = sub, d = 2)                                                                    # build subtitle
  minT <- ptp::min0(t)                                                                                                                         # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                         # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                             # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                             # y-axis expansion controls for ggplot2
  etx  <- ptp::XPL_TCC(t, b, a = a, c = c, D = D)                                                                                              # expected total raw score [x] given theta
  if (items) {                                                                                                                                 # IF item contributions are to be shown
    lab  <- ptp::p0(mod, " Test Characteristic Curve with Individual Item Contributions")                                                      # : plot title
    IIC  <- "individual item contribution"                                                                                                     # : label for item contribution curves
    TCC  <- "test characteristic curve"                                                                                                        # : label for TCC
    data <- tibble::tibble(x = NA_real_, y = NA_real_, i = NA_integer_, type = NA_character_, .rows = 0)                                       # : zero-row data running tibble
    prob <- ptp::XPL_prob(t, b, a = a, c = c, D = D)                                                                                           # : [np] by [ni] matrix of correct-response probabilities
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
  p <- p + ggplot2::scale_x_continuous(name = "θ"   , breaks = ptp:::tbrks(t), limits = base::c(minT, maxT), expand = exX)                     # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "E(x)", breaks = ptp:::xbrks(ni   ), limits = base::c(0   , ni  ), expand = exY)                 # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T, leg.pos = "bottom", .quiet = .quiet) # polish the plot appearance
  p <- ptp::named_scalar_list(p, mod, ptp::fork(items, " TCC with items", " TCC"))                                                             # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)       # process the plot
}

#' @rdname plot_XPL_test
#' @export
plot_XPL_TIF <- function(t, b, a = NULL, c = NULL, D = 1.702, items = T, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                                        # infer the XPL IRT model
  if (!.quiet) {ptp::say("Build a", mod, "test information function plot")}                                                                    # user update
  D    <- ptp:::D_value(D)                                                                                                                     # validate arg
  ni   <- ptp:::ni_XPL(b, a = a, c = c)                                                                                                        # number of items
  np   <- ptp::N(t)                                                                                                                            # number of persons
  sub  <- ptp:::XPL_test_subtitle(b, a = a, c = c, D = D, sub = sub, d = 2)                                                                    # build subtitle
  tif  <- ptp::XPL_TIF(t = t, b = b, a = a, c = c, D = D)                                                                                      # expected total raw score [x] given theta
  minT <- ptp::min0(t)                                                                                                                         # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                         # maximum theta value
  maxI <- 1.05 * ptp::max0(tif)                                                                                                                # y-axis (information) upper bound
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                             # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                             # y-axis expansion controls for ggplot2
  if (items) {                                                                                                                                 # IF item contributions are to be shown
    lab  <- ptp::p0(mod, " Test Information Function with Individual Item Contributions")                                                      # : plot title
    labI <- "individual item contribution"                                                                                                     # : label for item contribution curves
    labT <- "test information function"                                                                                                        # : label for TIF
    data <- tibble::tibble(x = NA_real_, y = NA_real_, i = NA_integer_, type = NA_character_, .rows = 0)                                       # : zero-row data running tibble
    IIF  <- ptp::XPL_IIF(t, b, a = a, c = c, D = D)                                                                                            # : [np] by [ni] matrix of item information values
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
  p <- p + ggplot2::scale_x_continuous(name = "θ"   , breaks = ptp:::tbrks(t), limits = base::c(minT, maxT), expand = exX)                     # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "I(θ)", breaks = ptp:::ibrks(maxI), limits = base::c(0   , maxI), expand = exY)                  # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T, leg.pos = "bottom", .quiet = .quiet) # polish the plot appearance
  p <- ptp::named_scalar_list(p, mod, ptp::fork(items, " TIF with items", " TIF"))                                                             # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)       # process the plot
}

#' @rdname plot_XPL_test
#' @export
plot_XPL_CSEM <- function(t, b, a = NULL, c = NULL, D = 1.702, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                      # what XPL model this is for
  if (!.quiet) {ptp::say("Build a", mod, "test CSEM plot")}                                                                              # user update
  D    <- ptp:::D_value(D)                                                                                                               # ensure valid value of [D]
  sub  <- ptp:::XPL_test_subtitle(b, a = a, c = c, D = D, sub = sub, d = 2)                                                              # build subtitle
  mod  <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                      # what XPL model this is for
  CSEM <- ptp::XPL_CSEM(t, b, a = a, c = c, D = D)                                                                                       # expected total raw score [x] given theta
  minT <- ptp::min0(t)                                                                                                                   # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                   # maximum theta value
  maxC <- 1.05 * ptp::max0(CSEM)                                                                                                         # y-axis (CSEM) upper bound
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                       # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                       # y-axis expansion controls for ggplot2
  lab  <- ptp::p0(mod, " Conditional Standard Error of Measurement (CSEM)")                                                              # plot title
  data <- tibble::tibble(x = t, y = CSEM)                                                                                                # data tibble needs only x and y
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                                # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                      # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                 # add a line geometry to the data
  p <- p + ggplot2::scale_x_continuous(name = "θ"    , breaks = ptp:::tbrks(t   ), limits = base::c(minT, maxT), expand = exX)           # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "SE(θ)", breaks = ptp:::ibrks(maxC), limits = base::c(0   , maxC), expand = exY)           # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T, .quiet = .quiet)               # polish the plot appearance
  p <- ptp::named_scalar_list(p, mod, " CSEM")                                                                                           # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet) # process the plot
}

#' @encoding UTF-8
#' @family plots
#' @family XPL
#' @title Generate IRT Data and Build All 1PL, 2PL, and 3PL IRT Plots
#' @description Includes an annotated 1PL, 2PL, and 3PL ICC plot for a random item, a TIF, a CSEM curve, plots demonstrating the effects of differences in item parameters, non-annotated ICCs for all items, and IIFs for all items.
#' @param inheritParams sim_2PL
#' @param interitParams process_plots
#' @param ni.eff Integer scalar number of evenly-spaced item parameters to generate to show the effect of differences in item parameters on ICC and IIF plots.
#' @param max.t Optional numeric scalar maximum \eqn{ \theta } value for generating evenly-spaced values in the interval `[-max.t, max.t]`.
#' @param max.b Optional numeric scalar maximum \eqn{ b } value for generating evenly-spaced values in the interval `[-max.b, max.b]`.
#' @param min.a,max.a Optional numeric scalar minimum and maximum \eqn{ a } value for generating evenly-spaced values in the interval `[min.a, max.a]`.
#' @param min.c,max.c Numeric scalar minimum and maximum \eqn{ c } value for generating evenly-spaced values in the interval `[min.c, max.c]`.
#' @return A named list containing all arguments necessary to replicate all plots produced by the call to this function.
#' @export
plot_XPL_all <- function(t = NULL, a = NULL, b = NULL, c = NULL, D = 1.702, np = 10000, ni = 40, ni.eff = 7, max.t = NULL, max.b = NULL, min.a = NULL, max.a = NULL, min.c = 0, max.c = 0.4, no = 4, mt = 0, st = 1, gt = 0, rab = 0.85, mb = 0, sb = 0.7, gb = 0, ma = 0, sa = 0.2, sub = NULL, cap = NULL, border = "black", cex = 1, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {ptp::say("BUILD AND SAVE/RENDER 1PL, 2PL, AND 3PL PLOTS")}                                               # user update
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  NI <- ptp:::ni_XPL(b, a = a, c = c)                                                                                    # number of items with supplied params
  NP <- ptp::N(t)                                                                                                        # number of persons with supplied thetas
  ni <- ptp::fork(NI == 0, ptp::fork(base::is.null(ni),    40, ni), NI)                                                  # if (no supplied items ) if ([ni] is NULL) default to    40 else take [ni] ELSE take supplied number
  np <- ptp::fork(NP == 0, ptp::fork(base::is.null(t ), 10000, np), NP)                                                  # if (no supplied thetas) if ([np] is NULL) default to 10000 else take [np] ELSE take supplied number
  c  <- ptp::fork(ptp::N(c) == 0, ptp::sim_c(ni = ni, no = no, .quiet = .quiet), c)                                      # if no supplied c, generate some
  ab <- ptp::fork(ptp::N(b) == 0 | ptp::N(a) == 0,                                                                       # list of a and b params
                  ptp::sim_ab(ni = ni, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, .quiet = .quiet),         #   ...IF none supplied, generate
                  base::list(a = a, b = b))                                                                              #   ...ELSE store supplied values
  b  <- ab$b                                                                                                             # extract b vals
  a  <- ab$a                                                                                                             # extract a vals
  t  <- ptp::fork(ptp::N(t) == 0, ptp::even_ts(D = D, n = np    , max.t = max.t), t)                                     # IF no supplied thetas, generate evenly spaced values, ELSE take supplied values
  bb <-                           ptp::even_bs(D = D, n = ni.eff, max.b = max.b)                                         # generate evenly spaced b values for parameter effect plots
  aa <- base::sample(             ptp::even_as(D = D, n = ni.eff, min.a = min.a, max.a = max.a), ni.eff)                 # generate evenly spaced a values for parameter effect plots
  cc <- base::sample(             ptp::even_cs(       n = ni.eff, min.c = min.c, max.c = max.c), ni.eff)                 # generate evenly spaced c values for parameter effect plots
  i  <- base::which(base::abs(b) <= 1.5)                                                                                 # index items with b params in interval [-1.5, 1.5]
  i  <- base::sample(i, 1)                                                                                               # sample one of those items
  ii <- base::sample(1:ni.eff, 1)                                                                                        # sample one item for parameter effect plots
  if (!.quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TCCs WITH ITEM CONTRIBUTIONS")}
  ptp::plot_XPL_TCC(t, b,               D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TCC(t, b, a = a,        D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TCC(t, b, a = a, c = c, D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TCCs WITHOUT ITEM CONTRIBUTIONS")}
  ptp::plot_XPL_TCC(t, b,               D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TCC(t, b, a = a,        D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TCC(t, b, a = a, c = c, D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TIFs WITH ITEM CONTRIBUTIONS")}
  ptp::plot_XPL_TIF(t, b,               D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TIF(t, b, a = a,        D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TIF(t, b, a = a, c = c, D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL TIFs WITHOUT ITEM CONTRIBUTIONS")}
  ptp::plot_XPL_TIF(t, b,               D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TIF(t, b, a = a,        D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TIF(t, b, a = a, c = c, D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("TESTWIDE 1PL, 2PL, AND 3PL CSEM")}
  ptp::plot_XPL_CSEM(t, b,               D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_CSEM(t, b, a = a,        D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_CSEM(t, b, a = a, c = c, D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("DEMONSTRATIONS OF ITEM PARAMETER EFFECTS")}
  # Effect of differences in just one parameter
  ptp::plot_XPL_abc(t, bb    ,                         D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_abc(t, 0     , a = aa    ,             D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_abc(t, 0     , a = 1     , c = cc    , D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  # Effect of differences in just one parameter in the 2PL model
  ptp::plot_XPL_abc(t, bb    , a = aa[ii],             D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_abc(t, bb[ii], a = aa    ,             D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  # Effect of differences in just one parameter in the 3PL model
  ptp::plot_XPL_abc(t, bb    , a = aa[ii], c = cc[ii], D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_abc(t, bb[ii], a = aa    , c = cc[ii], D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_abc(t, bb[ii], a = aa[ii], c = cc    , D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  # Effect of differences in just two parameters in the 3PL model
  ptp::plot_XPL_abc(t, bb    , a = aa    , c = cc[ii], D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_abc(t, bb    , a = aa[ii], c = cc    , D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_abc(t, bb[ii], a = aa    , c = cc    , D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  # Effect of differences in all 2PL/3PL model parameters
  ptp::plot_XPL_abc(t, bb, a = aa,         D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_abc(t, bb, a = aa, c = cc, D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("ANNOTATED ITEM CHARACTERISTIC CURVES (ICCs)")}
  ptp::plot_XPL_ICC(t, b[i],                     D = D, item = i, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, .quiet = .quiet)
  ptp::plot_XPL_ICC(t, b[i], a = a[i],           D = D, item = i, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, .quiet = .quiet)
  ptp::plot_XPL_ICC(t, b[i], a = a[i], c = c[i], D = D, item = i, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, .quiet = .quiet)
  if (!.quiet) {ptp::say("NON-ANNOTATED ICCs")}
  if (!.quiet) {ptp::say("1PL item characteristic curves")};  ptp::plot_each_XPL_ICC(t, b,               D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "1PL ICCs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("2PL item characteristic curves")};  ptp::plot_each_XPL_ICC(t, b, a = a,        D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "2PL ICCs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("3PL item characteristic curves")};  ptp::plot_each_XPL_ICC(t, b, a = a, c = c, D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "3PL ICCs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("ITEM INFORMATION FUNCTIONS (IIFs)")}
  if (!.quiet) {ptp::say("1PL item information functions")};  ptp::plot_each_XPL_IIF(t, b,               D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "1PL IIFs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("2PL item information functions")};  ptp::plot_each_XPL_IIF(t, b, a = a,        D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "2PL IIFs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {ptp::say("3PL item information functions")};  ptp::plot_each_XPL_IIF(t, b, a = a, c = c, D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "3PL IIFs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  base::list(t = t, a = a, b = b, c = c, D = D, i = i, np = np, ni = ni, no = no, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, sub = sub, cap = cap, border = border, cex = cex, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi)
}
