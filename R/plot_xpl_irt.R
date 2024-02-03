# plot labeling ####

pbrks <- function() {base::seq(0, 1, by = 0.1)}                                                                          # p(x = 1) breaks at every 0.10
tbrks <- function(t) {base::pretty(t, n = base::min(15, base::round(ptp::max0(t) - ptp::min0(t) + 1)))}                  # as many breaks as whole numbers in the theta range with a max of 15
xbrks <- function(ni) {base::pretty(0:ni, n = 11)}                                                                       # about 11 total raw score breaks
ibrks <- function(maxI) {base::pretty(base::seq(0, maxI, length.out = 100), n = 11)}                                     # about 11 information breaks

xpl_one_item_subtitle <- function(b, a = NULL, c = NULL, sub = NULL, d = 3) {
  t <- ptp::p0(base::c("b", "a", "c"), " = %0.", d, "f")                                                                   # sprintf template
  if      (ptp::fork(base::is.null(a), T, a == 1)) {y <- base::c(ptp::spf(t[1], b)                                      )} # IF there is no a-parameter, format only b-parameter
  else if (ptp::fork(base::is.null(c), T, c == 1)) {y <- base::c(ptp::spf(t[1], b), ptp::spf(t[2], a)                   )} # ELSE IF there is no c-parameter, format only a- and b-parameters
  else                                             {y <- base::c(ptp::spf(t[1], b), ptp::spf(t[2], a), ptp::spf(t[3], c))} # ELSE format all three
  ptp::p0(base::c(sub, y), collapse = "\n")                                                                                # separate formatted parameters with newlines
}

xpl_multi_item_subtitle <- function(b, a = NULL, c = NULL, sub = NULL, d = 2) {
  ni  <- ptp::N(b)
  tb  <- ptp::p0("%+0.", d, "f")
  tac <- ptp::p0(" %0.", d, "f")
  if (ni > 9) {
    i <- 1:5
    j <- (ni - 3):ni
    b <- base::c(ptp::spf(tb, b[i]), "...", ptp::spf(tb, b[j]))
    if (!base::is.null(a)) {a <- base::c(ptp::spf(tac, a[i]), "...", ptp::spf(tac, a[j]))}
    if (!base::is.null(c)) {c <- base::c(ptp::spf(tac, c[i]), "...", ptp::spf(tac, c[j]))}
  } else {
    b <- ptp::spf(tb, b)
    if (!base::is.null(a)) {a <- ptp::spf(tac, a)}
    if (!base::is.null(c)) {c <- ptp::spf(tac, c)}
  }
  b <- ptp::p0("b = {", ptp::p0(b, collapse = ", "), "}")
  if (!base::is.null(a)) {a <- ptp::p0("a = {", ptp::p0(a, collapse = ", "), "}")}
  if (!base::is.null(c)) {c <- ptp::p0("c = {", ptp::p0(c, collapse = ", "), "}")}
  ptp::p0(base::c(sub, b, a, c), collapse = "\n")
}

xpl_item_labels <- function(b, a = NULL, c = NULL, d = 2, extra = NULL) {
  t <- ptp::p0(base::c("b", ", a", ", c"), " = %0.", d, "f")                                                             # sprintf template
  y <- ptp::spf(t[1], b)                                                                                                 # the starts of item identifiers (identified by parameters)
  if (!base::is.null(a)) {y <- ptp::p0(y, ptp::spf(t[2], a))}                                                            # if there are a-parameters, append them
  if (!base::is.null(c)) {y <- ptp::p0(y, ptp::spf(t[3], c))}                                                            # if there are c-parameters, append them
  y <- base::c(y, ptp::fork(base::is.null(extra), NULL, extra))                                                          # add an extra label if supplied
  base::factor(y, levels = y, ordered = T)                                                                               # as factor to ensure ordering matches given item parameters
}

# plotting ####

#' @encoding UTF-8
#' @name plot_xpl_items
#' @family plots
#' @family IRT
#' @title Plot One or More Item Characteristic Curve (TCC) or Item Information Function (IIF) for an xpl IRT Model (1PL, 2PL, 3PL)
#' @description Builds an ICC or TIF for one or more items given person and item parameters and saves and/or renders the plot to the current device.
#' \cr\cr **`plot_xpl_icc`** plots a single item's ICC.
#' \cr\cr **`plot_xpl_iccs`** plots ICCs for multiple items on the same plot.
#' \cr\cr **`plot_xpl_iccs_each`** plots all item ICCs separately.
#' \cr\cr **`plot_xpl_iif`** plots a single item's IIF.
#' \cr\cr **`plot_xpl_iifs`** plots IIFs for multiple items on the same plot.
#' \cr\cr **`plot_xpl_iifs_each`** plots all item IIFs.
#' @inheritParams xpl_irt
#' @param lab Character scalar plot title.
#' @param item Integer scalar item number for which to produce a plot.
#' @param .annotate Logical scalar indicating whether to annotate the plot with item parameter values.
#' @inheritParams process_plots
#' @return `NULL`. Called for the side effect of building and saving/rendering a plot.
#' @export
plot_xpl_icc <- function(item, theta, b, a = NULL, c = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .annotate = F, quiet = T) {
  mod  <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                     # what XPL model this is for
  b    <- ptp::fork(ptp::N(b) == 1, b, b[item])                                                                                         # select the single-item b
  a    <- ptp::fork(ptp::N(a) == 0, 1, ptp::fork(ptp::N(a) == 1, a, a[item]))                                                           # select the single-item a
  c    <- ptp::fork(ptp::N(c) == 0, 0, ptp::fork(ptp::N(c) == 1, c, c[item]))                                                           # select the single-item c
  sub  <- ptp:::xpl_one_item_subtitle(b, a = a, c = c, sub = sub)                                                                       # build the subtitle
  prob <- ptp::xpl_prob(theta, b, a = a, c = c)                                                                                         # expected total raw score [x] given theta
  minT <- ptp::min0(theta)                                                                                                              # minimum theta value
  maxT <- ptp::max0(theta)                                                                                                              # maximum theta value
  rngT <- maxT - minT                                                                                                                   # range of theta values
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                      # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                      # y-axis expansion controls for ggplot2
  lab  <- base::paste0("Item Characteristic Curve for ", mod, " Item ", item)                                                           # plot title
  data <- tibble::tibble(x = theta, y = prob)                                                                                           # data tibble needs only x and y
  col  <- ptp::ptp_colors(3)                                                                                                            # get the first 3 ptp-package colors
  p    <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                            # initialize a ggplot
  p    <- p + ggplot2::geom_hline(yintercept = 0:1, color = "grey60", linetype = "22", linewidth = 0.35)                                # add light grey dashed horizontal reference lines at y = 0 and y = 1
  if (.annotate) {                                                                                                                      # IF annotation is specified
    xPad <- 0.01 * (maxT - minT)                                                                                                        # : padding for shifting labels horizontally
    yPad <- 0.01                                                                                                                        # : padding for shifting labels vertically
    x0   <- b                                                                                                                           # : : horz midpoint of a-parameter reference line
    y0   <- (1 + c) / 2                                                                                                                 # : inflection point (vertically)
    yL   <- (c + y0) / 2                                                                                                                # : midway between c-value and inflection point
    BL   <- ptp::spf("b = %0.3f", b)                                                                                                    # : b-parameter label formatted to 3 decimals
    y1   <- 0  ;  y2 <- y0 - 1.4 * yPad                                                                                                 # : vert start & end points for b-parameter reference line
    x1   <- b  ;  x2 <- b                                                                                                               # : horz start & end points for b-parameter reference line
    p    <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[2])                               # : add the b-parameter reference line
    p    <- p + ggplot2::annotate(geom = "text"   , x = x1 + xPad, y = yL, label = BL, color = col[2], hjust = 0, vjust = 0.5)          # : add the b-parameter reference line label
    if (mod != "1PL") {                                                                                                                 # : IF there is an a-parameter
      AL <- ptp::spf("a = %0.3f", a)                                                                                                    # : : a-parameter label to 3 decimals
      y1 <- c + 0.05                                                                                                                    # : : vert start of a-parameter reference line
      y2 <- 0.95                                                                                                                        # : : vert end of a-parameter reference line
      m  <- a / 4                                                                                                                       # : : slope of a-paramter reference line
      x1 <- x0 + (y1 - y0) / m                                                                                                          # : : horz start of a-parameter reference line
      x2 <- x0 + (y2 - y0) / m                                                                                                          # : : horz end of a-parameter reference line
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[1])                               # : : add the a-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - 2 * xPad, y = y2 - yPad, label = AL, hjust = 1, vjust = 1, color = col[1]) # : : add the a-parameter label
    }                                                                                                                                   # : END IF
    if (mod == "3PL") {                                                                                                                 # : IF there is a c-parameter
      CL <- ptp::spf("c = %0.3f", c)                                                                                                    # : : c-parameter label to 3 decimals
      y1 <- c  ;  x1 <- minT                                                                                                            # : : vert and horz start of c-parameter reference line
      y2 <- c  ;  x2 <- b                                                                                                               # : : vert and horz end of c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[3])                               # : : add the c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - xPad, y = y1 + yPad, label = CL, hjust = 1, vjust = 0, color = col[3])     # : : add the c-parameter label
      p  <- p + ggplot2::annotate(geom = "segment", x = x1, y = y1, xend = x2, yend = y2, color = col[3])                               # : : add the c-parameter reference line
      p  <- p + ggplot2::annotate(geom = "text"   , x = x2 - xPad, y = y1 + yPad, label = CL, hjust = 1, vjust = 0, color = col[3])     # : : add the c-parameter label
    }                                                                                                                                   # : END IF
  }                                                                                                                                     # END IF
  ipLab <- "inflection\npoint"                                                                                                          # inflection point label
  eqLab <- ptp::fork(mod == "3PL", "(1 + c) / 2", "0.5")                                                                                # label for P(x = 1 | theta = b)
  p <- p + ggplot2::geom_line(na.rm = T, color = "black")                                                                               # add the ICC line
  if (.annotate) {                                                                                                                      # IF annotation is specified
    p <- p + ggplot2::annotate(geom = "point", x = x0, y = y0, shape = 1, size = 4, color = "red")                                      # : add the inflection point
    p <- p + ggplot2::annotate(geom = "segment", x = x0 + xPad, y = y0, xend = x0 + 1, yend = y0 - 0.05, color = "red")                 # : add a leader line to the inflection point
    p <- p + ggplot2::annotate(geom = "segment", x = minT, y = y0, xend = x0 - xPad, yend = y0, color = "red")                          # : add a leader line to the inflection point
    p <- p + ggplot2::annotate(geom = "text", x = x0 + 1 + xPad, y = y0 - 0.05, label = ipLab, color = "red", hjust = 0, vjust = 0.5)   # : add the inflection point label
    p <- p + ggplot2::annotate(geom = "text", x = minT + xPad, y = y0 + yPad, label = eqLab, color = "red", hjust = 0, vjust = 0)       # : add the label for P(x = 1 | theta = b)
  }                                                                                                                                     # END IF
  p <- p + ggplot2::scale_x_continuous(name = "θ"       , breaks = ptp:::tbrks(theta), limits = base::c(minT, maxT), expand = exX)      # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "P(x = 1)", breaks = ptp:::pbrks(     ), limits = base::c(0   , 1   ), expand = exY)      # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T)                               # polish the plot appearance
  p <- ptp::named_scalar_list(p, mod, " Item-", item, " ICC", ptp::fork(.annotate, " (annotated)", ""))                                 # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = quiet)  # process the plot
}

#' @rdname plot_xpl_items
#' @export
plot_xpl_iccs <- function(lab, theta, b, a = NULL, c = NULL, sub = sub, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  mod  <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                    # what XPL model this is for
  ni   <- ptp::N(b)                                                                                                                    # the number of item
  np   <- ptp::N(theta)                                                                                                                # the number of persons
  labs <- ptp:::xpl_item_labels(b, a = a, c = c, d = 2)                                                                                # build item labels
  nr   <- base::ceiling(ptp::N(labs) / 3)                                                                                              # number of legend rows (default width can only handle 3)
  prob <- ptp::xpl_prob(theta, b, a = a, c = c)                                                                                        # expected total raw score [x] given theta
  minT <- ptp::min0(theta)                                                                                                             # minimum theta value
  maxT <- ptp::max0(theta)                                                                                                             # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                     # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                     # y-axis expansion controls for ggplot2
  data <- tibble::tibble(x = base::rep(theta, ni), y = ptp::atoms(prob), item = base::rep(labs, each = np))                            # data tibble needs only x and y
  col  <- ptp::ptp_colors(ni)                                                                                                          # get the first [ni] ptp-package colors
  lty  <- ptp::ptp_linetypes(ni)                                                                                                       # get the first [ni] ptp-package linetypes
  p    <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = item, linetype = item))                            # initialize a ggplot
  p    <- p + ggplot2::geom_hline(yintercept = 0:1, color = "grey60", linetype = "22", linewidth = 0.35)                               # add light grey dashed horizontal reference lines at y = 0 and y = 1
  p    <- p + ggplot2::geom_line(na.rm = T)                                                                                            # add the ICC line
  p    <- p + ggplot2::scale_x_continuous(name = "θ"     , breaks = ptp:::tbrks(theta), limits = base::c(minT, maxT), expand = exX)    # set the x-axis scale
  p    <- p + ggplot2::scale_y_continuous(name = "P(x=1)", breaks = ptp:::pbrks(     ), limits = base::c(0   , 1   ), expand = exY)    # set the y-axis scale
  p    <- p + ggplot2::scale_color_manual(values = col)                                                                                # set the color values
  p    <- p + ggplot2::scale_linetype_manual(values = lty)                                                                             # set the linetype values
  p    <- p + ggplot2::guides(colour = ggplot2::guide_legend(nrow = nr))                                                               # ensure legend has right number of rows
  p    <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, leg.pos = "bottom", hide.leg.lab = T)       # polish the plot appearance
  p    <- ptp::named_scalar_list(p, mod, " Multiple-Item ICC")                                                                         # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = quiet) # process the plot
}

#' @rdname plot_xpl_items
#' @export
plot_xpl_iccs_each <- function(theta, b, a = NULL, c = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  if (!quiet) {base::cat("\nBuild and render and/or save an ICC plot for each item")}
  for (i in 1:base::length(b)) {base::cat("."); ptp::plot_xpl_icc(i, theta, b[i], a = a[i], c = c[i], sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)}
}

#' @rdname plot_xpl_items
#' @export
plot_xpl_iif <- function(item, theta, b, a = NULL, c = NULL, sub = sub, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  mod  <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                    # what XPL model this is for
  b    <- ptp::fork(ptp::N(b) == 1, b, b[item])                                                                                        # select the single-item b
  a    <- ptp::fork(ptp::N(a) == 1, a, a[item])                                                                                        # select the single-item a
  c    <- ptp::fork(ptp::N(c) == 1, c, c[item])                                                                                        # select the single-item c
  sub  <- ptp:::xpl_one_item_subtitle(b, a = a, c = c, sub = sub)                                                                      # build the subtitle
  info <- ptp::xpl_iif(theta, b, a = a, c = c)                                                                                         # expected total raw score [x] given theta
  minT <- ptp::min0(theta)                                                                                                             # minimum theta value
  maxT <- ptp::max0(theta)                                                                                                             # maximum theta value
  maxI <- 1.05 * ptp::max0(info)                                                                                                       # maximum y-axis value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                     # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                     # y-axis expansion controls for ggplot2
  lab  <- base::paste0(mod, " Item-", item, " Item Information Function")                                                              # plot title
  data <- tibble::tibble(x = theta, y = info)                                                                                          # data tibble needs only x and y
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                              # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                    # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                               # add a line geometry to the data
  p <- p + ggplot2::scale_x_continuous(name = "θ"   , breaks = ptp:::tbrks(theta), limits = base::c(minT, maxT), expand = exX)         # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "I(θ)", breaks = ptp:::ibrks(maxI ), limits = base::c(0   , maxI), expand = exY)         # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, hide.leg.lab = T)                              # polish the plot appearance
  p <- ptp::named_scalar_list(p, mod, " Item-", item, " IIF")                                                                          # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = quiet) # process the plot
}

#' @rdname plot_xpl_items
#' @export
plot_xpl_iifs <- function(lab, theta, b, a = NULL, c = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  mod  <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                    # what XPL model this is for
  ni   <- ptp::N(b)                                                                                                                    # the number of item
  np   <- ptp::N(theta)                                                                                                                # the number of persons
  labs <- ptp:::xpl_item_labels(b, a = a, c = c, d = 2, extra = "Across Items")                                                        # item identifiers (a, b, c values)
  nr   <- base::ceiling(ptp::N(labs) / 3)                                                                                              # number of legend rows (default width can only handle 3)
  info <- ptp::xpl_iif(theta, b, a = a, c = c)                                                                                         # expected total raw score [x] given theta
  info <- base::cbind(info, base::matrix(ptp::rsums0(info), ncol = 1))                                                                 # append a total-across-items column
  minT <- ptp::min0(theta)                                                                                                             # minimum theta value
  maxT <- ptp::max0(theta)                                                                                                             # maximum theta value
  maxI <- 1.05 * ptp::max0(ptp::atoms(info))                                                                                           # maximum y-axis value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                     # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                     # y-axis expansion controls for ggplot2
  data <- tibble::tibble(x = base::rep(theta, ni + 1), y = ptp::atoms(info), item = base::rep(labs, each = np))                        # data tibble needs x, y, and label
  col  <- ptp::ptp_colors(ni + 1)                                                                                                      # get the first [ni] ptp-package colors
  lty  <- ptp::ptp_linetypes(ni + 1)                                                                                                   # get the first [ni] ptp-package linetypes
  p    <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = item, linetype = item))                            # initialize a ggplot
  p    <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                 # add light grey dashed horizontal reference lines at y = 0
  p    <- p + ggplot2::geom_line(na.rm = T)                                                                                            # add the ICC line
  p    <- p + ggplot2::scale_x_continuous(name = "θ"   , breaks = ptp:::tbrks(theta), limits = base::c(minT, maxT), expand = exX)      # set the x-axis scale
  p    <- p + ggplot2::scale_y_continuous(name = "I(θ)", breaks = ptp:::ibrks(maxI ), limits = base::c(0   , maxI), expand = exY)      # set the y-axis scale
  p    <- p + ggplot2::scale_color_manual(values = col)                                                                                # set the color values
  p    <- p + ggplot2::scale_linetype_manual(values = lty)                                                                             # set the linetype values
  p    <- p + ggplot2::guides(colour = ggplot2::guide_legend(nrow = nr))                                                               # ensure right number of rows in legend
  p    <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, leg.pos = "bottom", hide.leg.lab = T)       # polish the plot appearance
  p    <- ptp::named_scalar_list(p, mod, " multi-tem IIFs")                                                                            # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = quiet) # process the plot
}

#' @rdname plot_xpl_items
#' @export
plot_xpl_iifs_each <- function(theta, b, a = NULL, c = NULL, sub = sub, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  if (!quiet) {base::cat("\nBuild and render and/or save an IIF plot for each item")}
  for (i in 1:base::length(b)) {base::cat("."); ptp::plot_xpl_iif(i, theta, b[i], a = a[i], c = c[i], sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)}
}

#' @encoding UTF-8
#' @name plot_xpl_test
#' @family plots
#' @family IRT
#' @title Plot a Test Characteristic Curve (TCC), Test Information Function (TIF), or the Conditional Standard Error of Measurement (CSEM) for an xpl IRT Model (1PL, 2PL, 3PL)
#' @description Builds a TCC, TIF, or CSEM plot for a test given person and item parameters and saves and/or renders the plot to the current device.
#' \cr\cr **`plot_xpl_tcc`** plots a TCC, with optional curves for item contributions.
#' \cr\cr **`plot_xpl_tif`** plots a TIF, with optional curves for item contributions.
#' \cr\cr **`plot_xpl_csem`** plots a CSEM curve.
#' @inheritParams xpl_irt
#' @param items Logical scalar indicating whether to include individual item contribution curves on the resulting plot.
#' @inheritParams process_plots
#' @return `NULL`. Called for the side effect of building and saving/rendering a plot.
#' @export
plot_xpl_tcc <- function(theta, b, a = NULL, c = NULL, items = T, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  mod  <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                    # what XPL model this is for
  ni   <- base::length(b)                                                                                                              # number of items
  np   <- base::length(theta)                                                                                                          # number of persons
  sub  <- ptp:::xpl_multi_item_subtitle(b, a = a, c = c, sub = sub, d = 2)                                                             # build subtitle
  minT <- ptp::min0(theta)                                                                                                             # minimum theta value
  maxT <- ptp::max0(theta)                                                                                                             # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                     # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                     # y-axis expansion controls for ggplot2
  ext  <- ptp::xpl_tcc(theta, b, a = a, c = c)                                                                                         # expected total raw score [x] given theta
  if (items) {                                                                                                                         # IF item contributions are to be shown
    lab  <- ptp::p0(mod, " Test Characteristic Curve with Individual Item Contributions")                                              # : plot title
    iic  <- "Individual item contribution"                                                                                             # : label for item contribution curves
    tcc  <- "Test characteristic curve"                                                                                                # : label for TCC
    data <- tibble::tibble(x = NA_real_, y = NA_real_, i = NA_integer_, type = NA_character_, .rows = 0)                               # : zero-row data running tibble
    prob <- ptp::xpl_prob(theta, b, a = a, c = c)                                                                                      # : [np] by [ni] matrix of correct-response probabilities
    prev <- base::rep(0, np)                                                                                                           # : baseline expected total raw score
    for (i in 1:ni) {                                                                                                                  # : FOR each item
      curr <- prev + prob[ , i]                                                                                                        # : : add its vector of probabilities to the running expected total raw score vector
      prev <- curr                                                                                                                     # : : store it as the new baseline
      data <- base::rbind(data, tibble::tibble(x = theta, y = curr, i = i, type = iic))                                                # : : append a tibble to the running tibble
    }                                                                                                                                  # : END FOR
    data      <- base::rbind(data, tibble::tibble(x = theta, y = ext, i = i + 1, type = tcc))                                          # : append the test characteristic curve sub tibble to the running tibble
    data$type <- base::factor(data$type, levels = base::c(iic, tcc), ordered = T)                                                      # : set the order so the TCC prints on top of the last item contribution curve
    colors    <- ptp::ptp_colors(2)                                                                                                    # : need 2 colors (one for TCC, one for item contribution curves)
    colors[2] <- scales::alpha(colors[2], alpha = 0.25)                                                                                # : set the opacity of the secondary color
    colors    <- base::rev(colors)                                                                                                     # : reverse the colors so that the primary color is for the TCC, the secondary for item contribution curves
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = type, group = i))                                   # : initialize ggplot mapping color to type and group to item
    p <- p + ggplot2::geom_hline(yintercept = base::c(0, ni), color = "grey60", linetype = "22", linewidth = 0.35)                     # add light grey dashed horizontal reference lines at y = 0 and y = ni
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                             # : add a line geometry for the data
    p <- p + ggplot2::scale_color_manual(values = colors)                                                                              # : specify colors to map to type
    p <- p + ggplot2::guides(color = ggplot2::guide_legend(override.aes = base::list(alpha = 1)))                                      # : override the alpha = 0.25 so the secondary color is fully opaque in the legend
  } else {                                                                                                                             # ELSE
    lab  <- ptp::p0(mod, " Test Characteristic Curve")                                                                                 # : plot title
    data <- tibble::tibble(x = theta, y = ext)                                                                                         # : data tibble needs only x and y
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                            # : initialize a ggplot
    p <- p + ggplot2::geom_hline(yintercept = base::c(0, ni), color = "grey60", linetype = "22", linewidth = 0.35)                     # add light grey dashed horizontal reference lines at y = 0 and y = ni
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                             # : add a line geometry to the data
  }                                                                                                                                    # END IF
  p <- p + ggplot2::scale_x_continuous(name = "θ"   , breaks = ptp:::tbrks(theta), limits = base::c(minT, maxT), expand = exX)         # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "E(x)", breaks = ptp:::xbrks(ni   ), limits = base::c(0   , ni  ), expand = exY)         # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T, leg.pos = "bottom")          # polish the plot appearance
  p <- ptp::named_scalar_list(p, mod, ptp::fork(items, " TCC with items", " TCC"))                                                     # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = quiet) # process the plot
}

#' @rdname plot_xpl_test
#' @export
plot_xpl_tif <- function(theta, b, a = NULL, c = NULL, items = T, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  mod  <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                    # what XPL model this is for
  ni   <- base::length(b)                                                                                                              # number of items
  np   <- base::length(theta)                                                                                                          # number of persons
  sub  <- ptp:::xpl_multi_item_subtitle(b, a = a, c = c, sub = sub, d = 2)                                                             # build subtitle
  tif  <- ptp::xpl_tif(theta, b, a = a, c = c)                                                                                         # expected total raw score [x] given theta
  minT <- ptp::min0(theta)                                                                                                             # minimum theta value
  maxT <- ptp::max0(theta)                                                                                                             # maximum theta value
  maxI <- 1.05 * ptp::max0(tif)                                                                                                        # y-axis (information) upper bound
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                     # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                     # y-axis expansion controls for ggplot2
  if (items) {                                                                                                                         # IF item contributions are to be shown
    lab  <- ptp::p0(mod, " Test Information Function with Individual Item Contributions")                                              # : plot title
    labI <- "Individual item contribution"                                                                                             # : label for item contribution curves
    labT <- "Test information function"                                                                                                # : label for TIF
    data <- tibble::tibble(x = NA_real_, y = NA_real_, i = NA_integer_, type = NA_character_, .rows = 0)                               # : zero-row data running tibble
    iif  <- ptp::xpl_iif(theta, b, a = a, c = c)                                                                                       # : [np] by [ni] matrix of item information values
    prev <- base::rep(0, np)                                                                                                           # : baseline expected total raw score
    for (i in 1:ni) {                                                                                                                  # : FOR each item
      curr <- prev + iif[ , i]                                                                                                         # : : add its vector of probabilities to the running expected total raw score vector
      prev <- curr                                                                                                                     # : : store it as the new baseline
      data <- base::rbind(data, tibble::tibble(x = theta, y = curr, i = i, type = labI))                                               # : : append a tibble to the running tibble
    }                                                                                                                                  # : END FOR
    data      <- base::rbind(data, tibble::tibble(x = theta, y = tif, i = i + 1, type = labT))                                         # : append the test characteristic curve sub tibble to the running tibble
    data$type <- base::factor(data$type, levels = base::c(labI, labT), ordered = T)                                                    # : set the order so the TIF prints on top of the last item contribution curve
    colors    <- ptp::ptp_colors(2)                                                                                                    # : need 2 colors (one for TIF, one for item contribution curves)
    colors[2] <- scales::alpha(colors[2], alpha = 0.25)                                                                                # : set the opacity of the secondary color
    colors    <- base::rev(colors)                                                                                                     # : reverse the colors so that the primary color is for the TIF, the secondary for item contribution curves
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, color = type, group = i))                                   # : initialize ggplot mapping color to type and group to item
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                  # : add light grey dashed horizontal reference lines at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                             # : add a line geometry for the data
    p <- p + ggplot2::scale_color_manual(values = colors)                                                                              # : specify colors to map to type
    p <- p + ggplot2::guides(color = ggplot2::guide_legend(override.aes = base::list(alpha = 1)))                                      # : override the alpha = 0.25 so the secondary color is fully opaque in the legend
  } else {                                                                                                                             # ELSE
    lab  <- ptp::p0(mod, " Test Information Function")                                                                                 # : plot title
    data <- tibble::tibble(x = theta, y = tif)                                                                                         # : data tibble needs only x and y
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                            # : initialize a ggplot
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                  # : add light grey dashed horizontal reference lines at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                             # : add a line geometry to the data
  }                                                                                                                                    # END IF
  p <- p + ggplot2::geom_hline(yintercept = 0, linewidth = 0.25)                                                                       # add a horizontal reference line at 0
  p <- p + ggplot2::scale_x_continuous(name = "θ"   , breaks = ptp:::tbrks(theta), limits = base::c(minT, maxT), expand = exX)         # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "I(θ)", breaks = ptp:::ibrks(maxI ), limits = base::c(0   , maxI), expand = exY)         # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T, leg.pos = "bottom")          # polish the plot appearance
  p <- ptp::named_scalar_list(p, mod, ptp::fork(items, " TIF with items", " TIF"))                                                     # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = quiet) # process the plot
}

#' @rdname plot_xpl_test
#' @export
plot_xpl_csem <- function(theta, b, a = NULL, c = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  sub  <- ptp:::xpl_multi_item_subtitle(b, a = a, c = c, sub = sub, d = 2)                                                             # build subtitle
  mod  <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                    # what XPL model this is for
  csem <- ptp::xpl_csem(theta, b, a = a, c = c)                                                                                        # expected total raw score [x] given theta
  minT <- ptp::min0(theta)                                                                                                             # minimum theta value
  maxT <- ptp::max0(theta)                                                                                                             # maximum theta value
  maxC <- 1.05 * ptp::max0(csem)                                                                                                       # y-axis (CSEM) upper bound
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                     # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                     # y-axis expansion controls for ggplot2
  lab  <- ptp::p0(mod, " Conditional Standard Error of Measurement")                                                                   # plot title
  data <- tibble::tibble(x = theta, y = csem)                                                                                          # data tibble needs only x and y
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                              # initialize a ggplot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                    # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                               # add a line geometry to the data
  p <- p + ggplot2::scale_x_continuous(name = "θ"    , breaks = ptp:::tbrks(theta), limits = base::c(minT, maxT), expand = exX)        # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "SE(θ)", breaks = ptp:::ibrks(maxC ), limits = base::c(0   , maxC), expand = exY)        # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, cap = cap, border = border, cex = cex, sub = sub, hide.leg.lab = T)                              # polish the plot appearance
  p <- ptp::named_scalar_list(p, mod, " CSEM")                                                                                         # place it in a 1-element named list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = quiet) # process the plot
}

#' @encoding UTF-8
#' @name plot_xpl_params
#' @title Plot Effects of Difference in 1-, 2-, and 3-PL IRT Item Parameters
#' @description **`plot_xpl_b`** Creates a plot demonstrating the effect of differences in only \eqn{ b } parameters.
#' \cr\cr **`plot_xpl_a`** Creates a plot demonstrating the effect of differences in only \eqn{ a } parameters.
#' \cr\cr **`plot_xpl_c`** Creates a plot demonstrating the effect of differences in only \eqn{ c } parameters.
#' \cr\cr **`plot_xpl_ab`** Creates a plot demonstrating the effect of differences in \eqn{ b } and \eqn{ a }-parameters.
#' \cr\cr **`plot_xpl_abc`** Creates a plot demonstrating the effect of differences in \eqn{ b } and \eqn{ a }, and \eqn{ c } parameters.
#' @param theta An optional vector of \eqn{ \theta } parameter values.
#' @param a An optional vector of \eqn{ a } parameter values.
#' @param b An optional vector of \eqn{ b } parameter values.
#' @param c An optional vector of \eqn{ c } parameter values.
#' @inheritParams plot_xpl_items
#' @return `NULL`. Called for side effect of building and rendering/saving plots.
#' @export
plot_xpl_b <- function(theta = NULL, b = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  theta <- ptp::fork(base::is.null(theta), base::seq(-6, 6, by = 0.01), theta)
  b     <- ptp::fork(base::is.null(b    ), -3:3                       , b    )
  ptp::plot_xpl_iccs("ICC Effects of Differences in Only b Parameters", theta, b, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = ptp::p0(ptp::atoms(prefix, "effect of b params"), collapse = "_"), dev = dev, dpi = dpi, quiet = quiet)
  ptp::plot_xpl_iifs("IIF Effects of Differences in Only b Parameters", theta, b, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = ptp::p0(ptp::atoms(prefix, "effect of b params"), collapse = "_"), dev = dev, dpi = dpi, quiet = quiet)
}

#' @rdname plot_xpl_params
#' @export
plot_xpl_a <- function(theta = NULL, a = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  theta <- ptp::fork(base::is.null(theta), base::seq(-6, 6, by = 0.01)       , theta)
  a     <- ptp::fork(base::is.null(a    ), base::c(0.25, 0.5, 1, 1.5, 2, 2.5), a    )
  b     <- base::rep(0, ptp::N(a))
  ptp::plot_xpl_iccs("ICC Effects of Differences in Only a Parameters", theta, b, a = a, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = ptp::p0(ptp::atoms(prefix, "effect of a params"), collapse = ""), dev = dev, dpi = dpi, quiet = quiet)
  ptp::plot_xpl_iifs("IIF Effects of Differences in Only a Parameters", theta, b, a = a, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = ptp::p0(ptp::atoms(prefix, "effect of b params"), collapse = "_"), dev = dev, dpi = dpi, quiet = quiet)
}

#' @rdname plot_xpl_params
#' @export
plot_xpl_c <- function(theta = NULL, c = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  theta <- ptp::fork(base::is.null(theta), base::seq(-6, 6  , by = 0.01), theta)
  c     <- ptp::fork(base::is.null(c    ), base::seq( 0, 0.3, by = 0.05), c)
  b     <- base::rep(0, ptp::N(c))
  a     <- base::rep(1, ptp::N(c))
  ptp::plot_xpl_iccs("ICC Effects of Differences in Only c Parameters", theta, b, a = a, c = c, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = ptp::p0(ptp::atoms(prefix, "effect of c params"), collapse = ""), dev = dev, dpi = dpi, quiet = quiet)
  ptp::plot_xpl_iifs("IIF Effects of Differences in Only c Parameters", theta, b, a = a, c = c, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = ptp::p0(ptp::atoms(prefix, "effect of c params"), collapse = ""), dev = dev, dpi = dpi, quiet = quiet)
}

#' @rdname plot_xpl_params
#' @export
plot_xpl_ab <- function(theta = NULL, b = NULL, a = NULL, c = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  theta <- ptp::fork(base::is.null(theta), base::seq(-6, 6  , by = 0.01), theta)
  b <- ptp::fork(base::is.null(b), base::c(-3.00, -2.00, -1.00, 0.00, 1.00, 2.00, 3.00), b)
  a <- ptp::fork(base::is.null(a), base::sample(base::c( 0.25,  0.50,  0.75, 1.00, 1.50, 2.00, 2.50), ptp::N(b)), a)
  ptp::plot_xpl_iccs("ICC Effect of Differences in 2PL IRT Item Parameters", theta, b, a = a, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = ptp::p0(ptp::atoms(prefix, "effect of 2PL item params"), collapse = ""), dev = dev, dpi = dpi, quiet = quiet)
  ptp::plot_xpl_iifs("IIF Effect of Differences in 2PL IRT Item Parameters", theta, b, a = a, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = ptp::p0(ptp::atoms(prefix, "effect of 2PL item params"), collapse = ""), dev = dev, dpi = dpi, quiet = quiet)
}

#' @rdname plot_xpl_params
#' @export
plot_xpl_abc <- function(theta = NULL, a = NULL, b = NULL, c = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, quiet = F) {
  theta <- ptp::fork(base::is.null(theta), base::seq(-6, 6, by = 0.01), theta)
  b <- ptp::fork(base::is.null(b), base::c(-3.00, -2.00, -1.00, 0.00, 1.00, 2.00, 3.00), b)
  a <- ptp::fork(base::is.null(a), base::sample(base::c( 0.25,  0.50,  0.75, 1.00, 1.50, 2.00, 2.50), ptp::N(b)), a)
  c <- ptp::fork(base::is.null(c), base::sample(base::c( 0.00,  0.05,  0.10, 0.15, 0.20, 0.25, 0.30), ptp::N(b)), c)
  ptp::plot_xpl_iccs("TCC Effect of Differences in 3PL IRT Item Parameters", theta, b, a = a, c = c, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = ptp::p0(ptp::atoms(prefix, "effect of 3PL item params"), collapse = ""), dev = dev, dpi = dpi, quiet = quiet)
  ptp::plot_xpl_iifs("IIF Effect of Differences in 3PL IRT Item Parameters", theta, b, a = a, c = c, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = ptp::p0(ptp::atoms(prefix, "effect of 3PL item params"), collapse = ""), dev = dev, dpi = dpi, quiet = quiet)
}

#' @encoding UTF-8
#' @family plots
#' @family xpl
#' @title Generate IRT Data and Build All 1PL, 2PL, and 3PL IRT Plots
#' @description Includes an annotated 1PL, 2PL, and 3PL ICC plot for a random item, a TIF, a CSEM curve, plots demonstrating the effects of differences in item parameters, non-annotated ICCs for all items, and IIFs for all items.
#' @param inheritParams sim_2PL
#' @param interitParams process_plots
#' @return `NULL`. Called for its side effect of building and rendering/saving plots.
#' @export
plot_xpl_all <- function(theta = NULL, a = NULL, b = NULL, c = NULL, np = NULL, ni = NULL, no = 4, mt = 0, st = 1, gt = 0, rab = 0.85, mb = 0, sb = 0.7, gb = 0, ma = 0, sa = 0.2, sub = NULL, cap = NULL, border = "black", cex = 1, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300) {
  base::cat("\nBUILD AND SAVE/RENDER 1PL, 2PL, AND 3PL PLOTS")
  simt   <- !base::is.null(np) | base::is.null(theta)
  simabc <- !base::is.null(ni) | base::is.null(b) | base::is.null(a) | base::is.null(c)
  ni     <- ptp::fork(base::is.null(ni),    50, ni)
  np     <- ptp::fork(base::is.null(np), 10000, np)
  t      <- ptp::fork(simt, ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = T)$t, theta)
  if (simabc) {
    b <- ptp::sim_ab(ni = ni, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, quiet = T)
    a <- b$a
    b <- b$b
    c <- ptp::sim_c(ni = ni, no = 4, quiet = T)
  }
  i <- base::sample(1:ni, 1)
  base::cat("\nTestwide 1PL, 2PL, and 3PL TCCs with item contributions")
  ptp::plot_xpl_tcc(t, b, a = NULL, c = NULL, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_tcc(t, b, a = a   , c = NULL, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_tcc(t, b, a = a   , c = c   , items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)

  base::cat("\nTestwide 1PL, 2PL, and 3PL TCCs without item contributions")
  ptp::plot_xpl_tcc(t, b, a = NULL, c = NULL, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_tcc(t, b, a = a   , c = NULL, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_tcc(t, b, a = a   , c = c   , items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)

  base::cat("\nTestwide 1PL, 2PL, and 3PL TIFs with item contributions")
  ptp::plot_xpl_tif(t, b, a = NULL, c = NULL, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_tif(t, b, a = a   , c = NULL, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_tif(t, b, a = a   , c = c   , items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)

  base::cat("\nTestwide 1PL, 2PL, and 3PL TIFs without item contributions")
  ptp::plot_xpl_tif(t, b, a = NULL, c = NULL, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_tif(t, b, a = a   , c = NULL, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_tif(t, b, a = a   , c = c   , items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)

  base::cat("\nTestwide 1PL, 2PL, and 3PL CSEM plots")
  ptp::plot_xpl_csem(t, b, a = NULL, c = NULL, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_csem(t, b, a = a   , c = NULL, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_csem(t, b, a = a   , c = c   , sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)

  base::cat("\nPlots demonstrating item parameter effects")
  ptp::plot_xpl_b(sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_a(sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_c(sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_ab(sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  ptp::plot_xpl_abc(sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, quiet = T)

  base::cat("\nAn annotated ICC each for 1PL, 2PL, and 3PL")
  ptp::plot_xpl_icc(i, t, b, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, quiet = T)
  ptp::plot_xpl_icc(i, t, b, a = a,sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, quiet = T)
  ptp::plot_xpl_icc(i, t, b, a = a, c = c, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, quiet = T)

  base::cat("\nAll 1PL ICCs");  ptp::plot_xpl_iccs_each(t, b, a = NULL, c = NULL, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "1PL ICCs"), prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  base::cat("\nAll 2PL ICCs");  ptp::plot_xpl_iccs_each(t, b, a = a   , c = NULL, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "2PL ICCs"), prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  base::cat("\nALL 3PL ICCs");  ptp::plot_xpl_iccs_each(t, b, a = a   , c = c   , sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "3PL ICCs"), prefix = prefix, dev = dev, dpi = dpi, quiet = T)

  base::cat("\nAll 1PL IIFs");  ptp::plot_xpl_iifs_each(t, b, a = NULL, c = NULL, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "1PL IIFs"), prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  base::cat("\nAll 2PL IIFs");  ptp::plot_xpl_iifs_each(t, b, a = a   , c = NULL, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "2PL IIFs"), prefix = prefix, dev = dev, dpi = dpi, quiet = T)
  base::cat("\nAll 3PL IIFs");  ptp::plot_xpl_iifs_each(t, b, a = a   , c = c   , sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "3PL IIFs"), prefix = prefix, dev = dev, dpi = dpi, quiet = T)
}
