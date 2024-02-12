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

# internal functions to create axis breaks
pbrks <- function() {base::seq(0, 1, by = 0.1)}                                                                          # p(x = 1) breaks at every 0.10
tbrks <- function(t) {base::pretty(t, n = base::min(15, base::round(ptp::max0(t) - ptp::min0(t) + 1)))}                  # as many breaks as whole numbers in the theta range with a max of 15
xbrks <- function(ni) {base::pretty(0:ni, n = 11)}                                                                       # about 11 total raw score breaks
ibrks <- function(maxI) {base::pretty(base::seq(0, maxI, length.out = 100), n = 11)}                                     # about 11 information breaks

# internal function to create a single-item plotting subtitle
XPL_item_subtitle <- function(b, a = NULL, c = NULL, D = 1.702, sub = NULL, d = 3) {
  mod <- ptp:::infer_mod(a = a, c = c)                                                                                   # infer the model
  sgn <- b < 0                                                                                                           # whether to include the sign in formats
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  tb <- ptp::p0("b = ", ptp::fork(sgn, "+", ""), "%0.", d, "f")                                                          # sprintf template
  ta <- ptp::p0("a = ", ptp::fork(sgn, " ", ""), "%0.", d, "f")                                                          # sprintf template
  tc <- ptp::p0("c = ", ptp::fork(sgn, " ", ""), "%0.", d, "f")                                                          # sprintf template
  tD <- ptp::p0("D = ", ptp::fork(sgn, " ", ""), "%0.", d, "f")                                                          # sprintf template
  if      (mod == "1PL") {y <- base::c(ptp::spf(tb, b), ptp::spf(tD, D), " "            , " "            )}              # IF there is no a-parameter, format only b-parameter
  else if (mod == "2PL") {y <- base::c(ptp::spf(tb, b), ptp::spf(ta, a), ptp::spf(tD, D), " "            )}              # ELSE IF there is no c-parameter, format only a- and b-parameters
  else                   {y <- base::c(ptp::spf(tb, b), ptp::spf(ta, a), ptp::spf(tc, c), ptp::spf(tD, D))}              # ELSE format all three
  ptp::p0(base::c(sub, y), collapse = "\n")                                                                              # separate formatted parameters with newlines
}

# internal function to create a multiple-item ICC or IIF plotting subtitle
XPL_items_subtitle <- function(b, a = NULL, c = NULL, D = 1.702, sub = NULL, d = 2) {
  mod <- ptp:::infer_mod(a = a, c = c)                                                                                             # infer the model
  D   <- ptp:::D_value(D)                                                                                                          # validate arg
  ni  <- ptp:::ni_XPL(b, a = a, c = c)                                                                                             # the number of items
  nb  <- ptp::N(b)  ;  na  <- ptp::N(a)  ;  nc  <- ptp::N(c)                                                                       # numbers of b, a, and c params
  sgn <- nb > 1                                                                                                                    # whether to include the sign in single value formats
  SGN <- ptp::fork(nb == 1, b < 0, F)                                                                                              # whether to include the sign in single value formats
  tb  <- ptp::p0("%"    , ptp::fork(sgn, "+", ""), "0.", d, "f")                                                                   # template for formatting multiple b-params
  ta  <- ptp::p0("%"    , ptp::fork(sgn, " ", ""), "0.", d, "f")                                                                   # template for formatting multiple a-params
  tc  <- ptp::p0("%"    , ptp::fork(sgn, " ", ""), "0.", d, "f")                                                                   # template for formatting multiple c-params
  tB  <- ptp::p0("%"    , ptp::fork(SGN, "+", ""), "0.", d, "f")                                                                   # template for formatting single b-params
  tA  <- ptp::p0("%"    , ptp::fork(SGN, " ", ""), "0.", d, "f")                                                                   # template for formatting single a-params
  tC  <- ptp::p0("%"    , ptp::fork(SGN, " ", ""), "0.", d, "f")                                                                   # template for formatting single c-params
  tD  <- ptp::p0("D = %", ptp::fork(SGN, " ", ""), "0.", d, "f")                                                                   # template for formatting D scaling constant
  D   <- ptp::spf(tD, D)                                                                                                           # final formatting of the D parameter
  if (ni > 9) {                                                                                                                    # IF there are more than 9 items
    i <- 1:5                                                                                                                       # : index the first five parameters
    j <- (ni - 3):ni                                                                                                               # : index the last four parameters
    b <- ptp::fork(nb == 1, ptp::spf(tB, b), base::c(ptp::spf(tb, b[i]), "...", ptp::spf(tb, b[j])))                               # : format the first five b's, ellipsis, format last four b's
    a <- ptp::fork(mod == "1PL", " ", ptp::fork(na == 1, ptp::spf(tA, a), base::c(ptp::spf(ta, a[i]), "...", ptp::spf(ta, a[j])))) # : format the first five c's, ellipsis, format last four c's
    c <- ptp::fork(mod != "3PL", " ", ptp::fork(nc == 1, ptp::spf(tC, c), base::c(ptp::spf(tc, c[i]), "...", ptp::spf(tc, c[j])))) # : format the first five c's, ellipsis, format last four c's
  } else {                                                                                                                         # ELSE
    b <- ptp::fork(nb == 1, ptp::spf(tB, b), ptp::spf(tb, b))                                                                      # : format the first five b's, ellipsis, format last four b's
    a <- ptp::fork(mod == "1PL", " ", ptp::fork(na == 1, ptp::spf(tA, a), ptp::spf(ta, a)))                                        # : format the first five c's, ellipsis, format last four a's
    c <- ptp::fork(mod != "3PL", " ", ptp::fork(nc == 1, ptp::spf(tC, c), ptp::spf(tc, c)))                                        # : format the first five c's, ellipsis, format last four c's
  }                                                                                                                                # END IF
  b <- ptp::fork(nb > 1, ptp::p0("b = {", ptp::p0(b, collapse = ", "), "}"), ptp::p0("b = ", b))                                   # final formatting of b-parameters
  a <- ptp::fork(mod == "1PL", a, ptp::fork(na > 1, ptp::p0("a = {", ptp::p0(a, collapse = ", "), "}"), ptp::p0("a = ", a)))       # final formatting of a-parameters
  c <- ptp::fork(mod != "3PL", c, ptp::fork(nc > 1, ptp::p0("c = {", ptp::p0(c, collapse = ", "), "}"), ptp::p0("c = ", c)))       # final formatting of c-parameters
  if      (mod == "1PL") {ptp::p0(base::c(sub, b, D, a, c), collapse = "\n")}                                                      # collapse the subtitle into a character scalar
  else if (mod == "2PL") {ptp::p0(base::c(sub, b, a, D, c), collapse = "\n")}
  else                   {ptp::p0(base::c(sub, b, a, c, D), collapse = "\n")}
}

# internal function to create a multiple-item plotting subtitle
XPL_test_subtitle <- function(b, a = NULL, c = NULL, D = 1.702, sub = NULL, d = 2) {
  mod <- ptp:::infer_mod(a = a, c = c)
  D   <- ptp:::D_value(D)                                                                                                # validate arg
  ni  <- ptp:::ni_XPL(b, a = a, c = c)                                                                                   # number of items
  tb  <- ptp::p0("%+0.", d, "f")                                                                                         # template for formatting b-parameter
  tx  <- ptp::p0(" %0.", d, "f")                                                                                         # template for formatting all other parameters
  tD  <- "D = %"                                                                                                         # template for formatting D scaling constant
  if (ni > 9) {                                                                                                          # IF there are more than 9 items
    i <- 1:5                                                                                                             # : index the first five parameters
    j <- (ni - 3):ni                                                                                                     # : index the last four parameters
    b <- base::c(ptp::spf(tb, b[i]), "...", ptp::spf(tb, b[j]))                                                          # : format the first five b's, ellipsis, format last four b's
    a <- ptp::fork(mod == "1PL", " ", base::c(ptp::spf(tx, a[i]), "...", ptp::spf(tx, a[j])))                            # : IF there are any a's, format the first five, ellipsis, format the last four
    c <- ptp::fork(mod != "3PL", " ", base::c(ptp::spf(tx, c[i]), "...", ptp::spf(tx, c[j])))                            # : IF there are any a's, format the first five, ellipsis, format the last four
  } else {                                                                                                               # ELSE
    b <- ptp::spf(tb, b)                                                                                                 # : format all b's
    a <- ptp::fork(mod == "1PL", " ", ptp::spf(tx, a))                                                                   # : IF there are any a's, format them
    c <- ptp::fork(mod != "3PL", " ", ptp::spf(tx, c))                                                                   # : IF there are any c's, format them
  }                                                                                                                      # END IF
  b <- ptp::p0("b = {", ptp::p0(b, collapse = ", "), "}")                                                                # final formatting of b-parameters
  if (mod != "1PL") {a <- ptp::p0("a = {", ptp::p0(a, collapse = ", "), "}")}                                            # final formatting of any a-parameters
  if (mod == "3PL") {c <- ptp::p0("c = {", ptp::p0(c, collapse = ", "), "}")}                                            # final formatting of any c-parameters
  D <- ptp::spfs(tD, D)                                                                                                  # final formatting of the D parameter
  ptp::fork(mod == "1PL", ptp::p0(base::c(sub, b, D, a, c), collapse = "\n"),                                            # collect all labels and newline separate them
    ptp::fork(mod == "2PL", ptp::p0(base::c(sub, b, a, D, c), collapse = "\n"),
                              ptp::p0(base::c(sub, b, a, c, D), collapse = "\n")))
}

# internal function to label items for legend
XPL_item_labels <- function(b, a = NULL, c = NULL, d = 2, extra = NULL) {
  ni  <- ptp:::ni_XPL(b, a = a, c = c)                                                                                   # number of items
  nb  <- ptp::N(b)  ;  na  <- ptp::N(a)  ;  nc  <- ptp::N(c)                                                             # numbers of item parameters
  t   <- ptp::p0(base::c("b", "a", "c"), " = %0.", d, "f")                                                               # sprintf template
  y   <- ptp::fork(nb > 1, ptp::spf(t[1], b), base::rep("", ni))                                                         # if there is more than one b-param, format them, otherwise initialize return value as a vector of blank strings
  if (na > 1) {y <- ptp::p0(y, ptp::fork(y[1] != "", ", ", ""), ptp::spf(t[2], a))}                                      # if there is more than one a-param, format and append them, otherwise append blank strings
  if (nc > 1) {y <- ptp::p0(y, ptp::fork(y[1] != "", ", ", ""), ptp::spf(t[3], c))}                                      # if there is more than one c-param, format and append them, otherwise append blank strings
  y   <- base::c(y, ptp::fork(base::is.null(extra), NULL, extra))                                                        # add an extra label if supplied
  base::factor(y, levels = y, ordered = T)                                                                               # as factor to ensure ordering matches given item parameters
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
plot_XPL_ICC <- function(t, b, a = NULL, c = NULL, D = 1.702, item = NULL, name = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .annotate = F, .quiet = T) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                                   # infer the XPL IRT model
  dot  <- ptp::caller() == "plot_each_XPL_ICC"                                                                                            # whether the user update should be just a dot
  if (!.quiet) {if (dot) {base::cat(".")} else {base::cat("\nBuild a", mod, "item characteristic curve plot")}}                           # user update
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
plot_XPL_IIF <- function(item, t, b, a = NULL, c = NULL, D = 1.702, np = 10000, name = NULL, sub = sub, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                       # infer the XPL IRT model
  dot  <- ptp::caller() == "plot_each_XPL_ICC"                                                                                # whether the user update should be just a dot
  if (!.quiet) {if (dot) {base::cat(".")} else {base::cat("\nBuild a", mod, "item characteristic curve plot")}}               # user update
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
plot_XPL_ICCs <- function(t, b, a = NULL, c = NULL, D = 1.702, lab = NULL, name = NULL, sub = sub, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                                           # infer the XPL IRT model
  dot  <- ptp::caller() == "plot_XPL_abc"                                                                                                         # whether the user update should be just a dot
  if (!.quiet) {base::cat(ptp::fork(dot, ".", base::c("\nBuild a", mod, "plot with multiple item characteristic curves")))}                       # user update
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
plot_XPL_IIFs <- function(t, b, a = NULL, c = NULL, D = 1.702, across = F, lab = NULL, name = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                                           # infer the XPL IRT model
  dot  <- ptp::caller() == "plot_XPL_abc"                                                                                                         # whether the user update should be just a dot
  if (!.quiet) {base::cat(ptp::fork(dot, ".", base::c("\nBuild a", mod, "plot with multiple item information functions")))}                       # user update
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
plot_each_XPL_ICC <- function(t, b, a = NULL, c = NULL, D = 1.702, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  D <- ptp:::D_value(D)
  if (!.quiet & ptp::caller() != "plot_XPL_all") {base::cat("\nBuild an item characteristic curve plot for each item")}
  for (i in 1:base::length(b)) {base::cat("."); ptp::plot_XPL_ICC(t, b[i], a = a[i], c = c[i], item = i, D = D, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = T)}
}

#' @rdname plot_XPL_items
#' @export
plot_each_XPL_IIF <- function(t, b, a = NULL, c = NULL, D = 1.702, sub = sub, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  D <- ptp:::D_value(D)
  if (!.quiet & ptp::caller() != "plot_XPL_all") {base::cat("\nBuild an item information function plot for each item")}
  for (i in 1:ptp::N(b)) {base::cat("."); ptp::plot_XPL_IIF(t, b[i], item = i, a = a[i], c = c[i], D = D, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = T)}
}

#' @rdname plot_XPL_items
#' @export
plot_XPL_abc <- function(t, b, a = NULL, c = NULL, D = 1.702, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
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
  if (!.quiet) {base::cat(ptp::p0("\n", update))}                                                                        # update if specified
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
plot_XPL_TCC <- function(t, b, a = NULL, c = NULL, D = 1.702, items = T, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                                        # infer the XPL IRT model
  if (!.quiet) {base::cat("\nBuild a", mod, "test characteristic curve plot")}                                                                 # user update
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
plot_XPL_TIF <- function(t, b, a = NULL, c = NULL, D = 1.702, items = T, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp:::infer_mod(a = a, c = c)                                                                                                        # infer the XPL IRT model
  if (!.quiet) {base::cat("\nBuild a", mod, "test information function plot")}                                                                 # user update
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
plot_XPL_CSEM <- function(t, b, a = NULL, c = NULL, D = 1.702, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  mod  <- ptp::fork(ptp::N(a) == 0, "1PL", ptp::fork(ptp::N(c) == 0, "2PL", "3PL"))                                                      # what XPL model this is for
  if (!.quiet) {base::cat("\nBuild a", mod, "test CSEM plot")}                                                                           # user update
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
plot_XPL_all <- function(t = NULL, a = NULL, b = NULL, c = NULL, D = 1.702, np = 10000, ni = 40, ni.eff = 7, max.t = NULL, max.b = NULL, min.a = NULL, max.a = NULL, min.c = 0, max.c = 0.4, no = 4, mt = 0, st = 1, gt = 0, rab = 0.85, mb = 0, sb = 0.7, gb = 0, ma = 0, sa = 0.2, sub = NULL, cap = NULL, border = "black", cex = 1, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "irt_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {base::cat("\nBUILD AND SAVE/RENDER 1PL, 2PL, AND 3PL PLOTS")}                                            # user update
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
  if (!.quiet) {base::cat("\nTESTWIDE 1PL, 2PL, AND 3PL TCCs WITH ITEM CONTRIBUTIONS")}
  ptp::plot_XPL_TCC(t, b,               D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TCC(t, b, a = a,        D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TCC(t, b, a = a, c = c, D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {base::cat("\nTESTWIDE 1PL, 2PL, AND 3PL TCCs WITHOUT ITEM CONTRIBUTIONS")}
  ptp::plot_XPL_TCC(t, b,               D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TCC(t, b, a = a,        D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TCC(t, b, a = a, c = c, D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {base::cat("\nTESTWIDE 1PL, 2PL, AND 3PL TIFs WITH ITEM CONTRIBUTIONS")}
  ptp::plot_XPL_TIF(t, b,               D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TIF(t, b, a = a,        D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TIF(t, b, a = a, c = c, D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {base::cat("\nTESTWIDE 1PL, 2PL, AND 3PL TIFs WITHOUT ITEM CONTRIBUTIONS")}
  ptp::plot_XPL_TIF(t, b,               D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TIF(t, b, a = a,        D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_TIF(t, b, a = a, c = c, D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {base::cat("\nTESTWIDE 1PL, 2PL, AND 3PL CSEM")}
  ptp::plot_XPL_CSEM(t, b,               D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_CSEM(t, b, a = a,        D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_XPL_CSEM(t, b, a = a, c = c, D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {base::cat("\nDEMONSTRATIONS OF ITEM PARAMETER EFFECTS")}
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
  if (!.quiet) {base::cat("\nANNOTATED ITEM CHARACTERISTIC CURVES (ICCs)")}
  ptp::plot_XPL_ICC(t, b[i],                     D = D, item = i, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, .quiet = .quiet)
  ptp::plot_XPL_ICC(t, b[i], a = a[i],           D = D, item = i, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, .quiet = .quiet)
  ptp::plot_XPL_ICC(t, b[i], a = a[i], c = c[i], D = D, item = i, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .annotate = T, .quiet = .quiet)
  if (!.quiet) {base::cat("\nNON-ANNOTATED ICCs")}
  if (!.quiet) {base::cat("\n1PL item characteristic curves")};  ptp::plot_each_XPL_ICC(t, b,               D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "1PL ICCs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {base::cat("\n2PL item characteristic curves")};  ptp::plot_each_XPL_ICC(t, b, a = a,        D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "2PL ICCs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {base::cat("\n3PL item characteristic curves")};  ptp::plot_each_XPL_ICC(t, b, a = a, c = c, D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "3PL ICCs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {base::cat("\nITEM INFORMATION FUNCTIONS (IIFs)")}
  if (!.quiet) {base::cat("\n1PL item information functions")};  ptp::plot_each_XPL_IIF(t, b,               D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "1PL IIFs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {base::cat("\n2PL item information functions")};  ptp::plot_each_XPL_IIF(t, b, a = a,        D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "2PL IIFs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  if (!.quiet) {base::cat("\n3PL item information functions")};  ptp::plot_each_XPL_IIF(t, b, a = a, c = c, D = D, sub = sub, cap = cap, border = border, cex = cex, save = T, print = F, h = h, w = w, dir = dir, sub.dir = ptp::p0(sub.dir, base::.Platform$file.sep, "3PL IIFs"), prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  base::list(t = t, a = a, b = b, c = c, D = D, i = i, np = np, ni = ni, no = no, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, sub = sub, cap = cap, border = border, cex = cex, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi)
}
