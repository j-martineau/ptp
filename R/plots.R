#' @encoding UTF-8
#' @family plots
#' @family plot_sizing
#' @title Get and Set Plotting Groups
#' @description Plotting groups determine whether a plot occurs by itself, as part of a set of two, three, four, five, six, seven, eight, or nine plots.
#' @param x A `ggplot` plot object.
#' @param group Required character scalar plot group label.
#' @param sub.group,sub.sub.group,sub.sub.sub.group Optional character scalar plot subgroup, sub-subgroup, and sub-sub-subgroup labels.
#' @return **`set_groups`** returns `x` with attributes named `'group'`, `'sub.group'`, `'sub.sub.group'`, and `'sub.sub.sub.group'`.
#' \cr\cr  **`get_groups`** returns a list with four elements named `'group'`, `'sub.group'`, `'sub.sub.group'`, and `'sub.sub.sub.group'`.
#' @export
set_groups <- function(x, group = "default", sub.group = NULL, sub.sub.group = NULL, sub.sub.sub.group = NULL) {
  base::attr(x, "plot.groups") <- base::list(group = group, sub.group = sub.group, sub.sub.group = sub.sub.group, sub.sub.sub.group = sub.sub.sub.group)
  x
}

#' @encoding UTF-8
#' @family plots
#' @title Package-Specific Color Palette
#' @param n The number of colors to place in the palette.
#' @param nu The number of unique colors to place in the palette (max value is 6).
#' @return Character vector of color names of length `n`.
#' @export
ptp_colors <- function(n, nu = 6) {base::rep(base::c("blue", "#FF9510", "magenta2", "limegreen", "red", "cyan4")[1:base::min(6, nu)], n)[1:n]}

#' @encoding UTF-8
#' @family plots
#' @title Package-Specific Shape Palette
#' @param n The number of shapes to place in the palette.
#' @param nu The number of unique shapes to place in the palette (max value is 5).
#' @return Character vector of color names of length `n`.
#' @export
ptp_shapes <- function(n, nu = 5) {base::rep(base::c(0, 1, 2, 5, 6)[1:base::min(5, nu)], n)[1:n]}

#' @encoding UTF-8
#' @family plots
#' @title Package-Specific Linetype Palette
#' @param n The number of linetypes to place in the palette.
#' @param nu The number of unique linetypes to place in the palette (max value is 4).
#' @return Character vector of linetype specifiers of length `n`.
#' @export
ptp_linetypes <- function(n, nu = 4) {base::rep(base::c(2, 4, 5, 6)[1:base::min(4, nu)], n)[1:n]}

#' @encoding UTF-8
#' @family plots
#' @name axis_breaks
#' @title Functions to Create Axis Tick (break) Values
#' @param t Numeric vector of \eqn{ \theta } values.
#' @param ni Integer scalar number of items.
#' @param max.info Numeric scalar maximum item or test information value.
#' @return A numeric vector.
NULL # >

#' @describeIn axis_breaks Probability breaks (0 to 1 in increments of 0,1).
#' @export
pbrks <- function() {base::seq(0, 1, by = 0.1)}

#' @describeIn axis_breaks No more than 15 \eqn{ \theta } breaks.
#' @export
tbrks <- function(t) {base::pretty(t, n = base::min(15, base::round(ptp::max0(t) - ptp::min0(t) + 1)))}

#' @describeIn axis_breaks Approximately 11 total raw score breaks.
#' @export
xbrks <- function(ni) {base::pretty(0:ni, n = 11)}

#' @describeIn axis_breaks Approximately 11 information breaks.
#' @export
ibrks <- function(max.info) {base::pretty(base::seq(0, max.info, length.out = 100), n = 11)}

#' @rdname set_groups
#' @export
get_groups <- function(x) {base::attr(x, "plot.groups")}

#' @encoding UTF-8
#' @family plots
#' @family plot_sizing
#' @title Get the Number of Plots Per Canvas
#' @description This function is provided to allow coders of this package to create their own groupings of plots that map to a different number of plots per canvas (see \code{\link{plot_hw}}) where the canvas is a 13.33" x 7.5" canvas matching a 16:9 PowerPoint slide. Plots can be imported directly into placeholders in the PowerPoint slide template for this training series without changing the placeholder slides.
#' @param groups A list of groups a plot belongs to with four elements named as follows: \itemize{ \item`'group'` \item `'sub.group'` \item `'sub.sub.group'` \item `'sub.sub.sub.group'`} The first value (`groups$group`) is a mandatory character scalar group label. The remaining three may be NULL.
#' @details Coders of this package can insert a new `else if {...}` statement into the body of this function to match their own value of the argument `group` where `...` is either a number of plots per canvas or additional code further evaluating `sub.group`, `sub.sub.group`, and/or `sub.sub.sub.group` to return an appropriate number of plots per canvas.
#' @return A positive integer scalar in the interval `[1, 9]`.
#' @export
n_plots <- function(groups) {
  if (base::is.null(groups$group) | groups$group == "default") {1}                                                       # IF      there is no group or the group is the default, one plot in the group
  else if (groups$group == "scaling") {ptp::fork(groups$sub.sub.group %in% base::c("X", "map"), 1, 2)}                   # ELSE IF the group is scaling plots, X and map plots have one in the group, otherwise, always two in the group
  else {1}                                                                                                               # ELSE    one plot in the group
}

#' @encoding UTF-8
#' @family plots
#' @family plot_sizing
#' @title Plot Height and Width in Inches on a Canvas the Size of a 16:9 PowerPoint Slide
#' @description Height is calculated as `(ch - npv * vph - xh) / nr` where
#' \itemize{
#'   \item `ch `is canvas height (7.5").
#'   \item `nvp `is the number of vertical pads separating vertical elements.
#'   \item `vph `is vertical pad height (0.1").
#'   \item `xh` is any height the title takes away from available canvas height (may be 0").
#'   \item `nr `is the number of plot rows.
#' }
#' Width is calculated as `(cw - nhp * hpw - xw) / nc` where
#' \itemize{
#'   \item `cw `is canvas width (13.33").
#'   \item `nhp `is the number of horizontal pads separating horizontal elements.
#'   \item `hpw `is the horizontal pad width (0.1").
#'   \item `xw `is any width the title takes away from available canvas width (may be 0").
#'   \item `nc `is the number of plot columns.
#' }
#' See the *canvas configurations* section for information about how this is operationalized.
#' @section Canvas Configurations: *One Plot Per Canvas* (configuration not to scale)
#' ```
#'    
#'   +----------------+
#'   |       +······+ |
#'   | title : PLOT : |
#'   |       +······+ |
#'   +----------------+
#'
#'   height = ( 7.50 - 2 * 0.1 - 0.0) / 1 =  7.30 inches
#'   width  = (13.33 - 3 * 0.1 - 0.7) / 1 = 12.33 inches
#'
#'   The title takes up 0.7 inches of the 13.33 inches of width
#'
#' ```
#' \cr
#' *Two Plots Per Canvas* (configuration not to scale)
#' ```
#'    
#'   +-------------------+
#'   |       title       |
#'   | +······+ +······+ |
#'   | : PLOT : : PLOT : |
#'   | +······+ +······+ |
#'   +-------------------+
#'
#'   height = ( 7.50 - 3 * 0.1 - 0.7) / 1 = 6.50 inches
#'   width  = (13.33 - 4 * 0.1 - 0.0) / 2 = 6.47 inches
#'
#'   The title takes up 0.7 inches of the 7.5 inches of height
#'
#' ```
#' \cr
#' *Three Plots Per Canvas* (configuration not to scale)
#' ```
#'    
#'   +-------------------+
#'   |          +······+ |
#'   |   title  : PLOT : |
#'   |          +······+ |
#'   | +······+ +······+ |
#'   | : PLOT : : PLOT : |
#'   | +······+ +······+ |
#'   +-------------------+
#'
#'   height = ( 7.50 - 3 * 0.1 - 0.0) / 2 = 3.60 inches
#'   width  = (13.33 - 3 * 0.1 - 0.0) / 2 = 6.52 inches
#'
#' ```
#' \cr
#' *Four Plots Per Canvas* (configuration not to scale)
#' ```
#'    
#'   +-------------------------+
#'   |       +······+ +······+ |
#'   |       : PLOT : : PLOT : |
#'   | title +······+ +······+ |
#'   |       +······+ +······+ |
#'   |       : PLOT : : PLOT : |
#'   |       +······+ +······+ |
#'   +-------------------------+
#'
#'   height = ( 7.50 - 3 * 0.1 - 0.0) / 2 = 3.60 inches
#'   width  = (13.33 - 4 * 0.1 - 0.7) / 2 = 6.12 inches
#'
#'   The title takes up 0.7 inches of the 13.33 inches of width
#'
#' ```
#' \cr
#' *Five Plots Per Canvas* (configuration not to scale)
#' ```
#'    
#'   +-----------------------------+
#'   |           +······+ +······+ |
#'   |   title   : PLOT : : PLOT : |
#'   |           +······+ +······+ |
#'   | +········ +······+ +······+ |
#'   | : PLOT  : : PLOT : : PLOT : |
#'   | +········ +······+ +······+ |
#'   +-----------------------------+
#'
#'   height = ( 7.50 - 3 * 0.1 - 0.0) / 2 = 3.60 inches
#'   width  = (13.33 - 4 * 0.1 - 0.0) / 3 = 4.31 inches
#'
#' ```
#' \cr
#' *Six Plots Per Canvas* (configuration not to scale)
#' ```
#'    
#'   +----------------------------------+
#'   |       +······+ +······+ +······+ |
#'   |       : PLOT : : PLOT : : PLOT : |
#'   | title +······+ +······+ +······+ |
#'   |       +······+ +······+ +······+ |
#'   |       : PLOT : : PLOT : : PLOT : |
#'   |       +······+ +······+ +······+ |
#'   +----------------------------------+
#'
#'   height = ( 7.50 - 3 * 0.1 - 0.0) / 2 = 3.60 inches
#'   width  = (13.33 - 5 * 0.1 - 0.7) / 3 = 4.04 inches
#'
#'   The title takes up 0.7 of the 13.33 inches of width
#'
#' ```
#' \cr
#' *Seven Plots Per Canvas* (configuration not to scale)
#' ```
#'    
#'   +-------------------------------------+
#'   |          +······+ +······+ +······+ |
#'   |  title   : PLOT : : PLOT : : PLOT : |
#'   |          +······+ +······+ +······+ |
#'   | +······+ +······+ +······+ +······+ |
#'   | : PLOT : : PLOT : : PLOT : : PLOT : |
#'   | +······+ +······+ +······+ +······+ |
#'   +-------------------------------------+
#'
#'   height = ( 7.50 - 3 * 0.1 - 0.0) / 2 = 3.60 inches
#'   width  = (13.33 - 5 * 0.1 - 0.0) / 3 = 3.21 inches
#'
#' ```
#' \cr
#' *Eight Plots Per Canvas* (configuration not to scale)
#' ```
#'    
#'   +----------------------------+
#'   |          +······+ +······+ |
#'   |  title   : PLOT : : PLOT : |
#'   |          +······+ +······+ |
#'   | +······+ +······+ +······+ |
#'   | : PLOT : : PLOT : : PLOT : |
#'   | +······+ +······+ +······+ |
#'   | +······+ +······+ +······+ |
#'   | : PLOT : : PLOT : : PLOT : |
#'   | +······+ +······+ +······+ |
#'   +----------------------------+
#'
#'   height = ( 7.50 - 4 * 0.1 - 0.0) / 2 = 3.35 inches
#'   width  = (13.33 - 5 * 0.1 - 0.0) / 3 = 4.28 inches
#'
#' ```
#' \cr\cr
#' *Nine Plots Per Canvas* (configuration not to scale)
#' ```
#'    
#'   +----------------------------------+
#'   |       +······+ +······+ +······+ |
#'   |       : PLOT : : PLOT : : PLOT : |
#'   |       +······+ +······+ +······+ |
#'   |       +······+ +······+ +······+ |
#'   | title : PLOT : : PLOT : : PLOT : |
#'   |       +······+ +······+ +······+ |
#'   |       +······+ +······+ +······+ |
#'   |       : PLOT : : PLOT : : PLOT : |
#'   |       +······+ +······+ +······+ |
#'   +----------------------------------+
#'
#'   height = ( 7.50 - 5 * 0.1 - 0.0) / 3 = 3.35 inches
#'   width  = (13.33 - 5 * 0.1 - 0.7) / 3 = 4.04 inches
#'
#'   The title takes up 0.7 of the 13.33 inches of width
#'
#' ```
#' @param groups List of groups a plot belongs to with four elements named `'group'`, `'sub.group'`, `'sub.sub.group'`, and `'sub.sub.sub.group'`. The first is a required character scalar group label. The remaining three may be `NULL`. See \code{\link{set_groups}} and \code{\link{n_plots}} for more information.
#' @param h,w Optional positive numeric scalar plot height and width (as overrides to the defaults as specified via labels in `groups`).
#' @return A list in the form `list(h = < height in inches >, w = < width in inches >)`.
#' @export
plot_size <- function(groups, h = NULL, w = NULL) {
  n <- ptp::fork(base::is.null(groups), 1, ptp:::n_plots(groups))                                                        # number of plots in the set
  if      (n == 1) {xw <- 0.7; xh <- 0.0; nr <- 1; nc <- 1; nvp <- 2; nhp <- 3}                                          # set variable values for...1 plot
  else if (n == 2) {xw <- 0.0; xh <- 0.7; nr <- 1; nc <- 2; nvp <- 3; nhp <- 3}                                          #                        ...2 plots
  else if (n == 3) {xw <- 0.0; xh <- 0.0; nr <- 2; nc <- 2; nvp <- 3; nhp <- 3}                                          #                        ...3 plots
  else if (n == 4) {xw <- 0.7; xh <- 0.0; nr <- 2; nc <- 2; nvp <- 3; nhp <- 4}                                          #                        ...4 plots
  else if (n == 5) {xw <- 0.0; xh <- 0.0; nr <- 2; nc <- 3; nvp <- 3; nhp <- 4}                                          #                        ...5 plots
  else if (n == 6) {xw <- 0.7; xh <- 0.0; nr <- 2; nc <- 3; nvp <- 3; nhp <- 4}                                          #                        ...6 plots
  else if (n == 7) {xw <- 0.0; xh <- 0.0; nr <- 2; nc <- 4; nvp <- 3; nhp <- 5}                                          #                        ...7 plots
  else if (n == 8) {xw <- 0.0; xh <- 0.0; nr <- 3; nc <- 3; nvp <- 3; nhp <- 4}                                          #                        ...8 plots
  else if (n == 9) {xw <- 0.7; xh <- 0.0; nr <- 3; nc <- 3; nvp <- 4; nhp <- 5}                                          #                        ...9 plots
  else             {xw <- 0.0; xh <- 0.0; nr <- 1; nc <- 1; nvp <- 2; nhp <- 2}                                          #                        ...unknown plots
  ch  <- 7.5                                                                                                             # canvas height
  cw  <- 13.33                                                                                                           # canvas width
  vph <- 0.1                                                                                                             # pad height between elements
  hpw <- 0.1                                                                                                             # pad width  between elements
  h   <- ptp::fork(!base::is.null(h), h, (ch - nvp * vph - xh) / nr)                                                     # height per plot
  w   <- ptp::fork(!base::is.null(w), w, (cw - nhp * hpw - xw) / nc)                                                     # width  per plot
  base::list(h = h, w = w)
}

#' @encoding UTF-8
#' @family plots
#' @title Get Standard Plot Label Values
#' @description Used as a shortcut in other functions. See examples.
#' @examples
#' xy <- sim_ab()
#' l  <- plot_labs()
#' plot_scatter(x$b, x$a, l$ab, l$b, l$a, save = F)
#' @return A named list of character scalar plot labeling strings.
#' @export
plot_labs <- function() {
  base::list(
    ctt = "classical test theory",                                                                                       # subtitling values
    etx = "expected 2-PL theta-hat given x",
    one = "1-PL item response theory",
    th1 = "1-PL IRT theta-hat",
    th2 = "2-PL IRT theta-hat",
    tp  = "pattern-scored theta-hat",
    two = "2-PL item response theory",
    x2  = "total raw score",
    a   = "a (known)",                                                                                                   # axis labels or plotted labels
    ah  = "a-hat",
    b   = "b (known)",
    bh  = "b-hat",
    d   = "estimated density",
    e   = "E(theta-hat | x)",
    n   = "frequency",
    s   = "s (reportable scaled score)",
    t   = "theta (known)",
    th  = "theta-hat",
    u   = "u (unprocessed scaled score)",
    x   = "x (total raw score)",
    AA  = "scatter(a, a-hat)",                                                                                           # plot file names and titles
    AB  = "scatter(a, b)",
    AD  = "density(a)",
    AN  = "normality(a)",
    BB  = "scatter(b, b-hat)",
    BD  = "density(b)",
    BN  = "normality(b)",
    EF  = "frequency(E(theta-hat | x ))",
    EU  = "scatter(E( theta-hat | x ), u)",
    ES  = "scatter(E( theta-hat | x ), s)",
    MAP = "score.map(x, s)",
    SF  = "frequency(s)",
    TD  = "density(theta)",
    THD = "density(theta-hat)",
    TE  = "scatter(theta-hat, E(theta-hat | x))",
    TF  = "frequency(theta-hat)",
    TN  = "normality(theta)",
    TT  = "scatter(theta, theta-hat)",
    TS  = "scatter(theta-hat, s)",
    TU  = "scatter(theta-hat, u)",
    UD  = "density(u)",
    US  = "scatter(u, s)",
    UF  = "frequency(u)",
    XE  = "scatter(x, E(theta-hat | x))",
    XF  = "frequency(x)",
    XS  = "scatter(x, s)",
    XT  = "scatter(x, theta-hat)",
    XU  = "scatter(x, u)",
    map = "score map — ",                                                                                                # labels specific to score mapping plot
    mrs = "total raw score — ",
    mss = "reportable scaled score — ",
    mf  = "frequency — ",
    X   = "bin counts of correct item responses",                                                                        # labels specific to item score matrix plot
    XM  = "bin.counts(X)",
    Xx  = "item bin — sorted on difficulty",
    Xy  = "person bin — sorted on ability"
  )
}

#' @encoding UTF-8
#' @family plots
#' @title Scale Values Relative to a Plot Region
#' @description Scales a vector of values to a plot location given the minimum and maximum possible non-scaled values, the location of the left/bottom edge of the plot region, and the location of the right/top edge of the plot region.
#' @param x A numeric vector of values to be scaled to the plot region.
#' @param min.val A numeric scalar minimum possible non-scaled value (i.e., the location of the left/bottom edge).
#' @param max.val A numeric scalar maximum possible non-scaled value (i.e., the location of the right/top edge).
#' @param reg.min A numeric scalar minimum possible scaled region value.
#' @param reg.max A numeric scalar maximum possible scaled region value.
#' @return The rescaled vector `x`.
#' @export
scale_reg <- function(x, min.val, max.val, reg.min, reg.max) {
  reg.prp <- (x - min.val) / (max.val - min.val)                                                                         # each element of [x]'s value as a proportion of the distance from [min.val] to [max.val]
  reg.rng <- reg.max - reg.min                                                                                           # the range of possible locations (from [region.min] to [region.max])
  reg.min + reg.prp * reg.rng                                                                                            # the rescaled value is the equivalent value as a proportion from the min possible location to the max possible location
}

#' @encoding UTF-8
#' @family plots
#' @title Save a `ggplot` Plot Object to the Working Directory
#' @details Plot height is calculated as `ph * (h - xh)` and plot width is calculated as `pw * (w - xw)`.
#' @param plots Named list of `ggplot` plot objects (names are used as the root of file names for saving plots to PDF format).
#' @param print Logical scalar indicating whether to print each plot in `plots` to the current graphics device.
#' @param save Logical scalar indicating whether to save each plot in `plots` to PDF format.
#' @param h,w Optional positive numeric scalar plot height and width in inches. Used to override default plot height and width. Ignored when `save = FALSE`. Default plot sizes are calculated automatically to fit the canvas configurations described in \code{\link{plot_size}} based on the number of plots per canvas returned from \code{\link{n_plots}}.
#' @param dir Character vector directory in which to save plots.
#' @param sub.dir Optional character vector subdirectories in `dir` in which to save plots.
#' @param prefix Optional character objects flattened and prefixed to file names.
#' @param dev Character scalar graphics device name.
#' @param dpi Dots per inch of resolution.
#' @param .quiet Logical scalar to suppress user updates
#' @return `NULL` (called for the side effect of saving a plot)
#' @export
process_plots <- function(plots, save, print, h = NULL, w = NULL, dir = getwd(), sub.dir = NULL, prefix = NULL, dev = "png", dpi = 300, .quiet = FALSE) {
  if (save | print) {                                                                                                    # IF printing or saving is requested
    if (save) {                                                                                                          # : IF saving is requested
      if (!base::dir.exists(dir)) {stop(ptp::p0("The specified directory [dir = '", dir, "'] does not exist."))}         # : : IF the base directory does not exist, thrown an error
      sep <- base::.Platform$file.sep                                                                                    # : : the platform-specific file/directory separator
      dir <- ptp::p0(ptp::atoms(dir, sub.dir), collapse = sep)                                                           # : : create the complete directory in which to save plots
      if (!base::dir.exists(dir)) {base::dir.create(dir, recursive = T)}                                                 # : : IF the sub directories don't exist, create them
    }                                                                                                                    # : END IF
    if (!.quiet & ptp::N(plots) > 1) {ptp::say("Render and/or save requested plots")}                                    # : major user update
    prefix <- ptp::atoms(prefix)                                                                                         # : atomize [prefix]
    if (base::is.null(prefix)) {prefix <- ""} else {prefix <- ptp::p0(ptp::p0(prefix, collapse = ""), "_")}              # : IF there is no prefix, make it a blank string ELSE collapse it to a character scalar
    labs <- ptp::p0(prefix, base::names(plots))                                                                          # : get plot names
    for (i in 1:ptp::N(plots)) {                                                                                         # : FOR each plot
      if (!.quiet) {ptp::say(".")}                                                                                       # : minor user update
      p <- plots[[i]]                                                                                                    # : : extract the plot
      if (save) {                                                                                                        # : : IF saving is requested
        lab    <- labs[i]                                                                                                # : : : get its name
        groups <- ptp::get_groups(p)                                                                                     # : : : get plotting groups
        size   <- ptp::plot_size(groups, h = h, w = w)                                                                   # : : : calculate plot size from plotting groups
        path   <- ptp::p0(dir, sep, lab, ".", dev)                                                                       # : : : build the path for saving the plot
        ggplot2::ggsave(path, plot = p, device = dev, dpi = dpi, width = size$w, height = size$h, units = "in")          # : : : save the plot
      }                                                                                                                  # : : END IF
      if (print) {print(p)}                                                                                              # : : IF print is requested: print the plot to the current graphics device
    }                                                                                                                    # : END FOR
  }                                                                                                                      # END IF
}

#' @encoding UTF-8
#' @family plots
#' @title Polish the Appearance of a `ggplot` Plot Object
#' @description Attach title, subtitle, axis titles, and/or caption and apply common thematic plot elements.
#' @param p A `ggplot` plot object.
#' @param lab An optional character scalar plot title (rendered in bold black text).
#' @param sub An optional plot subtitle specification. A named list is used to create paired labels and associated values. A character object is collapsed to a newline-separated character scalar to create a subtitle. Subtitles are rendered in monospaced, italic, dark grey text.
#' @param x.lab An optional character scalar \eqn{x}-axis title (rendered in bold black text).
#' @param y.lab An optional character scalar \eqn{y}-axis title (rendered in bold black text).
#' @param cap An optional character scalar plot caption (rendered in italic 50% black/50% white text).
#' @param panel Logical scalar indicating whether to draw the panel background rectangle (only if `TRUE`).
#' @param blank Logical scalar indicating whether to draw on a blank canvas (with only a black outline and 95% white/5% black background).
#' @param border Valid color representation (including `NA` for no border).
#' @param cex Positive numeric scalar character expansion value (how much to shrink default text size if `cex < 1` or how much to enlarge text size if `cex > 1`).
#' @param identity Logical scalar indicating whether an identity line was added to the plot via \code{\link{add_identity}}.
#' @param hide.leg.lab Logical scalar indicating whethe to hide the legend title.
#' @param leg.pos Character scalar from `c('left', 'right', 'bottom', 'top'`.
#' @param .quiet Logical scalar indicating whether to suppress user update messages.
#' @return The argument `p` with any titling annotations attached and common thematic elements applied.
#' @export
polish_plot <- function(p, lab = NULL, sub = NULL, x.lab = NULL, y.lab = NULL, cap = NULL, panel = T, blank = F, border = "black", cex = 1, identity = F, hide.leg.lab = F, leg.pos = "right", .quiet = F) {
  if (!.quiet) {ptp::say(".")}                                                                                           # minor user update
  if (base::is.list(sub)) {                                                                                              # IF a subtitle is specified as a (named) list
    labels <- base::names(sub)                                                                                           # : get the value labels
    values <- base::unlist(sub, T, F)                                                                                    # : atomize the elements of sub (the values)
    sub <- ptp::p0("  ", labels, " = ", values)                                                                          # : paste each element into a '<label>: <value>' pair
    sub <- base::c(sub, " ")                                                                                             # : add non-breaking space for a trailing blank line
    sub <- ptp::p0(sub, collapse = "\n")                                                                                 # : collapse into a multiline subtitle
  } else if (base::is.character(sub)) {sub <- ptp::p0(ptp::p0(sub, collapse = "\n"), "\n")}                              # ELSE if subtitle is specified as a character object, collapse using newlines and add a blank line
  else {sub <- " "}                                                                                                      # ELSE subtitle is just a non-breaking space (to ensure space between title and plot panel)
  if (identity) {p <- p + ggplot2::labs(                      title = lab, subtitle = sub, caption = cap)}               # IF identity line has been added, attach titling annotations without x-axis and y-axis (already attached by [add_identity])
  else          {p <- p + ggplot2::labs(x = x.lab, y = y.lab, title = lab, subtitle = sub, caption = cap)}               # ELSE attach titling annotations
  if (blank) {                                                                                                           # IF the plot should be drawn on a blank canvas
    p <- p + ggplot2::theme_void()                                                                                       # : set the base plot theme to the void theme (no standard annotations)
    p <- p + ggplot2::theme(                                                                                             # : MODIFY the theme to
      plot.background  = ggplot2::element_rect(color =  border , fill = "grey95", linewidth = 2),                        # :     ...format the plot background
      title            = ggplot2::element_text(color = "black" , face = "bold"  , size = cex * 12),                      # :     ...format the plot title
      plot.subtitle    = ggplot2::element_text(color = "grey25", face = "plain" , size = cex * 10, family = "mono"),     # :     ...format the plot subtitle
      plot.caption     = ggplot2::element_text(color = "grey40", face = "italic", size = cex * 10),                      # :     ...format the plot caption
      legend.title     = ptp::fork(hide.leg.lab, ggplot2::element_blank(), ggplot2::element_text(size = cex * 10)),      # :     ...either suppress the legend title or not
      legend.text      = ggplot2::element_text(size = cex * 9),                                                          # : :    ...either suppress the legend title or not
      panel.background = ggplot2::element_blank(),                                                                       # :     ...suppress the panel background
      axis.title       = ggplot2::element_blank(),                                                                       # :     ...suppress axis titles
      axis.ticks       = ggplot2::element_blank(),                                                                       # :     ...suppress axis tick marks
      axis.text        = ggplot2::element_blank(),                                                                       # :     ...suppress axis tick labels
      panel.grid       = ggplot2::element_blank(),                                                                       # :     ...suppress panel grid lines
      legend.position  = leg.pos                                                                                         # :     ...locate the legend
    )                                                                                                                    # : END MODIFY
  } else {                                                                                                               # ELSE
    p <- p + ggplot2::theme_linedraw()                                                                                   # : set the base plot theme to the ggplot linedraw theme
    if (!panel) {                                                                                                        # : IF the panel background should be invisible
      p <- p + ggplot2::theme(                                                                                           # : : MODIFY the theme to
        plot.title.position = "plot",                                                                                    # : :    ...position the title to the left edge
        plot.background  = ggplot2::element_rect(color =  border , fill = "grey95", linewidth = 2),                      # : :    ...format the plot background
        panel.background = ggplot2::element_rect(color = "grey95", fill = "grey95", linewidth = 1),                      # : :    ...format the panel background to be invisible
        plot.title       = ggplot2::element_text(color = "black" , face = "bold"  , size = cex * 12),                    # : :    ...format the plot title
        axis.title       = ggplot2::element_text(color = "black" , face = "bold"  , size = cex * 11),                    # : :    ...format the axis titles
        plot.subtitle    = ggplot2::element_text(color = "grey25", face = "plain" , size = cex * 10, family = "mono"),   # : :    ...format the plot subtitle
        plot.caption     = ggplot2::element_text(color = "grey40", face = "italic", size = cex * 10),                    # : :    ...format the plot caption
        panel.border     = ggplot2::element_rect(color =  NA     , fill =  NA),                                          # : :    ...suppress the panel border
        legend.title     = ptp::fork(hide.leg.lab, ggplot2::element_blank(), ggplot2::element_text(size = cex * 10)),    # : :    ...either suppress the legend title or not
        legend.text      = ggplot2::element_text(size = cex * 9),                                                        # : :    ...either suppress the legend title or not
        axis.text        = ggplot2::element_blank(),                                                                     # : :    ...suppress axis tick labels
        axis.ticks       = ggplot2::element_blank(),                                                                     # : :    ...suppress axis tick marks
        panel.grid       = ggplot2::element_blank(),                                                                     # : :    ...suppress panel grid lines
        legend.position  = leg.pos                                                                                       # : :   ...locate the legend
      )                                                                                                                  # : : END MODIFY
    } else {                                                                                                             # : ELSE
      p <- p + ggplot2::theme(                                                                                           # : : MODIFY the theme to
        plot.title.position = "plot",                                                                                    # : :    ...position the title to the left edge
        plot.background  = ggplot2::element_rect(color =  border , fill = "grey95", linewidth = 2),                      # : :    ...format the plot background
        panel.background = ggplot2::element_rect(color = "black" , fill = "white" , linewidth = 1),                      # : :    ...format the panel background
        panel.border     = ggplot2::element_rect(color = "black" , fill =  NA     , linewidth = 1),                      # : :    ...suppress the panel border
        plot.title       = ggplot2::element_text(color = "black" , face = "bold"  , size = cex * 12),                    # : :    ...format the plot title
        axis.title       = ggplot2::element_text(color = "black" , face = "bold"  , size = cex * 11),                    # : :    ...format the axis titles
        plot.subtitle    = ggplot2::element_text(color = "grey25", face = "plain" , size = cex * 10, family = "mono"),   # : :    ...format the plot subtitle
        plot.caption     = ggplot2::element_text(color = "grey40", face = "italic", size = cex * 10),                    # : :    ...format the plot caption
        panel.grid.major = ggplot2::element_line(color = "grey80", linewidth = 0.1),                                     # : :    ...format the major panel grid lines
        panel.grid.minor = ggplot2::element_line(color = "grey90", linewidth = 0.1),                                     # : :    ...format the minor panel grid lines
        legend.title     = ptp::fork(hide.leg.lab, ggplot2::element_blank(), ggplot2::element_text(size = cex * 10)),    # : :   ...either suppress the legend title or not
        legend.text      = ggplot2::element_text(size = cex * 9),                                                        # : :    ...either suppress the legend title or not
        legend.position  = leg.pos                                                                                       # : :   ...locate the legend
      )                                                                                                                  # : : END MODIFY
    }                                                                                                                    # : END IF
  }                                                                                                                      # END IF
  p
}

#' @encoding UTF-8
#' @family plots
#' @title Add an Identity Line to a Plot
#' @description Adds an identity line to a plot and ensures that the identity line runs throught bottom-left and top-right corners of the plot panel.
#' @param p A `ggplot` plot object.
#' @param x,y All x and y values to be plotted.
#' @param x.lab,y.lab Character scalar x-axis and y-axis titles.
#' @param lw Positive numeric scalar linewidth.
#' @return `p` with the added identity line.
#' @export
add_identity <- function(p, x, y, x.lab, y.lab, lw = 0.2) {
  minVal <- ptp::min0(x, y)                                                                                              # joint x-/y-axis minimum observed value
  maxVal <- ptp::max0(x, y)                                                                                              # joint x-/y-axis maximum observed value
  pad    <- (maxVal - minVal) / 50                                                                                       # the magnitude of a 2% pad on the min and max values
  lims   <- base::c(minVal - pad, maxVal + pad)                                                                          # joint min and max value (including 2% pads)
  p <- p + ggplot2::scale_x_continuous(name = x.lab, limits = lims, expand = ggplot2::expansion())                       # make sure the x-axis runs from the joint min to the joint max value
  p <- p + ggplot2::scale_y_continuous(name = y.lab, limits = lims, expand = ggplot2::expansion())                       # make sure the y-axis runs from the joint min to the joint max value
  p + ggplot2::geom_abline(slope = 1, intercept = 0, color = "grey25", linewidth = lw)                                   # add the identity line
}

#' @encoding UTF-8
#' @family plots
#' @title Visualize Discrete Value Frequencies
#' @param x Numeric vector to be plotted.
#' @param n Optional integer vector of frequencies of length `length(x)`.
#' @inheritParams polish_plot
#' @return `NULL` (called for side effect of printing and/or saving a plot).
#' @export
plot_column <- function(x, lab, x.lab, y.lab = "Frequency", n = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, .quiet = F) {
  if (!.quiet) {ptp::say("Build column plot of ", base::tolower(x.lab), " ", base::tolower(y.lab))}
  col <- ptp::ptp_colors(1)                                                                                              # first color in the ptp palette
  .recount <- function(.x, .n) {                                                                                         # SUB-FUNCTION to consolidate duplicate small sample-bars for the same x-variable value
    .ux <- base::sort(base::unique(.x[!base::is.na(.x)]))                                                                # | unique values of the x-variable
    .y <- base::data.frame(x = .ux, y = NA_integer_)                                                                     # | allocate output DF
    for (.k in 1:base::nrow(.y)) {                                                                                       # | FOR each unique x-variable value
      .uxVal <- .ux[.k]                                                                                                  # | : get the unique value
      .matchingNvals <- .n[.x == .uxVal]                                                                                 # | : get the matching values of n.var
      .matchingNvals <- .matchingNvals[!base::is.na(.matchingNvals)]                                                     # | : remove any missing values
      .nMatchingVals <- ptp::N(.matchingNvals)                                                                           # | : get the number of matching values
      if (.nMatchingVals > 0) {.nSum <- ptp::sum0(.matchingNvals)} else {.nSum <- 0}                                     # | : sum the frequencies from all matching x-values
      .y$y[.k] <- .nSum                                                                                                  # | : store the sum
    }                                                                                                                    # | END FOR
    .y                                                                                                                   # | return remapped data
  }                                                                                                                      # END SUB
  if (base::is.null(n)) {                                                                                                # IF frequencies are not provided
    data <- base::as.data.frame(base::table(ptp::atoms(x)))                                                              # : get a frequency table
    data <- base::data.frame(x = base::as.numeric(base::as.character(data$x)), y = data$Freq)                            # : restore original values and store results
  } else {data <- .recount(x, n)}                                                                                        # ELSE consolidate duplicate small sample values in the same column
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                # initialize a plot
  p <- p + ggplot2::geom_col(color = col, fill = scales::alpha(col, 0.25), linewidth = 0.15, na.rm = T)                  # add a column geom to the plot
  ptp::polish_plot(p, lab = lab, x.lab = x.lab, y.lab = y.lab, sub = sub, cap = cap, border = border, cex = cex, .quiet = .quiet)
}

#' @encoding UTF-8
#' @family plots
#' @title Create a Clean (non-busy) Scatter Plot of Two Variables with Optional Weights
#' @param x,y Numeric vectors of equal length to be plotted.
#' @param n Integer vector of length `length(x)` frequencies of length `length(x)` (mapped to alpha opacity level if provided).
#' @param show.leg Logical scalar indicating whether to draw a legend interpreting alpha transparency level according to values of `n`.
#' @param identity Logical scalar whether to plot an identity line underneat the points.
#' @param inheritParams polish_plot
#' @return A `ggplot` plot object.
#' @export
plot_clean <- function(x, y, lab, x.lab, y.lab, n = NULL, sub = NULL, cap = NULL, show.leg = TRUE, border = "black", cex = 1, identity = FALSE, .quiet) {
  if (!.quiet) {ptp::say("\nBuild scatterplot of ", base::tolower(x.lab), " vs. ", base::tolower(y.lab))}
  col <- ptp::ptp_colors(1)                                                                                                # first color in the ptp palette
  if (ptp::N(x) > 200 | ptp::N(y) > 200) {shape <- "."} else {shape <- 1}                                                  # dynamically select the dot (. for large number of points)
  if (base::is.null(n)) {                                                                                                  # IF frequencies are not provided
    data <- base::data.frame(x = x, y = y)                                                                                 # : store x and y
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                # : initialize a plot
    if (identity) {p <- ptp::add_identity(p, x, y, x.lab, y.lab)}                                                          # : plot an identity line if requested
    p <- p + ggplot2::geom_point(shape = shape, color = col, alpha = 0.5, na.rm = T)                                       # : add a point geom to the plot
  } else {                                                                                                                 # ELSE
    data <- base::data.frame(x = x, y = y)                                                                                 # : store x, y, and frequencies as a data.frame
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, alpha = n))                                     # : initialize a plot
    if (identity) {p <- ptp::add_identity(p, x, y, x.lab, y.lab)}                                                          # : plot an identity line if requested
    p <- p + ggplot2::geom_point(shape = shape, color = col, show.legend = base::c(n = show.leg), na.rm = T)               # : add a point geom to the plot
    p <- p + ggplot2::scale_alpha_continuous(range = c(0.35, 1))                                                           # : set the minimum transparency 65%
  }                                                                                                                        # END IF
  ptp::polish_plot(p, lab = lab, x.lab = x.lab, y.lab = y.lab, sub = sub, border = border, cex = cex, identity = identity, .quiet = .quiet)
}

#' @encoding UTF-8
#' @family plots
#' @title Create a Scatterplot with Thousands of Points
#' @param x,y Numeric vectors of equal length to be plotted.
#' @param identity Logical scalar whether to plot an identity line underneath the points.
#' @param shape See the `pch` entry in the *details* section of the help page for \code{\link[base]{points}}.
#' @param inheritParams polish_plot
#' @return A `ggplot` plot object.
#' @export
plot_busy <- function(x, y, lab, x.lab, y.lab, sub = NULL, cap = NULL, border = "black", cex = 1, identity = FALSE, shape = ".", .quiet = F) {
  if (!.quiet) {ptp::say("Build scatterplot of ", base::tolower(x.lab), " vs. ", base::tolower(y.lab))}
  col  <- ptp::ptp_colors(1)                                                                                               # first color in the ptp palette
  size <- ptp::fork(shape == ".", 1, 0.5)                                                                                  # normal size for period, half size for all other shapes
  data <- base::unique(base::data.frame(x = x, y = y))                                                                     # store x and y as a data frame
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                  # initialize a plot
  if (identity) {p <- ptp::add_identity(p, x, y, x.lab, y.lab)}                                                            # plot an identity line if requested
  p <- p + ggplot2::geom_point(shape = shape, color = col, alpha = 0.3, size = size, na.rm = T)                            # add a point geom to the plot
  p <- p + ggplot2::scale_alpha_continuous(range = c(0.35, 1))                                                             # set the minimum transparency 65%
  ptp::polish_plot(p, lab = lab, x.lab = x.lab, y.lab = y.lab, sub = sub, border = border, cex = cex, identity = identity, .quiet = .quiet)
}

#' @encoding UTF-8
#' @family plots
#' @title Create a Plot of Two Variables with Y-axis Values being Point Estimate and Confidence Envelope
#' @param x Numeric vector of values to plot on the \eqn{x}-axis.
#' @param y Numeric vector of mean values to plot on the \eqn{y}-axis (of length equal to `x`)
#' @param lb Numeric vector of lower bounds on the values of `y`.
#' @param ub Numeric vector of upper bounds on the values of `y`.
#' @param inheritParams polish_plot
#' @return A `ggplot` plot object.
#' @export
plot_envelope <- function(x, y, lb, ub, lab, x.lab, y.lab, sub = NULL, cap = NULL, border = "black", cex = 1, .quiet = F) {
  if (!.quiet) {ptp::say("Build scatterplot of ", base::tolower(x.lab), " vs. ", base::tolower(y.lab), " with a confidence envelope")}
  cols <- ptp::ptp_colors(2)                                                                                                # first two colors in the ptp palette
  ok   <- !base::is.na(x + y + lb + ub)                                                                                     # whether envelope values are OK to be plotted
  OK   <- !base::is.na(x + y)                                                                                               # whether point values are OK to be plotted
  data <- base::data.frame(x = x[ok], y = y[ok], ymin = lb[ok], ymax = ub[ok])                                              # store x and ci bounds
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, ymin = ymin, ymax = ymax))                                # initialize a plot
  p <- p + ggplot2::geom_ribbon(color = cols[2], fill = scales::alpha(cols[2], alpha = 0.2))                                # add a ribbon geom to the plot (the envelope)
  p <- p + ggplot2::annotate(geom = "line", x = x[OK], y = y[OK], color = cols[1], na.rm = T)                               # add a line geom to the plot (the means)
  p <- p + ggplot2::annotate(geom = "point", x = x[OK], y = y[OK], shape = 21, color = cols[1], fill = "white", na.rm = T)  # add a point geom to the plot (the means)
  ptp::polish_plot(p, lab = lab, x.lab = x.lab, y.lab = y.lab, sub = sub, border = border, cex = cex, .quiet = .quiet)
}

#' @encoding UTF-8
#' @family plots
#' @title Build a P-P/Q-Q Plot
#' @param x Numeric vector of randomly generated values from the normal distribution with mean `mn` and standard deviation `sd`.
#' @param var Character scalar name of the variable being plotted.
#' @param mn Numeric scalar mean of the normal distribution from which values of `x` were drawn.
#' @param sd Positive numeric scalar standar deviation of the normal distribution from which values of `x` were drawn.
#' @inheritParams polish_plot
#' @return A `ggplot` plot object.
#' @export
plot_normality <- function(x, var, mn, sd, sub = NULL, border = "black", cex = 1, .quiet = F) {
  if (!.quiet) {ptp::say("Build PP and QQ normality QC plots for ", base::tolower(var))}                                 # user update
  colors   <- ptp::ptp_colors(2)                                                                                         # first two colors in the ptp palette
  x        <- base::sort(x)                                                                                              # sort low to high
  nVals    <- ptp::N(x)                                                                                                  # number of generated values
  genProbs <- stats::pnorm(x, mean = mn, sd = sd)                                                                        # cumulative probability associated with each generated known theta-parameter
  refProbs <- ((1:nVals) - 0.5) / nVals                                                                                  # cumulative probability for theoretically-distributed sample of the same size
  refVals  <- stats::qnorm(refProbs, mean = mn, sd = sd)                                                                 # quantiles for theoretically-distributed sample of the same size
  type     <- base::c(base::rep("Q-Q Plot", nVals), base::rep("P-P Plot", nVals))                                        # facet labels for QQ-plot and PP-plot facets
  data     <- base::data.frame(x = base::c(refVals, refProbs), y = base::c(x, genProbs), type = type)                    # data frame of reference values, generated values, and facet type (QQ vs. PP)
  minVal   <- base::max(base::c(x, refVals))                                                                             # min b-parameter value (reference or generated)
  maxVal   <- base::max(base::c(x, refVals))                                                                             # max b-parameter value (reference or generated)
  midVal   <- (minVal + maxVal) / 2  ;  botVal  <- lftVal  <- minVal  ;  rgtVal  <- topVal  <- maxVal                    # facet edge locations for theta-parameters
  midProb  <- 0.5                    ;  botProb <- lftProb <- 0       ;  rgtProb <- topProb <- 1                         # facet edge locations for theta-parameter probabilities
  pinsX    <- base::c(lftVal, rgtVal, midVal, midVal, lftProb, rgtProb, midProb, midProb)                                # x-locations for pins at the midpoint of each edge of each facet (to ensure identity line ends at facet corners)
  pinsY    <- base::c(midVal, midVal, botVal, topVal, midProb, midProb, botProb, topProb)                                # y-locations for pins at the midpoint of each edge of each facet (to ensure identity line ends at facet corners)
  type     <- base::c(base::rep("Q-Q Plot", 4), base::rep("P-P Plot", 4))                                                # facet identifiers for which facet each pin applies to
  pins     <- base::data.frame(x = pinsX, y = pinsY, type = type)                                                        # data frame for the pins.
  clear    <- "#FFFFFF01"                                                                                                # white, but 99.6% transparent (alpha = 255/256)
  cap      <- " \n* before any requested transformation"                                                                 # footnote
  xLab     <- " \nreference distribution value*"                                                                         # x axis title
  yLab     <- "sample distribution value*\n "                                                                            # y axis title
  lab      <- ptp::p0("normality( ", var, " )")                                                                          # plot title
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                # initialize a ggplot object
  p <- p + ggplot2::geom_point(shape = 16, color = colors[1], alpha = 0.5, na.rm = T)                                    # draw the PP and QQ points on the plot with a dark orange x shape
  p <- p + ggplot2::geom_line(color = colors[1], linewidth = 0.25, na.rm = T)                                            # draw the PP and QQ points on the plot with a dark orange x shape
  p <- p + ggplot2::geom_point(data = pins, mapping = ggplot2::aes(x = x, y = y), color = clear)                         # draw the pins in a clear color (to ensure identity line ends in corners, but pins don't obscure the plot)
  p <- p + ggplot2::geom_abline(slope = 1, intercept = 0, color = "white", linewidth = 0.75)                             # draw an identity reference line in dark blue
  p <- p + ggplot2::geom_abline(slope = 1, intercept = 0, color = colors[2], linewidth = 0.25)                           # draw an identity reference line in dark blue
  p <- p + ggplot2::facet_wrap(facets = ggplot2::vars(type), ncol = 2, scales = "free")                                  # facet the plot with two columns, allowing axis limits to vary by facet
  ptp::polish_plot(p, lab = lab, x.lab = xLab, y.lab = yLab, sub = sub, cap = cap, border = border, cex = cex, .quiet = .quiet)
}

#' @encoding UTF-8
#' @family plots
#' @title Build an Estimated Density Plot
#' @param x Numeric vector to be plotted.
#' @inheritParams polish_plot
#' @return A `ggplot` plot object.
#' @export
plot_density <- function(x, lab, x.lab, sub = NULL, cap = NULL, border = "black", cex = 1, .quiet = F) {
  if (!.quiet) {ptp::say("Build density plot for ", base::tolower(x.lab))}                                               # user update
  col  <- ptp::ptp_colors(1)                                                                                             # first color in the ptp palette
  data <- stats::density(ptp::atoms(x), na.rm = T)                                                                       # estimate the density
  data <- base::data.frame(x = data$x, y = data$y)                                                                       # store x and y
  yLab <- "estimated density"                                                                                            # y-axis label
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                # initialize a plot
  p <- p + ggplot2::geom_area(color = col, fill = scales::alpha(col, 0.25), na.rm = T)                                   # add a point geom to the plot
  ptp::polish_plot(p, lab = lab, x.lab = x.lab, y.lab = yLab, sub = sub, cap = cap, border = border, cex = cex, .quiet = .quiet)
}

#' @encoding UTF-8
#' @family plots
#' @title Visualize Discrete Value Frequencies as a Column Plot with a Smoothed Frequency Curve
#' @param x Numeric vector of \eqn{ x }-axis values to be plotted.
#' @param n Integer vector of frequencies of length `length(x)`.
#' @param m Number of power-moments to be matched in loglinear smoothing of frequencies (i.e., the `degree` parameter of \code{\link[SNSequate:loglin.smooth]{SNSequate::loglin.smooth}}). Ignored when `n.smooth` is not `NULL`.
#' @param n.smooth Optional numeric vector of smoothed frequencies of length `length(x)`. If not supplied, smoothed frequencies are calculated via \code{\link[SNSequate:loglin.smooth]{SNSequate::loglin.smooth}}.
#' @inheritParams polish_plot
#' @return `NULL` (called for side effect of printing and/or saving a plot).
#' @export
plot_freq_smooth <- function(x, n, lab, x.lab, y.lab = "Frequency", m = 4, n.smooth = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, .quiet = F) {
  if (!.quiet) {ptp::say("Build raw and smoothed frequency plot for ", base::tolower(x.lab))}
  colors <- ptp::ptp_colors(2)                                                                                            # first two colors in ptp palette
  x <- ptp::atoms(x)                                                                                                      # atomic values in [x] (avoids lingering properties)
  n <- ptp::atoms(n)                                                                                                      # atomic values in [n] (avoids lingering properties)
  if (base::is.null(n.smooth)) {n.smooth <- ptp::sum0(n) * SNSequate::loglin.smooth(n, degree = m, design = "EG")$sp.est} # IF not supplied: calculated smoothed frequencies
  x <- tibble::tibble(x = x, y = n, n.smooth = n.smooth)                                                                  # create data tibble for plotting
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                    # initialize a plot
  p <- p + ggplot2::geom_col(color = colors[1], fill = scales::alpha(colors[1], 0.25), linewidth = 0.15, na.rm = T)       # add a column geom to the plot
  p <- p + ggplot2::annotate(geom = "line", x = x$x, y = x$n.smooth, color = "white"  , linewidth = 1.5)                  # add a wide white background smoothed curve
  p <- p + ggplot2::annotate(geom = "line", x = x$x, y = x$n.smooth, color = colors[2], linewidth = 0.5)                  # add a narrow, non-white foreground smoothed curve
  ptp::polish_plot(p, lab = lab, x.lab = x.lab, y.lab = "frequency", sub = sub, cap = cap, border = border, cex = cex, .quiet = .quiet)
}

