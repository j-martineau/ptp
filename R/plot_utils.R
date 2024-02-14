# grouping/sizing ####

#' @encoding UTF-8
#' @family plot_utils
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

#' @rdname set_groups
#' @export
get_groups <- function(x) {base::attr(x, "plot.groups")}

#' @encoding UTF-8
#' @family plot_utils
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
#' @family plot_utils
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

# aesthetics ####
#
#' @encoding UTF-8
#' @family plot_utils
#' @title Package-Specific Color Palette
#' @param n The number of colors to place in the palette.
#' @param nu The number of unique colors to place in the palette (max value is 6).
#' @return Character vector of color names of length `n`.
#' @export
ptp_colors <- function(n, nu = 6) {base::rep(base::c("blue", "#FF9510", "magenta2", "limegreen", "red", "cyan4")[1:base::min(6, nu)], n)[1:n]}

#' @encoding UTF-8
#' @family plot_utils
#' @title Package-Specific Shape Palette
#' @param n The number of shapes to place in the palette.
#' @param nu The number of unique shapes to place in the palette (max value is 5).
#' @return Character vector of color names of length `n`.
#' @export
ptp_shapes <- function(n, nu = 5) {base::rep(base::c(0, 1, 2, 5, 6)[1:base::min(5, nu)], n)[1:n]}

#' @encoding UTF-8
#' @family plot_utils
#' @title Package-Specific Linetype Palette
#' @param n The number of linetypes to place in the palette.
#' @param nu The number of unique linetypes to place in the palette (max value is 4).
#' @return Character vector of linetype specifiers of length `n`.
#' @export
ptp_linetypes <- function(n, nu = 4) {base::rep(base::c(2, 4, 5, 6)[1:base::min(4, nu)], n)[1:n]}

# axis breaks ####

#' @encoding UTF-8
#' @family plot_utils
#' @name axis_breaks
#' @title Functions to Create Axis Tick (break) Values
#' @param ni Integer scalar number of items.
#' @param max.n Integer scalar maximum frequency.
#' @param max.i Numeric scalar maximum item or test information value.
#' @param min.t,max.t Numeric scalar minimum and maximum \eqn{ \theta } values.
#' @return A numeric vector.
NULL # >

#' @describeIn axis_breaks Frequency breaks.
#' @export
nbrks <- function(max.n) {
  max.n <- base::max(1, base::ceiling(max.n))
  n     <- 10
  y     <- base::pretty(0:max.n, n = n)
  down  <- TRUE
  while (base::any(y != base::round(y))) {
    if (n == 1) {down <- F}
    if (down) {n <- n - 1} else {n <- n + 1}
    y <- base::pretty(0:max.n, n = n)
  }
  y
}

#' @describeIn axis_breaks Probability breaks (0 to 1 in increments of 0,1).
#' @export
pbrks <- function() {base::seq(0, 1, by = 0.1)}

#' @describeIn axis_breaks No more than 15 \eqn{ \theta } breaks.
#' @export
tbrks <- function(min.t, max.t) {base::pretty(base::seq(min.t, max.t, length.out = 11), n = 8)}

#' @describeIn axis_breaks Approximately 11 total raw score breaks.
#' @export
xbrks <- function(ni) {base::pretty(0:ni, n = 10)}

#' @describeIn axis_breaks Approximately 11 information breaks.
#' @export
ibrks <- function(max.i) {base::pretty(base::seq(0, max.i, length.out = 100), n = 10)}

# pcm labeling ####

pcm_lab <- function(type, item = NULL) {
  prefix <- ptp::fork( base::is.null(item), "", ptp::p0("Item-", item, " "                 ))
  suffix <- ptp::fork(!base::is.null(item), "", ptp::p0(" (", base::sample(1:10000, 1), ")"))
  if      (type == "ICC"  ) {infix <- "PCM Item Characteristic Curve"}
  else if (type == "IIF"  ) {infix <- "PCM Item Information Function"}
  else if (type == "ICCCs") {infix <- "PCM Item Category Characteristic Curves"}
  else                      {infix <- "PCM Item Category Information Functions"}
  ptp::p0(prefix, infix, suffix)
}

pcm_name <- function(type, item = NULL) {
  prefix <- ptp::fork( base::is.null(item), "", ptp::p0("Item-", item, " "                 ))
  suffix <- ptp::fork(!base::is.null(item), "", ptp::p0(" (", base::sample(1:10000, 1), ")"))
  if      (type == "ICC"  ) {infix <- "PCM ICC"}
  else if (type == "IIF"  ) {infix <- "PCM IIF"}
  else if (type == "ICCCs") {infix <- "PCM ICCCs"}
  else                      {infix <- "PCM ICIFs"}
  ptp::p0(prefix, infix, suffix)
}

# pcm labeling ####

gpcm_lab <- function(type, item = NULL) {
  prefix <- ptp::fork( base::is.null(item), "", ptp::p0("Item-", item, " "                 ))
  suffix <- ptp::fork(!base::is.null(item), "", ptp::p0(" (", base::sample(1:10000, 1), ")"))
  if      (type == "ICC"  ) {infix <- "GPCM Item Characteristic Curve"}
  else if (type == "IIF"  ) {infix <- "GPCM Item Information Function"}
  else if (type == "ICCCs") {infix <- "GPCM Item Category Characteristic Curves"}
  else                      {infix <- "GPCM Item Category Information Functions"}
  ptp::p0(prefix, infix, suffix)
}

gpcm_name <- function(type, item = NULL) {
  prefix <- ptp::fork( base::is.null(item), "", ptp::p0("Item-", item, " "                 ))
  suffix <- ptp::fork(!base::is.null(item), "", ptp::p0(" (", base::sample(1:10000, 1), ")"))
  if      (type == "ICC"  ) {infix <- "GPCM ICC"}
  else if (type == "IIF"  ) {infix <- "GPCM IIF"}
  else if (type == "ICCCs") {infix <- "GPCM ICCCs"}
  else                      {infix <- "GPCM ICIFs"}
  ptp::p0(prefix, infix, suffix)
}

#' @encoding UTF-8
#' @family plot_utils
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

# scaling ####

#' @encoding UTF-8
#' @family plot_utils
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

# final processing ####

#' @encoding UTF-8
#' @family plot_utils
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
#' @family plot_utils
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
      legend.text      = ggplot2::element_text(size = cex * 9),                                                          # :     ...either suppress the legend title or not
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
#' @family plot_utils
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


