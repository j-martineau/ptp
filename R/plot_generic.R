#' @encoding UTF-8
#' @family generic_plots
#' @title Visualize Discrete Value Frequencies
#' @inheritParams plotting_args
#' @param x Numeric vector whose frequencies are to be plotted.
#' @param var Either a character scalar variable name or an expression for the variable name for use in the x-axis title. If this is an expression, `title` should not be `NULL` to avoid nonsensical variable names in the plot title.
#' @param n An optional vector of observation frequencies.
#' @param var.plain An optional character vector variable name to use in the plot title if `var` contains an expression.
#' @return `NULL` if `return = F`, a ggplot object if `return = T`.
#' @export
plot_column <- function(test, x, var, n = NULL, title = NULL, sub = NULL, quiet = F, dir = getwd(), sub.dir = NULL, border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {

  .recount <- function(.x, .n) {                                                     ## SUB-FUNCTION to consolidate duplicate small sample-bars for the same x-variable value
    .ux <- base::sort(base::unique(.x[!base::is.na(.x)]))                            ## : unique values of the x-variable
    .y <- base::data.frame(x = .ux, y = NA_integer_)                                 ## : allocate output DF
    for (.k in 1:base::nrow(.y)) {                                                   ## : FOR each unique x-variable value
      .uxVal <- .ux[.k]                                                              ## : : get the unique value
      .matchingNvals <- .n[.x == .uxVal]                                             ## : : get the matching values of n.var
      .matchingNvals <- .matchingNvals[!base::is.na(.matchingNvals)]                 ## : : remove any missing values
      .nMatchingVals <- ptp::N(.matchingNvals)                                       ## : : get the number of matching values
      if (.nMatchingVals > 0) {.nSum <- ptp::sum0(.matchingNvals)} else {.nSum <- 0} ## : : sum the frequencies from all matching x-values
      .y$y[.k] <- .nSum                                                              ## : : store the sum
    }                                                                                ## : END FOR
    .y                                                                               ## : return remapped data
  }                                                                                  ## END SUB

  if (!quiet) {ptp::say()}                                                                                               # user update
  if (base::is.null(n)) {                                                                                                # IF frequencies are not provided
    data <- base::as.data.frame(base::table(ptp::atoms(x)))                                                              # : get a frequency table
    data <- base::data.frame(x = base::as.numeric(base::as.character(data$x)), y = data$Freq)                            # : restore original values and store results
  } else {data <- .recount(x, n)}                                                                                        # ELSE consolidate duplicate small sample values in the same column
  title <- ptp::fork(base::is.null(title), ptp::p0("Frequency Distribution of ", var), title)                            # build plot title
  ylab <- "frequency"                                                                                                    # y-axis title
  col <- ptp::ptp_colors(1)                                                                                              # first color in the ptp palette
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                # initialize a plot
  p <- p + ggplot2::geom_col(color = col, fill = scales::alpha(col, 0.25), linewidth = 0.15, na.rm = T)                  # add a column geom to the plot
  p <- p + ggplot2::xlab(var)                                                                                            # add x-axis title
  p <- p + ggplot2::ylab(ylab)                                                                                           # add y-axis title
  ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, border = border, cex = cex)                  # polish and return the plot
}

#' @encoding UTF-8
#' @family generic_plots
#' @title Create a Clean (non-busy) Scatter Plot of Two Variables with Optional Weights
#' @param x,y Numeric vectors of equal length to be plotted.
#' @param x.var,y.var Either a character scalar variable name or an expression for the variable name for use in the x-axis title and y-axis title, respectively. If either is an expression, `title` should not be `NULL` to avoid nonsensical variable names in the title.
#' @param n Optional integer vector of length `length(x)` giving frequency observations (mapped to point size if provided).
#' @param shape Shape to use in plotting points.
#' @param size Size to use in plotting points.
#' @param alpha Numeric scalar alpha opacity level in the interval `(0, 1]`.
#' @param x.lims Optional 2-element numeric vector of x-axis limits.
#' @param y.lims Optional 2-element numeric vector of y-axis limits.
#' @param show.leg Logical scalar indicating whether to draw a legend interpreting alpha transparency level according to values of `n` (ignored when `n = NULL`).
#' @param identity Logical scalar whether to plot an identity line underneath the points.
#' @inheritParams plotting_args
#' @return `NULL` if `return = F`, a ggplot object if `return = T`.
#' @export
plot_clean <- function(test, x, y, x.var, y.var, n = NULL, title = NULL, sub = NULL, show.leg = T, identity = F, quiet = F, shape = 21, size = 0.5, alpha = 1, border = "black", cex = 1, x.lims = NULL, y.lims = NULL) {
  if (!quiet) {ptp::say()}                                                                                                   # user update
  title <- ptp::fork(base::is.null(title), ptp::p0("Relationship of ", x.var, " and ", y.var), title)                        # build plot title, conditionally
  col <- ptp::ptp_colors(1)                                                                                                  # first color in the ptp palette
  if (base::is.null(n)) {                                                                                                    # IF frequencies are not provided
    data <- base::data.frame(x = x, y = y)                                                                                   # : store x and y
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                  # : initialize a plot
    if (identity) {p <- ptp::add_identity(p, x, y, x.var, y.var)}                                                            # : plot an identity line if requested
    p <- p + ggplot2::geom_point(shape = shape, size = size, color = col, alpha = alpha, na.rm = T)                          # : add a point geom to the plot
  } else {                                                                                                                   # ELSE
    data <- base::data.frame(x = x, y = y)                                                                                   # : store x, y, and frequencies as a data.frame
    p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y, size = n))                                        # : initialize a plot
    if (identity) {p <- ptp::add_identity(p, x, y, x.var, y.var)}                                                            # : plot an identity line if requested
    p <- p + ggplot2::geom_point(shape = shape, color = col, show.legend = base::c(n = show.leg), na.rm = T)                 # : add a point geom to the plot
    p <- p + ggplot2::scale_size_continuous(range = c(0.2, 1.5))                                                             # : set the point-size scale
  }                                                                                                                          # END IF
  if (!identity) {                                                                                                           # IF identity line has not ben added
    p <- p + ggplot2::scale_x_continuous(name = x.var, limits = x.lims)                                                      # : set the x-axis scale
    p <- p + ggplot2::scale_y_continuous(name = y.var, limits = y.lims)                                                      # : set the y-axis scale
  }                                                                                                                          # END IF
  ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, border = border, cex = cex, identity = identity) # polish the plot appearance
}

#' @encoding UTF-8
#' @family generic_plots
#' @title Create a Scatterplot with Thousands of Points
#' @inheritParams plot_clean
#' @return `NULL` if `return = F`, a ggplot object if `return = T`.
#' @export
plot_busy <- function(test, x, y, x.var, y.var, title = NULL, sub = NULL, identity = F, quiet = F, alpha = 0.3, border = "black", cex = 1, x.lims = NULL, y.lims = NULL) {
  if (!quiet) {ptp::say()}                                                                                               # user update
  title <- ptp::fork(base::is.null(title), ptp::p0("Relationship of ", x.var, " and ", y.var), title)                    # build plot title, conditionally
  data <- base::unique(base::data.frame(x = x, y = y))                                                                   # store x and y as a data frame
  col <- ptp::ptp_colors(1)                                                                                              # first color in the ptp palette
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                # initialize a plot
  if (identity) {p <- ptp::add_identity(p, x, y, x.var, y.var)}                                                          # plot an identity line if requested
  p <- p + ggplot2::geom_point(shape = ".", color = col, alpha = alpha, na.rm = T)                                       # add a point geom to the plot
  p <- p + ggplot2::scale_alpha_continuous(range = c(0.35, 1))                                                           # set the minimum transparency 65%
  if (!identity) {                                                                                                       # IF identity line has not ben added
    p <- p + ggplot2::scale_x_continuous(name = x.var, limits = x.lims)                                                  # : set the x-axis scale
    p <- p + ggplot2::scale_y_continuous(name = y.var, limits = y.lims)                                                  # : set the y-axis scale
  }                                                                                                                      # END IF
  ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, border = border, cex = cex)                  # polish the plot appearance
}

#' @encoding UTF-8
#' @family generic_plots
#' @title Build a P-P/Q-Q Plot
#' @param x Numeric vector of randomly generated values from the normal distribution with mean `mn` and standard deviation `sd`.
#' @param mn Numeric scalar mean of the normal distribution from which values of `x` were drawn.
#' @param sd Positive numeric scalar standard deviation of the normal distribution from which values of `x` were drawn.
#' @param var A character scalar variable name for use in the plot title.
#' @inheritParams plotting_args
#' @return A `ggplot` plot object.
#' @export
plot_normality <- function(test, x, mn, sd, var, title = NULL, sub = NULL, quiet = F, border = "black", cex = 1) {
  if (!quiet) {ptp::say()}                                                                                                           # user update
  colors   <- ptp::ptp_colors(2)                                                                                                     # first two colors in the ptp palette
  x        <- base::sort(x)                                                                                                          # sort low to high
  nVals    <- ptp::N(x)                                                                                                              # number of generated values
  genProbs <- stats::pnorm(x, mean = mn, sd = sd)                                                                                    # cumulative probability associated with each generated known theta-parameter
  refProbs <- ((1:nVals) - 0.5) / nVals                                                                                              # cumulative probability for theoretically-distributed sample of the same size
  refVals  <- stats::qnorm(refProbs, mean = mn, sd = sd)                                                                             # quantiles for theoretically-distributed sample of the same size
  type     <- base::c(base::rep("Q-Q Plot", nVals), base::rep("P-P Plot", nVals))                                                    # facet labels for QQ-plot and PP-plot facets
  data     <- base::data.frame(x = base::c(refVals, refProbs), y = base::c(x, genProbs), type = type)                                # data frame of reference values, generated values, and facet type (QQ vs. PP)
  minVal   <- base::max(base::c(x, refVals))                                                                                         # min b-parameter value (reference or generated)
  maxVal   <- base::max(base::c(x, refVals))                                                                                         # max b-parameter value (reference or generated)
  midVal   <- (minVal + maxVal) / 2  ;  botVal  <- lftVal  <- minVal  ;  rgtVal  <- topVal  <- maxVal                                # facet edge locations for theta-parameters
  midProb  <- 0.5                    ;  botProb <- lftProb <- 0       ;  rgtProb <- topProb <- 1                                     # facet edge locations for theta-parameter probabilities
  pinsX    <- base::c(lftVal, rgtVal, midVal, midVal, lftProb, rgtProb, midProb, midProb)                                            # x-locations for pins at the midpoint of each edge of each facet (to ensure identity line ends at facet corners)
  pinsY    <- base::c(midVal, midVal, botVal, topVal, midProb, midProb, botProb, topProb)                                            # y-locations for pins at the midpoint of each edge of each facet (to ensure identity line ends at facet corners)
  type     <- base::c(base::rep("Q-Q Plot", 4), base::rep("P-P Plot", 4))                                                            # facet identifiers for which facet each pin applies to
  pins     <- base::data.frame(x = pinsX, y = pinsY, type = type)                                                                    # data frame for the pins.
  clear    <- "#FFFFFF01"                                                                                                            # white, but 99.6% transparent (alpha = 255/256)
  xLab     <- "reference (normal) distribution value"                                                                                # x-axis title
  yLab     <- "sample distribution value\n(before any requested transformation)"                                                     # y-axis title
  title    <- ptp::fork(base::is.null(title), ptp::p0("Normal P-P and Q-Q Plot for ", var), title)                                   # build the plot title, conditionally
  p <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                            # initialize a ggplot object
  p <- p + ggplot2::geom_point(shape = 16, color = colors[1], alpha = 0.5, na.rm = T)                                                # draw the PP and QQ points on the plot with a dark orange x shape
  p <- p + ggplot2::geom_line(color = colors[1], linewidth = 0.25, na.rm = T)                                                        # draw the PP and QQ points on the plot with a dark orange x shape
  p <- p + ggplot2::geom_point(data = pins, mapping = ggplot2::aes(x = x, y = y), color = clear)                                     # draw the pins in a clear color (to ensure identity line ends in corners, but pins don't obscure the plot)
  p <- p + ggplot2::geom_abline(slope = 1, intercept = 0, color = "white", linewidth = 0.75)                                         # draw an identity reference line in dark blue
  p <- p + ggplot2::geom_abline(slope = 1, intercept = 0, color = colors[2], linewidth = 0.25)                                       # draw an identity reference line in dark blue
  p <- p + ggplot2::facet_wrap(facets = ggplot2::vars(type), ncol = 2, scales = "free")                                              # facet the plot with two columns, allowing axis limits to vary by facet
  ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, x.lab = xLab, y.lab = yLab, border = border, cex = cex)  # polish and return the plot
}

#' @encoding UTF-8
#' @family generic_plots
#' @title Build an Estimated Density Plot
#' @param x Numeric vector to be plotted.
#' @param var Either a character scalar variable name or an expression for the variable name for the x-axis title. If this is an expression, `title` should not be `NULL` to avoid nonsensical variable names in the title.
#' @inheritParams plotting_args
#' @return A `ggplot` plot object.
#' @export
plot_density <- function(test, x, var, title = NULL, sub = NULL, quiet = F, border = "black", cex = 1) {
  if (!quiet) {ptp::say()}                                                                                                         # user update
  col   <- ptp::ptp_colors(1)                                                                                                      # first color in the ptp palette
  data  <- stats::density(ptp::atoms(x), na.rm = T)                                                                                # estimate the density
  data  <- base::data.frame(x = data$x, y = data$y)                                                                                # store x and y
  yLab  <- "estimated density"                                                                                                     # y-axis label
  title <- ptp::fork(base::is.null(title), ptp::p0("Estimated Density of ", var), title)                                           # build plot title
  p     <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = x, y = y))                                                      # initialize a plot
  p     <- p + ggplot2::geom_area(color = col, fill = scales::alpha(col, 0.25), na.rm = T)                                         # add a point geom to the plot
  ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, x.lab = var, y.lab = yLab, border = border, cex = cex) # polish and return the plot
}

#' @encoding UTF-8
#' @family generic_plots
#' @title Visualize Discrete Value Frequencies as a Column Plot with a Smoothed Frequency Curve
#' @param x Numeric vector of \eqn{ x }-axis values to be plotted.
#' @param n Integer vector of frequencies of length `length(x)`.
#' @param var Either a character scalar variable name or an expression for the variable name for the x-axis title. If this is an expression, `title` should not be `NULL` to avoid nonsensical variable names in the title.
#' @param m Number of power-moments to be matched in loglinear smoothing of frequencies (i.e., the `degree` parameter of \code{\link[SNSequate:loglin.smooth]{SNSequate::loglin.smooth}}). Ignored when `n.smooth` is not `NULL`.
#' @param n.smooth Optional numeric vector of smoothed frequencies of length `length(x)`. If not supplied, smoothed frequencies are calculated via \code{\link[SNSequate:loglin.smooth]{SNSequate::loglin.smooth}}.
#' @inheritParams plotting_args
#' @return `NULL` (called for side effect of printing and/or saving a plot).
#' @export
plot_freq_smooth <- function(test, x, n, var, m = 4, n.smooth = NULL, title = NULL, sub = NULL, quiet = F, border = "black", cex = 1) {
  if (!quiet) {ptp::say()}                                                                                                           # user update
  colors <- ptp::ptp_colors(2)                                                                                                       # first two colors in ptp palette
  title <- ptp::fork(base::is.null(title), ptp::p0("Raw and Smoothed Frequency Distributions of ", var), title)                      # build plot title
  ylab <- "frequency"                                                                                                                # y-axis title
  x <- ptp::atoms(x)                                                                                                                 # atomic values in [x] (avoids lingering properties)
  n <- ptp::atoms(n)                                                                                                                 # atomic values in [n] (avoids lingering properties)
  if (base::is.null(n.smooth)) {n.smooth <- ptp::sum0(n) * SNSequate::loglin.smooth(n, degree = m, design = "EG")$sp.est}            # IF not supplied: calculated smoothed frequencies
  x <- tibble::tibble(x = x, y = n, n.smooth = n.smooth)                                                                             # create data tibble for plotting
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                               # initialize a plot
  p <- p + ggplot2::geom_col(color = colors[1], fill = scales::alpha(colors[1], 0.25), linewidth = 0.15, na.rm = T)                  # add a column geom to the plot
  p <- p + ggplot2::annotate(geom = "line", x = x$x, y = x$n.smooth, color = "white"  , linewidth = 1.5)                             # add a wide white background smoothed curve
  p <- p + ggplot2::annotate(geom = "line", x = x$x, y = x$n.smooth, color = colors[2], linewidth = 0.5)                             # add a narrow, non-white foreground smoothed curve
  ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, x.lab = var, y.lab = ylab, border = border, cex = cex)   # polish and return the plot
}
