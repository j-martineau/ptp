#' @encoding UTF-8
#' @family generic_plots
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
#' @family generic_plots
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
#' @family generic_plots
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
#' @family generic_plots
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
#' @family generic_plots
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
#' @family generic_plots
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
#' @family generic_plots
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
