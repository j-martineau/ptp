#' @encoding UTF-8
#' @family ctt
#' @family equating
#' @family equipercentile_equating
#' @title Plot Results of Simple Equipercentile Equating
#' @param x The result of a call to \code{\link{eqp_equate}} or \code{\link{sim_ctt_eqp_equate}}.
#' @param quiet Logical scalar indicating whether to suppress progress update messages.
#' @inheritParams plotting_args
#' @return `NULL` (called for the side effect of building and saving plots)
#' @export
plot_ctt_equate_equipercentile <- function(test, abb, x, quiet = F, dir = getwd(), sub.dir = "Equipercentile_Equating", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {ptp::say("Build and process equipercentile equating plots")}                                                    # user update
  suffs  <- ptp::p0(".", base::c("raw", ptp::p0("m", 2:x$m)))                                                                   # variable suffixes
  exX    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                            # x-axis expansion for ggplot
  exY    <- ggplot2::expansion(mult = 0.05, add = 0)                                                                            # y-axis expansion for ggplot
  xLab   <- "x (total raw score)"                                                                                               # total raw score variable label
  yLab   <- "frequency"                                                                                                         # frequency label
  MLab   <- 2:x$m                                                                                                               # power moment labels
  mLab   <- base::c("None", MLab)                                                                                               #   ...add no smoothing label
  MLab   <- base::factor(MLab, levels = MLab, ordered = T)                                                                      # power moment labels as ordered factor
  mLab   <- base::factor(mLab, levels = mLab, ordered = T)                                                                      #   ...add no smoothing label
  nm     <- ptp::N(mLab)                                                                                                        # number of power moment labels
  nvars  <- ptp::p0("n", suffs)                                                                                                 # frequency variable names
  minx   <- 0                                                                                                                   # min total raw score value
  maxx   <- ptp::fork("sim.settings" %in% names(x),                                                                             # IF there are settings
                      x$sim.settings$ni,                                                                                        # > max total raw score equals the number of items
                      ptp::max0(ptp::atoms(x$lookup.R2N$x), ptp::atoms(x$lookup.N2R$x)))                                        # > ELSE infer max total raw score as max observed total raw score
  maxn   <- ptp::max0(ptp::atoms(x$lookup.R2N[ , nvars]), ptp::atoms(x$lookup.N2R[ , nvars]))                                   # max frequency value
  xlims  <- base::c(minx, maxx)                                                                                                 # x limits
  nlims  <- base::c(0   , maxn)                                                                                                 # frequency limits
  plims  <- base::c(0   , 1   )                                                                                                 # percentile rank limits limits
  xbrks  <- ptp::xbrks(maxx)                                                                                                    # total raw score breaks
  nbrks  <- ptp::nbrks(maxn)                                                                                                    # frequency breaks
  pbrks  <- ptp::pbrks()                                                                                                        # probability breaks breaks

  raw_ns <- function(form) {                                                                                                    # SUB-FUNCTION to build raw frequency plots
    title <- ptp::p0(form, "-Form Score Frequencies")                                                                           # # build plot title
    d <- ptp::fork(form == "Reference", x$lookup.R2N, x$lookup.N2R)                                                             # # data frame to use for building plot data
    d <- tibble::tibble(x = d$x, y = d$n.raw)                                                                                   # # reduce to the needed data
    p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y))                                                                         # # init the plot
    p <- p + ggplot2::geom_col(color = "white", fill = ptp::ptp_colors(1), na.rm = T)                                           # # add column geometry
    p <- p + ggplot2::scale_x_continuous(name = xLab, breaks = xbrks, limits = xlims, expand = exX)                             # # set the x-axis
    p <- p + ggplot2::scale_y_continuous(name = yLab, breaks = nbrks, limits = nlims, expand = exY)                             # # set the y-axis
    p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, x.lab = xLab, y.lab = yLab, border = border, cex = cex) # # polish the plot appearance
    p                                                                                                                           # # return it
  }                                                                                                                             # END FUNCTION

  all_ns <- function(form) {                                                                                                    # SUB-FUNCTION to build raw frequency plots
    title <- ptp::p0(form, "-Form Raw and Smoothed Score Frequencies")                                                          # # build plot title
    d   <- ptp::fork(form == "Reference", x$lookup.R2N, x$lookup.N2R)                                                           # # data frame to use for building plot data
    nr  <- base::nrow(d)                                                                                                        # # number of data rows
    d   <- tibble::tibble(x = base::rep(d$x, times = nm), y = ptp::atoms(d[ , nvars]),                                          # # x = [x]s, y = frequencies,
                          `Degree of\nLoglinear\nPresmoothing` = base::rep(mLab, each = nr))                                    # #   ...other aes = degree of smoothing
    p   <- ggplot2::ggplot(d , ggplot2::aes(x = x, y = y, color = `Degree of\nLoglinear\nPresmoothing`,                         # # init the plot, set color aesthetic
                                            shape    = `Degree of\nLoglinear\nPresmoothing`,                                    # #   ...and shape aesthetic
                                            linetype = `Degree of\nLoglinear\nPresmoothing`))                                   # #   ...and linetype aesthetic
    p <- p + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T)                                                          # # add a point geometry
    p <- p + ggplot2::geom_line(linewidth = 0.4, na.rm = T)                                                                     # # add a line geometry
    p <- p + ggplot2::scale_x_continuous(name = xLab, breaks = xbrks, limits = xlims, expand = exX)                             # # set the x-axis scale
    p <- p + ggplot2::scale_y_continuous(name = yLab, breaks = nbrks, limits = nlims, expand = exY)                             # # set the y-axis scale
    p <- p + ggplot2::scale_color_manual(values = base::c("black", ptp::ptp_colors(nm - 1)))                                    # # set the color scale
    p <- p + ggplot2::scale_linetype_manual(values = base::c(0, ptp::ptp_linetypes(nm - 1)))                                    # # set the linetype scale
    p <- p + ggplot2::scale_shape_manual(values = base::c(ptp::ptp_shapes(1), base::rep(NA, nm - 1)),                           # # set the shape scale
                                         guide  = ggplot2::guide_legend(override.aes = base::list(size = 1)))                   # #   ...and override the size in the legend
    p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, x.lab = xLab, y.lab = yLab, border = border, cex = cex) # # polish the plot appearance
    p                                                                                                                           # # return it
  }                                                                                                                             # END FUNCTION

  all_ps <- function(form) {                                                                                                    # FUNCTION to build raw frequency plots
    title <- ptp::p0(form, "-Form Raw and Smoothed Percentile Ranks")                                                           # # build plot title
    yLab  <- "percentile rank"                                                                                                  # # y-axis title
    d     <- ptp::fork(form == "Reference", x$lookup.R2N, x$lookup.N2R)                                                         # # data frame to use for building plot data
    nr    <- base::nrow(d)                                                                                                      # # number of data rows
    pVars <- ptp::p0("pr" , suffs)                                                                                              # # percentile rank variable naems
    d     <- tibble::tibble(x = base::rep(d$x, times = nm), y = ptp::atoms(d[ , pVars]   ),                                     # # x = [x]s, y = percentile ranks,
                            `Degree of\nLoglinear\nPresmoothing`  = base::rep(mLab, each = nr))                                 # #   ...aes = degree of smoothing
    p <- ggplot2::ggplot(d , ggplot2::aes(x = x, y = y, color     = `Degree of\nLoglinear\nPresmoothing`,                       # # init the plot, set color aesthetic
                                          shape     = `Degree of\nLoglinear\nPresmoothing`,                                     # #   ...and shape aesthetic
                                          linetype  = `Degree of\nLoglinear\nPresmoothing`))                                    # #   ...and linetype aesthetic
    p <- p + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T)                                                          # # add a point geometry
    p <- p + ggplot2::geom_line(linewidth = 0.4, na.rm = T)                                                                     # # add a line geometry
    p <- p + ggplot2::scale_x_continuous(name = xLab, breaks = xbrks, limits = xlims, expand = exX)                             # # set the x-axis scale
    p <- p + ggplot2::scale_y_continuous(name = yLab, breaks = pbrks, limits = plims, expand = exY)                             # # set the y-axis scale
    p <- p + ggplot2::scale_color_manual(values = base::c("black", ptp::ptp_colors(nm - 1)))                                    # # set the color scale
    p <- p + ggplot2::scale_linetype_manual(values = base::c(0, ptp::ptp_linetypes(nm - 1)))                                    # # set the linetype scale
    p <- p + ggplot2::scale_shape_manual(values = base::c(ptp::ptp_shapes(1), base::rep(NA, nm - 1)),                           # # set the shape scale
                                         guide  = ggplot2::guide_legend(override.aes = base::list(size = 1)))                   # #   ...and override the size in the legend
    p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, x.lab = xLab, y.lab = yLab, border = border, cex = cex) # # polish the plot appearance
    p                                                                                                                           # # return it
  }                                                                                                                             # END FUNCTION

  all_ds <- function(form) {                                                                                                    # FUNCTION to build raw frequency plots
    title <- ptp::p0(form, "-Form Raw and Smoothed Percentile Ranks")                                                           # # build plot title
    yLab  <- "smoothed – raw percentile rank"                                                                                   # # y-axis title
    dVars <- ptp::p0("dpr", suffs)[2:nm]                                                                                        # # delta PR variable names
    d     <- ptp::fork(form == "Reference", x$lookup.R2N, x$lookup.N2R)                                                         # # data frame to use for building plot data
    nr    <- base::nrow(d)                                                                                                      # # number of data rows
    d     <- tibble::tibble(x = base::rep(d$x, times = nm - 1),  y = ptp::atoms(d[ , dVars]),                                   # # x = [x]s, y = frequencies,
                            `Degree of\nLoglinear\nPresmoothing` = base::rep(MLab, each = nr))                                  # #   ...aes = degree of smoothing
    maxd  <- ptp::max0(base::abs(d$y))                                                                                          # # maximum delta value
    dlims <- base::c(-maxd, maxd)                                                                                               # # delta limits
    dbrks <- ptp::tbrks(-maxd, maxd)                                                                                            # # delta breaks
    p <- ggplot2::ggplot(d , ggplot2::aes(x = x, y = y, color    = `Degree of\nLoglinear\nPresmoothing`,                        # # init the plot, set color aesthetic
                                          linetype = `Degree of\nLoglinear\nPresmoothing`))                                     # #   ...and linetype aesthetic
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "black", linewidth = 0.2)                                              # # add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(linewidth = 0.4, na.rm = T)                                                                     # # add a line geometry
    p <- p + ggplot2::scale_x_continuous(name = xLab, breaks = xbrks, limits = xlims, expand = exX)                             # # set the x-axis scale
    p <- p + ggplot2::scale_y_continuous(name = yLab, breaks = dbrks, limits = dlims, expand = exY)                             # # set the y-axis scale
    p <- p + ggplot2::scale_color_manual(values = ptp::ptp_colors(nm - 1))                                                      # # set the color scale
    p <- p + ggplot2::scale_linetype_manual(values = ptp::ptp_linetypes(nm - 1))                                                # # set the linetype scale
    p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, x.lab = xLab, y.lab = yLab, border = border, cex = cex) # # polish the plot appearance
    p                                                                                                                           # # return it
  }                                                                                                                             # END FUNCTION

  eq_x <- function(form) {                                                                                                      # FUNCTION to equating plots
    title <- ptp::p0(form, "-Unequated and Equated Total Raw Scores")                                                           # # build plot title
    yLab  <- ptp::p0("equated "  , xLab)                                                                                        # # y-axis title
    xLab  <- ptp::p0("unequated ", xLab)                                                                                        # # x-axis title
    eVars <- ptp::p0("x", suffs)                                                                                                # # [x] variables
    d     <- ptp::fork(form == "Reference", x$lookup.R2N, x$lookup.N2R)                                                         # # data frame to use for building plot data
    nr    <- base::nrow(d)                                                                                                      # # number of data rows
    d     <- tibble::tibble(x = base::rep(d$x, times = nm), y = ptp::atoms(d[ , eVars]  ),                                      # # x = [x]s, y = frequencies,
                            `Degree of\nLoglinear\nPresmoothing` = base::rep(mLab, each = nr))                                  # #   ...aes = degree of smoothing
    p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y, color    = `Degree of\nLoglinear\nPresmoothing`,                         # # init the plot, set color aesthetic
                                         shape    = `Degree of\nLoglinear\nPresmoothing`,                                       # #   ...and shape aesthetic
                                         linetype = `Degree of\nLoglinear\nPresmoothing`))                                      # #   ...and linetype aesthetic
    p <- p + ggplot2::geom_abline(slope = 1, intercept = 0, color = "black", linewidth = 0.2)                                   # # add an identity reference line
    p <- p + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T)                                                          # # add a point geometry
    p <- p + ggplot2::geom_line(linewidth = 0.4, na.rm = T)                                                                     # # add a point geometry
    p <- p + ggplot2::scale_x_continuous(name = xLab, breaks = xbrks, limits = xlims, expand = exX)                             # # set the x-axis scale
    p <- p + ggplot2::scale_y_continuous(name = yLab, breaks = xbrks, limits = xlims, expand = exX)                             # # set the y-axis scale
    p <- p + ggplot2::scale_color_manual(values = base::c("black", ptp::ptp_colors(nm - 1)))                                    # # set the color scale
    p <- p + ggplot2::scale_linetype_manual(values = base::c(0, ptp::ptp_linetypes(nm - 1)))                                    # # set the linetype scale
    p <- p + ggplot2::scale_shape_manual(values = base::c(ptp::ptp_shapes(1), base::rep(NA, nm - 1)),                           # # set the shape scale
                                         guide  = ggplot2::guide_legend(override.aes = base::list(size = 1)))                   # #   ...and override the size in the legend
    p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, x.lab = xLab, y.lab = yLab, border = border, cex = cex) # # polish the plot appearance
    p                                                                                                                           # # return it
  }                                                                                                                             # END FUNCTION

  p <- base::list(`Reference-Form_Raw_Freqs`  = raw_ns("Reference"), `New-Form_Raw_Freqs`  = raw_ns("New"),                     # build a named list of plots
                  `Reference-Form_All_Freqs`  = all_ns("Reference"), `New-Form_All_Freqs`  = all_ns("New"),
                  `Reference-Form_PRs`        = all_ps("Reference"), `New-Form_PRs`        = all_ps("New"),
                  `Reference-Form_Delta(PRs)` = all_ds("Reference"), `New-Form_Delta(PRs)` = all_ds("New"),
                  `Reference-Form_Scores`     = eq_x(  "Reference"), `New-Form_Scores`     = eq_x(  "New"))
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)             # and process them
}
