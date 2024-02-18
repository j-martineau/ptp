#' @encoding UTF-8
#' @family plots
#' @family equating
#' @title Build and Save Plots of the Results of Linear Equating vs. Linear Regression with One Predictor
#' @description Simulates values to be equated and creates six plots all of the same size, all of which plot new-form value (\eqn{ \pi_{ n } }) on the \eqn{ x }-axis versus reference-form value (\eqn{ \pi_{ r } }) on the \eqn{ y }-axis. Values to be plotted are either total raw scores (\eqn{ x }), item difficulty parameter estimates (\eqn{ \hat{ b } }), or person trait estimates (\eqn{ \hat{ \theta } }). The plots also include lines of best fit for regression or equating to address all of the following:
#' \itemize{
#'   \item Linear regression of \eqn{ \pi_{ r } } on              \eqn{ \pi_{ n } }.
#'   \item Linear regression of \eqn{ \pi_{ n } } on              \eqn{ \pi_{ r } }.
#'   \item Linear regression of \eqn{ \pi_{ r } } on              \eqn{ \pi_{ n } } and vice versa.
#'   \item Equating          of \eqn{ \pi_{ n } } to the scale of \eqn{ \pi_{ r } }.
#'   \item Equating          of \eqn{ \pi_{ r } } to the scale of \eqn{ \pi_{ n } }.
#'   \item Equating          of \eqn{ \pi_{ n } } to the scale of \eqn{ \pi_{ r } } and vice versa.
#' }
#' In addition, calculates the following:
#' \itemize{
#'   \item \eqn{ \hat{ \pi }_{  r } } (\eqn{ \pi_{ r } } predicted from          \eqn{ \pi_{ n } }).
#'   \item \eqn{ \hat{ \pi }_{  n } } (\eqn{ \pi_{ n } } predicted from          \eqn{ \pi_{ r } }).
#'   \item \eqn{       \pi'_{   r } } (\eqn{ \pi_{ n } } equated to the scale of \eqn{ \pi_{ r } }).
#'   \item \eqn{       \pi'_{   n } } (\eqn{ \pi_{ r } } equated to the scale of \eqn{ \pi_{ n } }).
#' }
#' and plots the following:
#' \itemize{
#'   \item \eqn{       \pi_{    n } } on the \eqn{ x }-axis vs. \eqn{       \pi_{    r } } on the \eqn{ y }-axis.
#'   \item \eqn{ \hat{ \pi }_{  r } } on the \eqn{ x }-axis vs. \eqn{       \pi_{    r } } on the \eqn{ y }-axis.
#'   \item \eqn{       \pi'_{   r } } on the \eqn{ x }-axis vs. \eqn{       \pi_{    r } } on the \eqn{ y }-axis.
#'   \item \eqn{       \pi_{    n } } on the \eqn{ x }-axis vs. \eqn{ \hat{ \pi }_{  n } } on the \eqn{ y }-axis.
#'   \item \eqn{       \pi_{    n } } on the \eqn{ x }-axis vs. \eqn{       \pi'_{   n } } on the \eqn{ y }-axis.
#' }
#' @param n Integer scalar number of item parameters or person scores on which to conduct the regressions and equatings.
#' @param rho Numeric scalar correlation of reference-form and new-form values (\eqn{ \rho_{ \pi_{ n } \pi_{ r } } }).
#' @param ref,new Optional numeric vector of the same length containing reference-form and new-form values, respectively. The arguments `ni` and `rho` are ignored if these are supplied.
#' @param scale A character scalar indicating the scale values exist on. Must be one of `c('x', 'b', 'theta')` for CTT \eqn{x} (total raw score), 1-PL IRT \eqn{ \hat{ b } }, or 1-PL IRT \eqn{ \hat{ \theta } }, respectively.
#' @inheritParams polish_plot
#' @inheritParams sim_1pl
#' @return `NULL` (called for side effect of building and saving plots).
#' @export
plot_lin_reg_vs_lin_eq <- function(test = NULL, prefix = NULL, n = 50, rho = 0.85, h = 3.3, w = 4.31, dir = getwd(), sub.dir = "lin_reg_vs_lin_eq", dev = "png", dpi = 300, ref = NULL, new = NULL, scale = "b", .quiet = F) {
  prefix <- ptp::.prefix(prefix, "xpl", npar = 1)
  test <- ptp::.test(test, "xpl", npar = 1)

  # function to insert the scale in place of "%" and evaluate the result (as an expression)
  insert <- function(x) {base::eval(base::parse(text = base::gsub("%", scale, x, fixed = T)))}

  # axis titles
  at.ref.obs    <- insert("base::expression(italic(%[r]))")
  at.new.obs    <- insert("base::expression(italic(%[n]))")
  at.ref.hat    <- insert("base::expression(italic(hat(%)[r]))")
  at.new.hat    <- insert("base::expression(italic(hat(%)[n]))")
  at.ref.prime  <- insert("base::expression(italic(paste(%, \"'\")[n]))")
  at.new.prime  <- insert("base::expression(italic(paste(%, \"'\")[r]))")

  # plot titles
  pt.n2r.reg    <- insert("base::expression(Regression~of~italic(%[r])~on~italic(%[n]))")
  pt.r2n.reg    <- insert("base::expression(Regression~of~italic(%[n])~on~italic(%[r]))")
  pt.both.reg   <- insert("base::expression(Regression~of~italic(%[r])~and~italic(%[n])~and~vice~versa)")
  pt.n2r.eq     <- insert("base::expression(Equating~of~italic(%[n])~to~scale~of~italic(%[r]))")
  pt.r2n.eq     <- insert("base::expression(Equating~of~italic(%[r])~to~scale~of~italic(%[n]))")
  pt.both.eq    <- insert("base::expression(Equating~of~italic(%[r])~and~italic(%[n])~to~scale~of~each~other)")
  pt.n.v.r      <- insert("base::expression(italic(%[n])~vs~italic(%[r]))")
  pt.rhat.v.r   <- insert("base::expression(Predicted~italic(%[r])~vs~italic(%[r]))")
  pt.n.v.nhat   <- insert("base::expression(italic(%[n])~vs~Predicted~italic(%[n]))")
  pt.rprime.v.r <- insert("base::expression(Equated~italic(%[n])~vs~italic(%[r]))")
  pt.n.v.nprime <- insert("base::expression(italic(%[n])~vs~Equated~italic(%[r]))")

  # function to create directories for storing plots
  mk.dir <- function(x) {if (!base::dir.exists(x)) {base::dir.create(x)}}

  # locate and/or create directory and sub-directory for saving plots
  tmp <- mk.dir(dir)
  sep <- base::.Platform$file.sep
  dir <- ptp::p0(dir, sep, "lin_reg_vs_lin_eq")
  tmp <- mk.dir(dir)

  # if reference- and new-form values need to be generated...
  if (base::is.null(ref) & base::is.null(new)) {
    # ...simulate correlated b-values with mean vector and correlation matrix
    mu    <- base::c(-0.1, 0.1)
    Sigma <- base::matrix(base::c(1, rho, rho, 1), ncol = 2)
    x     <- MASS::mvrnorm(n = n, mu = mu, Sigma = Sigma)
    new   <- x[ , 1]
    ref   <- x[ , 2]
  } else {n <- base::length(ref)}

  # calculate descriptive stats and assign colors to new and reference form b-values
  mean.new <- base::mean(new)       ;  mean.ref <- base::mean(ref)
  sd.new   <- stats::sd(new)        ;  sd.ref   <- stats::sd(ref)
  col.new  <- ptp::ptp_colors(1)    ;  col.ref  <- ptp::ptp_colors(2)[2]
  r.obs    <- stats::cor(new, ref)

  # calculate conversion constants
  # A.reg = cor(xy) * sd(y) / sd(x)             ;  A.eq = sd(y) / sd(x)
  # B.reg = mean(y) - A.reg * mean(x)           ;  B.eq = mean(y) - A.eq * mean(x)
  A.n2r.reg <- r.obs * sd.ref / sd.new          ;  A.n2r.eq <- sd.ref / sd.new
  A.r2n.reg <- r.obs * sd.new / sd.ref          ;  A.r2n.eq <- sd.new / sd.ref
  B.n2r.reg <- mean.ref - A.n2r.reg * mean.new  ;  B.n2r.eq <- mean.ref - A.n2r.eq * mean.new
  B.r2n.reg <- mean.new - A.r2n.reg * mean.ref  ;  B.r2n.eq <- mean.new - A.r2n.eq * mean.ref
  constants <- tibble::tibble(constant   = base::c("A.n2r"   , "B.n2r"   , "A.r2n"   , "B.r2n"   ),
                              regression = base::c( A.n2r.reg,  B.n2r.reg,  A.r2n.reg,  B.r2n.reg),
                              equating   = base::c( A.n2r.eq ,  B.n2r.eq ,  A.r2n.eq ,  B.r2n.eq ))

  # create predicted and equated values based on conversion constants
  new.hat   <- A.r2n.reg * ref + B.r2n.reg  ;  ref.hat   <- A.n2r.reg * new + B.n2r.reg
  new.prime <- A.r2n.eq  * ref + B.r2n.eq   ;  ref.prime <- A.n2r.eq  * ref + B.n2r.eq

  # create a data frame with all variables created for plotting
  data <- tibble::tibble(new = new, ref = ref, new.hat = new.hat, ref.hat = ref.hat, new.prime = new.prime, ref.prime = ref.prime, col = "a")

  # calculate bounds on all values to be plotted create pins that go outside the bounds by 2.5% on the bottom and top ends
  lb.xy <- base::min(ptp::atoms(ref, new, new.hat, ref.hat, new.prime, ref.prime))
  ub.xy <- base::max(ptp::atoms(ref, new, new.hat, ref.hat, new.prime, ref.prime))
  pins  <- base::c(lb.xy - 0.025 * (ub.xy - lb.xy), ub.xy + 0.025 * (ub.xy - lb.xy))

  # create a tibble with those pins and append to the data frame to ensure x- and y-axis values have the same limits for all plots
  pins <- tibble::tibble(new = pins, ref = pins, new.hat = pins, ref.hat = pins, new.prime = pins, ref.prime = pins, col = "b")
  data <- base::rbind(data, pins)

  # colors for b-value points vs. nearly invisible for pins, for identity lines, and for new and reference-form conversion line
  shape    <- ptp::fork(n < 200, 1, ".")
  col.pts  <- ptp::fork(n < 200, "grey50", "#00000010")
  col.pts  <- base::c(col.pts, "#FFFFFF01")
  col.id   <- "grey50"
  col.both <- base::c(col.new  , col.ref  )

  # line as y outcome:     y  =  A * x + B
  # line as x outcome: A * x  =      y - B   >>   x = (y - B) / A   >>  x = (1 / A) * y - B / A
  # y-slope     = A   |   x-slope     =  1 / A
  # y.intercept = B   |   x-intercept = -B / A
  # convert y regression on x intercept and slope to x-intercept and x-slope
  #
  BB.r2n.reg  <- -B.r2n.reg / A.r2n.reg          ;  BB.r2n.eq  <- -B.r2n.eq / A.r2n.eq
  AA.r2n.reg  <-  1         / A.r2n.reg          ;  AA.r2n.eq  <-  1        / A.r2n.eq
  AA.both.reg <- base::c(A.n2r.reg, AA.r2n.reg)  ;  AA.both.eq <- base::c(A.n2r.eq, AA.r2n.eq)
  BB.both.reg <- base::c(B.n2r.reg, BB.r2n.reg)  ;  BB.both.eq <- base::c(B.n2r.eq, BB.r2n.eq)

  # linetypes and linewidths by reference line types
  type.ref  <- "dashed"                     ;  lwd.ref  <- 0.5
  type.new  <- "dotted"                     ;  lwd.new  <- 1.0
  type.both <- base::c(type.new, type.ref)  ;  lwd.both <- base::c(lwd.new, lwd.ref)
  type.id   <- "solid"                      ;  lwd.id   <- 0.2

  # function to format thematic elements to polish the plot appearance
  polish <- function(p) {
    if (!.quiet) {ptp::say(".")}
    p <- p + ggplot2::theme(                                                                                             # : : MODIFY the theme to
      plot.title.position = "plot",                                                                                      # : :    ...position the title to the left edge
      plot.background  = ggplot2::element_rect(color = "black" , fill = "grey95", linewidth = 1),                        # : :    ...format the plot background
      panel.background = ggplot2::element_rect(color = "black" , fill = "white" , linewidth = 1),                        # : :    ...format the panel background
      panel.border     = ggplot2::element_rect(color = "black" , fill =  NA     , linewidth = 1),                        # : :    ...suppress the panel border
      plot.title       = ggplot2::element_text(color = "black" , face = "bold"  , size = 12),                            # : :    ...format the plot title
      axis.title       = ggplot2::element_text(color = "black" , face = "bold"  , size = 11),                            # : :    ...format the axis titles
      plot.subtitle    = ggplot2::element_text(color = "grey25", face = "plain" , size = 10, family = "mono"),           # : :    ...format the plot subtitle
      plot.caption     = ggplot2::element_text(color = "grey40", face = "italic", size = 10),                            # : :    ...format the plot caption
      panel.grid.major = ggplot2::element_line(color = "grey80", linewidth = 0.1),                                       # : :    ...format the major panel grid lines
      panel.grid.minor = ggplot2::element_line(color = "grey90", linewidth = 0.1)                                        # : :    ...format the minor panel grid lines
    )                                                                                                                    # : : END MODIFY
    p
  }

  # top-left and bottom right corner label giving values of A and B (n to r) prediction and equating conversion constants        ;  horizontal justify  ;  vertical justify    ;  x location                           ;  y location
  lab.n2r.reg   <- ptp::spf("atop(paste(A[n %%->%% r], ' = %+0.3f'), paste(B[n %%->%% r], ' = %+0.3f'))", A.n2r.reg, B.n2r.reg)  ;  hj.n2r.reg  <- 0    ;  vj.n2r.reg  <- 1    ;  x.n2r.reg  <- lb.xy                  ;  y.n2r.reg  <- ub.xy
  lab.n2r.eq    <- ptp::spf("atop(paste(A[n %%->%% r], ' = %+0.3f'), paste(B[n %%->%% r], ' = %+0.3f'))", A.n2r.eq , B.n2r.eq )  ;  hj.n2r.eq   <- 0    ;  vj.n2r.eq   <- 1    ;  x.n2r.eq   <- lb.xy                  ;  y.n2r.eq   <- ub.xy
  lab.r2n.reg   <- ptp::spf("atop(paste(A[r %%->%% n], ' = %+0.3f'), paste(B[r %%->%% n], ' = %+0.3f'))", A.r2n.reg, B.r2n.reg)  ;  hj.r2n.reg  <- 1    ;  vj.r2n.reg  <- 0    ;  x.r2n.reg  <- ub.xy                  ;  y.r2n.reg  <- lb.xy
  lab.r2n.eq    <- ptp::spf("atop(paste(A[r %%->%% n], ' = %+0.3f'), paste(B[r %%->%% n], ' = %+0.3f'))", A.r2n.eq , B.r2n.eq )  ;  hj.r2n.eq   <- 1    ;  vj.r2n.eq   <- 0    ;  x.r2n.eq   <- ub.xy                  ;  y.r2n.eq   <- lb.xy
  lab.both.reg  <- base::c(lab.n2r.reg, lab.r2n.reg)                                                                             ;  hj.both.reg <- 0:1  ;  vj.both.reg <- 1:0  ;  x.both.reg <- base::c(lb.xy, ub.xy)  ;  y.both.reg <- base::c(ub.xy, lb.xy)
  lab.both.eq   <- base::c(lab.n2r.eq , lab.r2n.eq )                                                                             ;  hj.both.eq  <- 0:1  ;  vj.both.eq  <- 1:0  ;  x.both.eq  <- base::c(lb.xy, ub.xy)  ;  y.both.eq  <- base::c(ub.xy, lb.xy)

  # plot reg lines polish: ggplot initialization                                                              + add points                                                    + set color for b-values vs. pin points         + set the x-axis scale........title..............without expansion beyond pins      + set the y-axis scale........title..............without expansion beyond pins      + add the regression line(s)                                                                                                       + add a plot title              + add labels in corner(s) for conversion constants
  if (!.quiet) {ptp::say("Build equating vs. simple linear regression plots")}
  plot.n2r.reg  <- polish(ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new, y = ref, color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope =  A.n2r.reg , intercept =  B.n2r.reg , color = col.new , linewidth = lwd.new , linetype = type.new ) + ggplot2::labs(title = pt.n2r.reg , caption = test) + ggplot2::annotate("text", x = x.n2r.reg , y = y.n2r.reg , label = lab.n2r.reg , hjust = hj.n2r.reg , vjust = vj.n2r.reg , family = "mono", parse = T))
  plot.r2n.reg  <- polish(ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new, y = ref, color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.r2n.reg , intercept = BB.r2n.reg , color = col.ref , linewidth = lwd.ref , linetype = type.ref ) + ggplot2::labs(title = pt.r2n.reg , caption = test) + ggplot2::annotate("text", x = x.r2n.reg , y = y.r2n.reg , label = lab.r2n.reg , hjust = hj.r2n.reg , vjust = vj.r2n.reg , family = "mono", parse = T))
  plot.both.reg <- polish(ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new, y = ref, color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.both.reg, intercept = BB.both.reg, color = col.both, linewidth = lwd.both, linetype = type.both) + ggplot2::labs(title = pt.both.reg, caption = test) + ggplot2::annotate("text", x = x.both.reg, y = y.both.reg, label = lab.both.reg, hjust = hj.both.reg, vjust = vj.both.reg, family = "mono", parse = T))

  # plot eq lines  polish: ggplot initialization                                                              + add points                                                    + set color for b-values vs. pin points         + set the x-axis scale........title...............without expansion beyond pins     + set the y-axis scale........title..............without expansion beyond pins      + add the equating line(s)                                                                                                       + add a plot title             + add labels in corner(s) for conversion constants
  plot.n2r.eq   <- polish(ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new, y = ref, color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope =  A.n2r.eq , intercept =  B.n2r.eq , color = col.new , linewidth = lwd.new , linetype = type.new ) + ggplot2::labs(title = pt.n2r.eq , caption = test) + ggplot2::annotate("text", x = x.n2r.eq , y = y.n2r.eq , label = lab.n2r.eq , hjust = hj.n2r.eq , vjust = vj.n2r.eq , family = "mono", parse = T))
  plot.r2n.eq   <- polish(ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new, y = ref, color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.r2n.eq , intercept = BB.r2n.eq , color = col.ref , linewidth = lwd.ref , linetype = type.ref ) + ggplot2::labs(title = pt.r2n.eq , caption = test) + ggplot2::annotate("text", x = x.r2n.eq , y = y.r2n.eq , label = lab.r2n.eq , hjust = hj.r2n.eq , vjust = vj.r2n.eq , family = "mono", parse = T))
  plot.both.eq  <- polish(ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new, y = ref, color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs, expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.both.eq, intercept = BB.both.eq, color = col.both, linewidth = lwd.both, linetype = type.both) + ggplot2::labs(title = pt.both.eq, caption = test) + ggplot2::annotate("text", x = x.both.eq, y = y.both.eq, label = lab.both.eq, hjust = hj.both.eq, vjust = vj.both.eq, family = "mono", parse = T))

  # scatterplot    polish: ggplot initialization                                                                          + add points                                                    + set color for b-values vs. pin points         + set the x-axis scale........title................without expansion beyond pins      + set the y-axis scale........title................without expansion beyond pins      + add the identity line                                                                                        + add a plot title
  plot.new.ref  <- polish(ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1, intercept = 0, color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = pt.n.v.r     , caption = test))
  plot.rhat.ref <- polish(ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = ref.hat  , y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.ref.hat  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1, intercept = 0, color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = pt.rhat.v.r  , caption = test))
  plot.new.nhat <- polish(ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = new.hat  , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.new.hat  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1, intercept = 0, color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = pt.n.v.nhat  , caption = test))
  plot.rprm.ref <- polish(ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = ref.prime, y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.ref.prime, expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1, intercept = 0, color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = pt.rprime.v.r, caption = test))
  plot.new.nprm <- polish(ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = new.prime, color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.new.prime, expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1, intercept = 0, color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = pt.n.v.nprime, caption = test))

  # store all plots in a list with descriptive names
  p <- base::list(
    `predict b.new to b.ref.hat`    = plot.n2r.reg , `predict b.ref to b.new.hat`    = plot.r2n.reg , `predict both`                = plot.both.reg,
    `equate b.new to b.ref.prime`   = plot.n2r.eq  , `equate b.ref to b.new.prime`   = plot.r2n.eq  , `equate both`                 = plot.both.eq ,
    `scatter b.new vs. b.ref`       = plot.new.ref , `scatter b.ref.hat vs. b.ref`   = plot.rhat.ref, `scatter b.new vs. b.new.hat` = plot.new.nhat,
    `scatter b.ref.prime vs. b.ref` = plot.rprm.ref, `scatter b.new vs. b.new.prime` = plot.new.nprm
  )

  # render and save requested plots
  ptp::process_plots(p, save = T, print = F, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, sdev = dev, dpi = dpi, .quiet = .quiet)
  base::list(data = data, constants = constants)
}

#' @describeIn plot_lin_reg_vs_lin_eq Plots linear regression vs. linear equating using estimated1-PL IRT \eqn{ b }-parameters.
#' @export
plot_lin_reg_vs_lin_eq_bs <- function(test = NULL, prefix = NULL, ni = 50, rb = 0.85, mb = c(-0.1, 0.1), sb = c(0.7, 0.7), gb = c(0, 0), h = 3.3, w = 4.31, dir = getwd(), sub.dir = "lin_reg_vs_lin_eq", dev = "png", dpi = 300, scale = "b", .quiet = F) {
  prefix <- ptp::.prefix(prefix, "xpl", npar = 1)
  test <- ptp::.test(test, "xpl", npar = 1)
  bs <- ptp::sim_bs(ni = ni, rb = rb, mb = mb, sb = sb, gb = gb, .quiet = .quiet)
  ptp::plot_lin_reg_vs_lin_eq(test = test, prefix = prefix, n = NULL, rho = NULL, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, ref = bs$b1, new = bs$b2, scale = "x", .quiet = .quiet)
}

#' @describeIn plot_lin_reg_vs_lin_eq Plots linear regression vs. linear equating using total raw scores (\eqn{ x }) from data simulated from a 1PL IRT model.
#' @export
plot_lin_reg_vs_lin_eq_xs <- function(test = NULL, prefix = NULL, ni = 50, np = 10000, rt = 0.85, mt = c(-0.1, 0.1), st = c(1, 1), gt = c(0, 0), mb = 0, sb = 0.7, gb = 0, D = 1.702, h = 3.3, w = 4.31, dir = getwd(), sub.dir = "lin_reg_vs_lin_eq", dev = "png", dpi = 300, scale = "b", .quiet = F) {
  prefix <- ptp::.prefix(prefix, "xpl", npar = 1)
  test <- ptp::.test(test, "xpl", npar = 1)
  b  <- ptp::sim_b(ni = ni, mb = mb, sb = sb, gb = gb, .quiet = .quiet)$b                                                # simulate b-params
  ts <- ptp::sim_ts(np = np, rt = 0.85, mt = mt, st = st, gt = gt, .quiet = .quiet)                                      # simulate two vectors of theta params
  x1 <- base::rowSums(ptp::sim_X("1PL", ts$t1, b, D = D))                                                                # simulate item score matrix 1 and reduce to total raw scores
  x2 <- base::rowSums(ptp::sim_X("1PL", ts$t2, b, D = D))                                                                #                         ...2...
  ptp::release(b, ts)                                                                                                    # release memory
  ptp::plot_lin_reg_vs_lin_eq(test = test, prefix = prefix, n = NULL, rho = NULL, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, ref = x1, new = x2, scale = "x", .quiet = .quiet)
}

#' @describeIn plot_lin_reg_vs_lin_eq Plots linear regression vs. linear equating using estimated 1PL IRT \eqn{ \theta }-parameters.
#' @export
plot_lin_reg_vs_lin_eq_ts <- function(test = NULL, prefix = NULL, ni = 50, np = 10000, rt = 0.85, mt = c(-0.1, 0.1), st = c(1, 1), gt = c(0, 0), h = 3.3, w = 4.31, dir = getwd(), sub.dir = "lin_reg_vs_lin_eq", dev = "png", dpi = 300, scale = "b", .quiet = F) {
  prefix <- ptp::.prefix(prefix, "xpl", npar = 1)
  test <- ptp::.test(test, "xpl", npar = 1)
  ts <- ptp::sim_ts(np = np, rt = rt, mt = mt, st = st, gt = gt, .quiet = .quiet)                                        # simulate theta-params
  ptp::plot_lin_reg_vs_lin_eq(test = test, prefix = prefix, n = NULL, rho = NULL, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, ref = ts$t1, new = ts$t2, scale = "theta", .quiet = .quiet)
  ptp::release(ts)
}

