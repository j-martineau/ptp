#' @encoding UTF-8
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
#' @param ref,new Optional numeric vector of the same length containing reference-form and new-form values, respectively.
#' @param scale A character scalar indicating the scale values exist on. Must be one of `c('x', 'b', 'theta')` for CTT \eqn{x} (total raw score), 1-PL IRT \eqn{ \hat{ b } }, or 1-PL IRT \eqn{ \hat{ \theta } }, respectively.
#' @inheritParams plotting_args
#' @inheritParams sim_1pl
#' @return `NULL` (called for side effect of building and saving plots).
#' @export
plot_regression_vs_equating <- function(ref, new, scale, quiet = F, dir = getwd(), sub.dir = "Regression_vs_Equating", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  n <- ptp::N(ref)

  # function to insert the scale in place of "%" and evaluate the result (as an expression)
  insert <- function(x) {base::eval(base::parse(text = base::gsub("%", ptp::fork(scale == "t", "\theta", scale), x, fixed = T)))}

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

  # calculate descriptive stats and assign colors to new and reference form b-values
  mean.new <- base::mean(new)
  mean.ref <- base::mean(ref)
  sd.new   <- stats::sd(new)
  sd.ref   <- stats::sd(ref)
  col.new  <- ptp::ptp_colors(1)
  col.ref  <- ptp::ptp_colors(2)[2]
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

  # linetypes and line widths by reference line types
  type.ref  <- "dashed"                          ;  lwd.ref  <- 0.5
  type.new  <- "dotted"                          ;  lwd.new  <- 1.0
  type.both <- base::c(type.new, type.ref)       ;  lwd.both <- base::c(lwd.new, lwd.ref)
  type.id   <- "solid"                           ;  lwd.id   <- 0.2

  # top-left and bottom right corner label giving values of A and B (n to r) prediction and equating conversion constants        ;  horizontal justify  ;  vertical justify    ;  x location                           ;  y location
  lab.n2r.reg   <- ptp::spf("atop(paste(A[n %%->%% r], ' = %+0.3f'), paste(B[n %%->%% r], ' = %+0.3f'))", A.n2r.reg, B.n2r.reg)  ;  hj.n2r.reg  <- 0    ;  vj.n2r.reg  <- 1    ;  x.n2r.reg  <- lb.xy                  ;  y.n2r.reg  <- ub.xy
  lab.n2r.eq    <- ptp::spf("atop(paste(A[n %%->%% r], ' = %+0.3f'), paste(B[n %%->%% r], ' = %+0.3f'))", A.n2r.eq , B.n2r.eq )  ;  hj.n2r.eq   <- 0    ;  vj.n2r.eq   <- 1    ;  x.n2r.eq   <- lb.xy                  ;  y.n2r.eq   <- ub.xy
  lab.r2n.reg   <- ptp::spf("atop(paste(A[r %%->%% n], ' = %+0.3f'), paste(B[r %%->%% n], ' = %+0.3f'))", A.r2n.reg, B.r2n.reg)  ;  hj.r2n.reg  <- 1    ;  vj.r2n.reg  <- 0    ;  x.r2n.reg  <- ub.xy                  ;  y.r2n.reg  <- lb.xy
  lab.r2n.eq    <- ptp::spf("atop(paste(A[r %%->%% n], ' = %+0.3f'), paste(B[r %%->%% n], ' = %+0.3f'))", A.r2n.eq , B.r2n.eq )  ;  hj.r2n.eq   <- 1    ;  vj.r2n.eq   <- 0    ;  x.r2n.eq   <- ub.xy                  ;  y.r2n.eq   <- lb.xy
  lab.both.reg  <- base::c(lab.n2r.reg, lab.r2n.reg)                                                                             ;  hj.both.reg <- 0:1  ;  vj.both.reg <- 1:0  ;  x.both.reg <- base::c(lb.xy, ub.xy)  ;  y.both.reg <- base::c(ub.xy, lb.xy)
  lab.both.eq   <- base::c(lab.n2r.eq , lab.r2n.eq )                                                                             ;  hj.both.eq  <- 0:1  ;  vj.both.eq  <- 1:0  ;  x.both.eq  <- base::c(lb.xy, ub.xy)  ;  y.both.eq  <- base::c(ub.xy, lb.xy)

  if (!quiet) {ptp::say("Build equating vs. simple linear regression plots")}

  # plot regression/equating lines polish: ggplot initialization                                                   + add points                                                    + set color for b-values vs. pin points         + set the x-axis scale........title................without expansion beyond pins      + set the y-axis scale........title................without expansion beyond pins      + add the regression line(s) or identity line                                                                                      + add a plot title                                         + add labels in corner(s) for conversion constants
  plot.n2r.reg  <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope =  A.n2r.reg , intercept =  B.n2r.reg , color = col.new , linewidth = lwd.new , linetype = type.new ) + ggplot2::labs(title = base::parse(text = pt.n2r.reg   )) + ggplot2::annotate("text", x = x.n2r.reg , y = y.n2r.reg , label = lab.n2r.reg , hjust = hj.n2r.reg , vjust = vj.n2r.reg , family = "mono", parse = T)
  plot.r2n.reg  <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.r2n.reg , intercept = BB.r2n.reg , color = col.ref , linewidth = lwd.ref , linetype = type.ref ) + ggplot2::labs(title = base::parse(text = pt.r2n.reg   )) + ggplot2::annotate("text", x = x.r2n.reg , y = y.r2n.reg , label = lab.r2n.reg , hjust = hj.r2n.reg , vjust = vj.r2n.reg , family = "mono", parse = T)
  plot.both.reg <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.both.reg, intercept = BB.both.reg, color = col.both, linewidth = lwd.both, linetype = type.both) + ggplot2::labs(title = base::parse(text = pt.both.reg  )) + ggplot2::annotate("text", x = x.both.reg, y = y.both.reg, label = lab.both.reg, hjust = hj.both.reg, vjust = vj.both.reg, family = "mono", parse = T)
  plot.n2r.eq   <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope =  A.n2r.eq  , intercept =  B.n2r.eq  , color = col.new , linewidth = lwd.new , linetype = type.new ) + ggplot2::labs(title = base::parse(text = pt.n2r.eq    )) + ggplot2::annotate("text", x = x.n2r.eq  , y = y.n2r.eq  , label = lab.n2r.eq  , hjust = hj.n2r.eq  , vjust = vj.n2r.eq  , family = "mono", parse = T)
  plot.r2n.eq   <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.r2n.eq  , intercept = BB.r2n.eq  , color = col.ref , linewidth = lwd.ref , linetype = type.ref ) + ggplot2::labs(title = base::parse(text = pt.r2n.eq    )) + ggplot2::annotate("text", x = x.r2n.eq  , y = y.r2n.eq  , label = lab.r2n.eq  , hjust = hj.r2n.eq  , vjust = vj.r2n.eq  , family = "mono", parse = T)
  plot.both.eq  <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.both.eq , intercept = BB.both.eq , color = col.both, linewidth = lwd.both, linetype = type.both) + ggplot2::labs(title = base::parse(text = pt.both.eq   )) + ggplot2::annotate("text", x = x.both.eq , y = y.both.eq , label = lab.both.eq , hjust = hj.both.eq , vjust = vj.both.eq , family = "mono", parse = T)
  plot.new.ref  <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1          , intercept = 0          , color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = base::parse(text = pt.n.v.r     ))
  plot.rhat.ref <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = ref.hat  , y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.ref.hat  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1          , intercept = 0          , color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = base::parse(text = pt.rhat.v.r  ))
  plot.new.nhat <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = new.hat  , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.new.hat  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1          , intercept = 0          , color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = base::parse(text = pt.n.v.nhat  ))
  plot.rprm.ref <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = ref.prime, y = ref      , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.ref.prime, expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1          , intercept = 0          , color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = base::parse(text = pt.rprime.v.r))
  plot.new.nprm <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new      , y = new.prime, color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs  , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.new.prime, expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1          , intercept = 0,           color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = base::parse(text = pt.n.v.nprime))

  # polish th plots, suppressing any new title, sub.title, and axis titles since they have already been applied
  plot.n2r.reg  <- ptp::polish_plot(plot.n2r.reg , quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.r2n.reg  <- ptp::polish_plot(plot.r2n.reg , quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.both.reg <- ptp::polish_plot(plot.both.reg, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.n2r.eq   <- ptp::polish_plot(plot.n2r.eq  , quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.r2n.eq   <- ptp::polish_plot(plot.r2n.eq  , quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.both.eq  <- ptp::polish_plot(plot.both.eq , quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.new.ref  <- ptp::polish_plot(plot.new.ref , quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.rhat.ref <- ptp::polish_plot(plot.rhat.ref, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.new.nhat <- ptp::polish_plot(plot.new.nhat, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.rprm.ref <- ptp::polish_plot(plot.rprm.ref, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.new.nprm <- ptp::polish_plot(plot.new.nprm, quiet = quiet, border = border, cex = cex, no.labs = T)

  # store all plots in a list with descriptive names
  p <- base::list(
    `Predict(b.new, b.ref.hat)`   = plot.n2r.reg , `Predict(b.ref, b.new.hat)`   = plot.r2n.reg , `Predict(both)`             = plot.both.reg,
    `Equate(b.new, b.ref.prime)`  = plot.n2r.eq  , `Equate(b.ref, b.new.prime)`  = plot.r2n.eq  , `Equate)both)`              = plot.both.eq ,
    `Scatter(b.new, b.ref)`       = plot.new.ref , `Scatter(b.ref.hat, b.ref)`   = plot.rhat.ref, `Scatter(b.new, b.new.hat)` = plot.new.nhat,
    `Scatter(b.ref.prime, b.ref)` = plot.rprm.ref, `Scatter(b.new, b.new.prime)` = plot.new.nprm
  )

  # render and save requested plots
  ptp::process_plots(p, dir = dir, sub.dir = sub.dir, h = h, w = h, dev = dev, dpi = dpi)
  base::list(data = data, constants = constants)
}

#' @describeIn plot_regression_vs_equating Plots linear regression vs. linear equating using estimated1-PL IRT \eqn{ b }-parameters.
#' @export
plot_regression_vs_equating_b <- function(ni = 50, rb = 0.85, mb = c(-0.1, 0.1), sb = c(0.7, 0.7), gb = c(0, 0), quiet = F, dir = getwd(), sub.dir = "Regression_vs_Equating_b", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  bs <- ptp::sim_bs(ni = ni, rb = rb, mb = mb, sb = sb, gb = gb, quiet = quiet)
  ptp::plot_regression_vs_equating(bs$b1, bs$b2, "b", quiet = quiet, dir = dir, sub.dir = sub.dir, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
}

#' @describeIn plot_regression_vs_equating Plots linear regression vs. linear equating using total raw scores (\eqn{ x }) from data simulated from a 1PL IRT model.
#' @export
plot_regression_vs_equating_x <- function(ni = 50, np = 10000, rt = 0.85, mt = c(-0.1, 0.1), st = c(1, 1), gt = c(0, 0), mb = 0, sb = 0.7, gb = 0, D = 1.702, quiet = F, dir = getwd(), sub.dir = "Regression_vs_Equating_x", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  b  <- ptp::sim_b(ni = ni, mb = mb, sb = sb, gb = gb, quiet = quiet)$b                                                  # simulate b-params
  ts <- ptp::sim_ts(np = np, rt = 0.85, mt = mt, st = st, gt = gt, quiet = quiet)                                        # simulate two vectors of theta params
  x1 <- base::rowSums(ptp::sim_X(ts$t1, b, D = D))                                                                       # simulate item score matrix 1 and reduce to total raw scores
  x2 <- base::rowSums(ptp::sim_X(ts$t2, b, D = D))                                                                       #                         ...2...
  ptp::release(b, ts)                                                                                                    # release memory
  ptp::plot_regression_vs_equating(x1, x2, "x", quiet = quiet, dir = dir, sub.dir = sub.dir, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
}

#' @describeIn plot_regression_vs_equating Plots linear regression vs. linear equating using estimated 1PL IRT \eqn{ \theta }-parameters.
#' @export
plot_regression_vs_equating_t <- function(test, abb, ni = 50, np = 10000, rt = 0.85, mt = c(-0.1, 0.1), st = c(1, 1), gt = c(0, 0), quiet = F, dir = getwd(), sub.dir = "Regression_vs_Equating_theta", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  ts <- ptp::sim_ts(np = np, rt = rt, mt = mt, st = st, gt = gt, quiet = quiet)
  ptp::plot_regression_vs_equating(ts$t1, ts$t2, "t", quiet = quiet, dir = dir, sub.dir = sub.dir, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::release(ts)
}

