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
#' @param x A list produced by a call to a \code{\link{sim_regression_vs_equating}} function.
#' @inheritParams plotting_args
#' @inheritParams sim_1pl
#' @return `NULL` (called for side effect of building and saving plots).
#' @export
plot_lin_reg_vs_lin_equate <- function(test, abb, x, quiet = F, dir = getwd(), sub.dir = "lin_reg_vs_lin_equate", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  n     <- ptp::N(x$values$ref)
  scale <- x$scale

  # function to insert the scale in place of "%" and evaluate the result (as an expression)
  insert <- function(x) {base::eval(base::parse(text = base::gsub("%", ptp::fork(scale == "t", "\theta", scale), x, fixed = T)))}

  # axis titles
  at.ref.obs   <- insert("base::expression(italic(%[ref]))")
  at.new.obs   <- insert("base::expression(italic(%[new]))")
  at.ref.hat   <- insert("base::expression(italic(hat(%)[ref]))")
  at.new.hat   <- insert("base::expression(italic(hat(%)[new]))")
  at.ref.star  <- insert("base::expression(italic(paste(%, \"'\")[new]))")
  at.new.star  <- insert("base::expression(italic(paste(%, \"'\")[ref]))")

  # plot titles
  pt.n2r.reg   <- insert("base::expression(Regression~of~italic(%[ref])~on~italic(%[new]))")
  pt.r2n.reg   <- insert("base::expression(Regression~of~italic(%[new])~on~italic(%[ref]))")
  pt.both.reg  <- insert("base::expression(Regression~of~italic(%[ref])~and~italic(%[new])~and~vice~versa)")
  pt.n2r.eq    <- insert("base::expression(Equating~of~italic(%[new])~to~scale~of~italic(%[ref]))")
  pt.r2n.eq    <- insert("base::expression(Equating~of~italic(%[ref])~to~scale~of~italic(%[new]))")
  pt.both.eq   <- insert("base::expression(Equating~of~italic(%[ref])~and~italic(%[new])~to~scale~of~each~other)")
  pt.n.v.r     <- insert("base::expression(italic(%[new])~vs~italic(%[ref]))")
  pt.rhat.v.r  <- insert("base::expression(Predicted~italic(%[ref])~vs~italic(%[ref]))")
  pt.n.v.nhat  <- insert("base::expression(italic(%[new])~vs~Predicted~italic(%[new]))")
  pt.rstar.v.r <- insert("base::expression(Equated~italic(%[new])~vs~italic(%[ref]))")
  pt.n.v.nstar <- insert("base::expression(italic(%[new])~vs~Equated~italic(%[ref]))")

  data      <- x$values
  new       <- data$new
  ref       <- data$ref
  new.hat   <- data$new.hat
  ref.hat   <- data$ref.hat
  new.star  <- data$new.star
  ref.star  <- data$ref.star
  constants <- x$constants

  # create a data frame with all variables created for plotting
  col  <- tibble::tibble(col = base::rep.int("a", base::nrow(data)))
  data <- base::cbind(data, col)

  # calculate bounds on all values to be plotted create pins that go outside the bounds by 2.5% on the bottom and top ends
  lb.xy <- base::min(ptp::atoms(ref, new, new.hat, ref.hat, new.star, ref.star))
  ub.xy <- base::max(ptp::atoms(ref, new, new.hat, ref.hat, new.star, ref.star))
  pins  <- base::c(lb.xy - 0.025 * (ub.xy - lb.xy), ub.xy + 0.025 * (ub.xy - lb.xy))

  # create a tibble with those pins and append to the data frame to ensure x- and y-axis values have the same limits for all plots
  pins <- tibble::tibble(new = pins, ref = pins, new.hat = pins, ref.hat = pins, new.star = pins, ref.star = pins, col = "b")
  data <- base::rbind(data, pins)

  # colors for b-value points vs. nearly invisible for pins, for identity lines, and for new and reference-form conversion line
  col.new  <- ptp::ptp_colors(1)
  col.ref  <- ptp::ptp_colors(2)[2]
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
  A.r2n.reg <- constants$A.r2n.reg  ;  A.r2n.eq <- constants$A.r2n.eq
  A.n2r.reg <- constants$A.n2r.reg  ;  A.n2r.eq <- constants$A.n2r.eq
  B.r2n.reg <- constants$B.r2n.reg  ;  B.r2n.eq <- constants$B.r2n.eq
  B.n2r.reg <- constants$B.n2r.reg  ;  B.n2r.eq <- constants$B.n2r.eq

  BB.r2n.reg  <- -B.r2n.reg / A.r2n.reg          ;  BB.r2n.eq  <- -B.r2n.eq / A.r2n.eq
  AA.r2n.reg  <-  1         / A.r2n.reg          ;  AA.r2n.eq  <-  1        / A.r2n.eq
  AA.both.reg <- base::c(A.n2r.reg, AA.r2n.reg)  ;  AA.both.eq <- base::c(A.n2r.eq, AA.r2n.eq)
  BB.both.reg <- base::c(B.n2r.reg, BB.r2n.reg)  ;  BB.both.eq <- base::c(B.n2r.eq, BB.r2n.eq)

  # linetypes and line widths by reference line types
  type.ref  <- "dashed"                          ;  lwd.ref  <- 0.5
  type.new  <- "dotted"                          ;  lwd.new  <- 1.0
  type.both <- base::c(type.new, type.ref)       ;  lwd.both <- base::c(lwd.new, lwd.ref)
  type.id   <- "solid"                           ;  lwd.id   <- 0.2

  # top-left and bottom right corner label giving values of A and B (n to r) prediction and equating conversion constants                ;  horizontal justify  ;  vertical justify    ;  x location                           ;  y location
  lab.n2r.reg   <- ptp::spf("atop(paste(A[new %%->%% ref], ' = %+0.3f'), paste(B[new %%->%% ref], ' = %+0.3f'))", A.n2r.reg, B.n2r.reg)  ;  hj.n2r.reg  <- 0    ;  vj.n2r.reg  <- 1    ;  x.n2r.reg  <- lb.xy                  ;  y.n2r.reg  <- ub.xy
  lab.n2r.eq    <- ptp::spf("atop(paste(A[new %%->%% ref], ' = %+0.3f'), paste(B[new %%->%% ref], ' = %+0.3f'))", A.n2r.eq , B.n2r.eq )  ;  hj.n2r.eq   <- 0    ;  vj.n2r.eq   <- 1    ;  x.n2r.eq   <- lb.xy                  ;  y.n2r.eq   <- ub.xy
  lab.r2n.reg   <- ptp::spf("atop(paste(A[ref %%->%% new], ' = %+0.3f'), paste(B[ref %%->%% new], ' = %+0.3f'))", A.r2n.reg, B.r2n.reg)  ;  hj.r2n.reg  <- 1    ;  vj.r2n.reg  <- 0    ;  x.r2n.reg  <- ub.xy                  ;  y.r2n.reg  <- lb.xy
  lab.r2n.eq    <- ptp::spf("atop(paste(A[ref %%->%% new], ' = %+0.3f'), paste(B[ref %%->%% new], ' = %+0.3f'))", A.r2n.eq , B.r2n.eq )  ;  hj.r2n.eq   <- 1    ;  vj.r2n.eq   <- 0    ;  x.r2n.eq   <- ub.xy                  ;  y.r2n.eq   <- lb.xy
  lab.both.reg  <- base::c(lab.n2r.reg, lab.r2n.reg)                                                                                     ;  hj.both.reg <- 0:1  ;  vj.both.reg <- 1:0  ;  x.both.reg <- base::c(lb.xy, ub.xy)  ;  y.both.reg <- base::c(ub.xy, lb.xy)
  lab.both.eq   <- base::c(lab.n2r.eq , lab.r2n.eq )                                                                                     ;  hj.both.eq  <- 0:1  ;  vj.both.eq  <- 1:0  ;  x.both.eq  <- base::c(lb.xy, ub.xy)  ;  y.both.eq  <- base::c(ub.xy, lb.xy)

  if (!quiet) {ptp::say("Build equating vs. simple linear regression plots")}

  # plot regression/equating lines polish: ggplot initialization                                                 + add points                                                    + set color for b-values vs. pin points         + set the x-axis scale........title................without expansion beyond pins     + set the y-axis scale........title................without expansion beyond pins     + add the regression line(s) or identity line                                                                                      + add a plot title                                         + add labels in corner(s) for conversion constants
  plot.n2r.reg  <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new     , y = ref     , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope =  A.n2r.reg , intercept =  B.n2r.reg , color = col.new , linewidth = lwd.new , linetype = type.new ) + ggplot2::labs(title = base::parse(text = pt.n2r.reg   )) + ggplot2::annotate("text", x = x.n2r.reg , y = y.n2r.reg , label = lab.n2r.reg , hjust = hj.n2r.reg , vjust = vj.n2r.reg , family = "mono", parse = T)
  plot.r2n.reg  <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new     , y = ref     , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.r2n.reg , intercept = BB.r2n.reg , color = col.ref , linewidth = lwd.ref , linetype = type.ref ) + ggplot2::labs(title = base::parse(text = pt.r2n.reg   )) + ggplot2::annotate("text", x = x.r2n.reg , y = y.r2n.reg , label = lab.r2n.reg , hjust = hj.r2n.reg , vjust = vj.r2n.reg , family = "mono", parse = T)
  plot.both.reg <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new     , y = ref     , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.both.reg, intercept = BB.both.reg, color = col.both, linewidth = lwd.both, linetype = type.both) + ggplot2::labs(title = base::parse(text = pt.both.reg  )) + ggplot2::annotate("text", x = x.both.reg, y = y.both.reg, label = lab.both.reg, hjust = hj.both.reg, vjust = vj.both.reg, family = "mono", parse = T)
  plot.n2r.eq   <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new     , y = ref     , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope =  A.n2r.eq  , intercept =  B.n2r.eq  , color = col.new , linewidth = lwd.new , linetype = type.new ) + ggplot2::labs(title = base::parse(text = pt.n2r.eq    )) + ggplot2::annotate("text", x = x.n2r.eq  , y = y.n2r.eq  , label = lab.n2r.eq  , hjust = hj.n2r.eq  , vjust = vj.n2r.eq  , family = "mono", parse = T)
  plot.r2n.eq   <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new     , y = ref     , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.r2n.eq  , intercept = BB.r2n.eq  , color = col.ref , linewidth = lwd.ref , linetype = type.ref ) + ggplot2::labs(title = base::parse(text = pt.r2n.eq    )) + ggplot2::annotate("text", x = x.r2n.eq  , y = y.r2n.eq  , label = lab.r2n.eq  , hjust = hj.r2n.eq  , vjust = vj.r2n.eq  , family = "mono", parse = T)
  plot.both.eq  <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new     , y = ref     , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = AA.both.eq , intercept = BB.both.eq , color = col.both, linewidth = lwd.both, linetype = type.both) + ggplot2::labs(title = base::parse(text = pt.both.eq   )) + ggplot2::annotate("text", x = x.both.eq , y = y.both.eq , label = lab.both.eq , hjust = hj.both.eq , vjust = vj.both.eq , family = "mono", parse = T)
  plot.new.ref  <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new     , y = ref     , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1          , intercept = 0          , color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = base::parse(text = pt.n.v.r     ))
  plot.rhat.ref <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = ref.hat , y = ref     , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.ref.hat , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1          , intercept = 0          , color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = base::parse(text = pt.rhat.v.r  ))
  plot.new.nhat <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new     , y = new.hat , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.new.hat , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1          , intercept = 0          , color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = base::parse(text = pt.n.v.nhat  ))
  plot.rstr.ref <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = ref.star, y = ref     , color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.ref.star, expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.ref.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1          , intercept = 0          , color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = base::parse(text = pt.rstar.v.r))
  plot.new.nstr <- ggplot2::ggplot(data = data, mapping = ggplot2::aes(x = new     , y = new.star, color = col)) + ggplot2::geom_point(shape = shape, size = 1, show.legend = F) + ggplot2::scale_color_manual(values = col.pts) + ggplot2::scale_x_continuous(name = at.new.obs , expand = ggplot2::expansion(0, 0)) + ggplot2::scale_y_continuous(name = at.new.star, expand = ggplot2::expansion(0, 0)) + ggplot2::geom_abline(slope = 1          , intercept = 0,           color = col.id  , linewidth = lwd.id  , linetype = type.id  ) + ggplot2::labs(title = base::parse(text = pt.n.v.nstar))

  # polish th plots, suppressing any new title, sub.title, and axis titles since they have already been applied
  plot.n2r.reg  <- ptp::polish_plot(plot.n2r.reg , test = test, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.r2n.reg  <- ptp::polish_plot(plot.r2n.reg , test = test, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.both.reg <- ptp::polish_plot(plot.both.reg, test = test, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.n2r.eq   <- ptp::polish_plot(plot.n2r.eq  , test = test, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.r2n.eq   <- ptp::polish_plot(plot.r2n.eq  , test = test, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.both.eq  <- ptp::polish_plot(plot.both.eq , test = test, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.new.ref  <- ptp::polish_plot(plot.new.ref , test = test, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.rhat.ref <- ptp::polish_plot(plot.rhat.ref, test = test, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.new.nhat <- ptp::polish_plot(plot.new.nhat, test = test, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.rstr.ref <- ptp::polish_plot(plot.rstr.ref, test = test, quiet = quiet, border = border, cex = cex, no.labs = T)
  plot.new.nstr <- ptp::polish_plot(plot.new.nstr, test = test, quiet = quiet, border = border, cex = cex, no.labs = T)

  # store all plots in a list with descriptive names
  if (scale == "b") {
    p <- base::list(`predict(b.new, b.ref.hat)`  = plot.n2r.reg , `predict(b.ref, b.new.hat)`  = plot.r2n.reg , `predict(b.both)`           = plot.both.reg,
                    `equate(b.new, b.ref.star)`  = plot.n2r.eq  , `equate(b.ref, b.new.star)`  = plot.r2n.eq  , `equate(b.both)`            = plot.both.eq ,
                    `scatter(b.new, b.ref)`      = plot.new.ref , `scatter(b.ref.hat, b.ref)`  = plot.rhat.ref, `scatter(b.new, b.new.hat)` = plot.new.nhat,
                    `scatter(b.ref.star, b.ref)` = plot.rstr.ref, `scatter(b.new, b.new.star)` = plot.new.nstr                                             )
  } else if (scale == "x") {
    p <- base::list(`predict(x.new, x.ref.hat)`  = plot.n2r.reg , `predict(x.ref, x.new.hat)`  = plot.r2n.reg , `predict(x.both)`           = plot.both.reg,
                    `equate(x.new, x.ref.star)`  = plot.n2r.eq  , `equate(x.ref, x.new.star)`  = plot.r2n.eq  , `equate(x.both)`            = plot.both.eq ,
                    `scatter(x.new, x.ref)`      = plot.new.ref , `scatter(x.ref.hat, x.ref)`  = plot.rhat.ref, `scatter(x.new, x.new.hat)` = plot.new.nhat,
                    `scatter(x.ref.star, x.ref)` = plot.rstr.ref, `scatter(x.new, x.new.star)` = plot.new.nstr                                             )
  } else {
    p <- base::list(`predict(t.new, t.ref.hat)`  = plot.n2r.reg , `predict(t.ref, t.new.hat)`  = plot.r2n.reg , `predict(t.both)`           = plot.both.reg,
                    `equate(t.new, t.ref.star)`  = plot.n2r.eq  , `equate(t.ref, t.new.star)`  = plot.r2n.eq  , `equate(t.both)`            = plot.both.eq ,
                    `scatter(t.new, t.ref)`      = plot.new.ref , `scatter(t.ref.hat, t.ref)`  = plot.rhat.ref, `scatter(t.new, t.new.hat)` = plot.new.nhat,
                    `scatter(t.ref.star, t.ref)` = plot.rstr.ref, `scatter(t.new, t.new.star)` = plot.new.nstr                                             )
   }

  # render and save requested plots
  ptp::process_plots(p, dir = dir, sub.dir = sub.dir, abb = abb, h = h, w = h, dev = dev, dpi = dpi)
  base::list(data = data, constants = constants)
}

#' @encoding UTF-8
#' @title Calculate Transformation Constants for Simple Linear Regression vs. Equating
#' @param ref Vector of reference-form values (either \eqn{ \theta }, \eqn{ b }, or \eqn{ x }).
#' @param new Vector of new-form values (containing the same type of values as `ref`).
#' @param scale Character scalar scale of values being equated (either `'t'` for \eqn{ \theta }, `'b'` for \eqn{ b }-parameters, or `'x'` for total raw scores, or \eqn{x}).
#' @return A list with the following structure:
#' ```
#'   $ scale          The value of the argument [scale]
#'   $ constants     Data frame of transformation constants
#'     $ constant      Character vector of transformation constant identifiers of form [AB].[rn]2[rn](*)
#'     $ regression    Numeric vector of transformation constants for regression/prediction
#'     $ equating    Numeric vector of transformation constant for equating
#'   $ values        Data frame of untransformed, prediction, and equated values
#'     $ ref           The value of the argument [ref]
#'     $ new           The value of the argument [new]
#'     $ ref.hat       [new] transformed to predicted reference-form values
#'     $ new.hat       [ref] transformed to predicted new-form values
#'     $ ref.star      [new] equated to the scale of [ref]
#'     $ new.star      [ref] equated to the scale of [new]
#'
#' (*) A.n2r = slope constant for going from new-form to reference-form.
#'     A.r2n = slope constant for going from reference-form to new-form.
#'     B.n2r = intercept constant for going from new-form to reference-form.
#'     B.r2n = intercept constant for going from reference-form to new-form.
#' ```
#' @export
calc_lin_reg_vs_lin_equate <- function(ref, new, scale) {
  # calculate descriptive stats and assign colors to new and reference form b-values
  mean.new <- base::mean(new)
  mean.ref <- base::mean(ref)
  sd.new   <- stats::sd(new)
  sd.ref   <- stats::sd(ref)
  r.obs    <- stats::cor(new, ref)

  # calculate conversion constants
  # A.reg = cor(xy) * sd(y) / sd(x)             ;  A.eq = sd(y) / sd(x)
  # B.reg = mean(y) - A.reg * mean(x)           ;  B.eq = mean(y) - A.eq * mean(x)
  A.n2r.reg <- r.obs * sd.ref / sd.new          ;  A.n2r.eq <- sd.ref / sd.new
  A.r2n.reg <- r.obs * sd.new / sd.ref          ;  A.r2n.eq <- sd.new / sd.ref
  B.n2r.reg <- mean.ref - A.n2r.reg * mean.new  ;  B.n2r.eq <- mean.ref - A.n2r.eq * mean.new
  B.r2n.reg <- mean.new - A.r2n.reg * mean.ref  ;  B.r2n.eq <- mean.new - A.r2n.eq * mean.ref
  constants <- base::list(A.n2r.reg = A.n2r.reg, A.n2r.eq = A.n2r.eq, A.r2n.reg = A.r2n.reg, A.r2n.eq = A.r2n.eq,
                          B.n2r.reg = B.n2r.reg, B.n2r.eq = B.n2r.eq, B.r2n.reg = B.r2n.reg, B.r2n.eq = B.r2n.eq)

  # create predicted and equated values based on conversion constants
  new.hat  <- A.r2n.reg * ref + B.r2n.reg  ;  ref.hat  <- A.n2r.reg * new + B.n2r.reg
  new.star <- A.r2n.eq  * ref + B.r2n.eq   ;  ref.star <- A.n2r.eq  * ref + B.n2r.eq

  # create a data frame with all variables created for plotting
  values <- tibble::tibble(new = new, ref = ref, new.hat = new.hat, ref.hat = ref.hat, new.star = new.star, ref.star = ref.star)

  base::list(scale = scale, constants = constants, values = values)
}

#' @encoding UTF-8
#' @family equating
#' @title Simulate Regression versus Equating with \eqn{ \hat{ \theta } }, \eqn{ \hat{ b } }, and \eqn{ x } as the Underlying Scale
#' @description Simulates values to be equated, conducts equatings, and if requested, plots the results via a call to \code{\link{plot_regression_vs_equating}}
#' @inheritParams sim_ts
#' @inheritParams sim_bs
#' @inheritParams plotting_args
#' @return `NULL` (called for side effect of building and saving plots).
sim_lin_reg_vs_lin_equate <- function(ni, np, rt, mt, st, gt, rb, mb, sb, gb, quiet, plot, dir, sub.dir, cex, h, w, dev, dpi) {utils::help("sim_lin_reg_vs_equate")}

#' @describeIn sim_lin_reg_vs_lin_equate Plots linear regression vs. linear equating using estimated item difficulty (\eqn{ \hat{ b } }) from data simulated from a 1PL IRT model.
#' @export
sim_lin_reg_vs_lin_equate_b <- function(ni = 50, rb = 0.85, mb = c(-0.1, 0.1), sb = c(0.7, 0.7), gb = c(0, 0), quiet = F, plot = T, dir = getwd(), sub.dir = "lin_reg_vs_lin_equate", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  test <- ptp::p0(ni, "-Item MC Test (simulated via 1PL)")
  abb <- ptp::p0(ni, "-item MC test (sim=1PL)")
  bs <- ptp::sim_bs(ni = ni, rb = rb, mb = mb, sb = sb, gb = gb, quiet = quiet)
  y  <- ptp::calc_lin_reg_vs_lin_equate(bs$b1, bs$b2, "b")
  if (plot) {ptp::plot_lin_reg_vs_lin_equate(test, abb, y, quiet = quiet, dir = dir, sub.dir = sub.dir, cex = cex, h = h, w = w, dev = dev, dpi = dpi)}
  y
}

#' @describeIn sim_lin_reg_vs_lin_equate Plots linear regression vs. linear equating using total raw scores (\eqn{ x }) from data simulated from a 1PL IRT model.
#' @export
sim_lin_reg_vs_lin_equate_x <- function(ni = 50, np = 10000, rt = 0.85, mt = c(-0.1, 0.1), st = c(1, 1), gt = c(0, 0), mb = 0, sb = 0.7, gb = 0, D = 1.702, quiet = F, plot = T, dir = getwd(), sub.dir = "lin_reg_vs_lin_equate", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  test <- ptp::p0(ni, "-Item MC Test (simulated via 1PL)")
  abb <- ptp::p0(ni, "-item MC test (sim=1PL)")
  b  <- ptp::sim_b(ni = ni, mb = mb, sb = sb, gb = gb, quiet = quiet)$b                                                  # simulate b-params
  ts <- ptp::sim_ts(np = np, rt = 0.85, mt = mt, st = st, gt = gt, quiet = quiet)                                        # simulate two vectors of theta params
  x1 <- base::rowSums(ptp::sim_X(ts$t1, b, D = D))                                                                       # simulate item score matrix 1 and reduce to total raw scores
  x2 <- base::rowSums(ptp::sim_X(ts$t2, b, D = D))                                                                       #                         ...2...
  y <- ptp::calc_lin_reg_vs_lin_equate(x1, x2, "x")
  ptp::plot_lin_reg_vs_lin_equate(test, abb, y, quiet = quiet, dir = dir, sub.dir = sub.dir, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  y
}

#' @describeIn sim_lin_reg_vs_lin_equate Plots linear regression vs. linear equating using estimated 1PL IRT \eqn{ \theta }-parameters.
#' @export
sim_lin_reg_vs_lin_equate_t <- function(np = 10000, rt = 0.85, mt = c(-0.1, 0.1), st = c(1, 1), gt = c(0, 0), quiet = F, plot = T, dir = getwd(), sub.dir = "lin_reg_vs_lin_equate", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  test <- "MC Test (simulated via 2PL)"
  abb <- "MC test (sim=2PL)"
  ts <- ptp::sim_ts(np = np, rt = rt, mt = mt, st = st, gt = gt, quiet = quiet)
  y <- ptp::calc_lin_reg_vs_lin_equate(ts$t1, ts$t2, "t")
  ptp::plot_lin_reg_vs_lin_equate(test = test, abb = abb, y, quiet = quiet, dir = dir, sub.dir = sub.dir, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  y
}

#' @describeIn sim_lin_reg_vs_lin_equate Simulate parallel test forms for linear equating vs. linear regression where the equating scale varies from \eqn{ \hat{ \theta } } to \eqn{ \hat{ b } } to \eqn{ x }.
#' @export
sim_lin_reg_vs_lin_equate_all <- function(quiet = F, plot = T, dir = getwd(), sub.dir = "lin_reg_vs_lin_equate", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  t <- ptp::sim_lin_reg_vs_equate_t(quiet = quiet, plot = plot, dir = dir, sub.dir = sub.dir, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  b <- ptp::sim_lin_reg_vs_equate_b(quiet = quiet, plot = plot, dir = dir, sub.dir = sub.dir, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  x <- ptp::sim_lin_reg_vs_equate_x(quiet = quiet, plot = plot, dir = dir, sub.dir = sub.dir, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  base::list(regression.vs.equating.t = t, regression.vs.equating.b = b, regression.vs.equating.x = x)
}
