#' @encoding UTF-8
#' @family equating_and_scaling
#' @title Simulate Data and Conduct a Linear, Total-Raw-Score Equating and Produce Scaled Scores Using the \code{\link[=sim_scale]{method}} Scaling Method
#' @param method Character scalar scaling method from \code{c('\link[=loss_hoss]{loss-hoss}', '\link{piecewise}', '\link[=point_point]{point-point}', \link[=point_mean]{point-mean}'', '\link[=point_sd]{point-sd}', '\link[=mean_sd]{mean-sd}', '\link{arcsin}')}. Converted to lower case and spaces, periods, and underscores are replaced by hyphens to make this argument case insensitive and accepting of values with spaces, periods, and/or underscores rather than hyphens. Abbreviations are also valid where `'lh'` indicates `'loss-hoss'`, `'pw'` indicates `'piecewise'`, `'pp'` indicates `'point-point'`, `'pm'` indicates `'point-mean'`, `'ps'` indicates `'point-sd'`, `'ms'` indicates `'mean-sd'`, and `'arc'` indicates `'arcsin'`. Note that method `'arcsin'` is implemented only for `model = 'CTT'`.
#' @param type Character scalar type of equating.
#' @param ni.drop Integer scalar number of items to drop from the reference form to create the new form.
#' @param ni.add Integer scalar number of items to add to the reference for to create the new form.
#' @inheritParams ctt_linear_equating
#' @inheritParams plotting_args
#' @inheritParams sim_scale
#' @inheritDotParams sim_scale
#' @return A list with the following elements:
#' ```
#'   $ type       Character scalar type of equating
#'   $ method     Character scalar scaling method
#'   $ model      Character scalar data generating model
#'   $ x.ref      Vector of total raw scores on the reference form
#'   $ x.new      Vector of total raw scores on the new form
#'   $ x.star     [x.new] equated to the scale of [x.ref]
#'   $ u.ref      [x.ref] converted to unprocessed scaled scores
#'   $ u.new      [x.new] converted to unprocessed scaled scores
#'   $ s.ref      [u.ref] converted to reportable scaled scores
#'   $ s.new      [u.new] converted to reportable scaled score
#'   $ eq.params  A named list of equating parameters
#'   $ sc.params  A named list of scaling parameters
#'   $ settings   A named list of simulation settings
#' ```
#' @export
sim_ctt_linear_equating_and_scaling <- function(method, np = 50000, ni = 45, ni.drop = 3, ni.add = 3, mt = 0, st = 1, gt = 0, rab = 0.7, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, D = 1.702, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "linear_equating_and_scaling", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 12.33, ...) {utils::help("sim_ctt_scale_and_lin_equating", package = "ptp")}

#' @describeIn sim_ctt_linear_equating_and_scaling Simulates 2PL data and conducts single-group or equivalent-groups, linear, total-raw-score equating for new and reference forms, and applies scaling parameters in `params` to reference-form total raw scores and new-to-reference form equated total raw scores.
#' @export
sim_ctt_lin_equate_and_scale_sg <- function(method, type = "SG", np = 50000, ni = 45, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0, rab = NULL, ma = NULL, sa = NULL, D = 1.702, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = NULL, h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 12.33, ...) {
  sets   <- base::list(  np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, D = D)
  t      <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)$t
  if (!base::is.null(rab) & !base::is.null(ma) & !base::is.null(sa)) {
    model  <- "2PL"
    bRef   <- ptp::sim_ab(ni = ni, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, quiet = quiet)
    bNew   <- ptp::sim_ab(ni = ni, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, quiet = quiet)
    aRef   <- bRef$a
    aNew   <- bNew$a
    bRef   <- bRef$b
    bNew   <- bNew$b
    xRef   <- ptp::atoms(ptp::sim_x(t, bRef, a = aRef, D = D, quiet = quiet))
    xNew   <- ptp::atoms(ptp::sim_x(t, bNew, a = aNew, D = D, quiet = quiet))
  } else {
    model  <- "1PL"
    bRef   <- ptp::sim_b(ni = ni, mb = mb, sb = sb, gb = gb, quiet = quiet)
    bNew   <- ptp::sim_b(ni = ni, mb = mb, sb = sb, gb = gb, quiet = quiet)
    bRef   <- bRef$b
    bNew   <- bNew$b
    xRef   <- ptp::atoms(ptp::sim_x(t, bRef, D = D, quiet = quiet))
    xNew   <- ptp::atoms(ptp::sim_x(t, bNew, D = D, quiet = quiet))
  }
  equate <- ptp::ctt_lin_equate_sg(xNew, xRef, quiet = quiet)
  xStar  <- equate$x.star
  eqPars <- equate$params
  scPars <- ptp::scaling_params("2PL", method, xRef, "x", np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, D = D, ...)
  uRef   <- ptp::tau2u(xRef , scPars)
  uNew   <- ptp::tau2u(xStar, scPars)
  sRef   <- ptp::u2s(  uRef , scPars)
  sNew   <- ptp::u2s(  uNew , scPars)
  scores <- tibble::tibble(x.ref = xRef, x.new = xNew, x.star = xStar, u.ref = uRef, u.new = uNew, s.ref = sRef, s.new = sNew)
  y      <- base::list(type = type, method = method, model = model, scores = scores, eq.params = eqPars, sc.params = scPars, settings = sets)
  ptp::release(t, xRef, xNew, xStar, uRef, uNew, sRef, sNew, equate)
  if (plot) {
    test <- ptp::p0("MC Test with ", ni, " Items (simulated via ", model, ")")
    abb  <- ptp::p0("MC test with ", ni, " Items (sim via "      , model, ")")
    ptp::plot_ctt_lin_equate_and_scale(test, abb, y, quiet = quiet, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
  }
  y
}

#' @describeIn sim_ctt_linear_equating_and_scaling Conducts single-group, linear, part-to-whole, total-raw-score equating for new and reference forms, and applies scaling parameters in `params` to reference-form total raw scores and new-to-reference form equated total raw scores.
#' @export
sim_ctt_lin_equate_and_scale_p2w <- function(method, np = 50000, ni = 45, ni.drop = 3, mt = 0, st = 1, gt = 0, rab = 0.7, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, D = 1.702, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "linear_equating_and_scaling", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 12.33, ...) {
  drop <- base::sample(1:ni, ni.drop)
  x <- ptp::sim_scale("2PL", method, np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, D = D, quiet = quiet, plot = F, ...)
  y <- ptp::ctt_lin_equate_and_scale_p2w(x$observeds$X, drop, x$params, quiet = quiet, plot = F)
  z <- base::list(scale = x, equating = y, settings = base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, ma = ma, sa = sa, D = D))
  if (plot) {
    test <- ptp::p0("MC Test with ", ni, " Items (simulated via 2PL)")
    abb  <- ptp::p0("MC test with ", ni, " Items (sim via 2PL)"      )
    ptp::plot_ctt_lin_equate_and_scale(test, abb, z, quiet = quiet, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
  }
  ptp::release(x, y)
  z
}

#' @describeIn sim_ctt_linear_equating_and_scaling Conducts single-group, linear, whole-to-part, total-raw-score equating for new and reference forms, and applies scaling parameters in `params` to reference-form total raw scores and new-to-reference form equated total raw scores.
#' @export
sim_ctt_lin_equate_and_scale_w2p <- function(method, np = 50000, ni = 100, ni.add = 3, mt = 0, st = 1, gt = 0, rab = 0.7, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, D = 1.702, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "linear_equating_and_scaling", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 12.33, ...) {
  add <- base::sample(1:ni, ni.add)
  x <- ptp::sim_scale("2PL", method, np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, D = D, quiet = quiet, plot = F, ...)
  y <- ptp::ctt_lin_equate_and_scale_w2p(x$X, add, x$params, quiet = quiet, plot = F)
  z <- base::list(scale = x, equating = y, settings = base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, ma = ma, sa = sa, D = D))
  if (plot) {
    test <- ptp::p0("MC Test with ", ni, " Items (simulated via 2PL)")
    abb  <- ptp::p0("MC test with ", ni, " Items (sim via 2PL)"      )
    ptp::plot_ctt_lin_equate_and_scale(test, abb, z, quiet = quiet, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
  }
  ptp::release(x, y)
  z
}

#' @describeIn sim_ctt_linear_equating_and_scaling Conducts single-group, linear, whole-to-part, total-raw-score equating for new and reference forms, and applies scaling parameters in `params` to reference-form total raw scores and new-to-reference form equated total raw scores.
#' @export
sim_ctt_lin_equate_and_scale_scoring <- function(method, x.new, x.ref, params, np = 50000, ni = 45, ni.drop = 3, mt = 0, st = 1, gt = 0, rab = 0.7, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, D = 1.702, d.mb = 0.05, d.sb = 0.05, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "linear_equating_and_scaling", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 12.33, ...) {
  x <- ptp::sim_twin_scales("2PL", method, np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, d.mb = d.mb, d.sb = d.sb, D = D, quiet = quiet, plot = F, ...)
  y <- ptp::ctt_lin_equate_and_scale("score_change", ptp::atoms(x$twin$x), ptp::atoms(x$original$x), x$original$params, quiet = quiet, plot = F)
  z <- base::list(scales = x, equating = y, settings = base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, ma = ma, sa = sa, D = D, d.mb = d.mb, d.sb = d.sb))
  if (plot) {
    test <- ptp::p0("MC Test with ", ni, " Items (simulated via 2PL)")
    abb  <- ptp::p0("MC test with ", ni, " Items (sim via 2PL)"      )
    ptp::plot_ctt_lin_equate_and_scale(test, abb, z, quiet = quiet, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
  }
  z
}
