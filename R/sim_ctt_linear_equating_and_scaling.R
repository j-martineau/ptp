#' @encoding UTF-8
#' @family equating_and_scaling
#' @title Simulate Data and Conduct a Single-Group, Linear, Total-Raw-Score Equating and Produce Scaled Scores Using the \code{\link[=sim_scale]{scaling.method}} Scaling Method
#' @param scaling.method Character scalar scaling method from \code{c('\link[=loss_hoss]{loss-hoss}', '\link{piecewise}', '\link[=point_point]{point-point}', \link[=point_mean]{point-mean}'', '\link[=point_sd]{point-sd}', '\link[=mean_sd]{mean-sd}', '\link{arcsin}')}. Converted to lower case and spaces, periods, and underscores are replaced by hyphens to make this argument case insensitive and accepting of values with spaces, periods, and/or underscores rather than hyphens. Abbreviations are also valid where `'lh'` indicates `'loss-hoss'`, `'pw'` indicates `'piecewise'`, `'pp'` indicates `'point-point'`, `'pm'` indicates `'point-mean'`, `'ps'` indicates `'point-sd'`, `'ms'` indicates `'mean-sd'`, and `'arc'` indicates `'arcsin'`. Note that method `'arcsin'` is implemented only for classical test theory.
#' @param type Character scalar type of equating.
#' @param np.large The number of persons for an equivalent groups or CR score change equating.
#' @param np.medium The number of persons for a part-to-whole, whole-to-part, or single-group counterbalanced equating.
#' @param np.small The number of persons for a single intermediate round of SiGNET equating.
#' @param ni.drop Integer scalar number of items to drop from the reference form to create the new form.
#' @param ni.add Integer scalar number of items to add to the reference for to create the new form.
#' @param ni.mc The number of multiple choice items for which to simulate data.
#' @param ni.cr The number of constructed response items for which to simulate data.
#' @inheritParams ctt_linear_equating_single_pop
#' @inheritParams plotting_args
#' @inheritParams sim_scale
#' @inheritParams sim_gpcm
#' @inheritDotParams sim_scale
#' @return A list with the following elements:
#' ```
#'   $ type           Character scalar type of equating
#'   $ scaling.method   Character scalar scaling method
#'   $ gen.model      Character scalar data generating model
#'   $ x.ref          Vector of total raw scores on the reference form
#'   $ x.new          Vector of total raw scores on the new form
#'   $ x.star         [x.new] equated to the scale of [x.ref]
#'   $ u.ref          [x.ref] converted to unprocessed scaled scores
#'   $ u.new          [x.new] converted to unprocessed scaled scores
#'   $ s.ref          [u.ref] converted to reportable scaled scores
#'   $ s.new          [u.new] converted to reportable scaled score
#'   $ equating.params  A named list of equating parameters
#'   $ scaling.params   A named list of scaling parameters
#'   $ sim.settings   A named list of simulation settings
#' ```
#' @export
sim_ctt_lin_equating_and_scaling_sg <- function() {utils::help("sim_ctt_scale_and_lin_equating", package = "ptp")}

#' @describeIn sim_ctt_lin_equating_and_scaling_sg Simulates 1PL data and conducts a single intermediate round of single-group nearly-equivalent tests (SiGNET) observed-score equating and scales the results.
#' @export
sim_ctt_lin_equate_and_scale_sn <- function(scaling.method, np = 100, ni = 50, ni.refresh = 10, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0, D = 1.702, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "ctt_lin_equate_and_scale", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 13.13, ...) {
  if (!quiet) {ptp::say("\nSIMULATE MC TEST DATA CONDUCT LINEAR SIGNET EQUATING, AND SCALE")}
  niTot  <- ni + ni.refresh
  sets   <- base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, ni.refresh = ni.refresh)
  t      <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)$t
  b      <- ptp::sim_b(ni = niTot, mb = mb, sb = sb, gb = gb, quiet = quiet)$b
  X      <- ptp::sim_X(t, b, D = D, quiet = quiet)
  iAll   <- 1:niTot
  uiRef  <- 3 * base::seq(2, base::round(niTot / 3) - 2, length.out = ni.refresh)
  uiNew  <- NULL
  uiLeft <- iAll[-uiRef]
  maxDif <- 2
  for (i in 1:ni.refresh) {
    bRef <- b[uiRef[i]]
    difs <- base::abs(bRef - b[uiLeft])
    elig <- uiLeft[difs < maxDif]
    if (ptp::N(elig) == 0) {elig <- uiLeft[difs == ptp::min0(difs)]}
    item   <- base::sample(elig, 1)
    uiLeft <- uiLeft[uiLeft != item]
    uiNew  <- base::c(uiNew, item)
  }
  uiNew  <- uiRef + base::sample(base::c(-1, 1), ni.refresh, replace = T)
  uiBase <- uiLeft
  xRef   <- ptp::rsums0(X[ , base::c(uiRef, uiBase)])
  xNew   <- ptp::rsums0(X[ , base::c(uiNew, uiBase)])
  equate <- ptp::ctt_lin_equate_sp(xNew, xRef, quiet = quiet)
  xStar  <- equate$x.star
  eqPars <- equate$equating.params
  scPars <- ptp::scaling_params("CTT", scaling.method, xRef, "x", np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, K = ni, ...)
  uRef   <- ptp::tau2u(xRef , scPars)
  uNew   <- ptp::tau2u(xStar, scPars)
  sRef   <- ptp::u2s(  uRef , scPars)
  sNew   <- ptp::u2s(  uNew , scPars)
  scores <- tibble::tibble(x.ref = xRef, x.new = xNew, x.star = xStar, u.ref = uRef, u.new = uNew, s.ref = sRef, s.new = sNew)
  y      <- base::list(type = "sn", scaling.method = scaling.method, gen.model = "1PL", scores = scores, equating.params = eqPars, scaling.params = scPars, sim.settings = sets)
  ptp::release(t, xRef, xNew, xStar, uRef, uNew, sRef, sNew, equate)
  if (plot) {
    if (sub.dir == "ctt_lin_equate_and_scale") {sub.dir <- ptp::p0(sub.dir, base::.Platform$file.sep, "signet")}
    test <- ptp::p0("Reference Form with ", ni        , " MC Items (simulated via 1PL)\n",
                    "New Form with "      , ni.refresh, " MC Items Refreshed")
    abb  <- ptp::p0("MC test with ", ni, " Items (sim=1PL, eq=SiGNET)")
    sub  <- ptp::.sub_sim_equate_scale(y)
    ptp::plot_ctt_lin_equate_and_scale_sp(test, abb, y, sub = sub, quiet = quiet, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
  }
  y
}

#' @describeIn sim_ctt_lin_equating_and_scaling_sg Simulates 1PL data and conducts single-group, non-overlapping forms, counterbalanced equating assuming no practice or fatigue effects.
#' @export
sim_ctt_lin_equate_and_scale_cb <- function(scaling.method, np = 1000, ni = 50, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0, D = 1.702, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "ctt_lin_equate_and_scale", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 13.13, ...) {
  if (!quiet) {ptp::say("\nSIMULATE MC TEST DATA FOR 2 FORMS, CONDUCT LINEAR EQUATING, AND SCALE BOTH FORMS")}
  sets   <- base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D)
  t      <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)$t
  bRef   <- ptp::sim_b(ni = ni, mb = mb, sb = sb, gb = gb, quiet = quiet)
  bNew   <- ptp::sim_b(ni = ni, mb = mb, sb = sb, gb = gb, quiet = quiet)
  bRef   <- bRef$b
  bNew   <- bNew$b
  xRef   <- ptp::sim_x(t, bRef, D = D, quiet = quiet)
  xNew   <- ptp::sim_x(t, bNew, D = D, quiet = quiet)
  equate <- ptp::ctt_lin_equate_sp(xNew, xRef, quiet = quiet)
  xStar  <- equate$x.star
  eqPars <- equate$equating.params
  scPars <- ptp::scaling_params("CTT", scaling.method, xRef, "x", np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, K = ni, ...)
  uRef   <- ptp::tau2u(xRef , scPars)
  uNew   <- ptp::tau2u(xStar, scPars)
  sRef   <- ptp::u2s(  uRef , scPars)
  sNew   <- ptp::u2s(  uNew , scPars)
  scores <- tibble::tibble(x.ref = xRef, x.new = xNew, x.star = xStar, u.ref = uRef, u.new = uNew, s.ref = sRef, s.new = sNew)
  y      <- base::list(type = "cb", scaling.method = scaling.method, gen.model = "1PL", scores = scores, equating.params = eqPars, scaling.params = scPars, sim.settings = sets)
  ptp::release(t, xRef, xNew, xStar, uRef, uNew, sRef, sNew, equate)
  if (plot) {
    if (sub.dir == "ctt_lin_equate_and_scale") {sub.dir <- ptp::p0(sub.dir, base::.Platform$file.sep, "single_group")}
    test <- ptp::p0("Reference Form with ", ni, " MC Items (simulated via 1PL)\n",
                    "New Form with "      , ni, " MC Items (simulated via 1PL)"  )
    abb  <- ptp::p0("MC test with ", ni, " Items (sim=1PL, eq=counterbalanced)")
    sub  <- ptp::.sub_sim_equate_scale(y)
    ptp::plot_ctt_lin_equate_and_scale_sp(test, abb, y, sub = sub, quiet = quiet, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
  }
  y
}

#' @describeIn sim_ctt_lin_equating_and_scaling_sg Simulates 1PL data and conducts an observed-score part-to-whole equating and scales the result.
#' @export
sim_ctt_lin_equate_and_scale_pw <- function(scaling.method, np = 1000, ni = 50, ni.drop = 3, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0, D = 1.702, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "ctt_lin_equate_and_scale", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 13.13, ...) {
  if (!quiet) {ptp::say("\nSIMULATE MC TEST DATA FOR 1 FORM, DROP ITEMS, CONDUCT PART-TO-WHOLE EQUATING, AND SCALE BOTH FORMS")}
  sets   <- base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D)
  t      <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)$t
  iNew   <- base::sort(base::sample(1:ni, ni - ni.drop))
  b      <- ptp::sim_b(ni = ni, mb = mb, sb = sb, gb = gb, quiet = quiet)$b
  a      <- NULL
  X      <- ptp::sim_X(t, b, a = a, D = D, quiet = quiet)
  xRef   <- ptp::rsums0(X)
  xNew   <- ptp::rsums0(X[ , iNew])
  equate <- ptp::ctt_lin_equate_sp(xNew, xRef, quiet = quiet)
  xStar  <- equate$x.star
  eqPars <- equate$equating.params
  scPars <- ptp::scaling_params("CTT", scaling.method, xRef, "x", np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, K = ni, ...)
  uRef   <- ptp::tau2u(xRef , scPars)
  uNew   <- ptp::tau2u(xStar, scPars)
  sRef   <- ptp::u2s(  uRef , scPars)
  sNew   <- ptp::u2s(  uNew , scPars)
  scores <- tibble::tibble(x.ref = xRef, x.new = xNew, x.star = xStar, u.ref = uRef, u.new = uNew, s.ref = sRef, s.new = sNew)
  y      <- base::list(type = "pw", scaling.method = scaling.method, gen.model = "1PL", scores = scores, equating.params = eqPars, scaling.params = scPars, sim.settings = sets)
  ptp::release(t, xRef, xNew, xStar, uRef, uNew, sRef, sNew, equate)
  if (plot) {
    if (sub.dir == "ctt_lin_equate_and_scale") {sub.dir <- ptp::p0(sub.dir, base::.Platform$file.sep, "part_to_whole")}
    test <- ptp::p0("Reference Form with ", ni          , " MC Items (simulated via 1PL)\n",
                    "New Form with "      , ni - ni.drop, " MC Items (simulated via 1PL)"  )
    abb  <- ptp::p0("MC test with ", ni, " Items (sim=1PL, eq=part-to-whole)")
    sub  <- ptp::.sub_sim_equate_scale(y)
    ptp::plot_ctt_lin_equate_and_scale_sp(test, abb, y, sub = sub, quiet = quiet, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
  }
  y
}

#' @describeIn sim_ctt_lin_equating_and_scaling_sg Simulates 1PL data and conducts an observed-score whole-to-part equating and scales the result.
#' @export
sim_ctt_lin_equate_and_scale_wp <- function(scaling.method, np = 1000, ni = 50, ni.add = 3, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0, rab = NULL, ma = NA, sa = NULL, D = 1.702, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "ctt_lin_equate_and_scale", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 13.13, ...) {
  if (!quiet) {ptp::say("\nSIMULATE MC TEST DATA FOR 1 FORM, ADD ITEMS, CONDUCT WHOLE-TO-PAR EQUATING, AND SCALE BOTH FORMS")}
  sets   <- base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, D = D)
  t      <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)$t
  iRef   <- base::sort(base::sample(1:ni, ni - ni.add))
  b      <- ptp::sim_b(ni = ni, mb = mb, sb = sb, gb = gb, quiet = quiet)$b
  a      <- NULL
  X      <- ptp::sim_X(t, b, a = a, D = D, quiet = quiet)
  xNew   <- ptp::rsums0(X)
  xRef   <- ptp::rsums0(X[ , iRef])
  equate <- ptp::ctt_lin_equate_sp(xNew, xRef, quiet = quiet)
  xStar  <- equate$x.star
  eqPars <- equate$equating.params
  scPars <- ptp::scaling_params("CTT", scaling.method, xRef, "x", np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, D = D, K = ni, ...)
  uRef   <- ptp::tau2u(xRef , scPars)
  uNew   <- ptp::tau2u(xStar, scPars)
  sRef   <- ptp::u2s(  uRef , scPars)
  sNew   <- ptp::u2s(  uNew , scPars)
  scores <- tibble::tibble(x.ref = xRef, x.new = xNew, x.star = xStar, u.ref = uRef, u.new = uNew, s.ref = sRef, s.new = sNew)
  y      <- base::list(type = "wp", scaling.method = scaling.method, gen.model = "1PL", scores = scores, equating.params = eqPars, scaling.params = scPars, sim.settings = sets)
  ptp::release(t, xRef, xNew, xStar, uRef, uNew, sRef, sNew, equate)
  if (plot) {
    if (sub.dir == "ctt_lin_equate_and_scale") {sub.dir <- ptp::p0(sub.dir, base::.Platform$file.sep, "whole_to_part")}
    test <- ptp::p0("Reference Form with ", ni - ni.add , " MC Items (simulated via 1PL)\n",
                    "New Form with "      , ni          , " MC Items (simulated via 1PL)"  )
    abb  <- ptp::p0("MC test with ", ni, " Items (sim=1PL, eq=whole-to-part)")
    sub  <- ptp::.sub_sim_equate_scale(y)
    ptp::plot_ctt_lin_equate_and_scale_sp(test, abb, y, sub = sub, quiet = quiet, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
  }
  y
}

#' @describeIn sim_ctt_lin_equating_and_scaling_sg Simulates PCM data and conducts an observed-score equating to account for a change in scoring procedure, and scales the result.
#' @export
sim_ctt_lin_equate_and_scale_cr <- function(scaling.method, np = 1000, ni = 10, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0, D = 1.702, m.db = 0.2, s.db = 0.1, lims.max.x = c(2, 7), quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "ctt_lin_equate_and_scale", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 13.13, ...) {
  if (!quiet) {ptp::say("\nSIMULATE CR TEST DATA FOR 1 FORM, SIMULATE A CHANGE TO SCORING, CONDUCT EQUATING, AND SCALE BOTH FORMS")}
  sets <- base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D)
  t    <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)$t
  bRef <- ptp::sim_b_pcm(ni = ni, mb = mb, sb = sb, gb = gb, D = D, lims.max.x = lims.max.x, m.db = m.db, s.db = s.db, quiet = quiet)$b
  bNew <- bRef
  nB   <- ptp::sum0(base::lengths(bNew))
  dB   <- stats::runif(nB, min = -0.1, max = 0.1)
  for (i in 1:ni) {
    bs <- bRef[[i]]
    nB <- ptp::N(bs)
    bs <- bs + dB[1:nB]
    dB <- dB[-(1:nB)]
    drop <- ptp::fork(nB <= 2, F, base::sample(base::c(T, F, F), 1))
    if (drop) {bs <- bs[-base::sample(1:nB, 1)]}
    bNew[[i]] <- bs
  }
  X      <- ptp::sim_X_score_change_pcm(t, bRef, bNew, D = 1.702, quiet = T)
  K      <- ptp::N(ptp::atoms(bRef))
  xRef   <- ptp::rsums0(X$X.ref)
  xNew   <- ptp::rsums0(X$X.new)
  equate <- ptp::ctt_lin_equate_sp(xNew, xRef, quiet = quiet)
  xStar  <- equate$x.star
  eqPars <- equate$equating.params
  scPars <- ptp::scaling_params("CTT", scaling.method, xRef, "x", np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, K = K, ...)
  uRef   <- ptp::tau2u(xRef , scPars)
  uNew   <- ptp::tau2u(xStar, scPars)
  sRef   <- ptp::u2s(  uRef , scPars)
  sNew   <- ptp::u2s(  uNew , scPars)
  scores <- tibble::tibble(x.ref = xRef, x.new = xNew, x.star = xStar, u.ref = uRef, u.new = uNew, s.ref = sRef, s.new = sNew)
  y      <- base::list(type = "cr", scaling.method = scaling.method, gen.model = "PCM", scores = scores, equating.params = eqPars, scaling.params = scPars, sim.settings = sets)
  ptp::release(t, xRef, xNew, xStar, uRef, uNew, sRef, sNew, equate)
  if (plot) {
    if (sub.dir == "ctt_lin_equate_and_scale") {sub.dir <- ptp::p0(sub.dir, base::.Platform$file.sep, "cr_scoring_change")}
    sub  <- ptp::.sub_sim_equate_scale(y)
    pRef <- ptp::sum0(base::lengths(bRef))
    pNew <- ptp::sum0(base::lengths(bNew))
    test <- ptp::p0("Reference-Scored Test with ", ni, " CR Items and ", pRef, " Points (simulated via PCM)\n",
                    "Newly-Scored Test with "    , ni, " CR Items and ", pNew, " Points (simulated via PCM)"  )
    abb  <- ptp::p0("CR test with ", ni, " Items (sim=PCM, eq=cr-scoring)")
    ptp::plot_ctt_lin_equate_and_scale_sp(test, abb, y, sub = sub, quiet = quiet, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
  }
  y
}

#' @encoding UTF-8
#' @family equating_and_scaling
#' @title Simulate Randomly Equivalent Groups for Equating Non-overlapping Test Forms, Conduct Observed Score Equating, and Scale the Results for Both Forms
#' @param scaling.method Character scalar scaling method from \code{c('\link[=loss_hoss]{loss-hoss}', '\link{piecewise}', '\link[=point_point]{point-point}', \link[=point_mean]{point-mean}'', '\link[=point_sd]{point-sd}', '\link[=mean_sd]{mean-sd}', '\link{arcsin}')}. Converted to lower case and spaces, periods, and underscores are replaced by hyphens to make this argument case insensitive and accepting of values with spaces, periods, and/or underscores rather than hyphens. Abbreviations are also valid where `'lh'` indicates `'loss-hoss'`, `'pw'` indicates `'piecewise'`, `'pp'` indicates `'point-point'`, `'pm'` indicates `'point-mean'`, `'ps'` indicates `'point-sd'`, `'ms'` indicates `'mean-sd'`, and `'arc'` indicates `'arcsin'`. Note that method `'arcsin'` is implemented only for classical test theory.
#' @inheritParams sim_t
#' @inheritParams sim_b
#' @inheritParams plotting_args
#' @return A list with the structure
#' ```
#'   $ type             Character scalar type of equating
#'   $ scaling.method   Character scalar scaling method
#'   $ gen.model        Character scalar data generating model
#'   $ scores           Data frame of unequated and equated scores
#'     $ x.ref            Vector of reference-form total raw scores
#'     $ x.new            Vector of new-form (unadjusted) total raw scores
#'     $ x.star           [x.new] equated to the scale of [x.ref]
#'     $ u.ref            [x.ref] converted to unprocessed scaled scores
#'     $ u.new            [x.star] converted to unprocessed scaled scores
#'     $ s.ref            [u.ref] converted to reportable scaled scores
#'     $ s.new            [u.new] converted to reportable scaled scores
#'   $ equating.params  A list of equating parameters
#'     $ type             'eg' (for equivalent groups)
#'     $ A                The calculated slope equating constant
#'     $ B                The calculated intercept equating constant
#'     $ new.mean         The mean of [x.new]
#'     $ ref.mean         The mean of [x.ref]
#'     $ new.sd           The standard deviation of [x.new]
#'     $ ref.sd           The standard deviation of [x.ref]
#'     $ drop             Integer vector of dropped items, for [ctt_lin_equate_p2w] only
#'     $ add              Integer vector of added items, for [ctt_lin_equate_w2p] only
#'   $ scaling.params  Named list of scaling parameters (depends on [scaling.method])
#'   $ sim.settings    Named list of simulation settings
#'                       (args [np] through [D])
#' ```
#' @export
sim_ctt_lin_equate_and_scale_eg <- function(scaling.method, np = 5000, ni = 50, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0, D = 1.702, quiet = F, plot = T, border = "black", cex = 1, dir = getwd(), sub.dir = "ctt_lin_equate_and_scale", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 13.13, ...) {
  if (!quiet) {ptp::say("\nSIMULATE CR TEST DATA FOR 1 FORM, SIMULATE A CHANGE TO SCORING, CONDUCT EQUATING, AND SCALE BOTH FORMS")}
  sets   <- base::list(np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D)
  t1     <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)$t
  t2     <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)$t
  b      <- ptp::sim_bs(ni = ni, rb = 0.7, mb = base::c(mb, mb), sb = base::c(sb, sb), gb = base::c(gb, gb), quiet = quiet)
  xRef   <- ptp::sim_x(t1, b$b1, D = D, quiet = quiet)
  xNew   <- ptp::sim_x(t2, b$b2, D = D, quiet = quiet)
  equate <- ptp::ctt_lin_equate_sp(xNew, xRef, quiet = quiet)
  xStar  <- equate$x.star
  eqPars <- equate$equating.params
  scPars <- ptp::scaling_params("CTT", scaling.method, xRef, "x", np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, ...)
  uRef   <- ptp::tau2u(xRef , scPars)
  uNew   <- ptp::tau2u(xStar, scPars)
  sRef   <- ptp::u2s(  uRef , scPars)
  sNew   <- ptp::u2s(  uNew , scPars)
  scores <- tibble::tibble(x.ref = xRef, x.new = xNew, x.star = xStar, u.ref = uRef, u.new = uNew, s.ref = sRef, s.new = sNew)
  y      <- base::list(type = "eg", scaling.method = scaling.method, gen.model = "1PL", scores = scores, equating.params = eqPars, scaling.params = scPars, sim.settings = sets)
  ptp::release(t1, t2, xRef, xNew, xStar, uRef, uNew, sRef, sNew, equate)
  if (plot) {
    if (sub.dir == "ctt_lin_equate_and_scale") {sub.dir <- ptp::p0(sub.dir, base::.Platform$file.sep, "equivalent_groups")}
    sub  <- ptp::.sub_sim_equate_scale(y)
    test <- ptp::p0("Reference Test Form with ", ni, " MC Items (simulated via 1PL)\nParallel, Non-overlapping New Test Form (simulated via 1PL)")
    abb  <- ptp::p0("MC test with ", ni, " Items (sim=1PL, eq=equiv-groups)")
    ptp::plot_ctt_lin_equate_and_scale_sp(test, abb, y, sub = sub, quiet = quiet, border = border, cex = cex, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
  }
  y
}

#' @encoding UTF-8
#' @family equating_and_scaling
#' @title Simulate Data for and Conduct Single-Group and Equivalent Group Equatings and Plot the Results
#' @inheritParams sim_ctt_lin_equating_and_scaling_sg
#' @export
sim_ctt_lin_equate_and_scale_sg_eg <- function(np.large = 5000, np.medium = 1000, np.small = 100, ni.mc = 50, ni.cr = 10, ni.drop = 3, ni.add = 3, ni.refresh = 10, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0, rab = 0.7, ma = 0, sa = 0.2, D = 1.702, m.db = 0.3, s.db = 0.15, lims.max.x = c(2, 7), quiet = F, border = "black", cex = 1, dir = getwd(), sub.dir = "ctt_lin_equate_and_scale", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 13.13, ...) {
  if (!quiet) {ptp::say("SIMULATE SINGLE-GROUP AND EQUIVALENT-GROUP CTT LINEAR EQUATINGS BY SCALING METHOD")}
  for (scaling.method in ptp::scaling_methods()) {
    if (!quiet) {ptp::say("> scaling method = ", scaling.method)}
    modelMC <- "1PL"
    modelCR <- "PCM"
    if (!quiet) {ptp::say("> > CR scoring change equating (generating model = ", modelCR, ")")}  ;  x <- ptp::sim_ctt_lin_equate_and_scale_cr(scaling.method, np = np.large , ni = ni.cr, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, quiet = T, border = border, cex = cex, dir = dir, sub.dir = ptp::p0(base::c(sub.dir, "single_group", "cr_scoring_change", scaling.method), collapse = base::.Platform$file.sep), h = h, w = w, dev = dev, dpi = dpi, map.w = map.w, m.db = m.db, s.db = s.db, lims.max.x = lims.max.x, ...)
    if (!quiet) {ptp::say("> > SiGNET equating (generating model = "           , modelMC, ")")}  ;  x <- ptp::sim_ctt_lin_equate_and_scale_sn(scaling.method, np = np.small , ni = ni.mc, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, quiet = T, border = border, cex = cex, dir = dir, sub.dir = ptp::p0(base::c(sub.dir, "single_group", "signet"           , scaling.method), collapse = base::.Platform$file.sep), h = h, w = w, dev = dev, dpi = dpi, map.w = map.w, ni.refresh = ni.refresh, ...)
    if (!quiet) {ptp::say("> > part-to-whole equating (generating model = "    , modelMC, ")")}  ;  x <- ptp::sim_ctt_lin_equate_and_scale_pw(scaling.method, np = np.medium, ni = ni.mc, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, quiet = T, border = border, cex = cex, dir = dir, sub.dir = ptp::p0(base::c(sub.dir, "single_group", "part_to_whole"    , scaling.method), collapse = base::.Platform$file.sep), h = h, w = w, dev = dev, dpi = dpi, map.w = map.w, ni.drop = ni.drop, ...)
    if (!quiet) {ptp::say("> > whole-to-part equating (generating model = "    , modelMC, ")")}  ;  x <- ptp::sim_ctt_lin_equate_and_scale_wp(scaling.method, np = np.medium, ni = ni.mc, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, quiet = T, border = border, cex = cex, dir = dir, sub.dir = ptp::p0(base::c(sub.dir, "single_group", "whole_to_part"    , scaling.method), collapse = base::.Platform$file.sep), h = h, w = w, dev = dev, dpi = dpi, map.w = map.w, ni.add = ni.add, ...)
    if (!quiet) {ptp::say("> > counterbalanced equating (generating model = "  , modelMC, ")")}  ;  x <- ptp::sim_ctt_lin_equate_and_scale_cb(scaling.method, np = np.medium, ni = ni.mc, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, quiet = T, border = border, cex = cex, dir = dir, sub.dir = ptp::p0(base::c(sub.dir, "single_group", "two_form"         , scaling.method), collapse = base::.Platform$file.sep), h = h, w = w, dev = dev, dpi = dpi, map.w = map.w, ...)
    if (!quiet) {ptp::say("> > equivalent-groups equating (generating model = ", modelMC, ")")}  ;  x <- ptp::sim_ctt_lin_equate_and_scale_eg(scaling.method, np = np.large , ni = ni.mc, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, quiet = T, border = border, cex = cex, dir = dir, sub.dir = ptp::p0(base::c(sub.dir, "equivalent_groups"                , scaling.method), collapse = base::.Platform$file.sep), h = h, w = w, dev = dev, dpi = dpi, map.w = map.w, ...)
  }
  ptp::release(x)
  base::cat("")
}

