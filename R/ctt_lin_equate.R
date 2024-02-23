#' @encoding UTF-8
#' @family ctt
#' @family equating
#' @title Simulate Classical Test Theory Equivalent-Groups Parallel-Forms Linear Equating
#' @description Simulate 2-PL IRT data for equivalent groups on two parallel forms, simulate two item score matrices, calculate two total raw score vectors, and conduct linear equating on those total raw score vectors.
#' @inheritParams sim_ts
#' @inheritParams sim_abs
#' @return TBD
#' @export
sim_ctt_eq_eg <- function(ni = 50, np = 1000, rt = 1, ra = 1, rb = 1, rab = 0.85, mt = c(0, 0), st = c(1, 1), gt = c(0, 0), mb = c(0, 0), sb = c(1, 1), gb = c(0, 0), ma = c(0, 0), sa = c(0.2, 0.2), D = 1.702, quiet = F) {
  ptp::say("Generate IRT parameters, generate item responses, and perform an equipercentile equating")                   # user update
  D    <- ptp:::D_value(D)                                                                                               # validate arg
  xs   <- ptp::sim_xs(ni = ni, np = np, rt = rt, ra = ra, rb = rb, rab = rab, mt = mt, st = st, gt = gt, mb = mb,        # simulate two vectors of total raw scores
                      sb = sb, gb = gb, ma = ma, sa = sa, D = D, quiet = quiet)                                          #   ...
  xRef <- xs$x1
  xNew <- xs$x2
  mRef <- ptp::mean0(xRef)
  mNew <- ptp::mean0(xNew)
  sRef <- ptp::sd0(xRef)
  sNew <- ptp::sd0(xNew)
  A    <- sRef / sNew
  B    <- mRef - A * mNew
  xN2R <- xNew * A + B
  base::list(x.new    = xNew,
             x.ref    = xNew,
             x.N2R    = xN2R,
             s.new    = sNew,
             s.ref    = sRef,
             m.new    = mNew,
             m.ref    = mRef,
             A        = A   ,
             B        = B   ,
             settings = base::list(ni = ni, np = np, rt  = rt ,
                                   ra = ra, rb = rb, rab = rab,
                                   mt = mt, st = st, gt  = gt ,
                                   mb = mb, sb = sb, gb  = gb ,
                                   ma = ma, sa = sa, D   = D ))
}

#' @encoding UTF-8
#' @family ctt
#' @family equating
#' @title Simulate Classical Test Theory Single-Group Part-to-Whole Equating
#' @description Simulate 2-PL IRT data for equivalent groups on two parallel forms, simulate two item score matrices, calculate two total raw score vectors, and conduct linear equating on those total raw score vectors.
#' @inheritParams sim_ts
#' @inheritParams sim_abs
#' @return TBD
#' @export
sim_ctt_eq_p2w <- function(n.drop = 2, ni = 50, np = 1000, rab = 0.85, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, D = 1.702, quiet = F) {
  ptp::say("Generate IRT parameters, generate item responses, and perform an equipercentile equating")
  D     <- ptp:::D_value(D)
  i     <- 1:ni
  iKeep <- base::sample(1:ni, ni - n.drop)
  iDrop <- i[!(i %in% iKeep)]
  t     <- ptp::sim_ts(np = np, rt = rt, mt = mt, st = st, gt = gt, quiet = quiet)
  ab    <- ptp::sim_ab(ni = ni, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, quiet = quiet)
  XRef  <- ptp::sim_X(t = t, b = ab$b, a = ab$a, D = D, quiet = quiet)
  XNew  <- XRef[ , iKeep]
  xNew  <- ptp::rsums0(XNew)
  xRef  <- ptp::rsums0(XRef)
  mRef  <- ptp::mean0(xRef)
  mNew  <- ptp::mean0(xNew)
  sRef  <- ptp::sd0(xRef)
  sNew  <- ptp::sd0(xNew)
  A     <- sRef / sNew
  B     <- mRef - A * mNew
  xN2R  <- xNew * A + B
  base::list(x.new    = xNew,
             x.ref    = xNew,
             x.N2R    = xN2R,
             X.new    = XNew,
             X.ref    = XRef,
             s.new    = sNew,
             s.ref    = sRef,
             m.new    = mNew,
             m.ref    = mRef,
             A        = A   ,
             B        = B   ,
             settings = base::list(n.drop = n.drop, i.drop = iDrop, i.keep = iKeep,
                                   ni     = ni    , np     = np   , rab    = rab  ,
                                   mt     = mt    , st     = st   , gt     = gt   ,
                                   mb     = mb    , sb     = sb   , gb     = gb   ,
                                   ma     = ma    , sa     = sa   , D      = D    ))
}

#' @encoding UTF-8
#' @family ctt
#' @family equating
#' @title Simulate Classical Test Theory Single-Group Whole-to-Part Equating
#' @description Simulate 2-PL IRT data for equivalent groups on two parallel forms, simulate two item score matrices, calculate two total raw score vectors, and conduct linear equating on those total raw score vectors.
#' @inheritParams sim_ts
#' @inheritParams sim_abs
#' @return TBD
#' @export
sim_ctt_eq_w2p <- function(n.add = 2, ni = 50, np = 1000, rab = 0.85, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, D = 1.702, quiet = F) {
  ptp::say("Generate IRT parameters, generate item responses, and perform an equipercentile equating")
  D     <- ptp:::D_value(D)
  i     <- 1:ni
  iKeep <- base::sample(1:ni, ni - n.add)
  iDrop <- i[!(i %in% iKeep)]
  t     <- ptp::sim_ts(np = np, rt = rt, mt = mt, st = st, gt = gt, quiet = quiet)
  ab    <- ptp::sim_ab(ni = ni, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, quiet = quiet)
  XNew  <- ptp::sim_X(t = t, b = ab$b, a = ab$a, D = D, quiet = quiet)
  XRef  <- XNew[ , iKeep]
  xNew  <- ptp::rsums0(XNew)
  xRef  <- ptp::rsums0(XRef)
  mRef  <- ptp::mean0(xRef)
  mNew  <- ptp::mean0(xNew)
  sRef  <- ptp::sd0(xRef)
  sNew  <- ptp::sd0(xNew)
  A     <- sRef / sNew
  B     <- mRef - A * mNew
  xN2R  <- xNew * A + B
  base::list(x.new = xNew,
             x.ref = xNew,
             x.N2R = xN2R,
             X.new = XNew,
             X.ref = XRef,
             s.new = sNew,
             s.ref = sRef,
             m.new = mNew,
             m.ref = mRef,
             A     = A   ,
             B     = B   ,
             settings = base::list(n.add = n.add, i.drop = iDrop, i.keep = iKeep,
                                   ni    = ni   , np     = np   , rab    = rab  ,
                                   mt    = mt   , st     = st   , gt     = gt   ,
                                   mb    = mb   , sb     = sb   , gb     = gb   ,
                                   ma    = ma   , sa     = sa   , D      = D    ))
}

#' @encoding UTF-8
#' @family equating
#' @title Simulate a Scoring Change to an Essay Essay-Only Test with a Scoring Change and Equate Scores Using the Original and Revised Scores
#'
sim_ctt_eq_cr_scoring_change <- function(np = 500, ni = 12, max.ix.lims = c(3, 6), mt = 0, st = 1, gt = 0, mb = -1, sb = 0.7, gb = 0, m.db = 0.5, s.db = 0.25, quiet = F) {
  t        <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, quiet = quiet)
  b1       <- ptp::sim_b(ni = ni, mb = mb, sb = sb, gb = gb, quiet = quiet)
  ixMaxes  <- base::sample(ptp::min0(max.ix.lims):ptp::max0(max.ix.lims), ni, replace = T)
  nbParams <- ptp::sum0(ixMaxes)
  bDeltas  <- stats::rnorm(nbParams - ni, mean = m.db, sd = s.db)
  B        <- NULL
  for (i in 1:ni) {
    nAddBs  <- ixMaxes[i] - 1
    deltas  <- bDeltas[  1:nAddBs ]
    bDeltas <- bDeltas[-(1:nAddBs)]
    deltas  <- base::cumsum(bDeltas)
    currBs  <- base::c(b1[i], b1[i] + deltas)
    B       <- base::c(B, ptp::named_scalar_list(currBs, "item.", i))
  }
}
