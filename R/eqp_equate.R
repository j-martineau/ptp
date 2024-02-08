#' @encoding UTF-8
#' @title Conduct Equivalent Groups Equipercentile Equating of Total Raw Scores with Non-presmoothed an Loglinear-Presmoothed Frequency Distributions and Linear Interpolation of Percentile Ranks
#' @description Uses the \code{\link[SNSequate:loglin.smooth]{SNSequate::loglin.smooth}} function for presmoothing.
#' @inheritParams sim_xs
#' @param m Integer scalar maximum number of power moments which should be preserved in loglinear-smoothed scores.
#' @param x.ref,x.new Optional vectors of reference-form and new-form total raw scores. If provided, all other arguments are ignored because they are used to generate total raw scores for a reference form and a new form.
#' @param t Optional vector of known \eqn{ \theta }-parameters. Arguments `np, mt, st,` and `gt` are ignored if this argument is supplied.
#' @param b Optional vector of known \eqn{ b }-parameters. Arguments `ni, mb, sb,` and `gb` are ignored if this argument is supplied.
#' @param D Numeric scalar IRT scaling constant (default value makes logistic ICCs closely approximate normal ogive ICCs).
#' @return A four-element list with structure
#' ```
#'   $ m             Integer scalar value of argument [m]
#'
#'   $ lookup        List of lookup values
#'     $ x             all possible total raw scores in order
#'     $ n.ref.raw     unsmoothed ref-form total raw score frequencies
#'     $ n.ref.m2      loglinear-smoothed ref-form total raw score frequencies preserving moments 1:2
#'     $ n.ref.m3      loglinear-smoothed ref-form total raw score frequencies preserving moments 1:3
#'     $ ...           ...
#'     $ n.ref.m<m>    loglinear-smoothed ref-form total raw score frequencies preserving moments 1:[m]
#'
#'     $ n.new.raw     unsmoothed new-form total raw score frequencies
#'     $ n.new.m2      loglinear-smoothed new-form total raw score frequencies preserving moments 1:2
#'     $ n.new.m3      loglinear-smoothed new-form total raw score frequencies preserving moments 1:3
#'     $ ...           ...
#'     $ n.new.m<m>    loglinear-smoothed new-form total raw score frequencies preserving moments 1:[m]
#'
#'     $ pr.ref.raw    unsmoothed ref-form percentile ranks
#'     $ pr.ref.m2     loglinear-smoothed ref-form percentile ranks preserving moments 1:2
#'     $ pr.ref.m3     loglinear-smoothed ref-form percentile ranks preserving moments 1:3
#'     $ ...           ...
#'     $ pr.ref.m<m>   loglinear-smoothed ref-form percentile ranks preserving moments 1:[m]
#'
#'     $ pr.new.raw    unsmoothed new-form percentile ranks
#'     $ pr.new.m2     loglinear-smoothed new-form percentile ranks preserving moments 1:2
#'     $ pr.new.m3     loglinear-smoothed new-form percentile ranks preserving moments 1:3
#'     $ ...           ...
#'     $ pr.new.m<m>   loglinear-smoothed new-form percentile ranks preserving moments 1:[m]
#'
#'     $ x.n2r.raw     unsmoothed new-form total score equated to ref-form scale
#'     $ x.n2r.m2      loglinear-smoothed new-form score equated to ref-form scale preserving moments 1:2
#'     $ x.n2r.m3      loglinear-smoothed new-form score equated to ref-form scale preserving moments 1:3
#'     $ ...           ...
#'     $ x.n2r.m<m>    loglinear-smoothed new-form score equated to ref-form scale preserving moments 1:[m]
#'
#'     $ x.r2n.raw     unsmoothed ref-form total score equated to new-form scale
#'     $ x.r2n.m2      loglinear-smoothed ref-form score equated to new-form scale preserving moments 1:2
#'     $ x.r2n.m3      loglinear-smoothed ref-form score equated to new-form scale preserving moments 1:3
#'     $ ...           ...
#'     $ x.r2n.m<m>    loglinear-smoothed ref-form score equated to new-form scale preserving moments 1:[m]
#'
#'   $ x.ref         Numeric data frame of scores derived from the ref form
#'     $ x             ref-form total raw score (non-equated)
#'     $ x.r2n.raw     unsmoothed ref-form [x] equated to new-form scale
#'     $ x.r2n.m2      loglinear-smoothed ref-form [x] equated to new-form scale preserving moments 1:2
#'     $ x.r2n.m3      loglinear-smoothed ref-form [x] equated to new-form scale preserving moments 1:3
#'     $ ...           ...
#'     $ x.r2n.m<m>    loglinear-smoothed ref-form [x] equated to new-form scale preserving moments 1:[m]
#'
#'   $ x.new         Numeric data frame of scores derived from the new form
#'     $ x             new-form total raw score (non-equated)
#'     $ x.n2r.raw     unsmoothed new-form [x] equated to ref-form scale
#'     $ x.n2r.m2      loglinear-smoothed new-form [x] equated to ref-form scale preserving moments 1:2
#'     $ x.n2r.m3      loglinear-smoothed new-form [x] equated to ref-form scale preserving moments 1:3
#'     $ ...           ...
#'     $ x.n2r.m<m>    loglinear-smoothed new-form [x] equated to ref-form scale preserving moments 1:[m]
#'
#'   $ ref.pms       Numeric matrix of unsmoothed power moments of and deltas of smoothed power moments
#'                   for reference-form total raw scores as displayed below.
#'
#'   $ new.pms       Numeric matrix of unsmoothed power moments of and deltas of smoothed power moments
#'                   for new-form total raw scores as displayed below.
#'
#'                                           +-------------+-------------+-------+---------------+
#'                                           |  pwr.mom.1  |  pwr.mom.2  |  ...  |  pwr.mom.<m>  |
#'                      +--------------------+-------------+-------------+-------+---------------+
#'                      |  raw               |  < value >  |  < value >  |  ...  |  < value >    |
#'                      |  delta(m=2, raw)   |  < delta >  |  < delta >  |  ...  |  < delta >    |
#'                      |  delta(m=2, raw)   |  < delta >  |  < delta >  |  ...  |  < delta >    |
#'                      |  ...               |    ...      |    ...      |  ...  |    ...        |
#'                      |  delta(m=<m>, raw) |  < delta >  |  < delta >  |  ...  |  < delta >    |
#'                      +--------------------+-------------+-------------+-------+---------------+
#'
#' ```
#' @export
eqp_equate <- function(ni = 50, np = 10000, rt = 0.95, mt = c(0, 0), st = c(1, 1), gt = c(0, 0), rb = 0.95, mb = c(-0.15, 0.15), sb = c(0.7, 0.7), gb = c(0, 0), D = 1.702, m = 3, x.ref = NULL, x.new = NULL, t = NULL, b = NULL, .quiet = F) {
  D         <- ptp:::D_value(D)
  suppliedX <- !base::is.null(x.ref) & !base::is.null(x.new)
  suppliedPars <- !base::is.null(t) | !base::is.null(b)
  if (!.quiet) {
    if (!suppliedX) {
      if (suppliedPars) {base::cat("\nGenerate item responses and perform an equipercentile equating")}
      else {base::cat("\nGenerate IRT parameters, generate item responses, and perform an equipercentile equating")}
    } else {base::cat("\nPerform an equipercentile equating")}
  }

  max.m <- m
  m     <- 2:m

  # internal function to calculate percentile rank
  #   n = vector of frequencies
  prs <- function(n){
    N <- ptp::sum0(n)                                                                                    # number of cases
    x <- 1:ptp::N(n)                                                                                     # vector of positions in [n]
    p <- base::sapply(x, function(x) {(0.5 * n[x] + ptp::fork(x == 1, 0, ptp::sum0(n[1:(x - 1)]))) / N}) # calculate percentile rank for each element of n
    tibble::tibble(x = x - 1, pr = p)
  }

  # internal function to interpolate a fractional raw score as equated score
  #   x    = a vector of total raw scores
  #   from = a data frame of total raw scores and percentile ranks on the form to be equated from
  #   to   = a data frame of total raw scores and percentile ranks on the form to be equated to
  lin_interp <- function(x, from, to) {
    y  <- x                                                                                             # store a copy of the vector of total raw scores
    nr <- base::nrow(from)                                                                              # number of rows of percentile ranks
    for (v in base::sort(base::unique(x))) {                                                            # FOR each unique observed total raw score value
      rLB <- base::which(from$x <= v); if (ptp::N(rLB) == 0) {rLB <- 1 }; rLB <- base::max(rLB)         # : lower bound on matching row of from tibble
      rUB <- base::which(from$x >= v); if (ptp::N(rUB) == 0) {rUB <- nr}; rUB <- base::min(rUB)         # : upper bound on matching row of from tibble
      xLB <- from$x[rLB]                                                                                # : lower bound on total raw score in from tibble
      xUB <- from$x[rUB]                                                                                # : upper bound on total raw score in from tibble
      pLB <- from$pr[rLB]                                                                               # : lower bound on percentile rank of current total raw score in from tibble
      pUB <- from$pr[rUB]                                                                               # : upper bound on percentile rank of current total raw score in from tibble
      if (xLB != xUB) {pVal <- pLB + (pUB - pLB) * ((v - xLB) / (xUB - xLB))} else {pVal <- pLB}        # : IF needed, linearly interpolate percentile rank for current total raw score
      rLB <- base::which(to$pr <= pVal); if (ptp::N(rLB) == 0) {rLB <- 1 }; rLB <- base::max(rLB)       # : lower bound on matching row of to tibble
      rUB <- base::which(to$pr >= pVal); if (ptp::N(rUB) == 0) {rUB <- nr}; rUB <- base::min(rUB)       # : upper bound on matching row of to tibble
      xLB <- to$x[rLB]                                                                                  # : lower bound on total raw score from to tibble
      xUB <- to$x[rUB]                                                                                  # : upper bound on total raw score from to tibble
      pLB <- to$pr[rLB]                                                                                 # : lower bound on percentile rank of current total raw score in to tibble
      pUB <- to$pr[rUB]                                                                                 # : upper bound on percentile rank of current total raw score in to tibble
      if (pLB != pUB) {xVal <- xLB + (xUB - xLB) * (pVal - pLB) / (pUB - pLB)} else {xVal <- xLB}       # : IF needed, linearly interpolate current total raw score
      y[x == v] <- xVal                                                                                 # : replacing matching rows with the interpolated total raw score
    }                                                                                                   # END
    y
  }

  if (base::is.null(x.ref) & base::is.null(x.new)) {                                                                     # IF ref- or new-form scores are not provided
    xs    <- ptp::sim_xs(ni = ni, np = np, rt = rt, mt = mt, st = st, gt = gt, rb = rb, mb = mb, sb = sb, gb = gb, t = t, b = b, D = D, .quiet = .quiet) # : simulate total raw scores
    x.ref <- ptp::atoms(xs$x1)                                                                                           # : extract ref-form total raw scores
    x.new <- ptp::atoms(xs$x2)                                                                                           # : extract new-form total raw scores
    xmax  <- ni                                                                                                          # : store the maximum total raw score
  } else {                                                                                                               # ELSE
    ni    <- xmax <- ptp::max0(x.ref, x.new)                                                                             # : calculate number of items and total raw score
    x.ref <- ptp::atoms(x.ref)                                                                                           # : remove any attributes of total raw scores
    x.new <- ptp::atoms(x.new)                                                                                           # :   ...
  }                                                                                                                      # END
  xmin <- 0                                                                                                              # minimum total raw score
  x    <- base::as.integer(xmin:xmax)                                                                                    # all possible total raw score values
  refns <- tibble::as_tibble(base::table(x.ref))                                                                         # get a table of ref-form total raw scores
  newns <- tibble::as_tibble(base::table(x.new))                                                                         # get a table of new-form total raw scores
  refns$x.ref <- base::as.integer(refns$x.ref)                                                                           # coerce results for matching
  newns$x.new <- base::as.integer(newns$x.new)                                                                           #   ...
  i     <- base::which(x %in% refns$x.ref)                                                                               # index existing total raw scores for ref form
  j     <- base::which(x %in% newns$x.new)                                                                               # index existing total raw scores for new form
  xx    <- tibble::tibble(x = x)                                                                                         # initialize total raw score sub-tibble for overall lookup tibble
  nref  <- tibble::tibble(n.ref.raw = base::rep(0, ni + 1))                                                              # initialize ref-form frequency sub-tibble for overall lookup tibble
  nnew  <- tibble::tibble(n.new.raw = base::rep(0, ni + 1))                                                              # initialize new-form frequency sub-tibble for overall lookup tibble
  nref$n.ref.raw[i] <- refns$n                                                                                           # store observed frequencies
  nnew$n.new.raw[j] <- newns$n                                                                                           #   ...
  pref  <- prs(nref$n.ref.raw)                                                                                           # initialize ref-form percentile rank sub-tibble for overall lookup tibble
  pnew  <- prs(nnew$n.new.raw)                                                                                           # initialize new-form percentile rank sub-tibble for overall lookup tibble
  refp  <- ptp::atoms(pref$pr)                                                                                           # vector of ref-form percentile ranks
  newp  <- ptp::atoms(pnew$pr)                                                                                           # vector of new-form percentile ranks
  refn  <- ptp::sum0(nref$n.ref.raw)                                                                                     # total number of examinees on ref form
  newn  <- ptp::sum0(nnew$n.new.raw)                                                                                     # total number of examinees on new form
  LR2N  <- tibble::tibble(x.r2n.raw = lin_interp(x, pref, pnew))                                                         # initialize equated ref-to-new form total raw score sub-tibble for overall lookup tibble
  LN2R  <- tibble::tibble(x.n2r.raw = lin_interp(x, pnew, pref))                                                         # initialize equated new-to-ref form total raw score sub-tibble for overall lookup tibble
  RR2N  <- tibble::tibble(x = x.ref, x.r2n.raw = lin_interp(x.ref, pref, pnew))                                          # initialize ref-to-new form total raw score all-students tibble
  NN2R  <- tibble::tibble(x = x.new, x.n2r.raw = lin_interp(x.new, pnew, pref))                                          # initialize new-to-ref form total raw score all-students tibble
  pref  <- tibble::tibble(pr.ref.raw = pref$pr)                                                                          # retain only the needed column of this sub-tibble
  pnew  <- tibble::tibble(pr.new.raw = pnew$pr)                                                                          # retain only the needed column of this sub-tibble
  dref  <- tibble::tibble(d.ref.raw = refp - refp)                                                                       # initialize ref-form delta(pr) from raw(pr) sub-tibble
  dnew  <- tibble::tibble(d.new.raw = newp - newp)                                                                       # initialize new-form delta(pr) from raw(pr) sub-tibble
  for (mom in m) {                                                                                                       # FOR each max moment of presmoothing
    rN <- ptp::atoms(SNSequate::loglin.smooth(scores = nref$n.ref.raw, degree = mom, design = "EG")$sp.est) * refn       # : calculate ref-form smoothed frequencies
    nN <- ptp::atoms(SNSequate::loglin.smooth(scores = nnew$n.new.raw, degree = mom, design = "EG")$sp.est) * newn       # :       ... new-form ...
    rP <- prs(rN)                                                                                                        # : calculate ref-form smoothed percentile ranks
    nP <- prs(nN)                                                                                                        # :           new-form ...
    rD <- rP$pr - refp                                                                                                   # : delta from pr.ref.raw
    nD <- nP$pr - newp                                                                                                   # : delta from pr.new.raw
    rX <- lin_interp(x, rP, nP)                                                                                          # : calculate ref-to-new-form equated scores for lookup
    nX <- lin_interp(x, nP, rP)                                                                                          # : calculate new-to-ref-form equated scores for lookup
    RX <- lin_interp(x.ref, rP, nP)                                                                                      # : calculate ref-to-new-form equated scores
    NX <- lin_interp(x.new, nP, rP)                                                                                      # : calculate new-to-ref-form equated scores
    nR <- tibble::tibble(rN   ); base::colnames(nR) <- ptp::p0("n.ref.m" , mom); nref <- base::cbind(nref, nR)           # : store smoothed ref-form counts   , name column, bind to overall ref-form counts sub-tibble
    nN <- tibble::tibble(nN   ); base::colnames(nN) <- ptp::p0("n.new.m" , mom); nnew <- base::cbind(nnew, nN)           # : store smoothed new-form counts   , name column, bind to overall new-form counts sub-tibble
    pR <- tibble::tibble(rP$pr); base::colnames(pR) <- ptp::p0("pr.ref.m", mom); pref <- base::cbind(pref, pR)           # : store smoothed ref-form p ranks  , name column, bind to overall ref-form pranks sub-tibble
    pN <- tibble::tibble(nP$pr); base::colnames(pN) <- ptp::p0("pr.new.m", mom); pnew <- base::cbind(pnew, pN)           # : store smoothed new-form p ranks  , name column, bind to overall new-form pranks sub-tibble
    dR <- tibble::tibble(rD   ); base::colnames(dR) <- ptp::p0("d.ref.m" , mom); dref <- base::cbind(dref, dR)           # : store smoothed new-form p rank Δs, name column, bind to overall new-form pranks sub-tibble
    dN <- tibble::tibble(nD   ); base::colnames(dN) <- ptp::p0("d.new.m" , mom); dnew <- base::cbind(dnew, dN)           # : store smoothed new-form p rank Δs, name column, bind to overall new-form pranks sub-tibble
    LR <- tibble::tibble(rX   ); base::colnames(LR) <- ptp::p0("x.r2n.m" , mom); LR2N <- base::cbind(LR2N, LR)           # : store smoothed ref-form equated x, name column, bind to overall ref-form equated x sub-tibble
    LN <- tibble::tibble(nX   ); base::colnames(LN) <- ptp::p0("x.n2r.m" , mom); LN2R <- base::cbind(LN2R, LN)           # : store smoothed new-form equated x, name column, bind to overall new-form equated x sub-tibble
    RR <- tibble::tibble(RX   ); base::colnames(RR) <- ptp::p0("x.r2n.m" , mom); RR2N <- base::cbind(RR2N, RR)           # : store smoothed ref-form equated x, name column, bind to overall ref-form equated x tibble
    NN <- tibble::tibble(NX   ); base::colnames(NN) <- ptp::p0("x.n2r.m" , mom); NN2R <- base::cbind(NN2R, NN)           # : store smoothed new-form equated x, name column, bind to overall new-form equated x tibble
  }                                                                                                                      # END
  look  <- base::cbind(xx, nref, nnew, pref, pnew, dref, dnew, LR2N, LN2R)                                               # build equating lookup tibble
  labs  <- base::list(base::c("raw", ptp::p0("delta(m=", 2:max.m, ")")), ptp::p0("pm.", 1:max.m))                        # row and column labels for power-moment matrices
  rMoms <- nMoms <- base::matrix(NA, nrow = max.m, ncol = max.m, dimnames = labs)                                        # initialize the power-moment matrices
  momsR <- ptp::pwr_moms_from_freqs(look$x, look$n.ref.raw, max.m)                                                       # vector of max.m power moments for ref-form raw score distribution
  momsN <- ptp::pwr_moms_from_freqs(look$x, look$n.new.raw, max.m)                                                       # vector of max.m power moments for new-form raw score distribution
  for (row in 1:max.m) {                                                                                                 # FOR each matrix row
    if (row == 1) {                                                                                                      # : IF for the first row
      rMoms[1, ] <- momsR                                                                                                # : : store all power-moments
      nMoms[1, ] <- momsN                                                                                                # : :   ...
    } else {                                                                                                             # : ELSE
      rMoms[row, ] <- ptp::pwr_moms_from_freqs(look$x, look[[ptp::p0("n.ref.m", row)]], max.m)                           # : : calculate and store up to the row-th power moment
      nMoms[row, ] <- ptp::pwr_moms_from_freqs(look$x, look[[ptp::p0("n.new.m", row)]], max.m)                           # : :   ...
      rMoms[row, ] <- rMoms[row, ] - momsR                                                                               # : : convert to the delta from raw
      nMoms[row, ] <- nMoms[row, ] - momsN                                                                               # : :   ...
    }                                                                                                                    # : END IF
  }                                                                                                                      # END FOR
  base::list(m = max.m, lookup = look, x.ref = RR2N, x.new = NN2R, ref.pms = rMoms, new.pms = nMoms)
}

#' @encoding UTF-8
#' @family plots
#' @title Plot Results of Simple Equipercentile Equating
#' @param x The result of a call to \code{\link{eqp_equate}}.
#' @inheritParams polish_plot
#' @inheritParams process_plots
#' @return `NULL` (called for the side effect of building and saving plots)
#' @export
plot_eqp_equate <- function(x, border = "black", save = TRUE, print = FALSE, h = 3.6, w = 6.1, dir = getwd(), sub.dir = NULL, prefix = NULL, dev = "png", dpi = 300, sub = NULL, cap = NULL, .quiet = F) {
  if (!.quiet) {base::cat("\nBuild and process equipercentile equating plots")}
  suff   <- base::c("raw", ptp::p0("m" , 2:x$m))
  n      <- base::length(suff)
  SUFF   <- suff[2:n]
  look   <- x$lookup
  m      <- base::c("none", ptp::p0(" \n", 2:x$m, " power\nmoments"))
  M      <- m[2:n]
  nr.l   <- base::nrow(look)
  NR.L   <- nr.l
  X      <- look$x
  N.R    <- look$n.ref.raw
  N.N    <- look$n.new.raw
  x.l    <- base::rep(look$x, times = n)
  X.L    <- base::rep(look$x, times = n - 1)
  m.l    <- base::factor(base::rep(m, each = nr.l), levels = m, ordered = T)
  M.L    <- base::factor(base::rep(M, each = NR.L), levels = M, ordered = T)
  n.r    <- ptp::atoms(look[ , ptp::p0("n.ref." , suff)])
  n.n    <- ptp::atoms(look[ , ptp::p0("n.new." , suff)])
  p.r    <- ptp::atoms(look[ , ptp::p0("pr.ref.", suff)])
  p.n    <- ptp::atoms(look[ , ptp::p0("pr.new.", suff)])
  D.N    <- ptp::atoms(look[ , ptp::p0("d.ref." , SUFF)])
  D.R    <- ptp::atoms(look[ , ptp::p0("d.new." , SUFF)])
  r2n    <- ptp::atoms(look[ , ptp::p0("x.r2n." , suff)])
  n2r    <- ptp::atoms(look[ , ptp::p0("x.n2r." , suff)])
  x.lims <- base::c(0, ptp::max0(look$x))
  N.LIMS <- base::c(ptp::min0(N.R, N.N), ptp::max0(N.R, N.N))
  n.lims <- base::c(ptp::min0(n.r, n.n), ptp::max0(n.r, n.n))
  p.lims <- base::c(ptp::min0(p.r, p.n), ptp::max0(p.r, p.n))
  D.LIMS <- ptp::max0(base::abs(D.R), base::abs(D.N))
  D.LIMS <- base::c(-D.LIMS, D.LIMS)
  X.LIMS <- base::c(ptp::min0(x.l, r2n, n2r), ptp::max0(x.l, r2n, n2r))
  X.RN   <- tibble::tibble(x = X, y = N.R)
  X.NN   <- tibble::tibble(x = X, y = N.N)
  x.rn   <- tibble::tibble(x = x.l, y = n.r, `Degree of\nLoglinear\nPresmoothing` = m.l)
  x.nn   <- tibble::tibble(x = x.l, y = n.n, `Degree of\nLoglinear\nPresmoothing` = m.l)
  x.rp   <- tibble::tibble(x = x.l, y = p.r, `Degree of\nLoglinear\nPresmoothing` = m.l)
  x.np   <- tibble::tibble(x = x.l, y = p.n, `Degree of\nLoglinear\nPresmoothing` = m.l)
  X.RD   <- tibble::tibble(x = X.L, y = D.R, `Degree of\nLoglinear\nPresmoothing` = M.L)
  X.ND   <- tibble::tibble(x = X.L, y = D.N, `Degree of\nLoglinear\nPresmoothing` = M.L)
  x.r2n  <- tibble::tibble(x = x.l, y = r2n, `Degree of\nLoglinear\nPresmoothing` = m.l)
  x.n2r  <- tibble::tibble(x = x.l, y = n2r, `Degree of\nLoglinear\nPresmoothing` = m.l)
  P.RN   <- ggplot2::ggplot(X.RN , ggplot2::aes(x = x, y = y))
  P.NN   <- ggplot2::ggplot(X.NN , ggplot2::aes(x = x, y = y))
  p.rn   <- ggplot2::ggplot(x.rn , ggplot2::aes(x = x, y = y, color = `Degree of\nLoglinear\nPresmoothing`, shape = `Degree of\nLoglinear\nPresmoothing`, linetype = `Degree of\nLoglinear\nPresmoothing`))
  p.nn   <- ggplot2::ggplot(x.nn , ggplot2::aes(x = x, y = y, color = `Degree of\nLoglinear\nPresmoothing`, shape = `Degree of\nLoglinear\nPresmoothing`, linetype = `Degree of\nLoglinear\nPresmoothing`))
  p.rp   <- ggplot2::ggplot(x.rp , ggplot2::aes(x = x, y = y, color = `Degree of\nLoglinear\nPresmoothing`, shape = `Degree of\nLoglinear\nPresmoothing`, linetype = `Degree of\nLoglinear\nPresmoothing`))
  p.np   <- ggplot2::ggplot(x.np , ggplot2::aes(x = x, y = y, color = `Degree of\nLoglinear\nPresmoothing`, shape = `Degree of\nLoglinear\nPresmoothing`, linetype = `Degree of\nLoglinear\nPresmoothing`))
  P.RD   <- ggplot2::ggplot(X.RD , ggplot2::aes(x = x, y = y, color = `Degree of\nLoglinear\nPresmoothing`,                                               linetype = `Degree of\nLoglinear\nPresmoothing`))
  P.ND   <- ggplot2::ggplot(X.ND , ggplot2::aes(x = x, y = y, color = `Degree of\nLoglinear\nPresmoothing`,                                               linetype = `Degree of\nLoglinear\nPresmoothing`))
  p.r2n  <- ggplot2::ggplot(x.r2n, ggplot2::aes(x = x, y = y, color = `Degree of\nLoglinear\nPresmoothing`, shape = `Degree of\nLoglinear\nPresmoothing`                                                 ))
  p.n2r  <- ggplot2::ggplot(x.n2r, ggplot2::aes(x = x, y = y, color = `Degree of\nLoglinear\nPresmoothing`, shape = `Degree of\nLoglinear\nPresmoothing`                                                 ))
  P.RN   <- P.RN  + ggplot2::geom_col(color = "white", fill = col[1])
  P.NN   <- P.NN  + ggplot2::geom_col(color = "white", fill = col[1])
  p.rn   <- p.rn  + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T) + ggplot2::geom_line(linewidth = 0.4, na.rm = T)
  p.nn   <- p.nn  + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T) + ggplot2::geom_line(linewidth = 0.4, na.rm = T)
  p.rp   <- p.rp  + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T) + ggplot2::geom_line(linewidth = 0.4, na.rm = T)
  p.np   <- p.np  + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T) + ggplot2::geom_line(linewidth = 0.4, na.rm = T)
  P.RD   <- P.RD  + ggplot2::geom_hline(yintercept = 0, color = "black", linewidth = 0.2) + ggplot2::geom_line(linewidth = 0.4, na.rm = T)
  P.ND   <- P.ND  + ggplot2::geom_hline(yintercept = 0, color = "black", linewidth = 0.2) + ggplot2::geom_line(linewidth = 0.4, na.rm = T)
  p.r2n  <- p.r2n + ggplot2::geom_abline(slope = 1, intercept = 0, color = "black", linewidth = 0.2) + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T)
  p.n2r  <- p.n2r + ggplot2::geom_abline(slope = 1, intercept = 0, color = "black", linewidth = 0.2) + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T)
  col    <- ptp::ptp_colors(6)
  COL    <- col[2:6]
  shp    <- base::rep(base::c(0, 1, 2, 5, 6), times = n)[1:n]
  lty    <- base::rep(base::c(0, 1, 3, 4, 5), times = n)[1:n]
  LTY    <- base::rep(base::c(1, 3, 4, 5, 6), times = n)[1:n]
  SHP    <- base::c(1, base::rep(NA, times = n))[1:n]
  P.RN   <- P.RN  +                                                                                                                                                             ggplot2::scale_x_continuous(name = "x"            , limits = x.lims, expand = ggplot2::expansion(mult = 0.02, add = 0)) + ggplot2::scale_y_continuous(name = "Frequency"           , limits = N.LIMS, expand = ggplot2::expansion(mult = 0.05, add = 0))
  P.RN   <- P.RN  +                                                                                                                                                             ggplot2::scale_x_continuous(name = "x"            , limits = x.lims, expand = ggplot2::expansion(mult = 0.02, add = 0)) + ggplot2::scale_y_continuous(name = "Frequency"           , limits = N.LIMS, expand = ggplot2::expansion(mult = 0.05, add = 0))
  p.rn   <- p.rn  + ggplot2::scale_color_manual(values = col) + ggplot2::scale_shape_manual(values = SHP, guide = ggplot2::guide_legend(override.aes = base::list(size = 1))) + ggplot2::scale_x_continuous(name = "x"            , limits = x.lims, expand = ggplot2::expansion(mult = 0.02, add = 0)) + ggplot2::scale_y_continuous(name = "Frequency"           , limits = n.lims, expand = ggplot2::expansion(mult = 0.05, add = 0)) + ggplot2::scale_linetype_manual(values = lty)
  p.nn   <- p.nn  + ggplot2::scale_color_manual(values = col) + ggplot2::scale_shape_manual(values = SHP, guide = ggplot2::guide_legend(override.aes = base::list(size = 1))) + ggplot2::scale_x_continuous(name = "x"            , limits = x.lims, expand = ggplot2::expansion(mult = 0.02, add = 0)) + ggplot2::scale_y_continuous(name = "Frequency"           , limits = n.lims, expand = ggplot2::expansion(mult = 0.05, add = 0)) + ggplot2::scale_linetype_manual(values = lty)
  p.rp   <- p.rp  + ggplot2::scale_color_manual(values = col) + ggplot2::scale_shape_manual(values = SHP, guide = ggplot2::guide_legend(override.aes = base::list(size = 1))) + ggplot2::scale_x_continuous(name = "x"            , limits = x.lims, expand = ggplot2::expansion(mult = 0.02, add = 0)) + ggplot2::scale_y_continuous(name = "Percentile Rank"     , limits = p.lims, expand = ggplot2::expansion(mult = 0.05, add = 0)) + ggplot2::scale_linetype_manual(values = lty)
  p.np   <- p.np  + ggplot2::scale_color_manual(values = col) + ggplot2::scale_shape_manual(values = SHP, guide = ggplot2::guide_legend(override.aes = base::list(size = 1))) + ggplot2::scale_x_continuous(name = "x"            , limits = x.lims, expand = ggplot2::expansion(mult = 0.02, add = 0)) + ggplot2::scale_y_continuous(name = "Percentile Rank"     , limits = p.lims, expand = ggplot2::expansion(mult = 0.05, add = 0)) + ggplot2::scale_linetype_manual(values = lty)
  P.RD   <- P.RD  + ggplot2::scale_color_manual(values = COL) +                                                                                                                 ggplot2::scale_x_continuous(name = "x"            , limits = x.lims, expand = ggplot2::expansion(mult = 0.02, add = 0)) + ggplot2::scale_y_continuous(name = "Smoothed PR - Raw PR", limits = D.LIMS, expand = ggplot2::expansion(mult = 0.05, add = 0)) + ggplot2::scale_linetype_manual(values = LTY)
  P.ND   <- P.ND  + ggplot2::scale_color_manual(values = COL) +                                                                                                                 ggplot2::scale_x_continuous(name = "x"            , limits = x.lims, expand = ggplot2::expansion(mult = 0.02, add = 0)) + ggplot2::scale_y_continuous(name = "Smoothed PR - Raw PR", limits = D.LIMS, expand = ggplot2::expansion(mult = 0.05, add = 0)) + ggplot2::scale_linetype_manual(values = LTY)
  p.r2n  <- p.r2n + ggplot2::scale_color_manual(values = col) + ggplot2::scale_shape_manual(values = shp, guide = ggplot2::guide_legend(override.aes = base::list(size = 1))) + ggplot2::scale_x_continuous(name = "x (unequated)", limits = X.LIMS, expand = ggplot2::expansion(mult = 0.02, add = 0)) + ggplot2::scale_y_continuous(name = "x (equated)"         , limits = X.LIMS, expand = ggplot2::expansion(mult = 0.02, add = 0))
  p.n2r  <- p.n2r + ggplot2::scale_color_manual(values = col) + ggplot2::scale_shape_manual(values = shp, guide = ggplot2::guide_legend(override.aes = base::list(size = 1))) + ggplot2::scale_x_continuous(name = "x (unequated)", limits = X.LIMS, expand = ggplot2::expansion(mult = 0.02, add = 0)) + ggplot2::scale_y_continuous(name = "x (equated)"         , limits = X.LIMS, expand = ggplot2::expansion(mult = 0.02, add = 0))
  P.RN   <- ptp::polish_plot(P.RN , lab = "Reference-Form\nRaw Frequencies"                    , border = border, sub = sub, cap = cap, .quiet = .quiet)
  P.NN   <- ptp::polish_plot(P.NN , lab = "New-Form\nRaw Frequencies"                          , border = border, sub = sub, cap = cap, .quiet = .quiet)
  p.rn   <- ptp::polish_plot(p.rn , lab = "Reference-Form\nRaw and Smoothed Frequencies"       , border = border, sub = sub, cap = cap, .quiet = .quiet)
  p.nn   <- ptp::polish_plot(p.nn , lab = "New-Form\nRaw and Smoothed Frequencies"             , border = border, sub = sub, cap = cap, .quiet = .quiet)
  p.rp   <- ptp::polish_plot(p.rp , lab = "Reference-Form\nRaw and Smoothed Percentile Ranks"  , border = border, sub = sub, cap = cap, .quiet = .quiet)
  p.np   <- ptp::polish_plot(p.np , lab = "New-Form\nRaw and Smoothed Percentile Ranks"        , border = border, sub = sub, cap = cap, .quiet = .quiet)
  P.RD   <- ptp::polish_plot(P.RD , lab = "Reference-Form\nSmoothed Minus Raw Percentile Ranks", border = border, sub = sub, cap = cap, .quiet = .quiet)
  P.ND   <- ptp::polish_plot(P.ND , lab = "New-Form\nSmoothed Minus Raw Percentile Ranks"      , border = border, sub = sub, cap = cap, .quiet = .quiet)
  p.r2n  <- ptp::polish_plot(p.r2n, lab = "Reference-Form\nUnequated vs. Equated Scores"       , border = border, sub = sub, cap = cap, .quiet = .quiet)
  p.n2r  <- ptp::polish_plot(p.n2r, lab = "New-Form\nUnequated vs. Equated Scores"             , border = border, sub = sub, cap = cap, .quiet = .quiet)
  plots  <- base::list(`ref-form raw freqs`  = P.RN , `new-form raw freqs`  = P.NN ,
                       `ref-form all freqs`  = p.rn , `new-form all freqs`  = p.nn ,
                       `ref-form PRs`        = p.rp , `new-form PRs`        = p.np ,
                       `ref-form delta(PRs)` = P.RD , `new-form delta(PRs)` = P.ND ,
                       `ref-form scores`     = p.r2n, `new-form scores`     = p.n2r)
  ptp::process_plots(plots, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
}
