#' @encoding UTF-8
#' @family ctt
#' @family equating
#' @family equipercentile_equating
#' @title Convert Total Raw Scores (\eqn{ X }) from One Form to Equated Scores to the Scale of Another
#' @param x Vector of unequated underlying scores.
#' @param lookup An equating lookup table.
#' @param m The number of power-moments to matched in smoothing score frequencies for equating.
#' @return A vector of equated underlying scores.
#' @export
ctt_convert_eqp <- function(x, lookup, m) {
  y    <- base::rep(NA_real_, ptp::N(x))                                                                                 # init the result vector
  xs   <- base::sort(base::unique(x))                                                                                    # unique, sorted [x]s
  xs   <- xs[!base::is.na(xs)]                                                                                           # remove any NA values
  xvar <- ptp::fork(m == 0, "x.raw", ptp::p0("x.m", m))                                                                  # variable name of equated [x] in the lookup table
  for (i in 1:ptp::N(xs)) {                                                                                              # FOR each value of [x]
    currX    <- xs[i]                                                                                                    # : current value of [x]
    lookRow  <- base::which(lookup$x == currX)                                                                           # : the row the lookup table containing the current value of [x]
    if (ptp::N(lookRow) > 0) {                                                                                           # : IF there is a match
      newX   <- lookup[lookRow, xvar]                                                                                    # : : equated value of [x]
      xMatch <- x == currX                                                                                               # : : logically index positions of values of [x] matching the current value of [x]
      xMatch[base::is.na(xMatch)] <- F                                                                                   # : : set any [NA] values to [FALSE]
      if (base::any(xMatch)) {y[xMatch] <- newX}                                                                         # : : IF there are any matches: matching rows of output get equated value of [x]
    }                                                                                                                    # : END IF
  }                                                                                                                      # END FOR
  y
}

#' @encoding UTF-8
#' @family ctt
#' @family equipercentile_equating
#' @title Calculate Percentile Rank from Frequencies
#' @description Takes a vector of frequencies ordered from lowest to highest value of the variable on which the frequencies were tabulated and calculates percentile ranks as the sum of frequencies of lower values plus half the frequency of the current value all divided by the number of cases (the sum of all frequencies).
#' @param x A vector of total raw scores of of length equal to that of `n`.
#' @param n A vector of frequencies ordered from lowest to highest value of the variable on which frequencies were tabulated.
#' @return Data frame with the structure
#' ```
#'   $ x  Vector of total raw scores on the underlying scale
#'   $ n  Vector of frequencies
#'   $ pr Vector of percentile ranks
#' ```
#' @export
prs_from_ns <- function(x, n) {
  N <- ptp::sum0(n)                                                                                                      # number of cases
  i <- 1:ptp::N(n)                                                                                                       # vector of positions in [n]
  p <- base::sapply(i, function(x) {(0.5 * n[x] + ptp::fork(x == 1, 0, ptp::sum0(n[1:(x - 1)]))) / N})                   # calculate percentile rank for each element of n
  tibble::tibble(x = i - 1, n = n, pr = p)
}

#' @encoding UTF-8
#' @family ctt
#' @family equipercentile_equating
#' @title Linear Interpolation of Equated Total Raw Scores (\eqn{ x }) Using Percentile Ranks
#' @param x A numeric vector of total raw scores (\eqn{ x }) to be equated from the scale of one form to another.
#' @param from A data frame of total raw scores and associated percentile ranks on the form to be equated from.
#' @param to A data frame of total raw scores and associated percentile ranks on the form to be equated to.
#' @return A vector of total raw scores converted from the scale of the `from` data frame onto the scale of the `to` data frame via linear interpolation of percentile ranks on the two scales.
#' @export
lin_interp_from_prs <- function(x, from, to) {
  y  <- x                                                                                                                # store a copy of the vector of underlying scores
  nrf <- base::nrow(from)                                                                                                # number of rows of percentile ranks for the from lookup
  nrt <- base::nrow(to)                                                                                                  # number of rows of percentile ranks for the to lookup
  for (v in base::sort(base::unique(x))) {                                                                               # FOR each unique observed underlying score value
    rLB <- base::which(from$x <= v); if (ptp::N(rLB) == 0) {rLB <- 1  }; rLB <- base::max(rLB)                           # : lower bound on matching row of from tibble
    rUB <- base::which(from$x >= v); if (ptp::N(rUB) == 0) {rUB <- nrf}; rUB <- base::min(rUB)                           # : upper bound on matching row of from tibble
    xLB <- from$x[rLB]                                                                                                   # : lower bound on underlying score in from tibble
    xUB <- from$x[rUB]                                                                                                   # : upper bound on underlying score in from tibble
    pLB <- from$pr[rLB]                                                                                                  # : lower bound on percentile rank of current underlying score in from tibble
    pUB <- from$pr[rUB]                                                                                                  # : upper bound on percentile rank of current underlying score in from tibble
    if (xLB != xUB) {pVal <- pLB + (pUB - pLB) * ((v - xLB) / (xUB - xLB))} else {pVal <- pLB}                           # : IF needed, linearly interpolate percentile rank for current underlying score
    rLB <- base::which(to$pr <= pVal); if (ptp::N(rLB) == 0) {rLB <- 1  }; rLB <- base::max(rLB)                         # : lower bound on matching row of to tibble
    rUB <- base::which(to$pr >= pVal); if (ptp::N(rUB) == 0) {rUB <- nrt}; rUB <- base::min(rUB)                         # : upper bound on matching row of to tibble
    xLB <- to$x[rLB]                                                                                                     # : lower bound on underlying score from to tibble
    xUB <- to$x[rUB]                                                                                                     # : upper bound on underlying score from to tibble
    pLB <- to$pr[rLB]                                                                                                    # : lower bound on percentile rank of current underlying score in to tibble
    pUB <- to$pr[rUB]                                                                                                    # : upper bound on percentile rank of current underlying score in to tibble
    if (pLB != pUB) {xVal <- xLB + (xUB - xLB) * (pVal - pLB) / (pUB - pLB)} else {xVal <- xLB}                          # : IF needed, linearly interpolate current underlying score
    y[x == v] <- xVal                                                                                                    # : replacing matching rows with the interpolated underlying score
  }                                                                                                                      # END
  y
}

#' @encoding UTF-8
#' @family ctt
#' @family equating
#' @family equipercentile_equating
#' @title Conduct an Equipercentile Equating of Total Raw Scores from a Reference Form and a New Form
#' @description Conducts an equipercentile equating using the \code{\link[SNSequate:loglin.smooth]{SNSequate::loglin.smooth}} function for loglinear presmoothing of total raw score (\eqn{ x }) frequency distributions.
#' @param x.ref A vector of total raw scores scores on the reference form (\eqn{ x_{ ref } }).
#' @param x.new A vector of underlying scores on the new form (\eqn{ x_{ new } }).
#' @param m Integer scalar maximum number of power moments which should be preserved in loglinear-smoothed frequency distributions of \eqn{ x } scores.
#' @param test Character scalar test name.
#' @param prefix Character scalar plot name prefix for any plots.
#' @return A four-element list with structure
#' ```
#'   $ test        Value of the argument [test]
#'   $ prefix      Value of the argument [prefix]
#'   $ m           Integer scalar value of argument [m]
#'   $ lookup.R2N  Lookup data frame for equating from ref form to new form
#'     $ x           all ref form total raw score values
#'     $ n.raw       unsmoothed [x] frequencies
#'     $ pr.raw      unsmoothed percentile ranks
#'     $ x.raw       equated [x] values without presmoothing
#'     $ n.m2        smoothed frequencies matching 2 power moments
#'     $ pr.m2       smoothed percentile ranks matching 2 power moments
#'     $ dpr.m2      pr.m2 - pr.raw
#'     $ x.m2        smoothed equated [x]s matching 2 power moments
#'     $ n.m3        smoothed frequencies matching 3 power moments
#'     $ pr.m3       smoothed percentile ranks matching 3 power moments
#'     $ dpr.m3      pr.m3 - pr.raw
#'     $ x.m3        smoothed equated [x]s matching 3 power moments
#'     $ ...         ...
#'   $ lookup.N2R  Lookup data frame for equating from new form to ref form
#'     $ x           all new form total raw score values
#'     $ n.raw       unsmoothed [x] frequencies
#'     $ pr.raw      unsmoothed percentile ranks
#'     $ x.raw       equated [x] values without presmoothing
#'     $ n.m2        smoothed frequencies matching 2 power moments
#'     $ pr.m2       smoothed percentile ranks matching 2 power moments
#'     $ dpr.m2      pr.m2 - pr.raw
#'     $ x.m2        smoothed equated [x]s matching 2 power moments
#'     $ n.m3        smoothed frequencies matching 3 power moments
#'     $ pr.m3       smoothed percentile ranks matching 3 power moments
#'     $ dpr.m3      pr.m3 - pr.raw
#'     $ x.m3        smoothed equated [x]s matching 3 power moments
#'     $ ...         ...
#'   $ x.R2N       Data frame of scores derived from the ref form
#'     $ x           ref-form [x] (non-equated)
#'     $ x.raw       ref-form [x] equated to new-form scale without presmoothing
#'     $ x.m2        ref-form [x] equated to new-form scale with presmoothing matching 2 power moments
#'     $ x.m3        ref-form [x] equated to new-form scale with presmoothing matching 3 power moments
#'     $ ...         ...
#'   $ x.N2R       Data frame of scores derived from the new form
#'     $ x           new-form [x] (non-equated)
#'     $ x.raw       new-form [x] equated to ref-form scale without presmoothing
#'     $ x.m2        new-form [x] equated to ref-form scale with presmoothing matching 2 power moments
#'     $ x.m3        new-form [x] equated to ref-form scale with presmoothing matching 3 power moments
#'     $ ...         ...
#'   $ ref.pms     Matrix of unsmoothed power moments and deltas of ref-form [x] as displayed below.
#'   $ new.pms     Matrix of unsmoothed power moments and deltas of new-form [x] as displayed below.
#'
#'                          +-------------+-------------+-------+-----------------+
#'                          |  pwr.mom.1  |  pwr.mom.2  |  ...  |  pwr.mom.< m >  |
#'   +----------------------+-------------+-------------+-------+-----------------+
#'   |  raw                 |  < value >  |  < value >  |  ...  |  < value >      |
#'   |  delta(m=2, raw)     |  < delta >  |  < delta >  |  ...  |  < delta >      |
#'   |  delta(m=2, raw)     |  < delta >  |  < delta >  |  ...  |  < delta >      |
#'   |  ...                 |    ...      |    ...      |  ...  |    ...          |
#'   |  delta(m=< m >, raw) |  < delta >  |  < delta >  |  ...  |  < delta >      |
#'   +----------------------+-------------+-------------+-------+-----------------+
#' ```
#' @export
ctt_eqp_equate <- function(x.ref, x.new, m = 3, test = NULL, prefix = NULL) {
  prefix <- ptp::.prefix(prefix, "xpl", 1)
  test <- ptp::.test(test, "xpl", 1)
  ptp::say("Perform an equipercentile equating")                                                                         # user update
  max.m     <- m                                                                                                         # max moments to match
  m         <- 2:m                                                                                                       # all moments to match
  xRefs     <- base::sort(base::unique(x.ref))                                                                           # sorted, unique ref-form [x]s
  xNews     <- base::sort(base::unique(x.new))                                                                           #             ...new-form...
  xRefs     <- xRefs[!base::is.na(xRefs)]                                                                                # reduce to non-missing
  xNews     <- xNews[!base::is.na(xNews)]                                                                                # ...
  lookR2N   <- tibble::as_tibble(base::table(x.ref))                                                                     # get a table of ref-form [x]s
  lookN2R   <- tibble::as_tibble(base::table(x.new))                                                                     #             ...new-form...
  base::colnames(lookR2N) <- base::c("x", "n")                                                                           # rename columns
  base::colnames(lookN2R) <- base::c("x", "n")                                                                           # ...
  lookR2N$x <- base::as.numeric(lookR2N$x)                                                                               # coerce results for matching
  lookN2R$x <- base::as.numeric(lookN2R$x)                                                                               # ...
  nRef      <- ptp::sum0(lookR2N$n)                                                                                      # number of unique ref-form [x]s
  nNew      <- ptp::sum0(lookN2R$n)                                                                                      #               ...new-form...
  lookR2N   <- ptp::prs_from_ns(lookR2N$x, lookR2N$n)                                                                    # initialize ref-form percentile rank sub-tibble for overall lookup tibble
  lookN2R   <- ptp::prs_from_ns(lookN2R$x, lookN2R$n)                                                                    #         ...new-form...
  lookR2N   <- dplyr::mutate(lookR2N, x.raw = ptp::lin_interp_from_prs(lookR2N$x, lookR2N, lookN2R))                     # initialize equated ref-to-new form [x] sub-tibble for overall lookup tibble
  lookN2R   <- dplyr::mutate(lookN2R, x.raw = ptp::lin_interp_from_prs(lookN2R$x, lookN2R, lookR2N))                     #                 ...new-to-ref...
  base::colnames(lookR2N) <- base::c("x", "n.raw", "pr.raw", "x.raw")                                                    # rename the variables
  base::colnames(lookN2R) <- base::c("x", "n.raw", "pr.raw", "x.raw")                                                    # ...
  for (mom in m) {                                                                                                       # FOR each max moment of presmoothing
    llRef <- ptp::atoms(SNSequate::loglin.smooth(scores = lookR2N$n.raw, degree = mom, design = "EG")$sp.est) * nRef     # : calculate ref-form smoothed frequencies
    llNew <- ptp::atoms(SNSequate::loglin.smooth(scores = lookN2R$n.raw, degree = mom, design = "EG")$sp.est) * nNew     # :        ...new-form...
    llRef <- ptp::prs_from_ns(lookR2N$x, llRef)                                                                          # : calculate ref-form smoothed percentile ranks
    llNew <- ptp::prs_from_ns(lookN2R$x, llNew)                                                                          # :        ...new-form...
    eqRef <- ptp::lin_interp_from_prs(llRef$x, llRef, llNew)                                                             # : linearly interpolate ref to new form equated scores
    eqNew <- ptp::lin_interp_from_prs(llNew$x, llNew, llRef)                                                             # :                   ...new to ref...
    refDF <- tibble::tibble(n = llRef$n, pr = llRef$pr, dpr = pr - lookR2N$pr.raw, eq = eqRef)                           # : new sub-tibble of equated ref-form variables
    newDF <- tibble::tibble(n = llNew$n, pr = llNew$pr, dpr = pr - lookN2R$pr.raw, eq = eqNew)                           # :                        ...new-form...
    base::colnames(refDF) <- ptp::p0(base::c("n.m", "pr.m", "dpr.m", "x.m"), mom)                                        # : rename ref-form sub-tibble variables to indicate number of power moments to match
    base::colnames(newDF) <- ptp::p0(base::c("n.m", "pr.m", "dpr.m", "x.m"), mom)                                        # :     ...new-form...
    lookR2N <- base::cbind(lookR2N, refDF)                                                                               # : bind ref-form sub-tibble to ref-form overall tibble
    lookN2R <- base::cbind(lookN2R, newDF)                                                                               # :     ...new-form...
  }                                                                                                                      # END
  labs  <- base::list(base::c("raw", ptp::p0("delta(m=", 2:max.m, ")")), ptp::p0("pm.", 1:max.m))                        # row and column labels for power-moment matrices
  rMoms <- nMoms <- base::matrix(NA, nrow = max.m, ncol = max.m, dimnames = labs)                                        # initialize power-moment matrices
  momsR <- ptp::pwr_moms_from_freqs(lookR2N$x, lookR2N$n, max.m)                                                         # vector of max.m power moments for ref-form [x] distribution
  momsN <- ptp::pwr_moms_from_freqs(lookN2R$x, lookN2R$n, max.m)                                                         #                                ...new-form...
  for (row in 1:max.m) {                                                                                                 # FOR each matrix row
    if (row == 1) {                                                                                                      # : IF for the first row
      rMoms[1, ] <- momsR                                                                                                # : : store all power-moments
      nMoms[1, ] <- momsN                                                                                                # : :   ...
    } else {                                                                                                             # : ELSE
      rMoms[row, ] <- ptp::pwr_moms_from_freqs(lookR2N$x, lookR2N[[ptp::p0("n.m", row)]], max.m)                         # : : calculate and store up to the row-th power moment
      nMoms[row, ] <- ptp::pwr_moms_from_freqs(lookN2R$x, lookN2R[[ptp::p0("n.m", row)]], max.m)                         # : :   ...
      rMoms[row, ] <- rMoms[row, ] - momsR                                                                               # : : convert to the delta from raw
      nMoms[row, ] <- nMoms[row, ] - momsN                                                                               # : :   ...
    }                                                                                                                    # : END IF
  }                                                                                                                      # END FOR
  ref <- tibble::tibble(x = x.ref, x.raw = ptp::ctt_convert_eqp(x.ref, lookR2N, 0))                                      # create ref-form equated-scores data frame
  new <- tibble::tibble(x = x.new, x.raw = ptp::ctt_convert_eqp(x.new, lookN2R, 0))                                      # create new-form equated-scores data frame
  for (mom in m) {                                                                                                       # FOR each degree of power-moments to match
    currR <- tibble::tibble(x = ptp::ctt_convert_eqp(x.ref, lookR2N, mom))                                               # : create ref-to-new form equated scores tibble with the current power-moment
    currN <- tibble::tibble(x = ptp::ctt_convert_eqp(x.ref, lookN2R, mom))                                               # : create new-to-ref form equated scores tibble with the current power-moment
    base::colnames(currR) <- ptp::p0("x.m", mom)                                                                         # : rename ref-to-new form equated x variable
    base::colnames(currN) <- ptp::p0("x.m", mom)                                                                         # : rename new-to-ref form equated x variable
    ref <- base::cbind(ref, currR)                                                                                       # : bind ref-to-new form results
    new <- base::cbind(new, currN)                                                                                       # : bind new-to-ref form results
  }                                                                                                                      # END FOR
  base::list(test = test, prefix = prefix, m = max.m, lookup.R2N = lookR2N, lookup.N2R = lookN2R, x.R2N = ref, x.N2R = new, ref.pms = rMoms, new.pms = nMoms)
}

#' @encoding UTF-8
#' @family ctt
#' @family sim
#' @family equating
#' @family equipercentile_equating
#' @title Conduct Equivalent Groups Equipercentile Equating of Total Raw Scores with Non-presmoothed an Loglinear-Presmoothed Frequency Distributions and Linear Interpolation of Percentile Ranks
#' @inheritParams sim_xs
#' @inheritParams ctt_eqp_equate
#' @return The return value of \code{\link{eqp_equate}}.
#' @export
sim_ctt_eqp_equate <- function(test = NULL, prefix = NULL, ni = 50, np = 10000, rt = 1, mt = c(0, 0), st = c(1, 1), gt = c(0, 0), rb = 0.95, mb = c(-0.1, 0.1), sb = c(1, 1), gb = c(-0.1, 0.1), D = 1.702, m = 3, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "xpl", 1)
  test <- ptp::.test(test, "xpl", 1)
  ptp::say("Generate IRT parameters, generate item responses, and perform an equipercentile equating")                                # user update
  D  <- ptp:::D_value(D)                                                                                                              # validate arg
  xs <- ptp::sim_xs(ni = ni, np = np, rt = rt, mt = mt, st = st, gt = gt, rb = rb, mb = mb, sb = sb, gb = gb, D = D, .quiet = .quiet) # simulate total raw scores
  xr <- ptp::atoms(xs$x1)                                                                                                             # extract ref-form total raw scores
  xn <- ptp::atoms(xs$x2)                                                                                                             # extract new-form total raw scores
  y  <- ptp::ctt_eqp_equate(xr, xn, m = m, test = test, prefix = prefix)                                                              # equate the total raw scores
  base::c(y, base::list(settings = base::list(ni = ni, np = np, rt = rt, mt = mt, st = st, gt = gt, rb = rb, mb = mb, sb = sb, gb = gb, D = D, m = m)))
}

#' @encoding UTF-8
#' @family ctt
#' @family equating
#' @family plot_equating
#' @family equipercentile_equating
#' @title Plot Results of Simple Equipercentile Equating
#' @param x The result of a call to \code{\link{eqp_equate}} or \code{\link{sim_ctt_eqp_equate}}.
#' @inheritParams polish_plot
#' @inheritParams process_plots
#' @return `NULL` (called for the side effect of building and saving plots)
#' @export
plot_ctt_eqp_equate <- function(x, border = "black", save = TRUE, print = FALSE, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "equating_plots", dev = "png", dpi = 300, sub = NULL, cap = NULL, .quiet = F) {
  if (!.quiet) {ptp::say("Build and process equipercentile equating plots")}                                             # user update
  prefix <- x$prefix                                                                                                     # get the plot file name prefix
  cap    <- ptp::.cap(x$test)                                                                                            # plot caption
  suffs  <- ptp::p0(".", base::c("raw", ptp::p0("m", 2:x$m)))                                                            # variable suffixes
  exX    <- ggplot2::expansion(mult = 0.02, add = 0)                                                                     # x-axis expansion for ggplot
  exY    <- ggplot2::expansion(mult = 0.05, add = 0)                                                                     # y-axis expansion for ggplot
  xLab   <- ptp::.lab(x)                                                                                                 # total raw score variable label
  yLab   <- ptp::.lab(n)                                                                                                 # frequency label
  MLab   <- 2:x$m                                                                                                        # power moment labels
  mLab   <- base::c("None", MLab)                                                                                        #   ...add no smoothing label
  MLab   <- base::factor(MLab, levels = MLab, ordered = T)                                                               # power moment labels as ordered factor
  mLab   <- base::factor(mLab, levels = mLab, ordered = T)                                                               #   ...add no smoothing label
  nm     <- ptp::N(mLab)                                                                                                 # number of power moment labels
  nvars  <- ptp::p0("n", suffs)                                                                                          # frequency variable names
  minx   <- 0                                                                                                            # min total raw score value
  maxx   <- ptp::fork("settings" %in% colnames(x),                                                                       # IF there are settings
                      x$settings$ni,                                                                                     # > max total raw score equals the number of items
                      ptp::max0(ptp::atoms(x$lookup.R2N$x), ptp::atoms(x$lookup.N2R$x)))                                 # > ELSE infer max total raw score as max observed total raw score
  maxn   <- ptp::max0(ptp::atoms(x$lookup.R2N[ , nvars]), ptp::atoms(x$lookup.N2R[ , nvars]))                            # max frequency value
  xlims  <- base::c(minx, maxx)                                                                                          # x limits
  nlims  <- base::c(0   , maxn)                                                                                          # frequency limits
  plims  <- base::c(0   , 1   )                                                                                          # percentile rank limits limits
  xbrks  <- ptp::xbrks(maxx)                                                                                             # total raw score breaks
  nbrks  <- ptp::nbrks(maxn)                                                                                             # frequency breaks
  pbrks  <- ptp::pbrks()                                                                                                 # probability breaks breaks
  raw_ns <- function(form) {                                                                                             # FUNCTION to build raw frequency plots
    lab <- ptp::p0(form, ptp::.lab(n.raw))                                                                               # : plot title
    d <- ptp::fork(form == "Reference", x$lookup.R2N, x$lookup.N2R)                                                      # : data frame to use for building plot data
    d <- tibble::tibble(x = d$x, y = d$n.raw)                                                                            # : reduce to the needed data
    p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y))                                                                  # : init the plot
    p <- p + ggplot2::geom_col(color = "white", fill = ptp::ptp_colors(1), na.rm = T)                                    # : add column geometry
    p <- p + ggplot2::scale_x_continuous(name = xLab, breaks = xbrks, limits = xlims, expand = exX)                      # : set the x-axis
    p <- p + ggplot2::scale_y_continuous(name = yLab, breaks = nbrks, limits = nlims, expand = exY)                      # : set the y-axis
    ptp::polish_plot(p, lab = lab, border = border, sub = sub, cap = cap, .quiet = .quiet)                               # : polish the plot appearance and return it
  }                                                                                                                      # END FUNCTION
  all_ns <- function(form) {                                                                                             # FUNCTION to build raw frequency plots
    lab <- ptp::p0(form, ptp::.lab(n.raw.smooth))                                                                        # : plot title
    d   <- ptp::fork(form == "Reference", x$lookup.R2N, x$lookup.N2R)                                                    # : data frame to use for building plot data
    nr  <- base::nrow(d)                                                                                                 # : number of data rows
    d   <- tibble::tibble(x = base::rep(d$x, times = nm), y = ptp::atoms(d[ , nvars]),                                   # : x = [x]s, y = frequencies,
                          `Degree of\nLoglinear\nPresmoothing` = base::rep(mLab, each = nr))                             # :   ...other aes = degree of smoothing
    p   <- ggplot2::ggplot(d , ggplot2::aes(x = x, y = y, color    = `Degree of\nLoglinear\nPresmoothing`,               # : init the plot, set color aesthetic
                                            shape    = `Degree of\nLoglinear\nPresmoothing`,               # :   ...and shape aesthetic
                                            linetype = `Degree of\nLoglinear\nPresmoothing`))              # :   ...and linetype aesthetic
    p <- p + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T)                                                   # : add a point geometry
    p <- p + ggplot2::geom_line(linewidth = 0.4, na.rm = T)                                                              # : add a line geometry
    p <- p + ggplot2::scale_x_continuous(name = xLab, breaks = xbrks, limits = xlims, expand = exX)                      # : set the x-axis scale
    p <- p + ggplot2::scale_y_continuous(name = yLab, breaks = nbrks, limits = nlims, expand = exY)                      # : set the y-axis scale
    p <- p + ggplot2::scale_color_manual(values = ptp::ptp_colors(nm))                                                   # : set the color scale
    p <- p + ggplot2::scale_linetype_manual(values = base::c(0, ptp::ptp_linetypes(nm - 1)))                             # : set the linetype scale
    p <- p + ggplot2::scale_shape_manual(values = base::c(ptp::ptp_shapes(1), base::rep(NA, nm - 1)),                    # : set the shape scale
                                         guide  = ggplot2::guide_legend(override.aes = base::list(size = 1)))            # :   ...and override the size in the legend
    ptp::polish_plot(p, lab = lab, border = border, sub = sub, cap = cap, .quiet = .quiet )                              # : polish the plot appearance and return it
  }                                                                                                                      # END FUNCTION
  all_ps <- function(form) {                                                                                             # FUNCTION to build raw frequency plots
    lab   <- ptp::p0(form, ptp::.lab(pr.raw.smooth))                                                                     # : plot title
    yLab  <- ptp::.lab(pr)                                                                                               # : y-axis title
    d     <- ptp::fork(form == "Reference", x$lookup.R2N, x$lookup.N2R)                                                  # : data frame to use for building plot data
    nr    <- base::nrow(d)                                                                                               # : number of data rows
    pVars <- ptp::p0("pr" , suffs)                                                                                       # : percentile rank variable naems
    d     <- tibble::tibble(x = base::rep(d$x, times = nm), y = ptp::atoms(d[ , pVars]   ),                              # : x = [x]s, y = percentile ranks,
                            `Degree of\nLoglinear\nPresmoothing`  = base::rep(mLab, each = nr))                          # :   ...aes = degree of smoothing
    p <- ggplot2::ggplot(d , ggplot2::aes(x = x, y = y, color     = `Degree of\nLoglinear\nPresmoothing`,                # : init the plot, set color aesthetic
                                          shape     = `Degree of\nLoglinear\nPresmoothing`,                # :   ...and shape aesthetic
                                          linetype  = `Degree of\nLoglinear\nPresmoothing`))               # :   ...and linetype aesthetic
    p <- p + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T)                                                   # : add a point geometry
    p <- p + ggplot2::geom_line(linewidth = 0.4, na.rm = T)                                                              # : add a line geometry
    p <- p + ggplot2::scale_x_continuous(name = xLab, breaks = xbrks, limits = xlims, expand = exX)                      # : set the x-axis scale
    p <- p + ggplot2::scale_y_continuous(name = yLab, breaks = pbrks, limits = plims, expand = exY)                      # : set the y-axis scale
    p <- p + ggplot2::scale_color_manual(values = ptp::ptp_colors(nm))                                                   # : set the color scale
    p <- p + ggplot2::scale_linetype_manual(values = base::c(0, ptp::ptp_linetypes(nm - 1)))                             # : set the linetype scale
    p <- p + ggplot2::scale_shape_manual(values = base::c(ptp::ptp_shapes(1), base::rep(NA, nm - 1)),                    # : set the shape scale
                                         guide  = ggplot2::guide_legend(override.aes = base::list(size = 1)))            # :   ...and override the size in the legend
    ptp::polish_plot(p, lab = lab, border = border, sub = sub, cap = cap, .quiet = .quiet )                              # : polish the plot appearance and return it
  }                                                                                                                      # END FUNCTION
  all_ds <- function(form) {                                                                                             # FUNCTION to build raw frequency plots
    lab   <- ptp::p0(form, ptp::.lab(pr.delta))                                                                          # : plot title
    yLab  <- ptp::.lab(d.pr)                                                                                             # : y-axis title
    dVars <- ptp::p0("dpr", suffs)[2:nm]                                                                                 # : delta PR variable names
    d     <- ptp::fork(form == "Reference", x$lookup.R2N, x$lookup.N2R)                                                  # : data frame to use for building plot data
    nr    <- base::nrow(d)                                                                                               # : number of data rows
    d     <- tibble::tibble(x = base::rep(d$x, times = nm - 1),  y = ptp::atoms(d[ , dVars]),                            # : x = [x]s, y = frequencies,
                            `Degree of\nLoglinear\nPresmoothing` = base::rep(MLab, each = nr))                           # :   ...aes = degree of smoothing
    maxd  <- ptp::max0(base::abs(d$y))                                                                                   # : maximum delta value
    dlims <- base::c(-maxd, maxd)                                                                                        # : delta limits
    dbrks <- ptp::tbrks(-maxd, maxd)                                                                                     # : delta breaks
    p <- ggplot2::ggplot(d , ggplot2::aes(x = x, y = y, color    = `Degree of\nLoglinear\nPresmoothing`,                 # : init the plot, set color aesthetic
                                          linetype = `Degree of\nLoglinear\nPresmoothing`))                # :   ...and linetype aesthetic
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "black", linewidth = 0.2)                                       # : add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(linewidth = 0.4, na.rm = T)                                                              # : add a line geometry
    p <- p + ggplot2::scale_x_continuous(name = xLab, breaks = xbrks, limits = xlims, expand = exX)                      # : set the x-axis scale
    p <- p + ggplot2::scale_y_continuous(name = yLab, breaks = dbrks, limits = dlims, expand = exY)                      # : set the y-axis scale
    p <- p + ggplot2::scale_color_manual(values = ptp::ptp_colors(nm - 1))                                               # : set the color scale
    p <- p + ggplot2::scale_linetype_manual(values = ptp::ptp_linetypes(nm - 1))                                         # : set the linetype scale
    ptp::polish_plot(p, lab = lab, border = border, sub = sub, cap = cap, .quiet = .quiet)                               # : polish the plot appearance and return it
  }                                                                                                                      # END FUNCTION
  eq_x <- function(form) {                                                                                               # FUNCTION to equating plots
    lab   <- ptp::p0(form, .lab(eq.vs.raw), xLab)                                                                        # : plot title
    yLab  <- ptp::p0("equated "  , xLab)                                                                                 # : y-axis title
    xLab  <- ptp::p0("unequated ", xLab)                                                                                 # : x-axis title
    eVars <- ptp::p0("x", suffs)                                                                                         # : [x] variables
    d     <- ptp::fork(form == "Reference", x$lookup.R2N, x$lookup.N2R)                                                  # : data frame to use for building plot data
    nr    <- base::nrow(d)                                                                                               # : number of data rows
    d     <- tibble::tibble(x = base::rep(d$x, times = nm), y = ptp::atoms(d[ , eVars]  ),                               # : x = [x]s, y = frequencies,
                            `Degree of\nLoglinear\nPresmoothing` = base::rep(mLab, each = nr))                            # :   ...aes = degree of smoothing
    p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y, color    = `Degree of\nLoglinear\nPresmoothing`,                  # : init the plot, set color aesthetic
                                         shape    = `Degree of\nLoglinear\nPresmoothing`,                  # :   ...and shape aesthetic
                                         linetype = `Degree of\nLoglinear\nPresmoothing`))                 # :   ...and linetype aesthetic
    p <- p + ggplot2::geom_abline(slope = 1, intercept = 0, color = "black", linewidth = 0.2)                            # : add an identity reference line
    p <- p + ggplot2::geom_point(size = 1.25, stroke = 0.3, na.rm = T)                                                   # : add a point geometry
    p <- p + ggplot2::geom_line(linewidth = 0.4, na.rm = T)                                                              # : add a point geometry
    p <- p + ggplot2::scale_x_continuous(name = xLab, breaks = xbrks, limits = xlims, expand = exX)                      # : set the x-axis scale
    p <- p + ggplot2::scale_y_continuous(name = yLab, breaks = xbrks, limits = xlims, expand = exX)                      # : set the y-axis scale
    p <- p + ggplot2::scale_color_manual(values = ptp::ptp_colors(nm))                                                   # : set the color scale
    p <- p + ggplot2::scale_linetype_manual(values = base::c(0, ptp::ptp_linetypes(nm - 1)))                             # : set the linetype scale
    p <- p + ggplot2::scale_shape_manual(values = base::c(ptp::ptp_shapes(1), base::rep(NA, nm - 1)),                    # : set the shape scale
                                         guide  = ggplot2::guide_legend(override.aes = base::list(size = 1)))            # :   ...and override the size in the legend
    ptp::polish_plot(p, lab = lab, border = border, sub = sub, cap = cap, .quiet = .quiet)                               # : polish the plot appearance and return it
  }                                                                                                                      # END FUNCTION
  p <- base::list(`reference-form raw freqs`  = raw_ns("Reference"), `new-form raw freqs`  = raw_ns("New"),              # build and store all plots
                  `reference-form all freqs`  = all_ns("Reference"), `new-form all freqs`  = all_ns("New"),
                  `reference-form PRs`        = all_ps("Reference"), `new-form PRs`        = all_ps("New"),
                  `reference-form delta(PRs)` = all_ds("Reference"), `new-form delta(PRs)` = all_ds("New"),
                  `reference-form scores`     = eq_x(  "Reference"), `new-form scores`     = eq_x(  "New"))
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
}

#' @encoding UTF-8
#' @family ctt
#' @family sim
#' @family equating
#' @family plot_equating
#' @family equipercentile_equating
#' @title Simulate and Plot Results of Equipercentile Equating
#' @inheritParams sim_ctt_eqp_equate
#' @inheritParams plot_ctt_eqp_equate
#' @return The result of calling \code{\link{sim_ctt_eqp_equate}}.
#' @export
plot_sim_ctt_eqp_equate <- function(test = NULL, prefix = NULL, ni = 50, np = 10000, rt = 1, mt = c(0, 0), st = c(1, 1), gt = c(0, 0), rb = 0.95, mb = c(-0.1, 0.1), sb = c(1, 1), gb = c(-0.1, 0.1), D = 1.702, m = 3, border = "black", save = TRUE, print = FALSE, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "equating_plots", dev = "png", dpi = 300, sub = NULL, cap = NULL, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "xpl", 1)
  test <- ptp::.test(test, "xpl", 1)
  x <- ptp::sim_ctt_eqp_equate(test = test, prefix = prefix, ni = ni, np = np, rt = rt, mt = mt, st = st, gt = gt, rb = rb, mb = mb, sb = sb, gb = gb, D = D, m = m, .quiet = .quiet)
  ptp::plot_ctt_eqp_equate(x, border = border, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet)
}
