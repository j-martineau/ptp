#' @encoding UTF-8
#' @family equating_helpers
#' @title Convert Total Raw Scores (\eqn{ X }) from One Form to Equated Scores to the Scale of Another
#' @param x Vector of unequated underlying scores.
#' @param lookup An equating lookup table.
#' @param m The number of power-moments to matched in smoothing score frequencies for equating.
#' @return A vector of equated underlying scores.
#' @export
ctt_mc_convert_equipercentile <- function(x, lookup, m) {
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
#' @family equating_helpers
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
percentile_ranks_from_freqs <- function(x, n) {
  N <- ptp::sum0(n)                                                                                                      # number of cases
  i <- 1:ptp::N(n)                                                                                                       # vector of positions in [n]
  p <- base::sapply(i, function(x) {(0.5 * n[x] + ptp::fork(x == 1, 0, ptp::sum0(n[1:(x - 1)]))) / N})                   # calculate percentile rank for each element of n
  tibble::tibble(x = i - 1, n = n, pr = p)
}

#' @encoding UTF-8
#' @family equating_helpers
#' @title Linear Interpolation of Equated Total Raw Scores (\eqn{ x }) Using Percentile Ranks
#' @param x A numeric vector of total raw scores (\eqn{ x }) to be equated from the scale of one form to another.
#' @param from A data frame of total raw scores and associated percentile ranks on the form to be equated from.
#' @param to A data frame of total raw scores and associated percentile ranks on the form to be equated to.
#' @return A vector of total raw scores converted from the scale of the `from` data frame onto the scale of the `to` data frame via linear interpolation of percentile ranks on the two scales.
#' @export
linear_interpolation_from_percentile_ranks <- function(x, from, to) {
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
  }                                                                                                                      # END FOR
  y
}

#' @encoding UTF-8
#' @family ctt
#' @family equating
#' @family equipercentile_equating
#' @title Conduct an Equivalent-Groups Equipercentile Equating of Total Raw Scores
#' @description Conducts an equipercentile equating using the \code{\link[SNSequate:loglin.smooth]{SNSequate::loglin.smooth}} function for loglinear presmoothing of total raw score (\eqn{ x }) frequency distributions.
#' @param x.ref A vector of total raw scores scores on the reference form (\eqn{ x_{ ref } }).
#' @param x.new A vector of underlying scores on the new form (\eqn{ x_{ new } }).
#' @param m Integer scalar maximum number of power moments which should be preserved in loglinear-smoothed frequency distributions of \eqn{ x } scores.
#' @param ni Optional integer scalar number of items.
#' @inheritParams plotting_args
#' @return A four-element list with structure
#' ```
#'   $ test        Character scalar test name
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
ctt_equipercentile_equate <- function(x.ref, x.new, m = 3, quiet = F, plot = T, border = "black", dir = getwd(), sub.dir = "Equipercentile_Equating", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, ni = NULL) {
  ptp::say("Perform an equipercentile equating")                                                                                                                   # user update
  max.m     <- m                                                                                                                                                   # max moments to match
  m         <- 2:m                                                                                                                                                 # all moments to match
  xRefs     <- base::sort(base::unique(x.ref))                                                                                                                     # sorted, unique ref-form [x]s
  xNews     <- base::sort(base::unique(x.new))                                                                                                                     #             ...new-form...
  xRefs     <- xRefs[!base::is.na(xRefs)]                                                                                                                          # reduce to non-missing
  xNews     <- xNews[!base::is.na(xNews)]                                                                                                                          # ...
  lookR2N   <- tibble::as_tibble(base::table(x.ref))                                                                                                               # get a table of ref-form [x]s
  lookN2R   <- tibble::as_tibble(base::table(x.new))                                                                                                               #             ...new-form...
  base::colnames(lookR2N) <- base::c("x", "n")                                                                                                                     # rename columns
  base::colnames(lookN2R) <- base::c("x", "n")                                                                                                                     # ...
  lookR2N$x <- base::as.numeric(lookR2N$x)                                                                                                                         # coerce results for matching
  lookN2R$x <- base::as.numeric(lookN2R$x)                                                                                                                         # ...
  nRef      <- ptp::sum0(lookR2N$n)                                                                                                                                # number of unique ref-form [x]s
  nNew      <- ptp::sum0(lookN2R$n)                                                                                                                                #               ...new-form...
  lookR2N   <- ptp::percentile_ranks_from_freqs(lookR2N$x, lookR2N$n)                                                                                              # initialize ref-form percentile rank sub-tibble for overall lookup tibble
  lookN2R   <- ptp::percentile_ranks_from_freqs(lookN2R$x, lookN2R$n)                                                                                              #         ...new-form...
  lookR2N   <- dplyr::mutate(lookR2N, x.raw = ptp::linear_interpolation_from_percentile_ranks(lookR2N$x, lookR2N, lookN2R))                                        # initialize equated ref-to-new form [x] sub-tibble for overall lookup tibble
  lookN2R   <- dplyr::mutate(lookN2R, x.raw = ptp::linear_interpolation_from_percentile_ranks(lookN2R$x, lookN2R, lookR2N))                                        #                 ...new-to-ref...
  base::colnames(lookR2N) <- base::c("x", "n.raw", "pr.raw", "x.raw")                                                                                              # rename the variables
  base::colnames(lookN2R) <- base::c("x", "n.raw", "pr.raw", "x.raw")                                                                                              # ...
  for (mom in m) {                                                                                                                                                 # FOR each max moment of presmoothing
    llRef <- ptp::atoms(SNSequate::loglin.smooth(scores = lookR2N$n.raw, degree = mom, design = "EG")$sp.est) * nRef                                               # : calculate ref-form smoothed frequencies
    llNew <- ptp::atoms(SNSequate::loglin.smooth(scores = lookN2R$n.raw, degree = mom, design = "EG")$sp.est) * nNew                                               # :        ...new-form...
    llRef <- ptp::percentile_ranks_from_freqs(lookR2N$x, llRef)                                                                                                    # : calculate ref-form smoothed percentile ranks
    llNew <- ptp::percentile_ranks_from_freqs(lookN2R$x, llNew)                                                                                                    # :        ...new-form...
    eqRef <- ptp::linear_interpolation_from_percentile_ranks(llRef$x, llRef, llNew)                                                                                # : linearly interpolate ref to new form equated scores
    eqNew <- ptp::linear_interpolation_from_percentile_ranks(llNew$x, llNew, llRef)                                                                                # :                   ...new to ref...
    refDF <- tibble::tibble(n = llRef$n, pr = llRef$pr, dpr = pr - lookR2N$pr.raw, eq = eqRef)                                                                     # : new sub-tibble of equated ref-form variables
    newDF <- tibble::tibble(n = llNew$n, pr = llNew$pr, dpr = pr - lookN2R$pr.raw, eq = eqNew)                                                                     # :                        ...new-form...
    base::colnames(refDF) <- ptp::p0(base::c("n.m", "pr.m", "dpr.m", "x.m"), mom)                                                                                  # : rename ref-form sub-tibble variables to indicate number of power moments to match
    base::colnames(newDF) <- ptp::p0(base::c("n.m", "pr.m", "dpr.m", "x.m"), mom)                                                                                  # :     ...new-form...
    lookR2N <- base::cbind(lookR2N, refDF)                                                                                                                         # : bind ref-form sub-tibble to ref-form overall tibble
    lookN2R <- base::cbind(lookN2R, newDF)                                                                                                                         # :     ...new-form...
  }                                                                                                                                                                # END
  labs  <- base::list(base::c("raw", ptp::p0("delta(m=", 2:max.m, ")")), ptp::p0("pm.", 1:max.m))                                                                  # row and column labels for power-moment matrices
  rMoms <- nMoms <- base::matrix(NA, nrow = max.m, ncol = max.m, dimnames = labs)                                                                                  # initialize power-moment matrices
  momsR <- ptp::power_moments_from_freqs(lookR2N$x, lookR2N$n, max.m)                                                                                              # vector of max.m power moments for ref-form [x] distribution
  momsN <- ptp::power_moments_from_freqs(lookN2R$x, lookN2R$n, max.m)                                                                                              #                                ...new-form...
  for (row in 1:max.m) {                                                                                                                                           # FOR each matrix row
    if (row == 1) {                                                                                                                                                # : IF for the first row
      rMoms[1, ] <- momsR                                                                                                                                          # : : store all power-moments
      nMoms[1, ] <- momsN                                                                                                                                          # : :   ...
    } else {                                                                                                                                                       # : ELSE
      rMoms[row, ] <- ptp::power_moments_from_freqs(lookR2N$x, lookR2N[[ptp::p0("n.m", row)]], max.m)                                                              # : : calculate and store up to the row-th power moment
      nMoms[row, ] <- ptp::power_moments_from_freqs(lookN2R$x, lookN2R[[ptp::p0("n.m", row)]], max.m)                                                              # : :   ...
      rMoms[row, ] <- rMoms[row, ] - momsR                                                                                                                         # : : convert to the delta from raw
      nMoms[row, ] <- nMoms[row, ] - momsN                                                                                                                         # : :   ...
    }                                                                                                                                                              # : END IF
  }                                                                                                                                                                # END FOR
  ref <- tibble::tibble(x = x.ref, x.raw = ptp::ctt_mc_convert_equipercentile(x.ref, lookR2N, 0))                                                                  # create ref-form equated-scores data frame
  new <- tibble::tibble(x = x.new, x.raw = ptp::ctt_mc_convert_equipercentile(x.new, lookN2R, 0))                                                                  # create new-form equated-scores data frame
  for (mom in m) {                                                                                                                                                 # FOR each degree of power-moments to match
    currR <- tibble::tibble(x = ptp::ctt_mc_convert_equipercentile(x.ref, lookR2N, mom))                                                                           # : create ref-to-new form equated scores tibble with the current power-moment
    currN <- tibble::tibble(x = ptp::ctt_mc_convert_equipercentile(x.ref, lookN2R, mom))                                                                           # : create new-to-ref form equated scores tibble with the current power-moment
    base::colnames(currR) <- ptp::p0("x.m", mom)                                                                                                                   # : rename ref-to-new form equated x variable
    base::colnames(currN) <- ptp::p0("x.m", mom)                                                                                                                   # : rename new-to-ref form equated x variable
    ref <- base::cbind(ref, currR)                                                                                                                                 # : bind ref-to-new form results
    new <- base::cbind(new, currN)                                                                                                                                 # : bind new-to-ref form results
  }                                                                                                                                                                # END FOR
  x <- base::list(m = max.m, lookup.R2N = lookR2N, lookup.N2R = lookN2R, x.R2N = ref, x.N2R = new, ref.pms = rMoms, new.pms = nMoms)                               # store the return value
  if (plot) {                                                                                                                                                      # IF a plot is requested
    ni   <- ptp::fork(base::is.null(ni), ptp::max0(x.ref, x.new), ni)                                                                                              # : number of items
    sim  <- ptp::caller() == "sim_ctt_mc_eqp_equate"                                                                                                               # : whether this is known to be a simulatio
    test <- ptp::p0("MC Test with ", ni, " items")                                                                                                                 # : build test name
    abb  <- ptp::p0("MC west with ", ni, " items")                                                                                                                 # : build test abbreviation
    test <- ptp::fork(!sim, test, ptp::p0("Simulated ", test, " (simulated via 2PL IRT)"))                                                                         # : if simulated, append to test name
    abb  <- ptp::fork(!sim, abb , ptp::p0(abb, " (sim via 2PL)"))                                                                                                  # : if simulated, append to test abbreviation
    ptp::plot_ctt_equate_equipercentile(test, abb, x, quiet = quiet, border = border, dir = dir, sub.dir = sub.dir, cex = cex, h = h, w = w, dev = dev, dpi = dpi) # : plot the equating results
  }                                                                                                                                                                # END IF
  x
}
