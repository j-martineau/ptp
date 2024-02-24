#' @encoding UTF-8
#' @family ctt_mc
#' @title Calculate Classical Test Theory (CTT) Statistics
#' @description Calculate CTT statistics for an `ni`-item multiple-choice test as simulated via \code{\link{sim_mc}} or \code{\link{}}.
#' @param x The result of a call to \code{\link{sim_ctt_mc}}, \code{\link{sim_ctt_problems}}, or one of its associated `add_xxxx` functions.
#' @param m Integer scalar number of moments to match in calculating frequency distributions.
#' @inheritDotParams plotting_args
#' @return A list of the following structure
#' ```
#'   $ x              The argument of this function
#'   $ n              Data frame of total raw score frequencies
#'     $ x              total raw score
#'     $ n              total raw score observed frequency
#'   $ p              Vector of [ni] item p-values (mean item scores)
#'   $ rpb            Vector of [ni] item-score to corrected total point-biserial (pbis) correlations
#'   $ rb             Vector of [ni] item-score to corrected total score biserial (bis) correlations
#'   $ n.opt          An [ni] x [no + 2] matrix of item-response frequencies (see note)
#'   $ p.opt          An [ni] x [no + 2] matrix of item-response frequencies as proportions
#'   $ rpb.opt        An [ni] x [no + 2] matrix of item-response to total-score pbis correlations
#'   $ rb.opt         An [ni] x [no + 2] matrix of item-response to total-score bis correlations
#'   $ p.top10        An [ni] x [no + 2] matrix of item-response proportion in top 10% of scorers
#'   $ mn.opt         An [ni] x [no + 2] matrix of means of total raw score per item response
#'   $ sd.opt         An [ni] x [no + 2] matrix of SDs of total raw score per item response
#'   $ smooths        List of [ni] matrices with [no + 2] columns of smoothed option-choice proportions
#'   $ mx             Total raw score mean
#'   $ sx             Total raw score standard deviation
#'   $ vx             Total raw score variance
#'   $ vi             Vector of [ni] item score variances
#'   $ alpha          Cronbach's alpha internal consistency reliability
#'   $ SEM            Testwide standard error of measurement calculated from alpha
#'   $ alpha.without  Vector of [ni] values of Cronbach's alpha without the item
#' ```
#' Note: The `+ 2` in `[no + 2]` accounts for omitted and not-reached response codes.
#' @export
analyze_ctt_mc <- function(x, m = 4, quiet = F, plot = T, dir = getwd(), sub.dir = "CTT_MC_Analysis", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {ptp::say("Calculate classical item statistics")}                                                          # major user update
  arg  <- x                                                                                                              # store for later so [x] can be used for total raw score
  opts <- base::c(x$options, "o"  , "n" )                                                                                # item response values
  labs <- base::c(x$options, "Omt", "NR")                                                                                # item response labels
  R    <- x$R                                                                                                            # extract the item response matrix
  X    <- x$X                                                                                                            # extract the item score matrix
  np   <- base::nrow(X)                                                                                                  # number of persons
  ni   <- base::ncol(X)                                                                                                  # number of items
  no   <- ptp::N(opts)                                                                                                   # number of response choices per item
  raws <- 0:ni                                                                                                           # all possible total raw scores
  x    <- ptp::rsums0(X)                                                                                                 # total raw score
  iTop <- x >= stats::quantile(x, 0.9)                                                                                   # index students with total raw scores in the top 10 percent
  iTop[base::is.na(iTop)] <- F                                                                                           # do not count missing values as matches
  pv   <- rxx <- rpb <- rb <- base::rep(NA, ni)                                                                          # INIT item vectors of p-values, alpha without, rpbis, and rbis
  N    <- P <- RPB <- RB <- TOP <- MN <- SD <- base::matrix(NA, nrow = ni, ncol = no, dimnames = base::list(NULL, labs)) # INIT item x response choice matrices of proportional freqs, rpbis, rbis, pTop10, meanX, sdX
  n    <- tibble::tibble(x = 0:ni)                                                                                       # create a tibble containing all possible total raw scores
  n0   <- tibble::as_tibble(base::table(x))                                                                              # create a tibble of total raw score frequencies
  base::colnames(n0) <- base::c("x", "n")                                                                                # give the resulting tibble the right variable names
  n0$x <- base::as.integer(n0$x)                                                                                         # coerce total raw score to match actual total raw score values
  n    <- dplyr::left_join(n, n0, by = dplyr::join_by(x))                                                                # join the observed frequencies to the total raw scores tibble
  n$n[base::is.na(n$n)] <- 0                                                                                             # force any missing value frequencies to zero
  vi   <- base::rep(NA, ni)                                                                                              # INIT item variance vector
  vx   <- ptp::var0(x)                                                                                                   # calculate total raw score variance
  sx   <- base::sqrt(vx)                                                                                                 # calculate total raw score SD
  mx   <- ptp::mean0(x)                                                                                                  # calculate total raw score mean
  okX  <- !base::is.na(x) & !base::is.nan(x)                                                                             # : logically index non-NA total raw score values
  for (i in 1:ni) {                                                                                                      # FOR each item
    ptp::say(".")                                                                                                        # : minor user update
    ri     <- R[ , i]                                                                                                    # : extract the item response vector
    xi     <- X[ , i]                                                                                                    # : extract the item score vector
    okI    <- !base::is.na(xi   ) & !base::is.nan(xi   )                                                                 # : logically index non-NA item score values
    okBoth <- okX & okI                                                                                                  # : logically index complete cases
    vi[ i] <- ptp::var0(xi)                                                                                              # : calculate and store item variance
    pv[ i] <- ptp::mean0(xi)                                                                                             # : calculate and store the item p-value
    rb[ i] <- polycor::polyserial(x[okBoth], base::factor(xi[okBoth], levels = 0:1, ordered = T))                        # : calculate and store the item biserial correlation
    rpb[i] <- ptp::cor0(x[okBoth], xi[okBoth])                                                                           # : calculate and store the item point-biserial correlation
    for (j in 1:no) {                                                                                                    # : FOR each option
      opt       <- opts[j]                                                                                               # : : get the option value
      iMatch    <- ri == opt                                                                                             # : : : logically index not reached persons for the item
      iMatch[base::is.na(iMatch)] <- F                                                                                   # : : : do not count not-reached responses as matched
      xMatch    <- iMatch / 1                                                                                            # : : score the match as 0/1
      xTop      <- xMatch[iTop & okX]                                                                                    # : : extract item scores of the top 10 percent
      N[  i, j] <- ptp::N(base::which(iMatch))                                                                           # : : store the frequency of choosing this option for this item
      P[  i, j] <- N[i, j] / np                                                                                          # : : store the proportional frequency of choosing this option for this item
      RB[ i, j] <- polycor::polyserial(x[okX], base::factor(xMatch[okX], levels = 0:1, ordered = T))                     # : : store the option biserial correlation
      RPB[i, j] <- stats::cor(x[okX], xMatch[okX])                                                                       # : : store the option point-biserial correlations
      TOP[i, j] <- base::mean(xTop, na.rm = T)                                                                           # : : store proportional frequency of the top 10 percent choosing this option for this item
      MN[ i, j] <- base::mean(x[okX & iMatch], na.rm = T)                                                                # : : store the mean corrected total raw score for examinees choosing this option for this item
      SD[ i, j] <- stats::sd( x[okX & iMatch], na.rm = T)                                                                # : : store the standard deviation of corrected total raw score for examinees choosing this option for this item
    }                                                                                                                    # : END FOR
  }                                                                                                                      # END FOR
  names <- base::c("x", labs)                                                                                            # variable names for smoothed curves tibble
  tmp   <- base::matrix(NA, nrow = ni + 1, ncol = no + 1, dimnames = base::list(NULL, names))                            # create template matrix with the right dimension and column names for a smoothed curves tibble
  tmp   <- tibble::as_tibble(tmp)                                                                                        # convert the template to a tibble
  tmp[ , 1] <- raws                                                                                                      # store vector of attainable total raw scores in first column of the template
  smooths   <- NULL                                                                                                      # initialize a container for smoothed option proportion curves
  for (i in 1:ni) {                                                                                                      # FOR each item
    smooth <- tmp                                                                                                        # : copy the template
    itemR  <- R[ ,  i]                                                                                                   # : extract the item responses
    rxx[i] <- ((ni - 1) / (ni - 2)) * (1 - base::sum(vi[-i], na.rm = T) / ptp::var0(x - X[, i]))                         # : calculate and store Cronbach's alpha without this item
    for (raw in raws) {                                                                                                  # : FOR each possible total raw score value
      rawMatch  <- x == raw                                                                                              # : : index matching total raw scores
      rawMatch[base::is.na(rawMatch)] <- F                                                                               # : : do not count missing values as matches
      responses <- itemR[rawMatch]                                                                                       # : : get item responses for examinees with matching total raw scores
      for (opt in opts) {                                                                                                # : : FOR each response option
        num      <- base::which(opts == opt)                                                                             # : : : : get the option number
        optMatch <- responses == opt                                                                                     # : : : : index matching responses
        optMatch[base::is.na(optMatch)] <- F                                                                             # : : : : do not count missing values as matches
        optProp <- base::mean(optMatch)                                                                                  # : : : calculate the proportion of examinees choosing the option
        smooth[raw + 1, num + 1] <- optProp                                                                              # : : : store the proportion in the cell specific to the item and raw score
      }                                                                                                                  # : : END FOR
    }                                                                                                                    # : END FOR
    for (opt in opts) {                                                                                                  # : FOR each option's proportion curve: smooth the curve and impose 0 as lower bound and 1 as upper bound
      num    <- base::which(opts == opt)                                                                                 # : : get the option number
      vals   <- ptp::atoms(smooth[ , num + 1])                                                                           # : : get the proportional values and convert to counts
      vals[base::is.nan(vals) | base::is.infinite(vals)] <- NA                                                           # : : replace [NaN] and infinite values with [NA]
      ok     <- base::which(!base::is.na(vals))                                                                          # : : index non-missing values for smoothing
      okVals <- vals[ok]                                                                                                 # : : subset only non-missing values
      okVals <- np * okVals                                                                                              # : : multiply the proportions by total number of persons to get counts
      okSum  <- ptp::sum0(okVals)                                                                                        # : : sum the counts
      nuv    <- ptp::N(base::unique(okVals))                                                                             # : : get the number of unique non-missing values
      if (nuv > (2 * m)) {                                                                                               # : : IF there are more more unique values than there are power moments to be matched
        okVals <- okSum * SNSequate::loglin.smooth(okVals, degree = m, design = "EG")$sp.est                             # : : : smooth the values, multiplying by sum of counts to convert proportions to counts
        vals[ok] <- okVals                                                                                               # : : : replace the non-missing values with smoothed values
      }                                                                                                                  # : : END IF
      smooth[ , num + 1] <- vals                                                                                         # : : : put the smoothed values back
    }                                                                                                                    # : END FOR
    nc <- base::ncol(smooth)                                                                                             # : number of columns
    for (r in 1:base::nrow(smooth)) {                                                                                    # : FOR each row of of the smoothed frequency data frame
      vals <- ptp::atoms(smooth[r, 2:nc])                                                                                # : : smoothed values from that row and all but the first (total raw score) column
      ok   <- !base::is.na(vals)                                                                                         # : : index non-missing values
      if (base::any(ok)) {                                                                                               # : : IF there are any non-missing values
        rsum     <- base::sum(vals[ok])                                                                                  # : : : get the row sum
        vals[ok] <- vals[ok] / rsum                                                                                      # : : : divide by the row sum to get proportions
        smooth[r, 2:nc] <- base::as.list(vals)                                                                           # : : : and substitute the proportions
      }                                                                                                                  # : : END IF
    }                                                                                                                    # : END FOR
    smooth <- ptp::named_scalar_list(smooth, "item.", i)                                                                 # : store the smoothed curves in a list
    smooths <- base::c(smooths, smooth)                                                                                  # : append to the container for smoothed curves
  }                                                                                                                      # END FOR
  alpha <- (ni / (ni - 1)) * (1 - base::sum(vi, na.rm = T) / vx)                                                         # calculate Cronbach's alpha
  SEM   <- base::sqrt(vx) * base::sqrt(1 - alpha)                                                                        # calculate SEM
  y     <- base::list(x = arg, n = n, p = pv, rpb = rpb, rb = rb, n.opt = N, p.opt = P, rpb.opt = RPB, rb.opt = RB,      # store the return value
                      p.top10 = TOP, mn.opt = MN, sd.opt = SD, smooths = smooths, mx = mx, sx = sx, vx = vx, vi = vi,    #   ...
                      alpha = alpha, SEM = SEM, alpha.without = rxx)                                                     #   ...
  if (plot) {                                                                                                            # IF a plot is requested
    test <- "Simulated MC Test (simulated via 2PL IRT)"                                                                  # : test name
    abb <- "MC test sim via 2PL"                                                                                         # : test abbreviation
    ptp::plot_ctt_mc_analysis(test, abb, y, m = m, quiet = quiet, dir = dir, sub.dir = sub.dir, cex = cex, h = h, w = w, # : plot the analysis results
                              dev = dev, dpi = dpi)                                                                      # :   ...
  }                                                                                                                      # END IF
  y
}
