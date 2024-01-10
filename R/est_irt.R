#' @encoding UTF-8
#' @family est_irt
#' @family IRT_ETX
#' @title Approximate Expected Theta-Hat Given Total Raw Score Using an Inverse Test Characteristic Curve Approach
#' @description Calculates expected \eqn{ \hat{ \theta } } at each total raw score value \eqn{ x }, or \eqn{ E \left( \hat{ \theta } | x \right) }, using the following steps:
#' \cr \cr
#' \cr STEP 1: CALCULATE BOUNDS ON \eqn{ E \left( \hat{ \theta } | x \right) }
#' \cr
#' \cr The lower bound on \eqn{ E \left( \hat{ \theta } | x \right) } is the minimum non-infinite \eqn{ \hat{ \theta } } minus half the range of non-infinite values of \eqn{ \hat { \theta } }. The upper bound is the maximum non-infinite \eqn{ \hat{ \theta } } plus half the range of non-infinite values of \eqn{ \hat { \theta } },
#' \cr \cr
#' \cr STEP 2: GENERATE 100,000 EQUALLY-SPACED BRUTE-FORCE \eqn{ \hat{ \theta } } VALUES, OR \eqn{ \hat{ \theta }_{ BF } }
#' \cr
#' \cr \eqn{ \hat{ \theta }_{ BF } } is generated as 100,000 equally-spaced values in the interval running from the lower bound to the upper bound of \eqn{ E \left( \hat{ \theta } | x \right) }.
#' \cr \cr
#' \cr STEP 3: CALCULATE \eqn{ E \left( x | \hat{ \theta }_{ BF } \right) }
#' \cr
#' \cr Calculate expected total raw score \eqn{ x } at each value of \eqn{ \hat{ \theta }_{ BF } } as
#' \cr
#' \cr \eqn{ E \left( x | \hat{ \theta }_{ BF } \right) = \sum_{ i } \left( 1 / \left( 1 + e^{ -\hat{ a }_i \left( \hat{ \theta }_{ BF } - \hat{ b }_i \right) } \right) \right) }.
#' \cr \cr
#' \cr STEP 4: APPROXIMATE \eqn{ E \left( \hat{ \theta } | x \right) }
#' \cr
#' \cr Approximate \eqn{ E \left( \hat{ \theta } | x_k \right) } at a given raw score \eqn{ x_k } as the value of \eqn{ \hat{ \theta }_{ BF } } associated with the value of \eqn{ E \left( x | \theta_{ BF } \right) } closest to \eqn{ x_k }.
#' @param X An \eqn{ n_p } (number of persons) by \eqn{ n_i } (number of items) dichotomous item score matrix.
#' @param t A vector of \eqn{ n_p } \eqn{ \hat{ \theta } } values.
#' @param a A vector of \eqn{ n_i } \eqn{ \hat{ a } } values.
#' @param b A vector of \eqn{ n_i } \eqn{ \hat{ b } } values.
#' @return A vector of \eqn{ n_p } \eqn{ E \left( \hat{ \theta } | x \right) } values.
#' @export
approx_ETX <- function(X, t, a, b) {
  x    <- ptp::atoms(base::rowSums(X, na.rm = T))                                                                        # atomic total raw scores vector
  nB   <- 100000                                                                                                         # number of brute-force cases
  nP   <- base::nrow(X)                                                                                                  # extract number of estimated thetas
  nI   <- base::ncol(X)                                                                                                  # extract number of items
  ux   <- 0:nI                                                                                                           # all possible total raw scores
  OK   <- !(base::is.na(t) | base::is.infinite(t))                                                                       # logically index non-NA, non-infinite values of theta
  tMin <- base::min(t[OK])                                                                                               # update max theta to min finite theta
  tMax <- base::max(t[OK])                                                                                               # update max theta to max finite theta
  tRng <- tMax - tMin                                                                                                    # range of non-infinite theta values
  eMin <- tMin - tRng / 5                                                                                                # expand the range by 50 percent
  eMax <- tMax + tRng / 5                                                                                                #   ...
  bt   <- base::seq(eMin, eMax, length.out = nB)                                                                         # create a vector of brute-force thetas
  bx   <- base::rep(0, nB)                                                                                               # initialize a vector of brute-force expected raw scores
  for (i in 1:nI) {bx <- bx + 1 / (1 + base::exp(-a[i] * (bt - b[i])))}                                                  # FOR each item: update the expected raw score for each brute force theta valuer
  etx <- NULL                                                                                                            # initialize a running return value (expected theta associated with unique raw scores [ux])
  for (xx in ux) {                                                                                                       # FOR each unique raw score
    dbx <- base::abs(bx - xx)                                                                                            # : get the delta between it and the vector of brute-force expected raw score
    i   <- base::which(dbx == base::min(dbx, na.rm = T))[1]                                                              # : get the index number of the first value of [dBruteX] at its minimum value
    etx <- base::c(etx, bt[i])                                                                                           # : append the matching brute force theta to the running result
  }                                                                                                                      # END FOR
  loMin <- base::min(etx) < eMin                                                                                         # there is an unreasonably low expected theta
  hiMax <- base::max(etx) > eMax                                                                                         # there is an unreasonably high expected theta
  if (loMin | hiMax) {                                                                                                   # IF either is true
    eNearMin <- ptp::fork(loMin, base::min(etx[etx > eMin]), base::min(etx))                                             # : get the next to minimum value
    eNearMax <- ptp::fork(hiMax, base::max(etx[etx < eMax]), base::max(etx))                                             # : get the next to maximum value
    pad      <- (eNearMax - eNearMin) / 10                                                                               # : calculate a pad (10% of ranger)
    if (loMin) {etx[etx <= eMin] <- base::max(eMin, eNearMin - pad)}                                                     # : IF there is a low value, use next to min minus the pad
    if (hiMax) {etx[etx >= eMax] <- base::min(eMax, eNearMax + pad)}                                                     # : IF there is a high value, use next to max plus the pad
  }                                                                                                                      # END IF
  e <- base::rep(NA_real_, nP)                                                                                           # store the [np] vector of expected thetas
  for (i in 1:base::length(ux)) {e[x == ux[i]] <- etx[i]}                                                                # FOR each total raw score: store expected theta for matching persons
  e
}

#' @encoding UTF-8
#' @family est_IRT
#' @title Prepare an Item Score Matrix for Analysis
#' @description Ensures that `rownames(X)` contain unique person IDs and `colnames(X)` contain unique item IDs.
#' @param X An \eqn{ n_p } (number of persons) by \eqn{ n_i } (number of items) matrix of dichotomous item responses.
#' @return The argument `X` with unique row names and unique column names containing, respectively, person IDs and item IDs.
#' @export
prep_X <- function(X) {
  np    <- base::nrow(X)                                                                                                 # number of persons is number of rows
  ni    <- base::ncol(X)                                                                                                 # number of items   is number of columns
  pLab  <- base::rownames(X)                                                                                             # row    names are person labels
  iLab  <- base::colnames(X)                                                                                             # column names are item   labels
  upLab <- base::unique(pLab)                                                                                            # unique person labels
  uiLab <- base::unique(iLab)                                                                                            # unique item labels
  defP  <- !base::is.null(pLab)                                                                                          # whether person labels are defined
  defI  <- !base::is.null(iLab)                                                                                          # whether item   labels are defined
  okP   <- base::length(pLab) == base::length(upLab)                                                                     # whether person labels are unique
  okI   <- base::length(iLab) == base::length(uiLab)                                                                     # whether item labels are unique
  if (!defP | !okP) {base::rownames(X) <- base::paste0("person.", 1:np)}                                                 # IF person labels are missing or non-unique, give default person labels
  if (!defI | !okI) {base::colnames(X) <- base::paste0("item."  , 1:ni)}                                                 # IF item   labels are missing or non-unique, give default item labels
  X
}

#' @encoding UTF-8
#' @family est_IRT
#' @family IRT_1PL
#' @title Estimate a Dichotomous 1PL/Rasch IRT Model
#' @description Uses \code{\link[mirt]{mirt}} to estimate the following dichotomous 1PL/Rasch IRT model: \deqn{ P \left( x_{ij} = 1 | \hat{ \theta }_j, \hat{ b }_i \right) = \left( 1 + e^{ - \left( \hat{ \theta }_j - \hat{ b }_i \right) } \right)^{ -1 }}
#' @param X An \eqn{ n_p } (number of persons) by \eqn{ n_i } (number of items) matrix of dichotomous item responses.
#' @return A 2-element list with the following structure:
#' \tabular{llll}{
#'      \tab `$ t` \tab    \tab is a vector of \eqn{ n_p } person \eqn{ \theta }-parameter estimates,         \cr
#'      \tab       \tab    \tab                                                                               \cr
#'      \tab `$ b` \tab    \tab is a vector of \eqn{ n_i } item \eqn{ b }-parameter estimates.
#' }
#' @export
est_1PL <- function(X) {
  base::cat("\nEstimate dichotomous 1PL/Rasch IRT model\n\n")                                                            # update user
  ptp::prep_X(X)                                                                                                         # prep [X] for analysis
  model <- mirt::mirt(data = X, model = 1, itemtype = "Rasch")                                                           # estimate a dichotomous Rasch model
  t <- ptp::atoms(mirt::fscores(model))                                                                                  # calculate theta values
  p <- mirt::coef(model, IRTpars = T)                                                                                    # extract item parameters
  b <- NULL                                                                                                              # start a running list of b-parameters
  for (i in 1:base::ncol(X)) {b <- base::c(b, p[[i]][1, "b"])}                                                           # add values to the running list
  base::list(t = t, b = b)                                                                                               # return the result
}

#' @encoding UTF-8
#' @family est_IRT
#' @family IRT_2PL
#' @title Estimate a Dichotomous 2-PL IRT Model
#' @description Uses \code{\link[mirt]{mirt}} to estimate the following dichotomous 2-parameter logistic IRT model: \deqn{ P \left( x_{ij} = 1 | \theta_j, a_i, b_i \right) = \left( 1 + e^{ -a_i \left( \theta_j - b_i \right) } \right)^{ -1 } }
#' @inheritParams est_1PL
#' @return A 3-element list with the following structure:
#' \tabular{llll}{
#'      \tab `$ t` \tab    \tab is a vector of \eqn{ n_p } person \eqn{ \theta }-parameter estimates,         \cr
#'      \tab       \tab    \tab                                                                               \cr
#'      \tab `$ a` \tab    \tab is a vector of \eqn{ n_i } item \eqn{ a }-parameter estimates, and            \cr
#'      \tab       \tab    \tab                                                                               \cr
#'      \tab `$ b` \tab    \tab is a vector of \eqn{ n_i } item \eqn{ b }-parameter estimates.
#' }
#' @export
est_2PL <- function(X) {
  base::cat("\nEstimate dichotomous 2-PL IRT model\n\n")                                                                 # update user
  ptp::prep_X(X)                                                                                                         # prep [X] for analysis
  model <- mirt::mirt(data = X, model = 1, itemtype = "2PL")                                                             # estimate a 2PL IRT model
  t <- ptp::atoms(mirt::fscores(model))                                                                                  # calculate theta values
  p <- mirt::coef(model, IRTpars = T)                                                                                    # extract item parameters
  a <- b <- NULL                                                                                                         # initialize a and b vectors
  for (i in 1:base::ncol(X)) {a <- base::c(a, p[[i]][1, "a"]) ; b <- base::c(b, p[[i]][1, "b"])}                         # FOR each item: extract and store a and b values
  base::list(t = t, a = a, b = b)
}

#' @encoding UTF-8
#' @family est_IRT
#' @family IRT_ETX
#' @title Estimate a Theta-Hat at Total Raw Score Dichotomous 2-PL IRT Model
#' @description Uses \code{\link[mirt]{mirt}} to estimate the following dichotomous 2-parameter logistic IRT model: \deqn{ P \left( x_{ ij } = 1 | \theta_j, a_i, b_i \right) = \left( 1 + e^{ -a_i \left( \theta_j - b_i \right) } \right)^{ -1 } } and then reduce \eqn{ \hat{ \theta } } to expected  \eqn{ \hat{ \theta } } given total raw score (\eqn{ x }), or \eqn{ E \left( \hat{ \theta } | x \right) }.
#' @inheritParams est_1PL
#' @return A 4-element list with the following structure:
#' \tabular{llll}{
#'      \tab `$ e` \tab    \tab is a vector of \eqn{ n_p } values of \eqn{ E \left( \hat{ \theta } | x \right) }, \cr
#'      \tab       \tab    \tab                                                                                   \cr
#'      \tab `$ t` \tab    \tab is a vector of \eqn{ n_p } person \eqn{ \theta }-parameter estimates,             \cr
#'      \tab       \tab    \tab                                                                                   \cr
#'      \tab `$ a` \tab    \tab is a vector of \eqn{ n_i } item \eqn{ a }-parameter estimates, and                \cr
#'      \tab       \tab    \tab                                                                                   \cr
#'      \tab `$ b` \tab    \tab is a vector of \eqn{ n_i } item \eqn{ b }-parameter estimates.
#' }
#' @export
est_ETX <- function(X) {
  y <- ptp::est_2PL(X)                                                                            # estimate a 2-PL IRT mdoel
  base::cat("\nApproximate dichotomous 2-PL IRT model for expected theta-hat at total raw score") # update user
  e <- ptp::approx_ETX(X, y$t, y$a, y$b)                                                          # approximate expected theta-hat given x
  base::list(e = e, t = y$t, a = y$a, b = y$b)
}
