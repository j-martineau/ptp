#' @encoding UTF-8
#' @family sim_psych
#' @family expected
#' @title Calculate Expected \eqn{\hat{\theta}} at Each Total Raw Score Value Using an Inverse Test Characteristic Curve Approach
#' @description Calculates expected \eqn{\hat{\theta}} at each total raw score value \eqn{\left(\hat{\theta}_{e|x}\right)} using the following steps:
#' \cr\cr **STEP 1: Calculate bounds on \eqn{\hat{\theta}_{e|x}}**
#' \cr\cr If all values of \eqn{\hat{\theta}} are finite, then \eqn{\theta_{\min}=\min{\hat{\theta}}} and \eqn{\theta_{\max}=\max{\hat{\theta}}}.
#' \cr\cr If any values of \eqn{\hat{\theta}} are infinite, then
#' \cr\cr       \eqn{\hat{\theta}_{\min}=\min{\hat{\theta}_{|\hat{\theta}|<\infty}}-0.1\left(\max{\hat{\theta}_{|\hat{\theta}|<\infty}}-\min{\hat{\theta}_{|\hat{\theta}|<\infty}}\right)}
#' \cr\cr and
#' \cr\cr       \eqn{\hat{\theta}_{\max}=\max{\hat{\theta}_{|\hat{\theta}|<\infty}}+0.1\left(\max{\hat{\theta}_{|\hat{\theta}|<\infty}}-\min{\hat{\theta}_{|\hat{\theta}|<\infty}}\right)}
#' \cr\cr **STEP 2: Generate a large vector of equally spaced \eqn{\hat{\theta}} values \eqn{\left(\hat{\theta}_{B}\right)}**
#' \cr\cr \eqn{\hat{\theta}_{B}} is generated as 100,000 equally-spaced values in the interval \eqn{[\hat{\theta}_{\min}, \hat{\theta}_{\max}]}. Allows brute force estimation of \eqn{\hat{\theta}_{e|x}} with high precision.
#' \cr\cr **STEP 3: Calculate expected total raw scores**
#' \cr\cr Calculate expected total raw score at each value of \eqn{\hat{\theta}_B} as
#' \cr\cr       \eqn{x_{e|\hat{\theta}_B}=\sum_{i}\left(1+e^{-\hat{a}_i\left(\hat{\theta}_B-\hat{b}_i\right)}\right)^{-1}}.
#' \cr\cr **STEP 4: Estimate expected \eqn{\hat{\theta}} given raw score \eqn{\left(\hat{\theta}_{e|x}\right)}**
#' \cr\cr Estimate \eqn{\hat{\theta}_{e|x_k}} at a given raw score \eqn{x_k} as the value of \eqn{\hat{\theta}_B} associated with the value of \eqn{x_{e|\theta_B}} closest to \eqn{x_k}.
#' @param observeds A list containing observed-score elements `$x` (total raw score vector).
#' @param estimates A list containing estimated IRT parameter elements `$t` (\eqn{\hat{\theta}}), `$a` (\eqn{\hat{a}}), and `$b` (\eqn{\hat{b}}).
#' @return The argument `estimates` with a new element `$e` (\eqn{E\left(\hat{\theta}_{2PL}|x\right)}, or expected \eqn{\hat{\theta}_{2PL}} given total raw score).
#' @export
add_ETX <- function(observeds, estimates) {
  nB    <- 100000                                                                                                        # number of brute-force cases
  nP   <- base::nrow(observeds$X)                                                                                        # extract number of estimated thetas
  nI   <- base::ncol(observeds$X)                                                                                        # extract number of items
  ux   <- 0:nI                                                                                                           # all possible total raw scores
  x    <- observeds$x                                                                                                    # vector of total raw scores
  t    <- estimates$t                                                                                                    # vector of estimated theta-hat (2PL) given total raw score
  a    <- estimates$a                                                                                                    # vector of estimated a-parameters
  b    <- estimates$b                                                                                                    # vector of estimated b-parameters
  OK   <- !(base::is.na(t) | base::is.infinite(t))                                                                       # logically index non-NA, non-infinite values of theta
  tMin <- base::min(t[OK])                                                                                               # update max theta to min finite theta
  tMax <- base::max(t[OK])                                                                                               # update max theta to max finite theta
  tRng <- tMax - tMin                                                                                                    # range of non-infinite theta values
  eMin <- tMin - tRng / 2                                                                                                # expand the range by 50 percent
  eMax <- tMax + tRng / 2                                                                                                #   ...
  bt   <- base::seq(eMin, eMax, length.out = nB)                                                                         # create a vector of brute-force thetas
  bx   <- base::rep(0, nB)                                                                                               # initialize a vector of brute-force expected raw scores
  for (i in 1:nI) {bx <- bx + (1 / (1 + base::exp(-a[i] * (bt - b[i]))))}                                                # FOR each item: update the expected raw score for each brute force theta valuer
  etx <- NULL                                                                                                            # initialize a running return value (expected theta associated with unique raw scores [ux])
  for (x in ux) {                                                                                                        # FOR each unique raw score
    dbx <- base::abs(bx - x)                                                                                             # : get the delta between it and the vector of brute-force expected raw score
    i   <- base::which(dbx == base::min(dbx, na.rm = T))[1]                                                              # : get the index number of the first value of [dBruteX] at its minimum value
    etx <- base::c(etx, bt[i])                                                                                           # : append the matching brute force theta to the running result
  }                                                                                                                      # END FOR
  loMin <- base::min(etx) <= eMin                                                                                        # there is an unreasonably low expected theta
  hiMax <- base::max(etx) >= eMax                                                                                        # there is an unreasonably high expected theta
  if (loMin | hiMax) {                                                                                                   # IF either is true
    eNearMin <- ptp::fork(loMin, base::min(etx[etx > eMin]), base::min(etx))                                             # : get the next to minimum value
    eNearMax <- ptp::fork(hiMax, base::max(etx[etx < eMax]), base::max(etx))                                             # : get the next to maximum value
    pad      <- (eNearMax - eNearMin) / 10                                                                               # : calculate a pad (10% of ranger)
    if (loMin) {etx[etx <= eMin] <- base::max(eMin, eNearMin - pad)}                                                     # : IF there is a low value, use next to min minus the pad
    if (hiMax) {etx[etx >= eMax] <- base::min(eMax, eNearMax + pad)}                                                     # : IF there is a high value, use next to max plus the pad
  }                                                                                                                      # END IF
  e <- base::rep(NA_real_, nP)                                                                                           # store the [n.person] vector of expected thetas
  for (i in 1:base::length(ux)) {e[x == ux[i]] <- etx[i]}                                                                # FOR each total raw score: store expected theta for matching persons
  estimates$e <- e                                                                                                       # store the new estimate with the existing estimates
  estimates
}

# CTT ####

#' @encoding UTF-8
#' @family loss_hoss
#' @family CTT
#' @family scaling
#' @title Simulate Classical Test Theory Data and Scale the Result Using the \code{\link{loss_hoss}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), and converts \eqn{x} to scaled scores (\eqn{s}) as described in \code{\link{loss_hoss}}.
#' @param n.person,n.item Positive integer scalar counts of persons and items for which to simulate data.
#' @param t.mean,b.mean Numeric scalar means of the normal distributions from which \eqn{\theta} and \eqn{b} values are drawn (respectively).
#' @param t.sd,b.sd Positive numeric scalar standard deviations of the normal distributions from which \eqn{\theta} and \eqn{b} values are drawn (respectively).
#' @param t.sk,b.sk Numeric scalar skewness added to the values of \eqn{\theta} and \eqn{b}, respectively, after sampling from normal distributions `~N(t.mean, t.sd)` and `~N(b.mean, b.sd)`.
#' @inheritParams params_loss_hoss
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of n.person total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ u        ...   vector of [n.person] unprocessed scaled scores
#'     $ s        ...   vector of [n.person] reportable scaled scores
#'   $ lookup     ... score lookup tibble
#'     $ x        ...   total raw score
#'     $ u        ...   unprocessed scaled score
#'     $ s        ...   reportable scaled score
#'     $ n        ...   number of observations
#'   $ map        ... score mapping tibble
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('loss_hoss')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   value of argument [loss]
#'     $ hoss     ...   value of argument [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   [0]
#'     $ tau.max  ...   value of argument [n.item]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['CTT'] (psychometric model)
#'     $ gen      ...   ['1PL'] (data-generating model)
#'     $ tau      ...   ['x']   (underlying score scale, or total raw score)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_CTT_loss_hoss <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, loss = 100, hoss = 200, p.loss = 0.03, p.hoss = 0.03) {
  settings    <- base::list(model = "CTT", gen = "1PL", tau = "x", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  params      <- ptp::params_loss_hoss(observeds$X, loss, hoss, p.loss, p.hoss, tau.min = 0, tau.max = n.item)
  estimates   <- base::list(u = ptp::tau2u(observeds$x, params))
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_CTT(observeds$x, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family piecewise
#' @family CTT
#' @family scaling
#' @title Simulate Classical Test Theory Data and Scale the Result Using the \code{\link{piecewise}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), and converts \eqn{x} to scaled scores as described in \code{\link{piecewise}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_piecewise
#' @return A list in the form
#' ```
#'   $ knowns      ... list of known person and item parameter vectors
#'     $ t         ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b         ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds   ... list of observed item score data
#'     $ X         ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x         ...   vector of n.person total raw score values
#'   $ estimates   ... list of estimated person and item scores
#'     $ u         ...   vector of [n.person] unprocessed scaled scores
#'     $ s         ...   vector of [n.person] reportable scaled scores
#'   $ lookup      ... score lookup tibble
#'     $ x         ...   total raw score
#'     $ u         ...   unprocessed scaled score
#'     $ s         ...   reportable scaled score
#'     $ n         ...   number of observations
#'   $ map         ... score mapping tibble
#'     $ s         ...   reportable scaled score in ascending order
#'     $ x.min     ...   minimum total raw score associated with [s]
#'     $ x.max     ...   maximum total raw score associated with [s]
#'   $ params      ... list of scaling parameters
#'     $ type      ...   type of scaling ('piecewise')
#'     $ A         ...   slope scaling constant
#'     $ B         ...   intercept scaling constant
#'     $ loss      ...   value of argument [loss]
#'     $ hoss      ...   value of argument [hoss]
#'     $ p.loss    ...   value of argument [p.loss]
#'     $ p.hoss    ...   value of argument [p.hoss]
#'     $ tau.min   ...   [0]
#'     $ tau.max   ...   value of argument [n.item]
#'     $ tau.loss  ...   calculated value of [tau.loss]
#'     $ tau.hoss  ...   calculated value of [tau.hoss]
#'     $ x.anchors ...   value of argument [x.anchors]
#'     $ s.anchors ...   value of argument [s.anchors]
#'   $ settings    ... list of simulation settings (arguments of this function)
#'     $ model     ...   ['CTT'] (psychometric model)
#'     $ gen       ...   ['1PL'] (data-generating model)
#'     $ tau       ...   ['x']   (underlying score scale, or total raw score)
#'     $ ...       ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_CTT_piecewise <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, loss = 100, hoss = 200, p.loss = 0.03, p.hoss = 0.03, x.anchors = NULL, s.anchors = NULL) {
  if (base::is.null(x.anchors)) {x.anchors <- base::round(0    + 1:3 * (n.item - 0   ) / 4)}
  if (base::is.null(s.anchors)) {s.anchors <- base::round(loss + 1:3 / (hoss   - loss) / 4)}
  settings    <- base::list(model = "CTT", gen = "1PL", tau = "x", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  params      <- ptp::params_piecewise(observeds$x, x.anchors, s.anchors, loss, hoss, p.loss, p.hoss, tau.min = 0, tau.max = n.item)
  estimates   <- base::list(u = ptp::tau2u(observeds$x, params))
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_CTT(observeds$x, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_point
#' @family CTT
#' @family scaling
#' @title Simulate Classical Test Theory Data and Scale the Result Using the \code{\link{point-point}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), converts \eqn{x} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_point}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_point_point
#' @return A list in the form
#' ```
#'   $ knowns      ... list of known person and item parameter vectors
#'     $ t         ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b         ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds   ... list of observed item score data
#'     $ X         ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x         ...   vector of n.person total raw score values
#'   $ estimates   ... list of estimated person and item scores
#'     $ u         ...   vector of [n.person] unprocessed scaled scores
#'     $ s         ...   vector of [n.person] reportable scaled scores
#'   $ lookup      ... score lookup tibble
#'     $ x         ...   total raw score
#'     $ u         ...   unprocessed scaled score
#'     $ s         ...   reportable scaled score
#'     $ n         ...   number of observations
#'   $ map         ... score mapping tibble
#'     $ s         ...   reportable scaled score in ascending order
#'     $ x.min     ...   minimum total raw score associated with [s]
#'     $ x.max     ...   maximum total raw score associated with [s]
#'   $ params      ... list of scaling parameters
#'     $ type      ...   type of scaling ('point_point')
#'     $ A         ...   slope scaling constant
#'     $ B         ...   intercept scaling constant
#'     $ loss      ...   calculated value of [loss]
#'     $ hoss      ...   calculated value of [hoss]
#'     $ p.loss    ...   value of argument [p.loss]
#'     $ p.hoss    ...   value of argument [p.hoss]
#'     $ tau.min   ...   [0]
#'     $ tau.max   ...   value of argument [n.item]
#'     $ tau.loss  ...   calculated value of [tau.loss]
#'     $ tau.hoss  ...   calculated value of [tau.hoss]
#'     $ x.anchors ...   value of argument [x.anchors]
#'     $ s.anchors ...   value of argument [s.anchors]
#'   $ settings    ... list of simulation settings (arguments of this function)
#'     $ model     ...   ['CTT'] (psychometric model)
#'     $ gen       ...   ['1PL'] (data-generating model)
#'     $ tau       ...   ['x']   (underlying score scale, or total raw score)
#'     $ ...       ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_CTT_point_point <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, x.anchors = NULL, s.anchors = NULL) {
  if (base::is.null(x.anchors)) {x.anchors <- base::round(0    + 1:2 * (n.item - 0   ) / 3)}
  if (base::is.null(s.anchors)) {s.anchors <- base::c(100, 200)}
  settings    <- base::list(model = "CTT", gen = "1PL", tau = "x", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  params      <- ptp::params_point_point(observeds$x, x.anchors, s.anchors, p.loss, p.hoss, tau.min = 0, tau.max = n.item)
  estimates   <- base::list(u = ptp::tau2u(observeds$x, params))
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_CTT(observeds$x, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_mean
#' @family CTT
#' @family scaling
#' @title Simulate Classical Test Theory Data and Scale the Result Using the \code{\link{point_point}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), converts \eqn{x} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_point}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_point_mean
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of n.person total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ u        ...   vector of [n.person] unprocessed scaled scores
#'     $ s        ...   vector of [n.person] reportable scaled scores
#'   $ lookup     ... score lookup tibble
#'     $ x        ...   total raw score
#'     $ u        ...   unprocessed scaled score
#'     $ s        ...   reportable scaled score
#'     $ n        ...   number of observations
#'   $ map        ... score mapping tibble
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('point_mean')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [loss]
#'     $ hoss     ...   calculated value of [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   [0]
#'     $ tau.max  ...   value of argument [n.item]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.mean   ...   value of argument [s.mean]
#'     $ s.anchor ...   value of argument [s.anchor]
#'     $ x.anchor ...   value of argument [x.anchor]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['CTT'] (psychometric model)
#'     $ gen      ...   ['1PL'] (data-generating model)
#'     $ tau      ...   ['x']   (underlying score scale, or total raw score)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_CTT_point_mean <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.mean = NULL, s.anchor = NULL, x.anchor = NULL) {
  if (base::is.null(s.mean  )) {s.mean   <- 100}
  if (base::is.null(s.anchor)) {s.anchor <- 200}
  if (base::is.null(x.anchor)) {x.anchor <- base::round(0.9 * n.item)}
  settings    <- base::list(model = "CTT", gen = "1PL", tau = "x", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  params      <- ptp::params_point_mean(observeds$x, s.mean, s.anchor, x.anchor, p.loss, p.hoss)
  estimates   <- base::list(u = ptp::tau2u(observeds$x, params))
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_CTT(observeds$x, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_sd
#' @family CTT
#' @family scaling
#' @title Simulate Classical Test Theory Data and Scale the Result Using the \code{\link{point_sd}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), converts \eqn{x} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_sd}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_point_sd
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of n.person total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ u        ...   vector of [n.person] unprocessed scaled scores
#'     $ s        ...   vector of [n.person] reportable scaled scores
#'   $ lookup     ... score lookup tibble
#'     $ x        ...   total raw score
#'     $ u        ...   unprocessed scaled score
#'     $ s        ...   reportable scaled score
#'     $ n        ...   number of observations
#'   $ map        ... score mapping tibble
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('point_sd')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [loss]
#'     $ hoss     ...   calculated value of [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   [0]
#'     $ tau.max  ...   value of argument [n.item]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.sd     ...   value of argument [s.sd]
#'     $ s.anchor ...   value of argument [s.anchor]
#'     $ x.anchor ...   value of argument [x.anchor]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['CTT'] (psychometric model)
#'     $ gen      ...   ['1PL'] (data-generating model)
#'     $ tau      ...   ['x']   (underlying score scale, or total raw score)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_CTT_point_sd <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.sd = NULL, s.anchor = NULL, x.anchor = NULL) {
  if (base::is.null(s.sd    )) {s.sd     <- 10}
  if (base::is.null(s.anchor)) {s.anchor <- 100}
  if (base::is.null(x.anchor)) {x.anchor <- base::round(n.item / 2)}
  settings    <- base::list(model = "CTT", gen = "1PL", tau = "x", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  params      <- ptp::params_point_sd(observeds$x, s.sd, x.anchor, s.anchor, p.loss, p.hoss)
  estimates   <- base::list(u = ptp::tau2u(observeds$x, params))
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_CTT(observeds$x, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_sd
#' @family CTT
#' @family scaling
#' @title Simulate Classical Test Theory Data and Scale the Result Using the \code{\link{mean_sd}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), converts \eqn{x} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{mean_sd}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_mean_sd
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of n.person total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ u        ...   vector of [n.person] unprocessed scaled scores
#'     $ s        ...   vector of [n.person] reportable scaled scores
#'   $ lookup     ... score lookup tibble
#'     $ x        ...   total raw score
#'     $ u        ...   unprocessed scaled score
#'     $ s        ...   reportable scaled score
#'     $ n        ...   number of observations
#'   $ map        ... score mapping tibble
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('mean_sd')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [loss]
#'     $ hoss     ...   calculated value of [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   [0]
#'     $ tau.max  ...   value of argument [n.item]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.mean   ...   value of argument [s.mean]
#'     $ s.sd     ...   value of argument [s.sd]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['CTT'] (psychometric model)
#'     $ gen      ...   ['1PL'] (data-generating model)
#'     $ tau      ...   ['x']   (underlying score scale, or total raw score)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_CTT_mean_sd <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.mean = NULL, s.sd = NULL, n.sd.loss = NULL, n.sd.hoss = n.sd.loss) {
  if (base::is.null(s.mean   )) {s.mean    <- 100}
  if (base::is.null(s.sd     )) {s.sd      <- 10 }
  if (base::is.null(n.sd.loss)) {n.sd.loss <- 3  }
  if (base::is.null(n.sd.hoss)) {n.sd.hoss <- 3  }
  settings    <- base::list(model = "CTT", gen = "1PL", tau = "x", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  params      <- ptp::params_mean_sd(observeds$x, s.mean, s.sd, n.sd.loss, n.sd.hoss = n.sd.hoss)
  estimates   <- base::list(u = ptp::tau2u(observeds$x, params))
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_CTT(observeds$x, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

# 1PL ####

#' @encoding UTF-8
#' @family loss_hoss
#' @family IRT_1PL
#' @family scaling
#' @title Simulate 1-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{loss_hoss}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 1PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{1PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{loss_hoss}}.
#' @param n.person,n.item Positive integer scalar counts of persons and items for which to simulate data.
#' @param t.mean,b.mean Numeric scalar means of the normal distributions from which \eqn{\theta} and \eqn{b} values are drawn (respectively).
#' @param t.sd,b.sd Positive numeric scalar standard deviations of the normal distributions from which \eqn{\theta} and \eqn{b} values are drawn (respectively).
#' @param t.sk,b.sk Numeric scalar skewness added to the values of \eqn{\theta} and \eqn{b}, respectively, after sampling from normal distributions `~N(t.mean, t.sd)` and `~N(b.mean, b.sd)`.
#' @inheritParams params_loss_hoss
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... score lookup data frame
#'     $ x        ...   total raw score
#'     $ t        ...   theta-hat
#'     $ u        ...   unprocessed scaled score
#'     $ s        ...   reportable scaled score
#'     $ n        ...   number of observations
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('loss_hoss')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   value of argument [loss]
#'     $ hoss     ...   value of argument [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   value of argument [tau.min]
#'     $ tau.max  ...   value of argument [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['1PL'] (psychometric model)
#'     $ gen      ...   ['1PL'] (data-generating model)
#'     $ tau      ...   ['t']   (underlying score scale, or theta-hat)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_1PL_loss_hoss <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, loss = 100, hoss = 200, p.loss = 0.03, p.hoss = 0.03, tau.min = NULL, tau.max = NULL) {
  settings    <- base::list(model = "1PL", gen = "1PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  estimates   <- ptp::est_1PL(observeds$X)
  params      <- ptp::params_loss_hoss(estimates$t, loss, hoss, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_1PL(observeds$x, estimates$t, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family piecewise
#' @family IRT_1PL
#' @family scaling
#' @title Simulate 1-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{piecewise}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 1PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{1PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{piecewise}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_piecewise
#' @return A list in the form
#' ```
#'   $ knowns      ... list of known person and item parameter vectors
#'     $ t         ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b         ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds   ... list of observed item score data
#'     $ X         ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x         ...   vector of [n.person] total raw score values
#'   $ estimates   ... list of estimated person and item scores
#'     $ t         ...   vector of [n.person] estimated theta-parameters
#'     $ b         ...   vector of [n.item] estimated b-parameters
#'     $ u         ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s         ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup      ... score lookup data frame
#'     $ x         ...   total raw score
#'     $ t         ...   theta-hat
#'     $ u         ...   unprocessed scaled score
#'     $ s         ...   reportable scaled score
#'     $ n         ...   number of observations
#'   $ map         ... score mapping data frame
#'     $ s         ...   reportable scaled score in ascending order
#'     $ x.min     ...   minimum total raw score associated with [s]
#'     $ x.max     ...   maximum total raw score associated with [s]
#'   $ params      ... list of scaling parameters
#'     $ type      ...   type of scaling ('piecewise')
#'     $ A         ...   slope scaling constant
#'     $ B         ...   intercept scaling constant
#'     $ loss      ...   value of argument [loss]
#'     $ hoss      ...   value of argument [hoss]
#'     $ p.loss    ...   value of argument [p.loss]
#'     $ p.hoss    ...   value of argument [p.hoss]
#'     $ tau.min   ...   value of argument [tau.min]
#'     $ tau.max   ...   value of argument [tau.max]
#'     $ tau.loss  ...   calculated value of [tau.loss]
#'     $ tau.hoss  ...   calculated value of [tau.hoss]
#'     $ x.anchors ...   value of argument [x.anchors]
#'     $ s.anchors ...   value of argument [s.anchors]
#'   $ settings    ... list of simulation settings (arguments of this function)
#'     $ model     ...   ['1PL'] (psychometric model)
#'     $ gen       ...   ['1PL'] (data-generating model)
#'     $ tau       ...   ['t']   (underlying score scale, or theta-hat)
#'     $ ...       ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_1PL_piecewise <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, loss = 100, hoss = 200, p.loss = 0.03, p.hoss = 0.03, x.anchors = NULL, s.anchors = NULL, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(x.anchors)) {x.anchors <- base::round(0    + 1:3 * (n.item - 0   ) / 4)}
  if (base::is.null(s.anchors)) {s.anchors <- base::round(loss + 1:3 / (hoss   - loss) / 4)}
  settings    <- base::list(model = "1PL", gen = "1PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  estimates   <- ptp::est_1PL(observeds$X)
  params      <- ptp::params_piecewise(estimates$t, x.anchors, s.anchors, loss, hoss, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_1PL(observeds$x, estimates$t, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_point
#' @family IRT_1PL
#' @family scaling
#' @title Simulate 1-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{point_point}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 1PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{1PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_point}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_point_point
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... score lookup data frame
#'     $ x        ...   total raw score
#'     $ t        ...   theta-hat
#'     $ u        ...   unprocessed scaled score
#'     $ s        ...   reportable scaled score
#'     $ n        ...   number of observations
#'   $ map        ... score mapping data frame
#'     $ s         ...   reportable scaled score in ascending order
#'     $ x.min     ...   minimum total raw score associated with [s]
#'     $ x.max     ...   maximum total raw score associated with [s]
#'   $ params      ... list of scaling parameters
#'     $ type      ...   type of scaling ('point_point')
#'     $ A         ...   slope scaling constant
#'     $ B         ...   intercept scaling constant
#'     $ loss      ...   calculated value of [loss]
#'     $ hoss      ...   calculated value of [hoss]
#'     $ p.loss    ...   value of argument [p.loss]
#'     $ p.hoss    ...   value of argument [p.hoss]
#'     $ tau.min   ...   value of argument [tau.min]
#'     $ tau.max   ...   value of argument [tau.max]
#'     $ tau.loss  ...   calculated value of [tau.loss]
#'     $ tau.hoss  ...   calculated value of [tau.hoss]
#'     $ x.anchors ...   value of argument [x.anchors]
#'     $ s.anchors ...   value of argument [s.anchors]
#'   $ settings    ... list of simulation settings (arguments of this function)
#'     $ model     ...   ['1PL'] (psychometric model)
#'     $ gen       ...   ['1PL'] (data-generating model)
#'     $ tau       ...   ['t']   (underlying score scale, or theta-hat)
#'     $ ...       ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_1PL_point_point <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, x.anchors = NULL, s.anchors = NULL, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(x.anchors)) {x.anchors <- base::round(0    + 1:2 * (n.item - 0   ) / 3)}
  if (base::is.null(s.anchors)) {s.anchors <- base::c(100, 200)}
  settings    <- base::list(model = "1PL", gen = "1PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  estimates   <- ptp::est_1PL(observeds$X)
  params      <- ptp::params_point_point(estimates$t, x.anchors, s.anchors, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_1PL(observeds$x, estimates$t, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_mean
#' @family IRT_1PL
#' @family scaling
#' @title Simulate 1-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{point_mean}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 1PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{1PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_mean}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_point_mean
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... score lookup data frame
#'     $ x        ...   total raw score
#'     $ t        ...   theta-hat
#'     $ u        ...   unprocessed scaled score
#'     $ s        ...   reportable scaled score
#'     $ n        ...   number of observations
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('point_mean')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [loss]
#'     $ hoss     ...   calculated value of [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   calculated value of [tau.min]
#'     $ tau.max  ...   calculated value of [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.mean   ...   value of argument [s.mean]
#'     $ s.anchor ...   value of argument [s.anchor]
#'     $ x.anchor ...   value of argument [x.anchor]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['1PL'] (psychometric model)
#'     $ gen      ...   ['1PL'] (data-generating model)
#'     $ tau      ...   ['t']   (underlying score scale, or theta-hat)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_1PL_point_mean <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.mean = NULL, s.anchor = NULL, x.anchor = NULL) {
  if (base::is.null(s.mean  )) {s.mean   <- 100}
  if (base::is.null(s.anchor)) {s.anchor <- 200}
  if (base::is.null(x.anchor)) {x.anchor <- base::round(0.9 * n.item)}
  settings    <- base::list(model = "1PL", gen = "1PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  estimates   <- ptp::est_1PL(observeds$X)
  params      <- ptp::params_point_mean(estimates$t, s.mean, s.anchor, x.anchor, p.loss, p.hoss)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_1PL(observeds$x, estimates$t, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_sd
#' @family IRT_1PL
#' @family scaling
#' @title Simulate 1-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{point_sd}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 1PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{1PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_sd}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_point_sd
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... score lookup data frame
#'     $ x        ...   total raw score
#'     $ t        ...   theta-hat
#'     $ u        ...   unprocessed scaled score
#'     $ s        ...   reportable scaled score
#'     $ n        ...   number of observations
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('point_sd')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [tau.min]
#'     $ hoss     ...   calculated value of [tau.max]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   calculated value of [tau.min]
#'     $ tau.max  ...   calculated value of [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.sd     ...   value of argument [s.sd]
#'     $ s.anchor ...   value of argument [s.anchor]
#'     $ x.anchor ...   value of argument [x.anchor]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['1PL'] (psychometric model)
#'     $ gen      ...   ['1PL'] (data-generating model)
#'     $ tau      ...   ['t']   (underlying score scale, or theta-hat)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_1PL_point_sd <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.sd = NULL, s.anchor = NULL, x.anchor = NULL) {
  if (base::is.null(s.sd    )) {s.sd     <- 10}
  if (base::is.null(s.anchor)) {s.anchor <- 100}
  if (base::is.null(x.anchor)) {x.anchor <- base::round(n.item / 2)}
  settings    <- base::list(model = "1PL", gen = "1PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  estimates   <- ptp::est_1PL(observeds$X)
  params      <- ptp::params_point_sd(estimates$t, s.sd, x.anchor, s.anchor, p.loss, p.hoss)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_1PL(observeds$x, estimates$t, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_sd
#' @family IRT_1PL
#' @family scaling
#' @title Simulate 1-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{mean_sd}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, and \eqn{b_i} is the known parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 1PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{1PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{mean_sd}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_mean_sd
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... score lookup data frame
#'     $ x        ...   total raw score
#'     $ t        ...   theta-hat
#'     $ u        ...   unprocessed scaled score
#'     $ s        ...   reportable scaled score
#'     $ n        ...   number of observations
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('mean_sd')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [loss]
#'     $ hoss     ...   calculated value of [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   calculated value of [tau.min]
#'     $ tau.max  ...   calculated value of [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.mean   ...   value of argument [s.mean]
#'     $ s.sd     ...   value of argument [s.sd]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['1PL'] (psychometric model)
#'     $ gen      ...   ['1PL'] (data-generating model)
#'     $ tau      ...   ['t']   (underlying score scale, or theta-hat)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [b.mean], [b.sd], [b.sk]
#' ```
#' @export
sim_1PL_mean_sd <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.mean = NULL, s.sd = NULL, n.sd.loss = NULL, n.sd.hoss = n.sd.loss) {
  if (base::is.null(s.mean   )) {s.mean    <- 100}
  if (base::is.null(s.sd     )) {s.sd      <- 10 }
  if (base::is.null(n.sd.loss)) {n.sd.loss <- 3  }
  if (base::is.null(n.sd.hoss)) {n.sd.hoss <- 3  }
  settings    <- base::list(model = "1PL", gen = "1PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_1PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, b = knowns$b)
  estimates   <- ptp::est_1PL(observeds$X)
  params      <- ptp::params_mean_sd(estimates$t, s.mean, s.sd, n.sd.loss, n.sd.hoss = n.sd.hoss)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_1PL(observeds$x, estimates$t, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, params = params, settings = settings)
}

# 2PL ####

#' @encoding UTF-8
#' @family loss_hoss
#' @family IRT_2PL
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{loss_hoss}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{loss_hoss}}.
#' @param n.person,n.item Positive integer scalar counts of persons and items for which to simulate data.
#' @param t.mean,a.mean,b.mean Numeric scalar means of the normal distributions from which \eqn{\theta}, \eqn{a}, and \eqn{b} values are drawn (respectively).
#' @param t.sd,a.sd,b.sd Positive numeric scalar standard deviations of the normal distributions from which \eqn{\theta}, \eqn{a}, and \eqn{b} values are drawn (respectively). Note that \eqn{a} is converted to lognormal and rescaled to the interval `[0.4, 1.9]` after sampling.
#' @param t.sk,b.sk Numeric scalar skewness added to the values of \eqn{\theta} and \eqn{b}, respectively, after sampling from normal distributions `~N(t.mean, t.sd)` and `~N(b.mean, b.sd)`.
#' @inheritParams params_loss_hoss
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a        ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ a        ...   vector of [n.item] estimated a-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... [NULL]
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('loss_hoss')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   value of argument [loss]
#'     $ hoss     ...   value of argument [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   value of argument [tau.min]
#'     $ tau.max  ...   value of argument [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['2PL'] (psychometric model)
#'     $ gen      ...   ['2PL'] (data-generating model)
#'     $ tau      ...   ['t']   (underlying score scale, or theta-hat)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_2PL_loss_hoss <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, loss = 100, hoss = 200, p.loss = 0.03, p.hoss = 0.03, tau.min = NULL, tau.max = NULL) {
  settings    <- base::list(model = "2PL", gen = "2PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  params      <- ptp::params_loss_hoss(estimates$t, loss, hoss, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family piecewise
#' @family IRT_2PL
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{piecewise}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{piecewise}}.
#' @inheritParams sim_2PL_loss_hoss
#' @inheritParams params_piecewise
#' @return A list in the form
#' ```
#'   $ knowns      ... list of known person and item parameter vectors
#'     $ t         ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a         ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b         ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds   ... list of observed item score data
#'     $ X         ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x         ...   vector of [n.person] total raw score values
#'   $ estimates   ... list of estimated person and item scores
#'     $ t         ...   vector of [n.person] estimated theta-parameters
#'     $ a         ...   vector of [n.item] estimated a-parameters
#'     $ b         ...   vector of [n.item] estimated b-parameters
#'     $ u         ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s         ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup      ... [NULL]
#'   $ map         ... score mapping data frame
#'     $ s         ...   reportable scaled score in ascending order
#'     $ x.min     ...   minimum total raw score associated with [s]
#'     $ x.max     ...   maximum total raw score associated with [s]
#'   $ params      ... list of scaling parameters
#'     $ type      ...   type of scaling ('piecewise')
#'     $ A         ...   slope scaling constant
#'     $ B         ...   intercept scaling constant
#'     $ loss      ...   value of argument [loss]
#'     $ hoss      ...   value of argument [hoss]
#'     $ p.loss    ...   value of argument [p.loss]
#'     $ p.hoss    ...   value of argument [p.hoss]
#'     $ tau.min   ...   value of argument [tau.min]
#'     $ tau.max   ...   value of argument [tau.max]
#'     $ tau.loss  ...   calculated value of [tau.loss]
#'     $ tau.hoss  ...   calculated value of [tau.hoss]
#'     $ x.anchors ...   value of argument [x.anchors]
#'     $ s.anchors ...   value of argument [s.anchors]
#'   $ settings    ... list of simulation settings (arguments of this function)
#'     $ model     ...   ['2PL'] (psychometric model)
#'     $ gen       ...   ['2PL'] (data-generating model)
#'     $ tau       ...   ['t']   (underlying score scale, or theta-hat)
#'     $ ...       ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_2PL_piecewise <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, loss = 100, hoss = 200, p.loss = 0.03, p.hoss = 0.03, x.anchors = NULL, s.anchors = NULL, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(x.anchors)) {x.anchors <- base::round(0    + 1:3 * (n.item - 0   ) / 4)}
  if (base::is.null(s.anchors)) {s.anchors <- base::round(loss + 1:3 / (hoss   - loss) / 4)}
  settings    <- base::list(model = "2PL", gen = "2PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  params      <- ptp::params_piecewise(estimates$t, x.anchors, s.anchors, loss, hoss, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_point
#' @family IRT_2PL
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{point_point}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_point}}.
#' @inheritParams sim_2PL_loss_hoss
#' @inheritParams params_point_point
#' @return A list in the form
#' ```
#'   $ knowns      ... list of known person and item parameter vectors
#'     $ t         ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a         ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b         ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds   ... list of observed item score data
#'     $ X         ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x         ...   vector of [n.person] total raw score values
#'   $ estimates   ... list of estimated person and item scores
#'     $ t         ...   vector of [n.person] estimated theta-parameters
#'     $ a         ...   vector of [n.item] estimated a-parameters
#'     $ b         ...   vector of [n.item] estimated b-parameters
#'     $ u         ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s         ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup      ... [NULL]
#'   $ map         ... score mapping data frame
#'     $ s         ...   reportable scaled score in ascending order
#'     $ x.min     ...   minimum total raw score associated with [s]
#'     $ x.max     ...   maximum total raw score associated with [s]
#'   $ params      ... list of scaling parameters
#'     $ type      ...   type of scaling ('point_point')
#'     $ A         ...   slope scaling constant
#'     $ B         ...   intercept scaling constant
#'     $ loss      ...   calculated value of [loss]
#'     $ hoss      ...   calculated value of [hoss]
#'     $ p.loss    ...   value of argument [p.loss]
#'     $ p.hoss    ...   value of argument [p.hoss]
#'     $ tau.min   ...   value of argument [tau.min]
#'     $ tau.max   ...   value of argument [tau.max]
#'     $ tau.loss  ...   calculated value of [tau.loss]
#'     $ tau.hoss  ...   calculated value of [tau.hoss]
#'     $ x.anchors ...   value of argument [x.anchors]
#'     $ s.anchors ...   value of argument [s.anchors]
#'   $ settings    ... list of simulation settings (arguments of this function)
#'     $ model     ...   ['2PL'] (psychometric model)
#'     $ gen       ...   ['2PL'] (data-generating model)
#'     $ tau       ...   ['t']   (underlying score scale, or theta-hat)
#'     $ ...       ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_2PL_point_point <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, x.anchors = NULL, s.anchors = NULL, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(x.anchors)) {x.anchors <- base::round(0 + 1:2 * (n.item - 0) / 3)}
  if (base::is.null(s.anchors)) {s.anchors <- base::c(100, 200)}
  settings    <- base::list(model = "2PL", gen = "2PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  params      <- ptp::params_point_point(estimates$t, x.anchors, s.anchors, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_mean
#' @family IRT_2PL
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{point_mean}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_mean}}.
#' @inheritParams sim_2PL_loss_hoss
#' @inheritParams params_point_mean
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a        ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ a        ...   vector of [n.item] estimated a-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... [NULL]
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('point_mean')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [loss]
#'     $ hoss     ...   calculated value of [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   calculated value of [tau.min]
#'     $ tau.max  ...   calculated value of [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.mean   ...   value of argument [s.mean]
#'     $ s.anchor ...   value of argument [s.anchor]
#'     $ x.anchor ...   value of argument [x.anchor]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['2PL'] (psychometric model)
#'     $ gen      ...   ['2PL'] (data-generating model)
#'     $ tau      ...   ['t']   (underlying score scale, or theta-hat)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_2PL_point_mean <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.mean = NULL, s.anchor = NULL, x.anchor = NULL) {
  if (base::is.null(s.mean  )) {s.mean   <- 100}
  if (base::is.null(s.anchor)) {s.anchor <- 200}
  if (base::is.null(x.anchor)) {x.anchor <- base::round(0.9 * n.item)}
  settings    <- base::list(model = "2PL", gen = "2PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  params      <- ptp::params_point_mean(estimates$t, s.mean, s.anchor, x.anchor, p.loss, p.hoss)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_sd
#' @family IRT_2PL
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{point_sd}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_sd}}.
#' @inheritParams sim_2PL_loss_hoss
#' @inheritParams params_point_sd
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a        ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ a        ...   vector of [n.item] estimated a-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... [NULL]
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('point_sd')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [loss]
#'     $ hoss     ...   calculated value of [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   calculated value of [tau.min]
#'     $ tau.max  ...   calculated value of [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.sd     ...   value of argument [s.sd]
#'     $ s.anchor ...   value of argument [s.anchor]
#'     $ x.anchor ...   value of argument [x.anchor]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['2PL'] (psychometric model)
#'     $ gen      ...   ['2PL'] (data-generating model)
#'     $ tau      ...   ['x']   (underlying score scale, or theta-hat)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_2PL_point_sd <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.sd = NULL, s.anchor = NULL, x.anchor = NULL) {
  if (base::is.null(s.sd    )) {s.sd     <- 10}
  if (base::is.null(s.anchor)) {s.anchor <- 100}
  if (base::is.null(x.anchor)) {x.anchor <- base::round(n.item / 2)}
  settings    <- base::list(model = "2PL", gen = "2PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  params      <- ptp::params_point_sd(estimates$t, s.sd, x.anchor, s.anchor, p.loss, p.hoss)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_sd
#' @family IRT_2PL
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{mean_sd}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{mean_sd}}.
#' @inheritParams sim_2PL_loss_hoss
#' @inheritParams params_mean_sd
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a        ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ a        ...   vector of [n.item] estimated a-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... [NULL]
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('mean_sd')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [loss]
#'     $ hoss     ...   calculated value of [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   calculated value of [tau.min]
#'     $ tau.max  ...   calculated value of [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.mean   ...   value of argument [s.mean]
#'     $ s.sd     ...   value of argument [s.sd]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['2PL'] (psychometric model)
#'     $ gen      ...   ['2PL'] (data-generating model)
#'     $ tau      ...   ['x']   (underlying score scale, or theta-hat)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_2PL_mean_sd <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.mean = NULL, s.sd = NULL, n.sd.loss = NULL, n.sd.hoss = n.sd.loss) {
  if (base::is.null(s.mean   )) {s.mean    <- 100}
  if (base::is.null(s.sd     )) {s.sd      <- 10 }
  if (base::is.null(n.sd.loss)) {n.sd.loss <- 3  }
  if (base::is.null(n.sd.hoss)) {n.sd.hoss <- 3  }
  settings    <- base::list(model = "2PL", gen = "2PL", tau = "t", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  params      <- ptp::params_mean_sd(estimates$t, s.mean, s.sd, n.sd.loss, n.sd.hoss = n.sd.hoss)
  estimates$u <- ptp::tau2u(estimates$t, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

# ETX ####

#' @encoding UTF-8
#' @family loss_hoss
#' @family IRT_ETX
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{loss_hoss}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{loss_hoss}}.
#' @param n.person,n.item Positive integer scalar counts of persons and items for which to simulate data.
#' @param t.mean,a.mean,b.mean Numeric scalar means of the normal distributions from which \eqn{\theta}, \eqn{a}, and \eqn{b} values are drawn (respectively).
#' @param t.sd,a.sd,b.sd Positive numeric scalar standard deviations of the normal distributions from which \eqn{\theta}, \eqn{a}, and \eqn{b} values are drawn (respectively). Note that \eqn{a} is converted to lognormal and rescaled to the interval `[0.4, 1.9]` after sampling.
#' @param t.sk,b.sk Numeric scalar skewness added to the values of \eqn{\theta} and \eqn{b}, respectively, after sampling from normal distributions `~N(t.mean, t.sd)` and `~N(b.mean, b.sd)`.
#' @inheritParams params_loss_hoss
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a        ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ a        ...   vector of [n.item] estimated a-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ e        ...   vector of [n.person] expected [t] given [observeds$x]
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... score lookup data frame
#'     $ x        ...   total raw score
#'     $ t        ...   expected theta-hat
#'     $ u        ...   unprocessed scaled score
#'     $ s        ...   reportable scaled score
#'     $ n        ...   number of observations
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('loss_hoss')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   value of argument [loss]
#'     $ hoss     ...   value of argument [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   value of argument [tau.min]
#'     $ tau.max  ...   value of argument [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['E(t|x)'] (psychometric model)
#'     $ gen      ...   ['2PL']    (data-generating model)
#'     $ tau      ...   ['e']      (underlying score scale, or expected theta-hat given total raw score)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_ETX_loss_hoss <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, loss = 100, hoss = 200, p.loss = 0.03, p.hoss = 0.03, tau.min = NULL, tau.max = NULL) {
  settings    <- base::list(model = "E(t|x)", gen = "2PL", tau = "e", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  estimates   <- ptp::add_ETX(observeds, estimates)
  params      <- ptp::params_loss_hoss(estimates$e, loss, hoss, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  estimates$u <- ptp::tau2u(estimates$e, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_ETX(observeds$x, estimates$e, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family piecewise
#' @family IRT_ETX
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{piecewise}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{piecewise}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_piecewise
#' @return A list in the form
#' ```
#'   $ knowns      ... list of known person and item parameter vectors
#'     $ t         ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a         ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b         ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds   ... list of observed item score data
#'     $ X         ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x         ...   vector of [n.person] total raw score values
#'   $ estimates   ... list of estimated person and item scores
#'     $ t         ...   vector of [n.person] estimated theta-parameters
#'     $ a         ...   vector of [n.item] estimated a-parameters
#'     $ b         ...   vector of [n.item] estimated b-parameters
#'     $ e        ...   vector of [n.person] expected [t] given [observeds$x]
#'     $ u         ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s         ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup      ... [NULL]
#'   $ map         ... score mapping data frame
#'     $ s         ...   reportable scaled score in ascending order
#'     $ x.min     ...   minimum total raw score associated with [s]
#'     $ x.max     ...   maximum total raw score associated with [s]
#'   $ params      ... list of scaling parameters
#'     $ type      ...   type of scaling ('piecewise')
#'     $ A         ...   slope scaling constant
#'     $ B         ...   intercept scaling constant
#'     $ loss      ...   value of argument [loss]
#'     $ hoss      ...   value of argument [hoss]
#'     $ p.loss    ...   value of argument [p.loss]
#'     $ p.hoss    ...   value of argument [p.hoss]
#'     $ tau.min   ...   value of argument [tau.min]
#'     $ tau.max   ...   value of argument [tau.max]
#'     $ tau.loss  ...   calculated value of [tau.loss]
#'     $ tau.hoss  ...   calculated value of [tau.hoss]
#'     $ x.anchors ...   value of argument [x.anchors]
#'     $ s.anchors ...   value of argument [s.anchors]
#'   $ settings    ... list of simulation settings (arguments of this function)
#'     $ model     ...   ['E(t|x)'] (psychometric model)
#'     $ gen       ...   ['2PL']    (data-generating model)
#'     $ tau       ...   ['e']      (underlying score scale, or expected theta-hat given total raw score)
#'     $ ...       ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_ETX_piecewise <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, loss = 100, hoss = 200, p.loss = 0.03, p.hoss = 0.03, x.anchors = NULL, s.anchors = NULL, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(x.anchors)) {x.anchors <- base::round(0    + 1:3 * (n.item - 0   ) / 4)}
  if (base::is.null(s.anchors)) {s.anchors <- base::round(loss + 1:3 / (hoss   - loss) / 4)}
  settings    <- base::list(model = "E(t|x)", gen = "2PL", tau = "e", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  estimates   <- ptp::add_ETX(observeds, estimates)
  params      <- ptp::params_piecewise(estimates$e, x.anchors, s.anchors, loss, hoss, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  estimates$u <- ptp::tau2u(estimates$e, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_ETX(observeds$x, estimates$e, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_point
#' @family IRT_ETX
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{point_point}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_point}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_point_point
#' @return A list in the form
#' ```
#'   $ knowns      ... list of known person and item parameter vectors
#'     $ t         ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a         ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b         ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds   ... list of observed item score data
#'     $ X         ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x         ...   vector of [n.person] total raw score values
#'   $ estimates   ... list of estimated person and item scores
#'     $ t         ...   vector of [n.person] estimated theta-parameters
#'     $ a         ...   vector of [n.item] estimated a-parameters
#'     $ b         ...   vector of [n.item] estimated b-parameters
#'     $ e        ...   vector of [n.person] expected [t] given [observeds$x]
#'     $ u         ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s         ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup      ... [NULL]
#'   $ map         ... score mapping data frame
#'     $ s         ...   reportable scaled score in ascending order
#'     $ x.min     ...   minimum total raw score associated with [s]
#'     $ x.max     ...   maximum total raw score associated with [s]
#'   $ params      ... list of scaling parameters
#'     $ type      ...   type of scaling ('point_point')
#'     $ A         ...   slope scaling constant
#'     $ B         ...   intercept scaling constant
#'     $ loss      ...   calculated value of [loss]
#'     $ hoss      ...   calculated value of [hoss]
#'     $ p.loss    ...   value of argument [p.loss]
#'     $ p.hoss    ...   value of argument [p.hoss]
#'     $ tau.min   ...   value of argument [tau.min]
#'     $ tau.max   ...   value of argument [tau.max]
#'     $ tau.loss  ...   calculated value of [tau.loss]
#'     $ tau.hoss  ...   calculated value of [tau.hoss]
#'     $ x.anchors ...   value of argument [x.anchors]
#'     $ s.anchors ...   value of argument [s.anchors]
#'   $ settings    ... list of simulation settings (arguments of this function)
#'     $ model     ...   ['E(t|x)'] (psychometric model)
#'     $ gen       ...   ['2PL']    (data-generating model)
#'     $ tau       ...   ['e']      (underlying score scale, or expected theta-hat given total raw score)
#'     $ ...       ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_ETX_point_point <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, x.anchors = NULL, s.anchors = NULL, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(x.anchors)) {x.anchors <- base::round(0 + 1:2 * (n.item - 0) / 3)}
  if (base::is.null(s.anchors)) {s.anchors <- base::c(100, 200)}
  settings    <- base::list(model = "E(t|x)", gen = "2PL", tau = "e", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  estimates   <- ptp::add_ETX(observeds, estimates)
  params      <- ptp::params_point_point(estimates$e, x.anchors, s.anchors, p.loss, p.hoss, tau.min = tau.min, tau.max = tau.max)
  estimates$u <- ptp::tau2u(estimates$e, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_ETX(observeds$x, estimates$e, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_mean
#' @family IRT_ETX
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{point_mean}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_mean}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_point_mean
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a        ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ a        ...   vector of [n.item] estimated a-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ e        ...   vector of [n.person] expected [t] given [observeds$x]
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... [NULL]
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('point_mean')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [loss]
#'     $ hoss     ...   calculated value of [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   calculated value of [tau.min]
#'     $ tau.max  ...   calculated value of [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.mean   ...   value of argument [s.mean]
#'     $ s.anchor ...   value of argument [s.anchor]
#'     $ x.anchor ...   value of argument [x.anchor]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['E(t|x)'] (psychometric model)
#'     $ gen      ...   ['2PL']    (data-generating model)
#'     $ tau      ...   ['e']      (underlying score scale, or expected theta-hat given total raw score)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_ETX_point_mean <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.mean = NULL, s.anchor = NULL, x.anchor = NULL) {
  if (base::is.null(s.mean  )) {s.mean   <- 100}
  if (base::is.null(s.anchor)) {s.anchor <- 200}
  if (base::is.null(x.anchor)) {x.anchor <- base::round(0.9 * n.item)}
  settings    <- base::list(model = "E(t|x)", gen = "2PL", tau = "e", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  estimates   <- ptp::add_ETX(observeds, estimates)
  params      <- ptp::params_point_mean(estimates$e, s.mean, s.anchor, x.anchor, p.loss, p.hoss)
  estimates$u <- ptp::tau2u(estimates$e, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_ETX(observeds$x, estimates$e, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_sd
#' @family IRT_ETX
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{point_sd}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{point_sd}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_point_sd
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a        ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ a        ...   vector of [n.item] estimated a-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ e        ...   vector of [n.person] expected [t] given [observeds$x]
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... [NULL]
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('point_sd')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [loss]
#'     $ hoss     ...   calculated value of [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   calculated value of [tau.min]
#'     $ tau.max  ...   calculated value of [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.sd     ...   value of argument [s.sd]
#'     $ s.anchor ...   value of argument [s.anchor]
#'     $ x.anchor ...   value of argument [x.anchor]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['E(t|x)'] (psychometric model)
#'     $ gen      ...   ['2PL']    (data-generating model)
#'     $ tau      ...   ['e']      (underlying score scale, or expected theta-hat given total raw score)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_ETX_point_sd <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.sd = NULL, s.anchor = NULL, x.anchor = NULL) {
  if (base::is.null(s.sd    )) {s.sd     <- 10}
  if (base::is.null(s.anchor)) {s.anchor <- 100}
  if (base::is.null(x.anchor)) {x.anchor <- base::round(n.item / 2)}
  settings    <- base::list(model = "E(t|x)", gen = "2PL", tau = "e", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  estimates   <- ptp::add_ETX(observeds, estimates)
  params      <- ptp::params_point_sd(estimates$e, s.sd, x.anchor, s.anchor, p.loss, p.hoss)
  estimates$u <- ptp::tau2u(estimates$e, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_ETX(observeds$x, estimates$e, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

#' @encoding UTF-8
#' @family point_sd
#' @family IRT_ETX
#' @family scaling
#' @title Simulate 2-Parameter Logistic Item Response Theory Data and Scale the Result Using the \code{\link{mean_sd}} Method
#' @description Generates a set of \eqn{N_{person}} known person parameters and \eqn{N_{item}} item parameters for a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{P\left(X_{ij}=1|\theta_j,b_i\right)=\left(1+e^{-a(\theta_j-b_i)}\right)^{-1}}
#' where \eqn{i} and \eqn{j} are indicators for item and person, respectively, \eqn{X_{ij}} is student \eqn{j}'s score on item \eqn{i}, \eqn{\theta_j} is the known parameter for person \eqn{j}, \eqn{a_i} is the known discrimination parameter for item \eqn{i}, and \eqn{b_i} is the known difficulty parameter for item \eqn{i}.
#' \cr\cr From the known parameters simulates an item score matrix, calculates total raw scores (\eqn{x}), estimates a 2PL IRT model, converts the resulting values of \eqn{\hat{\theta}_{2PL}} to unprocessed scaled scores (\eqn{u}), and converts \eqn{u} to reportable scaled scores (\eqn{s}) as described in \code{\link{mean_sd}}.
#' @inheritParams sim_CTT_loss_hoss
#' @inheritParams params_mean_sd
#' @return A list in the form
#' ```
#'   $ knowns     ... list of known person and item parameter vectors
#'     $ t        ...   vector of [n.person] known theta-parameters in ascending order
#'     $ a        ...   vector of [n.item] known a-parameters in ascending order*
#'     $ b        ...   vector of [n.item] known b-parameters in ascending order
#'   $ observeds  ... list of observed item score data
#'     $ X        ...   [n.person] by [n.item] dichotomous item score matrix
#'     $ x        ...   vector of [n.person] total raw score values
#'   $ estimates  ... list of estimated person and item scores
#'     $ t        ...   vector of [n.person] estimated theta-parameters
#'     $ a        ...   vector of [n.item] estimated a-parameters
#'     $ b        ...   vector of [n.item] estimated b-parameters
#'     $ e        ...   vector of [n.person] expected [t] given [observeds$x]
#'     $ u        ...   vector of [n.person] estimated unprocessed scaled scores
#'     $ s        ...   vector of [n.person] estimated unprocessed scaled scores
#'   $ lookup     ... [NULL]
#'   $ map        ... score mapping data frame
#'     $ s        ...   reportable scaled score in ascending order
#'     $ x.min    ...   minimum total raw score associated with [s]
#'     $ x.max    ...   maximum total raw score associated with [s]
#'   $ params     ... list of scaling parameters
#'     $ type     ...   type of scaling ('mean_sd')
#'     $ A        ...   slope scaling constant
#'     $ B        ...   intercept scaling constant
#'     $ loss     ...   calculated value of [loss]
#'     $ hoss     ...   calculated value of [hoss]
#'     $ p.loss   ...   value of argument [p.loss]
#'     $ p.hoss   ...   value of argument [p.hoss]
#'     $ tau.min  ...   calculated value of [tau.min]
#'     $ tau.max  ...   calculated value of [tau.max]
#'     $ tau.loss ...   calculated value of [tau.loss]
#'     $ tau.hoss ...   calculated value of [tau.hoss]
#'     $ s.mean   ...   value of argument [s.mean]
#'     $ s.sd     ...   value of argument [s.sd]
#'   $ settings   ... list of simulation settings (arguments of this function)
#'     $ model    ...   ['E(t|x)'] (psychometric model)
#'     $ gen      ...   ['2PL']    (data-generating model)
#'     $ tau      ...   ['e']      (underlying score scale, or expected theta-hat given total raw score)
#'     $ ...      ...   [n.person], [n.item], [t.mean], [t.sd], [t.sk], [a.mean], [a.sd], [b.mean], [b.sd], [b.sk]
#' ```
#' `*` sorted along with \eqn{b}-parameters in ascending order.
#' @export
sim_ETX_mean_sd <- function(n.person = 100000, n.item = 100, t.mean = 0, t.sd = 1, t.sk = 0, a.mean = 0, a.sd = 0.2, b.mean = 0, b.sd = 0.7, b.sk = 0, p.loss = 0.03, p.hoss = 0.03, s.mean = NULL, s.sd = NULL, n.sd.loss = NULL, n.sd.hoss = n.sd.loss) {
  if (base::is.null(s.mean   )) {s.mean    <- 100}
  if (base::is.null(s.sd     )) {s.sd      <- 10 }
  if (base::is.null(n.sd.loss)) {n.sd.loss <- 3  }
  if (base::is.null(n.sd.hoss)) {n.sd.hoss <- 3  }
  settings    <- base::list(model = "E(t|x)", gen = "2PL", tau = "e", n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  knowns      <- ptp::sim_2PL(n.person = n.person, n.item = n.item, t.mean = t.mean, t.sd = t.sd, t.sk = t.sk, a.mean = a.mean, a.sd = a.sd, b.mean = b.mean, b.sd = b.sd, b.sk = b.sk)
  observeds   <- base::list(X = knowns$X, x = knowns$x)
  knowns      <- base::list(t = knowns$t, a = knowns$a, b = knowns$b)
  estimates   <- ptp::est_2PL(observeds$X)
  estimates   <- ptp::add_ETX(observeds, estimates)
  params      <- ptp::params_mean_sd(estimates$e, s.mean, s.sd, n.sd.loss, n.sd.hoss = n.sd.hoss)
  estimates$u <- ptp::tau2u(estimates$e, params)
  estimates$s <- ptp::u2s(estimates$u, params)
  lookup      <- ptp::lookup_ETX(observeds$x, estimates$e, n.item, params)
  map         <- ptp::score_map(observeds$x, estimates$s)
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = NULL, map = map, params = params, settings = settings)
}

# alt_form ####

#' @encoding UTF-8
#' @family CTT
#' @family scaling
#' @family alt_form
#' @title Simulate an Alternate Test Form Based on CTT
#' @param x A list containing simulated test form generated by a call to \code{\link{sim_CTT_loss_loss}}, \code{\link{sim_CTT_piecewise}}, \code{\link{sim_CTT_point_point}}, \code{\link{sim_CTT_point_mean}}, \code{\link{sim_CTT_point_sd}}, \code{\link{sim_CTT_mean_sd}}.
#' @param mean.db,sd.db Numeric scalars giving the mean and standard deviation of differences in IRT \eqn{b}-parameters used to generate the item score matrix compared to those used to generate the data in `x`.
#' @param mean.da,sd.da Numeric scalars giving the mean and standard deviation of differences in IRT \eqn{a}-parameters used to generate the item score matrix compared to those used to generate the data in `x`.
#' @param pair Logical scalar indicating whether to return both the base form `x` **and** the alternate form generated by this function (`pair = TRUE`) vs. only returning the alternate form generated by this function (`pair = FALSE`).
#' @return When `pair = FALSE`, returns an object with structure identical to `x` that represents an alternate form of the base-form instantiated by `x`. When `pair = TRUE`, returns a list with 2-element list with elements `$base.form` equal to the argument `x` and `$alt.form` containing the alternate form generated by this function.
sim_alt <- function(x, mean.db, sd.db, mean.da = 0, sd.da = 0, pair = TRUE) {
  y <- x
  if (y$settings$model == "CTT" | y$settings$model == "1PL") {
    y$settings$b.mean <- y$settings$b.mean + mean.db
    y$settings$b.sd <- y$settings$b.sd + sd.db
    y$knowns$b <- y$knowns$b + stats::rnorm(base::length(y$knowns$b), mean.db, sd.db)
    y$observeds$X <- ptp::sim_X(y$settings$gen, y$knowns$t, y$knowns$b)
    y$observeds$x <- base::rowSums(y$observeds$X, na.rm = T)
    if (y$settings$model == "CTT") {
      if (y$params$type == "point_point") {y$params <- ptp::params_point_point(y$observeds$x, y$params$x.anchors, y$params$s.anchors, y$params$p.loss, y$params$p.hoss, tau.min = 0, tau.max = y$settings$n.item)}
      else if (y$params$type == "point_sd") {y$params <- ptp::params_point_sd(y$observeds$x, y$params$s.sd, y$params$x.anchor, y$params$s.anchor, y$params$p.loss, y$params$p.hoss)}
      else if (y$params$type == "loss_loss") {y$params <- ptp::params_loss_hoss(y$observeds$X, y$params$loss, y$params$hoss, y$params$p.loss, y$params$p.hoss, tau.min = 0, tau.max = y$settings$n.item)}
      else if (y$params$type == "piecewise") {y$params <- ptp::params_piecewise(y$observeds$x, y$params$x.anchors, y$params$s.anchors, y$params$loss, y$params$hoss, y$params$p.loss, y$params$p.hoss, tau.min = 0, tau.max = y$settings$n.item)}
      else if (y$params$type == "point_mean") {y$params <- ptp::params_point_mean(y$observeds$x, y$params$s.mean, y$params$s.anchor, y$params$x.anchor, y$params$p.loss, y$params$p.hoss)}
      else {y$params <- ptp::params_mean_sd(y$observeds$x, y$params$s.mean, y$params$s.sd, y$params$n.sd.loss, n.sd.hoss = y$params$n.sd.hoss)}
      y$estimates <- base::list(u = ptp::tau2u(y$observeds$x, y$params))
      y$estimates$s <- ptp::u2s(y$estimates$u, y$params)
      y$lookup <- ptp::lookup_CTT(y$observeds$x, y$settings$n.item, y$params)
    } else {
      y$estimates <- ptp::est_1PL(y$observeds$X)
      if (y$params$type == "point_point") {y$params <- ptp::params_point_point(y$estimates$t, y$params$x.anchors, y$params$s.anchors, y$params$p.loss, y$params$p.hoss, tau.min = y$params$tau.min, tau.max = y$params$tau.max)}
      else if (y$params$type == "point_sd") {y$params <- ptp::params_point_sd(y$estimates$t, y$params$s.sd, y$params$x.anchor, y$params$s.anchor, y$params$p.loss, y$params$p.hoss)}
      else if (y$params$type == "loss_loss") {y$params <- ptp::params_loss_hoss(y$estimates$t, y$params$loss, y$params$hoss, y$params$p.loss, y$params$p.hoss, tau.min = y$params$tau.min, tau.max = y$params$tau.max)}
      else if (y$params$type == "piecewise") {y$params <- ptp::params_piecewise(y$estimates$t, y$params$x.anchors, y$params$s.anchors, y$params$loss, y$params$hoss, y$params$p.loss, y$params$p.hoss, tau.min = y$params$tau.min, tau.max = y$params$tau.max)}
      else if (y$params$type == "point_mean") {y$params <- ptp::params_point_mean(y$estimates$t, y$params$s.mean, y$params$s.anchor, y$params$x.anchor, y$params$p.loss, y$params$p.hoss)}
      else {y$params <- ptp::params_mean_sd(y$estimates$t, y$params$s.mean, y$params$s.sd, y$params$n.sd.loss, n.sd.hoss = y$params$n.sd.hoss)}
      y$estimates <- base::list(u = ptp::tau2u(y$observeds$x, y$params))
      y$estimates$s <- ptp::u2s(y$estimates$u, y$params)
      y$lookup <- ptp::lookup_1PL(y$observeds$x, y$estimates$t, y$settings$n.item, y$params)
    }
  } {
    y$settings$a.mean <- y$settings$a.mean + mean.da
    y$settings$b.mean <- y$settings$b.mean + mean.db
    y$settings$a.sd <- y$settings$a.sd + sd.da
    y$settings$b.sd <- y$settings$b.sd + sd.db
    y$knowns$a <- y$knowns$a + stats::rnorm(base::length(y$knowns$a), mean.da, sd.da)
    y$knowns$b <- y$knowns$b + stats::rnorm(base::length(y$knowns$b), mean.db, sd.db)
    y$observeds$X <- ptp::sim_X(y$settings$gen, y$knowns$t, y$knowns$b)
    y$observeds$x <- base::rowSums(y$observeds$X, na.rm = T)
    y$estimates <- ptp::est_2PL(y$observeds$X)
    if (y$settings$model == "2PL") {
      if (y$params$type == "point_point") {y$params <- ptp::params_point_point(y$estimates$t, y$params$x.anchors, y$params$s.anchors, y$params$p.loss, y$params$p.hoss, tau.min = y$params$tau.min, tau.max = y$params$tau.max)}
      else if (y$params$type == "point_sd") {y$params <- ptp::params_point_sd(y$estimates$t, y$params$s.sd, y$params$x.anchor, y$params$s.anchor, y$params$p.loss, y$params$p.hoss)}
      else if (y$params$type == "loss_loss") {y$params <- ptp::params_loss_hoss(y$estimates$t, y$params$loss, y$params$hoss, y$params$p.loss, y$params$p.hoss, tau.min = y$params$tau.min, tau.max = y$params$tau.max)}
      else if (y$params$type == "piecewise") {y$params <- ptp::params_piecewise(y$estimates$t, y$params$x.anchors, y$params$s.anchors, y$params$loss, y$params$hoss, y$params$p.loss, y$params$p.hoss, tau.min = y$params$tau.min, tau.max = y$params$tau.max)}
      else if (y$params$type == "point_mean") {y$params <- ptp::params_point_mean(y$estimates$t, y$params$s.mean, y$params$s.anchor, y$params$x.anchor, y$params$p.loss, y$params$p.hoss)}
      else {y$params <- ptp::params_mean_sd(y$estimates$t, y$params$s.mean, y$params$s.sd, y$params$n.sd.loss, n.sd.hoss = y$params$n.sd.hoss)}
      y$estimates <- base::list(u = ptp::tau2u(y$observeds$x, y$params))
      y$estimates$s <- ptp::u2s(y$estimates$u, y$params)
      y$lookup <- ptp::lookup_CTT(y$observeds$x, y$settings$n.item, y$params)
    } else {
      y$estimates <- ptp::add_ETX(y$observeds, y$estimates)
      if (y$params$type == "point_point") {y$params <- ptp::params_point_point(y$estimates$e, y$params$x.anchors, y$params$s.anchors, y$params$p.loss, y$params$p.hoss, tau.min = y$params$tau.min, tau.max = y$params$tau.max)}
      else if (y$params$type == "point_sd") {y$params <- ptp::params_point_sd(y$estimates$e, y$params$s.sd, y$params$x.anchor, y$params$s.anchor, y$params$p.loss, y$params$p.hoss)}
      else if (y$params$type == "loss_loss") {y$params <- ptp::params_loss_hoss(y$estimates$e, y$params$loss, y$params$hoss, y$params$p.loss, y$params$p.hoss, tau.min = y$params$tau.min, tau.max = y$params$tau.max)}
      else if (y$params$type == "piecewise") {y$params <- ptp::params_piecewise(y$estimates$e, y$params$x.anchors, y$params$s.anchors, y$params$loss, y$params$hoss, y$params$p.loss, y$params$p.hoss, tau.min = y$params$tau.min, tau.max = y$params$tau.max)}
      else if (y$params$type == "point_mean") {y$params <- ptp::params_point_mean(y$estimates$e, y$params$s.mean, y$params$s.anchor, y$params$x.anchor, y$params$p.loss, y$params$p.hoss)}
      else {y$params <- ptp::params_mean_sd(y$estimates$e, y$params$s.mean, y$params$s.sd, y$params$n.sd.loss, n.sd.hoss = y$params$n.sd.hoss)}
      y$estimates <- base::list(u = ptp::tau2u(y$observeds$x, y$params))
      y$estimates$s <- ptp::u2s(y$estimates$u, y$params)
      y$lookup <- ptp::lookup_1PL(y$observeds$x, y$estimates$t, y$settings$n.item, y$params)
    }
  }
  y$map <- ptp::score_map(y$observeds$x, y$estimates$s)
  if (pair) {base::list(base.form = x, alt.form = y)} else {y}
}
