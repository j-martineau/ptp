#' @encoding UTF-8
#' @family ctt
#' @family mc
#' @title Simulate Multiple Choice (MC) Item Responses
#' @description Simulates responses to a multiple choice test from known three-parameter logistic item response theory (3-PL IRT) parameters.
#' @details Probability of correct response on item \eqn{ i } for person \eqn{ j } is generated from the 2-PL IRT model \eqn{ P_{ ij } = c_i + \frac{ 1 - c_i }{ 1 + e^{ -a_i \left( \theta_j - b_i \right) } } } where known \eqn{ \theta_j }-, \eqn{ a_i }-, \eqn{ b_i }-, and \eqn{ c_i }-parameters are generated as described in \code{\link{sim_ab}} and \code{\link{sim_c}}.
#' \cr\cr From there, each item \eqn{ i }'s incorrect response options (or foils) \eqn{ f } are addressed by generating foil-specific \eqn{ a_{ if } }-, \eqn{ b_{ if } }-, and \eqn{ c_{ if } }-parameters by adding small amounts of random noise to \eqn{ a }- and \eqn{ c }-parameters, and making the foil-specific \eqn{ b }-parameters a little lower than the correct response \eqn{ b }-parameter.
#' \cr\cr Probabilities of selecting each foil are then initially calculated as \eqn{ P_{ ijf } = c_{ if } + \frac{ 1 - c_{ if } }{ 1 + e^{ -a_{ if } \left( \theta_j - b_{ if } \right) } } } and are then normalized to sum to the probability of incorrect response for each examinee, or \eqn{ P'_{ ijf } = \left( 1 - P_{ ij } \right) P'_{ ijf } / \sum_{ f = 1 }^{ N_f } P_{ ijf } } where \eqn{ N_f } is the number of foils (incorrect response options) per item.
#' \cr\cr Finally, the probabilities of selecting the correct response (\eqn{ P_{ ij } }) and each foil (\eqn{ P'_{ ijf } }) are compared to randomly generated uniformly-distributed values in the interval \eqn{ \left[ 0, 1 \right] } to determine which response an examinee selects.
#' @param name Character scalar name for a simulated test.
#' @param x The result of a call to `sim_ctt_mc`, the result of a call to one of the `add_xxxx` functions with the result of a call to `sim_ctt_mc`, or the result of a call to `ctt_mc_problems`.
#' @param no Integer scalar number of response options per MC item.
#' @param n.rate Scalar target proportion/rate of all responses to be coded as not reached (item responses is coded as `'n'`).
#' @param o.rate Scalar target proportion/rate of examinees omitting the selected item's response (item responses is coded as `'o'`).
#' @param D Numeric scalar IRT scaling constant (default value of 1.702 ensures that logistic ICCs closely approximate normal ogive ICCs).
#' @param .quiet Logical scalar indicating whether to suppress user updates.
#' @inheritParams sim_2pl
#' @return A list with the following structure:
#' ```
#'   $ name      Character scalar test name (value of argument [name])
#'   $ settings  A named list containing the arguments to this function
#'   $ t         A numeric vector of [np] known theta parameters
#'   $ A         An [ni] x [no] matrix of option-specific known item a-parameters
#'   $ B         An [ni] x [no] matrix of option-specific known item b-parameters
#'   $ C         An [ni] x [no] matrix of option-specific known item c-parameters
#'   $ options   A character vector of [no] response options
#'   $ keys      A character vector of [ni] keyed response options
#'   $ R         An [np] x [ni] character item response matrix (see notes)
#'   $ X         An [np] x [ni] 0/1 item score matrix (see notes).
#'   $ r.rate    Either [0] or a target non-reached response rate/proportion
#'   $ o.rate    Either [0] or a target omit response rate/proportion
#'   $ nones     Either [NULL] or a vector of item numbers without correct keys
#'   $ miskeys   Either [NULL] or a list with the following elements
#'     $ item      vector of miskeyed item numbers
#'     $ key       character vector of correct keys
#'   $ doubles   Either [NULL] or a list with the following elements
#'     $ item      vector of item numbers with two correct responses
#'     $ foil      character vector of second correct responses
#'   $ tricky    Either [NULL] or a list with the following elements
#'     $ item      vector of item numbers with some of top 20% choosing tricky foil
#'     $ foil      character vector of tricky/attractive foils
#' ```
#' Notes\cr
#' \cr 1. Responses options are the first `no` uppercase letters.
#' \cr 2. Omt (omitted) responses are coded as `'o'` and scored as `0`.
#' \cr 3. NR (not reached) responses items are coded as `'n'` and scored as `0`.
#' @export
sim_ctt_mc <- function(name, np = 20000, ni = 50, no = 4, mt = 0, st = 1, gt = 0, rab = 0.85, ma = 0, sa = 0.2, mb = 0, sb = 1, gb = 0, D = 1.702, .quiet) {
  D <- ptp:::D_value(D)
  if (!.quiet) {ptp::say("Simulate data for a multiple choice test using a 3PL IRT generating model")}                   # major user update
  opts <- LETTERS[1:no]                                                                                                  # multiple choice responses options {A, B, C, ...}
  keys <- base::sample(opts, ni, replace = T)                                                                            # randomly select one of the options as the key for each item
  nf   <- no - 1                                                                                                         # the number of foils
  t    <- ptp::sim_t(np = np, mt = mt, st = st, gt = gt, .quiet = .quiet)                                                # generate theta parameters
  t    <- base::sort(t$t)                                                                                                # sort thetas
  ab   <- ptp::sim_ab(ni = ni, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, .quiet = .quiet)                  # generate [a] and [b] parameters
  cc   <- ptp::sim_c(ni, no, .quiet = .quiet)                                                                            # generate [c] parameters
  ord  <- base::order(ab$b)                                                                                              # get an indexing vector for ordering item parameters
  A    <- B <- C <- base::matrix(NA, nrow = ni, ncol = no)                                                               # initialize matrices of [a] and [b] parameters for multiple response options
  X    <- R <- base::matrix(NA, nrow = np, ncol = ni)                                                                    # initialize item score and item response matrices
  pdB  <- base::seq(0, 1, length.out = no)[2:no]                                                                         # proportional deviation in incorrect option b-parameters from keyed response b-parameter
  pdI  <- pdB[2] - pdB[1]                                                                                                # interval between proportional deviation values
  A[ , 1] <- ab$a[ord]                                                                                                   # extract and store keyed-choice [a] parameters in first column of A matrix, sorted increasing on [b]
  B[ , 1] <- ab$b[ord]                                                                                                   # extract and store keyed-choice [b] parameters in first column of B matrix, sorted increasing on [b]
  C[ , 1] <- cc                                                                                                          # store keyed-choice [c] parameters in the first column of C matrix
  for (i in 1:ni) {                                                                                                      # FOR each item
    key        <- keys[i]                                                                                                # : get its keyed response
    foils      <- base::sample(opts[opts != key], nf)                                                                    # : get its foil responses
    aa         <- A[i, 1]                                                                                                # : get the keyed-response a-parameter
    bb         <- B[i, 1]                                                                                                # : get the keyed-response b-parameter
    cc         <- C[i, 1]                                                                                                # : get the keyed-response c-parameter
    minB       <- bb - 3 - 2 * stats::runif(1)                                                                           # : set the minimum incorrect response b-parameter between 3 and 5 logits below the keyed-response b-parameter
    rngB       <- bb - minB                                                                                              # : the range between keyed-response b and min distractor b
    intB       <- pdI * rngB                                                                                             # : the interval between distractor b's before adding noise
    difB       <- pdB * rngB + intB * (stats::runif(nf) - 0.5)                                                           # : set distractor b deltas as the proportion of the b-range + a random value between negative one half to positive half the interval between distractor b's
    B[i, 2:no] <- bb - base::sample(difB, nf)                                                                            # : store the generated [b] parameter minus the deltas
    A[i, 2:no] <- aa - 0.1 + 0.2 * stats::runif(nf)                                                                      # : store the generated [a] parameter plus a random value in the interval [-0.1 , 0.1 ]
    C[i, 2:no] <- base::pmax(0, cc - 0.05 + 0.1 * stats::runif(nf))                                                      # : store the generated [c] parameter plus a random value in the interval [-0.05, 0.05], with a lower bound of 0
    P          <- base::matrix(NA, nrow = np, ncol = no)                                                                 # : initialize a matrix of response selection probabilities
    for (j in 1:no) {P[ , j] <- C[i, 1] + (1 - C[i, 1]) / (1 + base::exp(-D * A[i, j] * (t - B[i, j])))}                 # : FOR each response option: store the response-selection probability in the corresponding column
    S          <- base::matrix(base::rep(base::rowSums(P[ , 2:no]), nf), nrow = np, ncol = nf)                           # : sum all foil response probabilities, replicate once per foil, store in a matrix with [nf] columns
    P[ , 2:no] <- P[ , 2:no] / S                                                                                         # : divide each foil response probabilities by the total of foil response probabilities so that foil probabilities sum to 1
    Q          <- 1 - P[ , 1]                                                                                            # : create a vector of probabilities of incorrect response
    Q          <- base::matrix(base::rep(Q, nf), nrow = np, ncol = nf)                                                   # : place [nf] copies into [nf] columns of a matrix
    P[ , 2:no] <- P[ , 2:no] * Q                                                                                         # : multiply the normalized response probabilities by the probability of incorrect response to get foil response probabilities after accounting for probability of correct response
    U          <- stats::runif(np)                                                                                       # : generate a vector of random uniform values for each examinee
    i1         <- U <= P[ , 1]                                                                                           # : index random values less than or equal to the probability of correct response
    X[  , i  ] <- i1 / 1                                                                                                 # : store item score of 1 if random value is less than or equal to probability of correct response, 0 otherwise
    R[i1, i  ] <- key                                                                                                    # : store the key as the item response for examinees scored as correct
    for (f in 1:nf) {                                                                                                    # : FOR each column beyond the correct response
      opt   <- f + 1                                                                                                     # : : choice index is the foil plus one to account for correct response
      foil  <- foils[f]                                                                                                  # : : get the foil (the incorrect response option A, B, C, ...)
      cols  <- 1:f                                                                                                       # : : index all columns lower than the current column
      pPrev <- base::rowSums(P[ , cols, drop = F])                                                                       # : : get the response selection probabilities already accounted for the keyed response and previously addressed foils
      pOpt  <- P[ , opt]                                                                                                 # : : get the probability of selecting this foil
      R[U > pPrev & U <= pPrev + pOpt, i] <- foil                                                                        # : : store the foil as the response if the uniform random number is between the already-accounted for probability and that plus the current probability
    }                                                                                                                    # : END FOR
  }                                                                                                                      # END FOR
  base::list(name = name, settings = base::list(np = np, ni = ni, no = no, mt = mt, st = st, gt = gt, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb), t = t, A = A, B = B, C = C, D = D, options = opts, keys = keys, R = R, X = X, n.rate = 0, o.rate = 0, nones = NULL, miskeys = base::list(item = NULL, key = NULL), doubles = base::list(item = NULL, foil = NULL), tricky = base::list(item = NULL, foil = NULL))
}

#' @describeIn sim_ctt_mc Randomly selects one item and miskeys that item by swapping the key with a randomly selected foil.
#' @export
add_miskey <- function(x, .quiet = F) {
  if (!.quiet) {ptp::say("Miskey an item")}                                                                              # user update
  items <- 1:x$settings$ni                                                                                               # vector of item numbers
  bad   <- base::c(x$miskeys$item, x$nones, x$doubles$item, x$tricky$item, x$omits$item)                                 # vector of item numbers for items with existing problems
  ok    <- items[!(items %in% bad)]                                                                                      # items that do not have a problem
  if (ptp::N(ok) > 0) {                                                                                                  # IF there are any items without problems
    item           <- base::sample(ok, 1)                                                                                # : randomly select an OK item to add a problem to
    key            <- x$keys[item]                                                                                       # : get the correct item key
    miskey         <- base::sample(x$options[x$options != key], 1)                                                       # : randomly select a miskey
    x$X[ , item]   <- (x$R[ , item] == miskey) / 1                                                                       # : rescore the item as correct if item response is the miskey
    x$keys[item]   <- miskey                                                                                             # : store the miskey as the key
    x$miskeys$item <- base::c(x$miskeys$item, item)                                                                      # : append the selected item's number to the vector of numbers of items with miskeys
    x$miskeys$key  <- base::c(x$miskeys$key , key )                                                                      # : append the correct key of the selected item to the vector of correct keys for miskeyed items
  } else {base::stop("There are no remaining items without problems.")}                                                  # ELSE: stop
  x
}

#' @describeIn sim_ctt_mc Randomly selects one item and randomly assigns a foil as the item response to all but `100 / no` percent of correct responses
#' @export
add_none <- function(x, .quiet = F) {
  if (!.quiet) {ptp::say("Remove correct response from an item")}                                                        # user update
  ni    <- x$settings$ni                                                                                                 # number of items
  items <- 1:ni                                                                                                          # vector of item numbers
  bad   <- base::c(x$miskeys$item, x$nones, x$doubles$item, x$tricky$item, x$omits$item)                                 # vector of item numbers for items with existing problems
  ok    <- items[!(items %in% bad)]                                                                                      # vector of item numbers for items without existing problems
  if (ptp::N(ok) > 0) {                                                                                                  # IF there are any items without problems
    i    <- base::sample(ok, 1)                                                                                          # : randomly select an OK item to add a problem to
    np   <- x$settings$np                                                                                                # : number of items
    no   <- x$settings$no                                                                                                # : number of response options per item
    opts <- x$options                                                                                                    # : vector of possible response options
    t    <- x$t                                                                                                          # : get known person thetas
    ab   <- ptp::sim_ab(ni = no, .quiet = .quiet)                                                                        # : generate option-specific a- and b-params
    cc   <- ptp::sim_c(ni = no, .quiet = .quiet)                                                                         # : generate option-specific c-params
    pp   <- base::matrix(NA, nrow = np, ncol = no)                                                                       # : initialize a probability matrix with 1 column per option and 1 row per person
    dp   <- 0.5 * stats::runif(no)                                                                                       # : generate a random noise constant for each option
    dp   <- dp / base::sum(dp)                                                                                           # : make the random noise sum to one
    for (col in 1:no) {                                                                                                  # : FOR each response option
      z <- ab$a[col] * (t - ab$b[col])                                                                                   # : : calculate the z in the exponent of the 3PL IRT model
      pp[ , col] <- cc[col] + (1 - cc[col]) / (1 + base::exp(-z))                                                        # : : store the probability of selecting that option if it were the correct option plus a uniform random constant to differentiate among options at the top end (probs may be larger than one, will be normalized)
      pp[ , col] <- pp[ , col] + dp[col]                                                                                 # : : add the random noise constant for the option
    }                                                                                                                    # : END FOR
    sumP <- base::matrix(base::rep(ptp::rsums0(pp), no), nrow = np, ncol = no)                                           # : row sums of probability matrix replicated so it appears in a column for each response option
    pp   <- pp / sumP                                                                                                    # : normalize probs so each row sums to 1
    R    <- base::rep(opts[no], np)                                                                                      # : store a response vector indicating all chose the last option
    U    <- stats::runif(np)                                                                                             # : generate a uniform random vector
    for (o in (no - 1):1) {                                                                                              # : FOR the next to last option down the first option
      cumP <- ptp::rsums0(pp[ , 1:o, drop = F])                                                                          # : : calculate the probability that each examine chose that option or any preceding option
      R[U <= cumP] <- opts[o]                                                                                            # : : store that response option for values of U less than or equal to the cumulative prob for that option
    }                                                                                                                    # : END FOR
    qt   <- 0.9 + 0.1 * stats::runif(1) - 0.05                                                                           # : generate a quantile threshold in the range 0.85 to 0.95
    j    <- base::which(t > qt)                                                                                          # : numerically index thetas above that quantile threshold
    n    <- ptp::N(j)                                                                                                    # : the number of numerically indexed thetas
    R[j] <- base::sample(opts, n, replace = T, prob = dp)                                                                # : ensure random responses at the very top with probability related to probability bump by response option
    x$R[ , i] <- R                                                                                                       # : store the new response options for the item
    x$X[ , i] <- (R == x$keys[i]) / 1                                                                                    # : rescore the item against the original keyed response option
    x$nones   <- base::c(x$nones, i)                                                                                     # : store the item number of the item from which a correct response was removed
  } else {base::stop("There are no remaining items without problems.")}                                                  # ELSE: stop
  x
}

#' @describeIn sim_ctt_mc Randomly selects one item, randomly selects a second key (correct response), generates an \eqn{ a }- and \eqn{ b }-parameter for that response, selects `100 * (no - 2) / no` percent of responses not matching the second key, calculates the probability of selecting the second key from known \eqn{ \theta }-parameters and the newly generated \eqn{ a }- and \eqn{ b }-parameters, and based on comparison of that probability to uniformly distributed randomly generated numbers, replaces the selected responses with either the second correct response or a randomly-selected incorrect response.
#' @export
add_double <- function(x, .quiet = F) {
  if (!.quiet) {ptp::say("Double key an item")}                                                                          # user update
  ni    <- x$settings$ni                                                                                                 # number of items
  np    <- x$settings$np                                                                                                 # number of persons
  items <- 1:ni                                                                                                          # vector of item numbers
  opts  <- x$options                                                                                                     # vector of possible response options
  bad   <- base::c(x$miskeys$item, x$nones, x$doubles$item, x$tricky$item, x$omits$item)                                 # vector of item numbers for items with existing problems
  ok    <- items[!(items %in% bad)]                                                                                      # vector of item numbers for items without existing problems
  if (ptp::N(ok) > 0) {                                                                                                  # IF there are any items without problems
    xx    <- ptp::rsums0(x$X)                                                                                            # : calculate total raw scores
    item  <- base::sample(ok, 1)                                                                                         # : randomly select an item to double key
    key   <- x$keys[item]                                                                                                # : get the keyed response for this item
    foils <- opts[opts != key]                                                                                           # : get the foil responses for this item
    foil  <- base::sample(foils, 1)                                                                                      # : randomly select a foil to double key
    mult  <- 0.9 + 0.2 * stats::runif(1)                                                                                 # : multiplier for proportion of keyed response proportion to be assigned to the double key
    for (ix in 0:ni) {                                                                                                   # : FOR each total raw score value
      iMatchOther <- base::which(xx == ix & x$X[ , item] == 0 & x$R[ , item] != foil)                                    # : : numerically index examinees with that total raw score and that chose neither the keyed response or the double key
      nMatchOther <- ptp::N(iMatchOther)                                                                                 # : : number of matching examinees
      if (nMatchOther > 0) {                                                                                             # : : IF there are any matching examinees
        iMatchKey   <- base::which(xx == ix & x$X[ , item] == 1   )                                                      # : : : numerically index examinees choosing the keyed response and with this total raw score
        pctKey      <- ptp::N(iMatchKey) / np                                                                            # : : : percent of examinees at this total raw score choosing the key
        pctFoil     <- base::max(0, base::min(1, pctKey * mult - 0.025 + 0.05 * stats::runif(1)))                        # : : : percentage of incorrect, non-double-key responses to change to the double key
        nMatchOther <- base::max(1, base::round(pctFoil * nMatchOther))                                                  # : : : calculate the number of responses to rescore
        iMatchOther <- base::sample(iMatchOther, nMatchOther)                                                            # : : : sample that many incorrect, non-double-key responses to change to the double key
        x$R[iMatchOther, item] <- foil                                                                                   # : : : change those responses to the double key
      }                                                                                                                  # : : END IF
    }                                                                                                                    # : END FOR
    x$X[ , item]   <- (x$R[ , item] == key) / 1                                                                          # : rescore the item using the original key
    x$doubles$item <- base::c(x$doubles$item, item)                                                                      # : append the item number to the vector of items with double keys
    x$doubles$foil <- base::c(x$doubles$foil, foil)                                                                      # : append the second key to the vector of double keys
  } else {base::stop("There are no remaining items without problems.")}                                                  # ELSE: stop
  x
}

#' @describeIn sim_ctt_mc Randomly selects one item to become a "tricky" item with an incorrect response attractive to top scorers, randomly selects a second key attractive to top scoring examinees, and randomly replaces a percent of correct responses of the top scorers with the attractive foil.
#' @export
add_tricky <- function(x, .quiet = F) {
  if (!.quiet) {ptp::say("Make an item foil attractive to top scorers")}                                                 # user update
  items <- 1:x$settings$ni                                                                                               # vector of item numbers
  opts  <- x$options                                                                                                     # vector of possible response options
  bad   <- base::c(x$miskeys$item, x$nones, x$doubles$item, x$tricky$item, x$omits$item)                                 # vector of item numbers for items with existing problems
  ok    <- items[!(items %in% bad)]                                                                                      # vector of item numbers for items without existing problems
  if (ptp::N(ok) > 0) {                                                                                                  # IF there are any items without problems
    item   <- base::sample(ok, 1)                                                                                        # : randomly select an item to make tricky
    pct    <- 0.25 + 0.5 * stats::runif(1)                                                                               # : percent of top scoring correct responses to reassign
    key    <- x$keys[item]                                                                                               # : get that items keyed response
    foil   <- base::sample(opts[opts != key], 1)                                                                         # : randomly select a foil to be attractive to top scorers
    raw    <- base::rowSums(x$X, na.rm = T)                                                                              # : calculate total raw score per person
    iTop   <- raw >= stats::quantile(raw, 0.6 + 0.3 * stats::runif(1))                                                   # : index persons in the top 60 to 90 percent of scorers
    iKey   <- ptp::atoms(x$X[ , item] == 1)                                                                              # : index correct item responses (item score = 1)
    iMatch <- base::which(iTop & iKey)                                                                                   # : numerically index correct responses in the top 20 percent of scorers
    nMatch <- ptp::N(iMatch)                                                                                             # : number of matching cases
    iMatch <- base::sample(iMatch, base::max(1, base::round(pct * nMatch)))                                              # : sample the specified percentage of matching cases
    x$R[iMatch, item] <- foil                                                                                            # : store the tricky foil as the response for the sampled top scorers
    x$X[      , item] <- ptp::atoms(x$R[ , item]) == key                                                                 # : rescore the item with the original key
    x$tricky$item <- base::c(x$tricky$item, item   )                                                                     # : append the item number to the vector of item numbers for tricky items
    x$tricky$foil <- base::c(x$tricky$foil, foil   )                                                                     # : append the attractive foil to the vector of attractive foils
  } else {base::stop("There are no remaining items without problems.")}                                                  # ELSE: stop
  x
}

#' @describeIn sim_ctt_mc Codes `100 * o.rate` percent of item responses as omitted (`'o'`) with greater probability of omit at lower total raw scores and higher item difficulty. If `o.rate` is not supplied, it is randomly drawn from the interval \eqn{ \left[ 0.01, 0.02 \right] }.
#' @export
add_omits <- function(x, o.rate = NULL, .quiet = F) {
  if (x$o.rate > 0) {base::stop("Omit codes were already added.")}                                                       # thrown an error if needed
  if (!.quiet) {ptp::say("Omit some responses")}                                                                         # user update
  ni <- x$settings$ni                                                                                                    # number of items
  np <- x$settings$np                                                                                                    # number of persons
  pv <- ptp::cmeans0(x$X)                                                                                                # calculate item p-values
  if (base::is.null(o.rate)) {o.rate <- 0.01 + 0.01 * stats::runif(1)}                                                   # IF rate is not supplied, randomly generate a mean omit.rate
  o.rates <- ((1 - pv) ^ 2) * o.rate * (stats::runif(ni) ^ 6)                                                            # create a highly right skewed distribution of item-specific omit rates with stochastically higher omit rates for harder items
  o.rates <- o.rates * o.rate / base::mean(o.rates)                                                                      # dilate the omit rates so the average omit rate equals the target omit rate
  for (i in 1:ni) {                                                                                                      # FOR each item
    key  <- x$keys[i]                                                                                                    # : get the keyed response for that item
    raw  <- ptp::rsums0(x$X)                                                                                             # : calculate raw score per person
    pct  <- raw / ni                                                                                                     # : percent of responses to omit per person
    U    <- stats::runif(np)                                                                                             # : uniform random values
    U    <- pct * U                                                                                                      # : multiplied to get the probability of each item response being omitted
    cut  <- stats::quantile(U, o.rates[i])                                                                               # : set a cutoff at the [o.rate]-th percentile of the multiplied probability
    j    <- U <= cut                                                                                                     # : index persons for whom to omit responses
    x$R[j, i] <- "o"                                                                                                     # : recode those responses as omitted
    x$X[ , i] <- ptp::atoms(x$R[ , i]) == key                                                                            # : rescore the item with the original key
  }                                                                                                                      # END FOR
  x$o.rate <- o.rate                                                                                                     # store the omitted-response rate to the vector of rates
  x
}

#' @describeIn sim_ctt_mc Codes approximately `100 * n.rate` percent of item responses as not reached ('n') with not-reached strings only at the end of item response strings for an individual student, and higher not-reached rates for lower overall-scoring examinees. If `n.rate` is not supplied, it is randomly drawn from the interval \eqn{ \left[ 0.1, 0.2 \right] }.
#' @export
add_nrs <- function(x, n.rate = NULL, .quiet = F) {
  if (x$n.rate > 0) {base::stop("Not reached codes were already added.")}                                                # thrown an error if needed
  if (!.quiet) {ptp::say("Enforce a consequential not-reached rate")}                                                    # user update
  if (base::is.null(n.rate)) {n.rate <- 0.1 + 0.1 * stats::runif(1)}                                                     # if rate is not supplied, randomly generate
  ni    <- x$settings$ni                                                                                                 # number of items
  np    <- x$settings$np                                                                                                 # number of persons
  Y     <- 1 - x$X                                                                                                       # matrix of incorrect item score indicators
  y     <- ptp::rsums0(Y)                                                                                                # total of incorrect item scores by person
  ppNR  <- y / ni                                                                                                        # probability of having not-reached items per person
  ppNR  <- ppNR * stats::runif(np) * n.rate                                                                              # multiplied by random uniform
  niNR  <- ppNR * ni                                                                                                     # current fractional number of items not reached per person
  curNR <- base::sum(niNR)                                                                                               # calculate current total number of not-reached codes
  expNR <- n.rate * ni * np                                                                                              # calculate expected total number of not-reached codes
  ppNR  <- ppNR * curNR / expNR                                                                                          # ensure not-reached code rate is approximately [nr.rate]
  niNR  <- base::pmax(0, base::pmin(ni, base::round(ppNR * ni)))                                                         # final integer numbers of not-reached items per person
  unNR  <- base::sort(base::unique(niNR[niNR != 0]))                                                                     # vector of unique numbers of not-reached items across persons
  for (nNR in unNR) {                                                                                                    # FOR each unique number of responses to mark as not reached for any given examinee
    ptp::say(".")                                                                                                        # : minor user update
    rows <- base::which(niNR == nNR)                                                                                     # : index persons to be recoded
    if (ptp::N(rows) > 0) {                                                                                              # : IF there are any person records to be recoded
      keep <- ni - nNR                                                                                                   # : : number of item values to keep for those persons
      cols <- ptp::fork(keep == 0, 1:ni, ptp::fork(keep == ni, 1:ni, (keep + 1):ni))                                     # : : index columns to be recoded
      if (ptp::N(cols) > 0) {                                                                                            # : : IF there are item records to be recoded
        x$X[rows, cols] <- 0                                                                                             # : : : recode person x item scores as zero
        x$R[rows, cols] <- 'n'                                                                                           # : : : recode person x item responses as not reached
      }                                                                                                                  # : : END IF
    }                                                                                                                    # : END IF
  }                                                                                                                      # END FOR
  x$n.rate <- n.rate                                                                                                     # store the not-reached rate
  x
}

#' @describeIn sim_ctt_mc Simulates data by calling `sim_mc(.)`, then adds problems to the data by:
#' \itemize{
#'    \item Miskeying one item,
#'    \item Modifying a different item to have no correct response,
#'    \item Double keying a different item,
#'    \item Modifying a different item to have an incorrect response attractive to high-ability examinees,
#'    \item Replacing approximately `100 * o.rate` percent of all responses with the omit code where omits are more likely for harder items and for lower ability examinees, and
#'    \item Replacing ends of some examinee response strings with strings of not-reached codes (`'n'`) such that approximately `100 * n.rate` percent of item responses are coded as not reached.
#' }
#' See other functions for how rates `n.rate` and `o.rate` are generated if they are not supplied.
#' @export
sim_ctt_mc_problems <- function(name, np = 20000, ni = 50, no = 4, mt = 0, st = 1, gt = 0, rab = 0.85, ma = 0, sa = 0.2, mb = 0, sb = 1, gb = 0, D = 1.702, n.rate = NULL, o.rate = NULL, .quiet = F) {
  D <- ptp:::D_value(D)
  x <- ptp::sim_ctt_mc(name, np = np, ni = ni, no = no, mt = mt, st = st, gt = gt, rab = rab, ma = ma, sa = sa, mb = mb, sb = sb, gb = gb, D = D, .quiet = .quiet)
  x <- ptp::add_miskey(x, .quiet = .quiet)
  x <- ptp::add_none(x, .quiet = .quiet)
  x <- ptp::add_double(x, .quiet = .quiet)
  x <- ptp::add_tricky(x, .quiet = .quiet)
  x <- ptp::add_omits(x, o.rate, .quiet = .quiet)
  x <- ptp::add_nrs(x, n.rate, .quiet = .quiet)
  x
}

#' @encoding UTF-8
#' @family ctt
#' @family mc
#' @title Calculate Classical Test Theory (CTT) Statistics
#' @description Calculate CTT statistics for an `ni`-item multiple-choice test as simulated via \code{\link{sim_mc}} or \code{\link{}}.
#' @param x The result of a call to \code{\link{sim_ctt_mc}} or one of its associated `add_xxxx` functions or a call to \code{\link{sim_ctt_problems}}
#' @param plot Logical scalar indicating whether to plot the results of the analysis.
#' @inheritParams plot_ctt_mc_analysis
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
analyze_ctt_mc <- function(x, plot = T, m = 4, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 7.3, w = 6.515, dir = getwd(), sub.dir = "ctt_mc_stats", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {ptp::say("Calculate classical item statistics")}                                                         # major user update
  arg  <- x                                                                                                              # store the argument so [x] can contain total raw scores
  opts <- base::c(x$options, "o"  , "n" )                                                                                # item response values
  labs <- base::c(x$options, "Omt", "NR")                                                                                # item response labels
  R    <- x$R                                                                                                            # extract the item response matrix
  X    <- x$X                                                                                                            # extract the item score matrix
  np   <- base::nrow(X)                                                                                                  # number of persons
  ni   <- base::ncol(X)                                                                                                  # number of items
  no   <- ptp::N(opts)                                                                                                   # number of response choices per item
  df   <- base::min(8, base::ceiling(ni / 5))                                                                            # degrees of freedom for smoothing proportion curves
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
    rb[ i] <- polycor::polyserial(x[okBoth], xi[okBoth])                                                                 # : calculate and store the item biserial correlation
    rpb[i] <- ptp::cor0(x[okBoth], xi[okBoth])                                                                           # : calculate and store the item point-biserial correlation
    for (j in 1:no) {                                                                                                    # : FOR each option
      opt       <- opts[j]                                                                                               # : : get the option value
      iMatch    <- ri == opt                                                                                             # : : : logically index not reached persons for the item
      iMatch[base::is.na(iMatch)] <- F                                                                                   # : : : do not count not-reached responses as matched
      xMatch    <- iMatch / 1                                                                                            # : : score the match as 0/1
      xTop      <- xMatch[iTop & okX]                                                                                    # : : extract item scores of the top 10 percent
      N[  i, j] <- ptp::N(base::which(iMatch))                                                                           # : : store the frequency of choosing this option for this item
      P[  i, j] <- N[i, j] / np                                                                                          # : : store the proportional frequency of choosing this option for this item
      RB[ i, j] <- polycor::polyserial(x[okX], xMatch[okX])                                                              # : : store the option biserial correlation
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
  y     <- base::list(x = arg, n = n, p = pv, rpb = rpb, rb = rb, n.opt = N, p.opt = P, rpb.opt = RPB, rb.opt = RB, p.top10 = TOP, mn.opt = MN, sd.opt = SD, smooths = smooths, mx = mx, sx = sx, vx = vx, vi = vi, alpha = alpha, SEM = SEM, alpha.without = rxx)
  if (plot) {ptp::plot_ctt_mc_analysis(y, m = m, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)}
  y
}

#' @encoding UTF-8
#' @family ctt
#' @family mc
#' @title Plot and Save/Render Simulated Classical Test Theory Analysis Results
#' @description Plot the results of CTT statistical analysis
#' @param x The result of calling \code{\link{analyze_ctt_mc}}.
#' @details Default values of the arguments `h` and `w` assume plots should fit on the left half of a widescreen PowerPoint slide with room for 0.1" margins around the plot.
#' @inheritParams plot_freq_smooth
#' @inheritParams process_plots
#' @return `NULL`. Called for side effects of building and saving/rendering plots.
#' @export
plot_ctt_mc_analysis <- function(x, m = 4, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 7.3, w = 6.515, dir = getwd(), sub.dir = "ctt_mc_stats", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {ptp::say("Build/render/save analysis plots")}                                                                                    # major user update
  smooths  <- x$smooths                                                                                                                          # list of smoothed option-response frequency curves
  opts     <- x$x$options                                                                                                                        # vector of response options
  name     <- x$x$name                                                                                                                           # test name
  alpha    <- ptp::spf("%0.3f", x$alpha)                                                                                                         # Cronbach's alpha formatted to 3 decimals
  SEM      <- ptp::spf("%0.3f", x$SEM)                                                                                                           # testwide standard error of measurement to 3 decimals
  ni       <- x$x$settings$ni                                                                                                                    # number of items
  sub      <- ptp::p0("  Test  = ", name, "\n  Alpha = ", alpha, "\n  SEM   = ", SEM)                                                            # subtitle for the testwide analysis plot
  lab      <- "Observed Total Raw Score Distribution with Smoothing"                                                                             # title for the testwide analysis plot
  xlab     <- "Total Raw Score"                                                                                                                  # x-axis title for testwide analysis plot
  p        <- ptp::plot_freq_smooth(x$n$x, x$n$n, lab, xlab, m = m, sub = sub, cap = cap, border = border, cex = cex, .quiet = .quiet)           # build the testwide analysis plot
  p        <- ptp::named_scalar_list(p, prefix, "testwide")                                                                                      # place it in a named scalar list for processing
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)         # process it quietly
  base::rm(p); base::gc()                                                                                                                        # housekeeping to avoid bogging down
  xlab     <- "Percent of Maximum Score"                                                                                                         # x-axis title for item-level plots
  ylab     <- "Smoothed Percent Choosing"                                                                                                        # y-axis title for item-level plots
  nCase    <- ni + 1                                                                                                                             # the number of cases in the item-level plot data frames
  nOpts    <- ptp::N(opts) + 2                                                                                                                   # add two options (omit and not reached)
  OPTS     <- base::c(opts, "o"  , "n" )                                                                                                         # add additional two option labels
  OPTS     <- base::factor(OPTS, OPTS, ordered = T)                                                                                              # make an ordered factor to ensure it displays in correct order
  opts     <- base::c(opts, "Omt", "NR")                                                                                                         # add additional two option labels without single-letter abbreviation
  interval <- base::floor((ni - 4) / 4)                                                                                                          # the number of cases between response labels superimposed on response frequency curves
  cases0   <- 4 + interval * 0:ni                                                                                                                # way too many cases at the right intervals
  maxCase  <- ni - 4                                                                                                                             # the maximum allowable case (avoids printing on the panel)
  cases0   <- cases0[cases0 <= maxCase]                                                                                                          # get just the cases that exist
  colors   <- ptp::ptp_colors(nOpts)                                                                                                             # color palette
  for (i in 1:ni) {                                                                                                                              # FOR each item
    if (!.quiet) {ptp::say(".")}                                                                                                                 # : minor user update
    lab <- ptp::p0("Item Analysis for Item ", i, " of ", name)                                                                                   # : plot title
    sub <- ptp::ctt_mc_subtitles(x, i)                                                                                                           # : generate the plot subtitle
    x1  <- smooths[[i]]                                                                                                                          # : extract the item's smoothed response frequency curves
    xs  <- 100 * base::rep(x1$x, nOpts) / ni                                                                                                     # : x-axis values (rescaled to 0 through 100 percent), one section per response option
    ys  <- 100 * ptp::atoms(x1[ , 2:base::ncol(x1)])                                                                                             # : y-axis values
    os  <- base::rep(OPTS, each = nCase)                                                                                                         # : response-option case identifiers/labels
    x1  <- tibble::tibble(x = xs, y = ys, Response = os)                                                                                         # : data frame for plotting the response-frequency curves
    for (o in 1:nOpts) {                                                                                                                         # : FOR each response option (to build curve-labeling data frame)
      subX1 <- x1[x1$Response == OPTS[o], ]                                                                                                      # : : get the relevant subset of the response option curves data frame
      cases <- 2 * (o - 1) + cases0                                                                                                              # : : get the cases at which to extract curve labels, offset so different option-labels don't overlap
      cases <- cases[cases <= maxCase]                                                                                                           # : : remove any cases that go beyond the maximum possible case
      subX1 <- subX1[cases, ]                                                                                                                    # : : extract just the selected cases from the data frame subset
      x2    <- ptp::fork(o == 1, subX1, base::rbind(x2, subX1))                                                                                  # : : store the subset of rows in the response-curve labeling data frame
    }                                                                                                                                            # : END FOR
    x1   <- x1[!base::is.na(x1$y), ]                                                                                                             # : remove cases with missing values from the response-curve data frame
    x2   <- x2[!base::is.na(x2$y), ]                                                                                                             # : remove cases with missing values from the response-curve labeling data frame
    brks <- base::seq(0, 100, by = 10)                                                                                                           # : x- and y-axis breaks
    lims <- base::c(0, 100)                                                                                                                      # : x- and y-axis limits
    exps <- ggplot2::expansion(0.03, 0)                                                                                                          # : x- and y-axis expansion (multiplicative, additive)
    p    <- ggplot2::ggplot(data = x1, mapping = ggplot2::aes(x = x, y = y, color = Response, linetype = Response))                              # : initialize the plot with color and line type dependent on response option
    p    <- p + ggplot2::geom_line(linewidth = 0.4, na.rm = T)                                                                                   # : apply lines to the plot to draw the response-frequency curves
    p    <- p + ggplot2::annotate(geom = "label", x = x2$x, y = x2$y, label = x2$Response, hjust = 0.5, vjust = 0.5, color = "white",            # : annotate the plot using the labeling data frame, but in white serve as a background for the colored labels
                                  label.padding = grid::unit(0.05, "lines"), label.r = grid::unit(0.05, "lines")   , na.rm = T      )            # :   ...
    for (o in 1:nOpts) {                                                                                                                         # : FOR each response option (to label the curves)
      x3 <- x2[x2$Response == OPTS[o], ]                                                                                                         # : : get just the applicable section of the response-curve labeling data frame
      p <- p + ggplot2::annotate(geom = "text", x = x3$x, y = x3$y, label = x3$Response, hjust = 0.5, vjust = 0.5, color = colors[o], na.rm = T) # : : annotate the plot to place the labels on the response-frequency curves
    }                                                                                                                                            # : END FOR
    p <- p + ggplot2::scale_color_manual(values = colors)                                                                                        # : set the color palette
    p <- p + ggplot2::scale_linetype_manual(values = ptp::ptp_linetypes(nOpts))                                                                  # : set the line type palette
    p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = brks, limits = lims, expand = exps)                                               # : set the properties of the x-axis (0 to 100 by 10s, expanded by 2% on each end)
    p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = brks, limits = lims, expand = exps)                                               # : set the properties of the y-axis (ditto)
    p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, panel = T, border = border, cex = cex)                                             # : polish the plot appearance
    p <- ptp::named_scalar_list(p, prefix, "ia.item.", i)                                                                                        # : place it in a named scalar list for processing
    ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)       # : process the plot quietly (done here to avoid building a massive list of plots for processing at the end)
    base::rm(p); base::gc()                                                                                                                      # : housekeeping to avoid bogging down with uncollected garbage of large plot objects
  }                                                                                                                                              # END FOR
  if (!.quiet) {ptp::say("Done!")}                                                                                                               # major user update
}
