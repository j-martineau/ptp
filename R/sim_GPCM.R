
sim_X_GPCM <- function(t, a, b, D = 1.702, .quiet = F) {
  if (!.quiet) {base::cat("\nCalculate GPCM score probabilities")}
  np <- ptp::N(t)
  ni <- ptp::N(a)
  X  <- base::matrix(0, nrow = np, ncol = ni)
  for (i in 1:ni) {
    B        <- b[[i]]
    nCat     <- 1 + ptp::N(B)
    maxCat   <- nCat - 1
    A        <- base::matrix(a[i]                   , nrow = np, ncol = nCat)
    B        <- base::matrix(base::rep(B, each = np), nrow = np, ncol = nCat)
    P        <- base::matrix(0                      , nrow = np, ncol = nCat)
    p        <- stats::runif(np)
    ix       <- base::rep(0, np)
    sz       <- P
    z        <- A * (t - B)
    sz[ , 1] <- z[ , 1]
    for (cat in 2:maxCat) {sz[ , cat] <- ptp::rsums0(z[ , 1:cat])}
    esz      <- base::exp(sz)
    sesz     <- ptp::rsums0(esz)
    P[ , 1]  <- 1 / (1 + sesz)
    for (cat in 1:maxCat) {P[ , cat + 1] <- esz[ , cat] / (1 + sesz)}
    for (cat in 1:maxCat) {ix[p > P[ , cat + 1], cat + 1] <- cat}
    X[ , i] <- ix
  }
  X
}
