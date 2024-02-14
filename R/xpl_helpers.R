# internal function to calculate the number of dichotomous items
ni_xpl <- function(b, a = NULL, c = NULL) {
  uni <- base::unique(base::c(ptp::N(b), ptp::N(a), ptp::N(c)))                                                          # unique numbers of item params
  nu  <- ptp::N(uni)                                                                                                     # length of the vector
  if (nu > 1) {                                                                                                          # IF there is more than one
    uni <- uni[uni != 0]                                                                                                 # : remove any zero lengths
    if (ptp::N(uni) > 1) {                                                                                               # : IF there are still more than one
      uni <- uni[uni != 1]                                                                                               # : : remove any one lengths
      if (ptp::N(uni) > 1) {base::stop("Inconsistent lengths among [a], [b], and [c] item parameters.")}                 # : : IF there are still more than one, lengths mismatch
    }}                                                                                                                     # END IF : END IF
  uni
}

# internal function to fill out item parameters into an [np] by [ni] matrix
par_mat <- function(x, np, ni) {
  if      (ptp::N(x) == ni) {base::matrix(base::rep(x, each  = np     ), nrow = np, ncol = ni)}                          # IF length matches number of items, rep each np times
  else if (ptp::N(x) == np) {base::matrix(base::rep(x, times = ni     ), nrow = np, ncol = ni)}                          # ELSE IF length matches number of persons, rep the vector ni times
  else if (ptp::N(x) == 1 ) {base::matrix(base::rep(x, times = ni * np), nrow = np, ncol = ni)}                          # ELSE IF length one, fill the whole matrix with the value
  else {stop("Invalid argument length of [x]")}
}

# internal function to infer the dichotomous IRT model
infer_mod <- function(a = NULL, c = NULL) {
  customA <- ptp::fork(ptp::N(a) == 1, a != 1, ptp::N(a) != 0) # whether there is any custom a param (i.e., not the default = 1)
  customC <- ptp::fork(ptp::N(c) == 1, c != 0, ptp::N(c) != 0) # whether there is any custom c param (i.e., not the default = 0)
  ptp::fork(customC, "3PL", ptp::fork(customA, "2PL", "1PL"))
}
