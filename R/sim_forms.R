#' @encoding UTF-8
#' @title Internal Function to Build a Frequency Table
#' @param x The result of a call to
tib <- function(x) {
  y <- tibble::tibble(x = 0:x$sim.settings$ni)                                                                           # initialize return value with just total raw score
  for (f in 1:x$sim.settings$nf) {                                                                                       # FOR each form
    lab <- ptp::p0("form", f)                                                                                            # : label the form
    n   <- dplyr::summarize(dplyr::group_by(tibble::tibble(x = x[[lab]]$x), x), n = dplyr::n())                          # : frequencies of total raw scores on the form
    base::names(n) <- base::c("x", ptp::p0("x.form", f))                                                                 # : set variable naems
    y   <- dplyr::left_join(y, n, by = dplyr::join_by(x))                                                                # : join the form frequencies to the output
  }                                                                                                                      # END FOR
  y
}

# exported ####

#' @encoding UTF-8
#' @family ctt
#' @family scaling
#' @family equating
#' @title Simulate Test Data with Common Items
#' @param model Character scalar from `c('CTT', '1PL', '2PL', 'ETX')` for classical test theory, 1PL IRT, 2PL IRT, and 2PL IRT with underlying score being \eqn{ E \left( \hat{ \theta} | x \right) }.
#' @param nf Integer scalar number of test forms to simulate data for.
#' @param pci Numeric scalar proportion of items common across forms.
#' @param D Numeric scalar IRT scaling constant (default value of 1.702 ensures that logistic ICCs closely approximate normal ogive ICCs).
#' @param quiet Logical scalar indicating whether to suppress user update message.
#' @inheritParams sim_2pl
#' @return A list with `nf + 1` elements of the form
#' ```
#'   $ form1         list of simulated form-1 data
#'     $ t             vector of known person theta parameters
#'     $ a             vector of known item discrimination parameters (only for model = '2PL' or model = 'ETX')
#'     $ b             vector of known item difficulty parameters
#'     $ X             matrix of observed item scores
#'     $ t0            [$ t] before adding any requested skewness
#'     $ a0            [$ a] before conversion to lognormal and rescaling (only for model = '2PL' or model = 'ETX')
#'     $ b0            [$ b] before adding any requested skewness
#'   $ form2         ...
#'   $ form3         ...
#'   $ ...           ...
#'   $ sim.settings  list of data simulation settings including arguments ['], [nf], [pci], and [...]
#' ```
#' @export
sim_forms <- function(gen.model, nf, pci = 0.25, D = 1.702, quiet = F, np = 10000, ni = 50, mt = 0, st = 1, gt = 1, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, rab = 0.85) {
  D         <- ptp:::D_value(D)
  gen.model <- ptp:::update_gen_model(gen.model)
  if (!quiet) {ptp::say("\nSIMULATE ", nf, " ", gen.model, "-BASED TEST FORMS")}

  # abbrevs for convenience
  ctt <- gen.model == "CTT"
  etx <- gen.model == "ETX"
  one <- gen.model == "1PL"
  two <- gen.model == "2PL"
  if (!(ctt | one | two | etx)) {stop("Unrecognized psychometric model '", gen.model, '".')}

  # internal function to extract user settings from [...]
  sets <- base::list(gen.model = ptp::fork(ctt | one, "1PL", "2PL"), pci = pci, nci = NA, nf = nf, np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb)
  if (two | etx) {sets <- base::c(sets, base::list(ma = ma, sa = sa, rab = rab))}
  nci      <- base::ceiling(sets$ni * pci)
  sets$nci <- nci
  NI       <- nci + nf * (sets$ni - nci)
  items    <- 1:NI
  t        <- ptp::sim_t(np = sets$np, mt = sets$mt, st = sets$st, gt = sets$gt, quiet = quiet)
  ci       <- base::sample(items, nci)
  items    <- items[!(items %in% ci)]
  if (ctt | one) {b <- ptp::sim_b( ni = NI, mb = sets$mb, sb = sets$sb, gb = sets$gb, quiet = quiet)}
  else           {b <- ptp::sim_ab(ni = NI, mb = sets$mb, sb = sets$sb, gb = sets$gb, ma = sets$ma, sa = sets$sa, rab = sets$rab, quiet = quiet)}
  for (f in 1:nf) {
    fi    <- base::c(ci, base::sample(items, sets$ni - nci))
    items <- items[!(items %in% fi)]
    if (ctt | one) {
      B     <- b$b[fi]
      B0    <- b$b0[fi]
      X     <- ptp::sim_X(t$t, B, D = D, quiet = quiet)
      x     <- ptp::rsums0(X)
      temp  <- base::list(base::list(t = t$t, b = B, X = X, x = x, t0 = t$t0, b0 = B0))
    } else {
      A    <- b$a[ fi]
      A0   <- b$a0[fi]
      B    <- b$b[ fi]
      B0   <- b$b0[fi]
      X    <- ptp::sim_X(t$t, B, a = A, D = D, quiet = quiet)
      x    <- base::rowSums(X, na.rm = T)
      temp <- base::list(base::list(t = t$t, a = A, b = B, X = X, x = x, t0 = t$t0, a0 = A0, b0 = B0))
    }
    base::names(temp) <- ptp::p0("form", f)
    y <- ptp::fork(f == 1, temp, base::c(y, temp))
  }
  base::c(y, base::list(sim.settings = sets))
}

