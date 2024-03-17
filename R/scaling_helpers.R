# internals ####

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Expand Abbreviations for Scaling Methods
#' @inheritParams sim_scales
#' @return Character scalar
#' @export
update_scale_method <- function(scaling.method) {
  scaling.method <- ptp::replace_chars(base::tolower(scaling.method), " _.", "-")
  if      (scaling.method == "lh" ) {scaling.method <- "loss-hoss"  }
  else if (scaling.method == "pw" ) {scaling.method <- "piecewise"  }
  else if (scaling.method == "pp" ) {scaling.method <- "point-point"}
  else if (scaling.method == "pm" ) {scaling.method <- "point-mean" }
  else if (scaling.method == "ps" ) {scaling.method <- "point-sd"   }
  else if (scaling.method == "ms" ) {scaling.method <- "mean-sd"    }
  else if (scaling.method == "arc") {scaling.method <- "arcsin"     }
  scaling.method
}

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Translate Aliases for Dichotomous IRT Models
#' @inheritParams sim_scales
#' @return Character scalar
#' @export
update_gen_model <- function(gen.model) {
  gen.model <- base::toupper(gen.model)
  if      (gen.model %in% base::c("1", "ONE"  )) {gen.model <- "1PL"}
  else if (gen.model %in% base::c("2", "TWO"  )) {gen.model <- "2PL"}
  else if (gen.model %in% base::c("3", "THREE")) {gen.model <- "3PL"}
  gen.model
}

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Translate Aliases for Dichotomous IRT Models
#' @inheritParams sim_scales
#' @return Character scalar
#' @export
update_fit_model <- function(fit.model) {
  fit.model <- base::toupper(fit.model)
  if      (fit.model %in% base::c("1", "ONE"  )) {fit.model <- "1PL"}
  else if (fit.model %in% base::c("2", "TWO"  )) {fit.model <- "2PL"}
  else if (fit.model %in% base::c("3", "THREE")) {fit.model <- "3PL"}
  fit.model
}

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Calculate Default Scaling Parameters from Data Generating Model, Scaling Method, Simulation Settings, and `...` Arguments
#' @param gen.model Character scalar data generating psychometric model from \code{c('CTT', '\link[est_1PL]{1PL}', '\link[est_2PL]{2PL}', '\link[=est_ETX]{ETX}')} for, respectively, classical test theory, 1-parameter logistic item response theory (1PL IRT), 2-parameter logistic item response theory (2PL IRT), and expected \eqn{ \hat { \theta } } given total raw score, or \eqn{ E \left( \hat{ \theta } | x \right) }. Converted to uppercase to make this argument case insensitive. Also accepts `1` and `'ONE'` for `'1PL'` and accepts `2` and `'TWO'` for `'2PL'`
#' @param fit.model Character scalar fitted psychometric model from \code{c('CTT', '\link[est_1PL]{1PL}', '\link[est_2PL]{2PL}', '\link[=est_ETX]{ETX}')} for, respectively, classical test theory, 1-parameter logistic item response theory (1PL IRT), 2-parameter logistic item response theory (2PL IRT), and expected \eqn{ \hat { \theta } } given total raw score, or \eqn{ E \left( \hat{ \theta } | x \right) }. Converted to uppercase to make this argument case insensitive. Also accepts `1` and `'ONE'` for `'1PL'` and accepts `2` and `'TWO'` for `'2PL'`
#' @param scaling.method Character scalar scaling method from \code{c('\link[=loss_hoss]{loss-hoss}', '\link{piecewise}', '\link[=point_point]{point-point}', \link[=point_mean]{point-mean}'', '\link[=point_sd]{point-sd}', '\link[=mean_sd]{mean-sd}', '\link{arcsin}')}. Converted to lower case and spaces, periods, and underscores are replaced by hyphens to make this argument case insensitive and accepting of values with spaces, periods, and/or underscores rather than hyphens. Abbreviations are also valid where `'lh'` indicates `'loss-hoss'`, `'pw'` indicates `'piecewise'`, `'pp'` indicates `'point-point'`, `'pm'` indicates `'point-mean'`, `'ps'` indicates `'point-sd'`, `'ms'` indicates `'mean-sd'`, and `'arc'` indicates `'arcsin'`. Note that method `'arcsin'` is implemented only for `fit.model = 'CTT'`.
#' @param tau Numeric vector of values on the underlying score scale, or \eqn{ \tau }. Must be on the total raw score scale for the `'arcsine'` scaling method.
#' @param tau.lab Character scalar name of the variable used as \eqn{ \tau }. Must be a value from from `c('x', 't', 'e')` for \eqn{ x } (total raw score), theta-hat \eqn{ \hat{ \theta } }, or \eqn{ E \left( \hat{ \theta } | x \right) }, respectively. Must be `'x'` for the `'arcsin'` scaling method.
#' @param K Maximum total raw score.
#' @inheritParams sim_2pl
#' @inheritDotParams sim_scale
#' @return A named list of scaling parameters
#' @export
default_scaling_params <- function(fit.model, scaling.method, np = 10000, ni = 50, mt = 0, st = 1, gt = 0, rab = 0.85, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, D = 1.702, K = NULL, ...) {
  D            <- ptp:::D_value(D)                                                                                       # validate [D]
  fit.model    <- ptp::update_fit_model(fit.model)                                                                       # finalize the model
  scaling.method <- ptp::update_scale_method(scaling.method)                                                             # finalize the method
  K    <- ptp::fork(base::is.null(K), ni, K)                                                                             # get the right value for K
  dots <- base::list(...)                                                                                                # simulation settings and scaling params
  labs <- base::names(dots)                                                                                              # names of sim scaling params
  ctt  <- fit.model    == "CTT"          ;  etx <- fit.model    == "ETX"         ;  one  <- fit.model    == "1PL"        # abbrevs for convenience
  two  <- fit.model    == "2PL"          ;  pcm <- fit.model    == "PCM"         ;  gpcm <- fit.model    == "GPCM"       #   ...
  lh   <- scaling.method == "loss-hoss"  ;  arc <- scaling.method == "arcsin"    ;  pw   <- scaling.method == "piecewise"#   ...
  pp   <- scaling.method == "point-point";  pm  <- scaling.method == "point-mean";  ps   <- scaling.method == "point-sd" #   ...
  ms   <- scaling.method == "mean-sd"                                                                                    #   ...
  if (!(ctt | one | two | etx | pcm | gpcm     )) {stop("Unrecognized psychometric model '", fit.model , "'.")}          # validate [model]
  if (!(lh  | pw  | arc | pp  | pm  | ps   | ms)) {stop("Unrecognized scaling method '"    , scaling.method, "'.")}        # validate [method]
  dots      <- base::list(...)                                                                                           # get a list of the [...] args
  labs      <- base::names(dots)                                                                                         # get names of [...] args
  gen.model <- ptp::fork(ctt | one, "1PL", ptp::fork(two | etx, "2PL", ptp::fork(pcm, "PCM", "GPCM")))                   # get the data generating IRT model
  sets      <- base::list(fit.model = fit.model, gen.model = gen.model, np = np, ni = ni, mt = mt, st = st,              # store the simulation settings for a 1PL simulation
                          gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, D = D)                                          #   ...
  if (two | etx) {sets <- base::c(sets, base::list(ma  = ma, sa = sa, rab = rab))}                                       # and if appropriate append a-paramter settings and a-b correlation
  st    <-  sets$st                                                                                                      # standard deviation of theta (sim setting)
  mt    <-  sets$mt                                                                                                      # mean of theta (sim setting)
  px    <-   0.025                                                                                                       # setting to expand range of scale by 2% at each end
  PX    <-  -0.025                                                                                                       # setting to cap scale range to truncate for ~1% of scores
  L     <-  100                                                                                                          # LOSS for scaling methods that do not auto-calculate LOSS
  H     <-  L + K                                                                                                        # HOSS...
  NL    <-  NULL                                                                                                         # abbrev for convenience
  s03   <-  base::round(base::c(L + K / 4, L + K / 2, L + 3 * K / 4))                                                    # fixed CTT reporting scale anchoring points for piecewise scaling method
  st3   <-  base::c(-2 * st, st, 2 * st)                                                                                 # fixed IRT underlying...
  t03   <-  base::round(base::c(0.2 * K, 0.6 * K, 0.75 * K))                                                             # fixed CTT underlying...
  pst0  <-  base::round(0.40 * K)                                                                                        # fixed CTT underlying scale anchoring point for point-sd method
  pmt0  <-  base::round(0.25 * K)                                                                                        # fixed CTT underlying scale anchoring point for point-mean method
  ppt1  <-  base::round(0.45 * K)                                                                                        # fixed CTT underlying scale first  anchoring point for point-point method
  ppt2  <-  base::round(0.75 * K)                                                                                        # fixed CTT underlying scale second anchoring point for point-point method
  s0ps  <-  base::round(L + K / 2)                                                                                       # anchor point-sd scaled scores at 50 percent of the way between loss and hoss
  s0pm  <-  base::round(L + K / 4)                                                                                       # anchor point-mean scaled scores at 25 percent...
  s1pp  <-  (L + K / 2) - (K / 10)                                                                                       # anchor first of point-point at 40 percent...
  s2pp  <-  (L + K / 2) + (K / 4)                                                                                        # anchor second of point-point scaled scores at 75 percent...
  s0arc <-  L                                                                                                            # anchor arcsin scaled scores at total raw score of zero
  t0arc <-  0                                                                                                            # anchor arcsin raw scores at total raw score of zero
  s.sem <-  2                                                                                                            # set SEM to 3 scaled score points
  s.mn  <-  L + K / 2                                                                                                    # set mean of scaled scores to the LOSS plus one half of the number of raw score points
  s.sd  <-  K / 4                                                                                                        # set standard deviation of scaled scores to a quarter of the number of points
  nsl   <-  nsh   <- 3.5                                                                                                 # set LOSS and HOSS to 3.5 standard deviations below and above the mean scaled score
  nsl.c <-  nsh.c <- 2                                                                                                   # set LOSS and HOSS to 3.5 standard deviations below and above the mean scaled score
  tmin  <-  0                                                                                                            # set min tau value to 0 raw score points
  defs  <-  base::list(                                                                                                  # default values for scaling parameters by psychometric model and scaling method
    `CTT`  = base::list(`arcsin`      = base::list(                                                                          K       = K , tau0 = t0arc   ,                 s0   = s0arc, s.sem = s.sem),
                        `mean-sd`     = base::list(                    n.sd.loss = nsl.c, n.sd.hoss = nsh.c,                                                                s.mn = s.mn , s.sd  = s.sd ),
                        `point-sd`    = base::list(                    p.loss    = PX   , p.hoss    = PX   ,                               tau0 = pst0    ,                 s0   = s0ps , s.sd  = s.sd ),
                        `loss-hoss`   = base::list(loss = L, hoss = H, p.loss    = PX   , p.hoss    = PX   , tau.min = tmin, tau.max = K                                                               ),
                        `piecewise`   = base::list(loss = L, hoss = H, p.loss    = PX   , p.hoss    = PX   , tau.min = tmin, tau.max = K , tau0 = t03     ,                 s0   = s03                 ),
                        `point-mean`  = base::list(                    p.loss    = PX   , p.hoss    = PX   ,                               tau0 = pmt0    ,                 s0   = s0pm , s.mn  = s.mn ),
                        `point-point` = base::list(                    p.loss    = PX   , p.hoss    = PX   , tau.min = tmin, tau.max = K , tau1 = ppt1    , tau2 = ppt2   , s1   = s1pp , s2    = s2pp )),
    `1PL`  = base::list(`mean-sd`     = base::list(                    n.sd.loss = nsl  , n.sd.hoss = nsh  ,                                                                s.mn = s.mn , s.sd  = s.sd ),
                        `point-sd`    = base::list(                    p.loss    = px   , p.hoss    = px   ,                               tau0 = mt + st ,                 s0   = s0ps , s.sd  = s.sd ),
                        `loss-hoss`   = base::list(loss = L, hoss = H, p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL                                                              ),
                        `piecewise`   = base::list(loss = L, hoss = H, p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL, tau0 = mt + st3,                 s0   = s03                 ),
                        `point-mean`  = base::list(                    p.loss    = px   , p.hoss    = px   ,                               tau0 = mt - st ,                 s0   = s0pm , s.mn  = s.mn ),
                        `point-point` = base::list(                    p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL, tau1 = mt - st , tau2 = mt + st, s1   = s1pp , s2    = s2pp )),
    `2PL`  = base::list(`mean-sd`     = base::list(                    n.sd.loss = nsl  , n.sd.hoss = nsh  ,                                                                s.mn = s.mn , s.sd  = s.sd ),
                        `point-sd`    = base::list(                    p.loss    = px   , p.hoss    = px   ,                               tau0 = mt + st ,                 s0   = s0ps , s.sd  = s.sd ),
                        `loss-hoss`   = base::list(loss = L, hoss = H, p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL                                                              ),
                        `piecewise`   = base::list(loss = L, hoss = H, p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL, tau0 = mt + st3,                 s0   = s03                 ),
                        `point-mean`  = base::list(                    p.loss    = px   , p.hoss    = px   ,                               tau0 = mt - st ,                 s0   = s0pm , s.mn  = s.mn ),
                        `point-point` = base::list(                    p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL, tau1 = mt - st , tau2 = mt + st, s1   = s1pp , s2    = s2pp )),
    `ETX`  = base::list(`mean-sd`     = base::list(                    n.sd.loss = nsl  , n.sd.hoss = nsh  ,                                                                s.mn = s.mn , s.sd  = s.sd ),
                        `point-sd`    = base::list(                    p.loss    = px   , p.hoss    = px   ,                               tau0 = mt + st ,                 s0   = s0ps , s.sd  = s.sd ),
                        `loss-hoss`   = base::list(loss = L, hoss = H, p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL                                                              ),
                        `piecewise`   = base::list(loss = L, hoss = H, p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL, tau0 = mt + st3,                 s0   = s03                 ),
                        `point-mean`  = base::list(                    p.loss    = px   , p.hoss    = px   ,                               tau0 = mt - st ,                 s0   = s0pm , s.mn  = s.mn ),
                        `point-point` = base::list(                    p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL, tau1 = mt - st , tau2 = mt + st, s1   = s1pp , s2    = s2pp )),
    `PCM`  = base::list(`mean-sd`     = base::list(                    n.sd.loss = nsl  , n.sd.hoss = nsh  ,                                                                s.mn = s.mn , s.sd  = s.sd ),
                        `point-sd`    = base::list(                    p.loss    = px   , p.hoss    = px   ,                               tau0 = mt + st ,                 s0   = s0ps , s.sd  = s.sd ),
                        `loss-hoss`   = base::list(loss = L, hoss = H, p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL                                                              ),
                        `piecewise`   = base::list(loss = L, hoss = H, p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL, tau0 = mt + st3,                 s0   = s03                 ),
                        `point-mean`  = base::list(                    p.loss    = px   , p.hoss    = px   ,                               tau0 = mt - st ,                 s0   = s0pm , s.mn  = s.mn ),
                        `point-point` = base::list(                    p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL, tau1 = mt - st , tau2 = mt + st, s1   = s1pp , s2    = s2pp )),
    `GPCM` = base::list(`mean-sd`     = base::list(                    n.sd.loss = nsl  , n.sd.hoss = nsh  ,                                                                s.mn = s.mn , s.sd  = s.sd ),
                        `point-sd`    = base::list(                    p.loss    = px   , p.hoss    = px   ,                               tau0 = mt + st ,                 s0   = s0ps , s.sd  = s.sd ),
                        `loss-hoss`   = base::list(loss = L, hoss = H, p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL                                                              ),
                        `piecewise`   = base::list(loss = L, hoss = H, p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL, tau0 = mt + st3,                 s0   = s03                 ),
                        `point-mean`  = base::list(                    p.loss    = px   , p.hoss    = px   ,                               tau0 = mt - st ,                 s0   = s0pm , s.mn  = s.mn ),
                        `point-point` = base::list(                    p.loss    = px   , p.hoss    = px   , tau.min = NL  , tau.max = NL, tau1 = mt - st , tau2 = mt + st, s1   = s1pp , s2    = s2pp ))
  )
  defs[[fit.model]][[scaling.method]]                                                                                      # defaults for the specified psychometric model and scaling method
}

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Gather and Calculate Scaling Parameters from Scaling Method, Underlying Scores, Simulation Settings, and `...` Arguments
#' @param fit.model Character scalar psychometric model from \code{c('CTT', '\link[est_1PL]{1PL}', '\link[est_2PL]{2PL}', '\link[=est_ETX]{ETX}')} for, respectively, classical test theory, 1-parameter logistic item response theory (1PL IRT), 2-parameter logistic item response theory (2PL IRT), and expected \eqn{ \hat { \theta } } given total raw score, or \eqn{ E \left( \hat{ \theta } | x \right) }. Converted to uppercase to make this argument case insensitive. Also accepts `1` and `'ONE'` for `'1PL'` and accepts `2` and `'TWO'` for `'2PL'`
#' @param scaling.method Character scalar scaling method from \code{c('\link[=loss_hoss]{loss-hoss}', '\link{piecewise}', '\link[=point_point]{point-point}', \link[=point_mean]{point-mean}'', '\link[=point_sd]{point-sd}', '\link[=mean_sd]{mean-sd}', '\link{arcsin}')}. Converted to lower case and spaces, periods, and underscores are replaced by hyphens to make this argument case insensitive and accepting of values with spaces, periods, and/or underscores rather than hyphens. Abbreviations are also valid where `'lh'` indicates `'loss-hoss'`, `'pw'` indicates `'piecewise'`, `'pp'` indicates `'point-point'`, `'pm'` indicates `'point-mean'`, `'ps'` indicates `'point-sd'`, `'ms'` indicates `'mean-sd'`, and `'arc'` indicates `'arcsin'`. Note that method `'arcsin'` is implemented only for `fit.model = 'CTT'`.
#' @param tau Numeric vector of values on the underlying score scale, or \eqn{ \tau }. Must be on the total raw score scale for the `'arcsine'` scaling method.
#' @param tau.lab Character scalar name of the variable used as \eqn{ \tau }. Must be a value from from `c('x', 't', 'e')` for \eqn{ x } (total raw score), theta-hat \eqn{ \hat{ \theta } }, or \eqn{ E \left( \hat{ \theta } | x \right) }, respectively. Must be `'x'` for the `'arcsin'` scaling method.
#' @inheritParams sim_2pl
#' @inheritDotParams sim_scale
#' @return A named list of scaling parameters
#' @export
scaling_params <- function(fit.model, scaling.method, tau, tau.lab, np = 10000, ni = 50, mt = 0, st = 1, gt = 0, rab = 0.85, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, D = 1.702, K = NULL, ...) {
  fit.model   <- ptp::update_fit_model(fit.model)
  scaling.method <- ptp::update_scale_method(scaling.method)
  dots   <- base::list(...)
  pars   <- ptp:::default_scaling_params(fit.model, scaling.method, np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, D = D, K = K, ...)
  labs   <- base::names(pars)
  for (i in 1:ptp::N(labs)) {if (!base::is.null(dots[[labs[i]]])) {pars[i] <- dots[[labs[i]]]}}
  if      (scaling.method == "loss-hoss"  ) {ptp::params_loss_hoss(  tau, tau.lab,                       pars$loss     , pars$hoss,  pars$p.loss, pars$p.hoss, tau.min = pars$tau.min, tau.max = pars$tau.max)}
  else if (scaling.method == "piecewise"  ) {ptp::params_piecewise(  tau, tau.lab, pars$tau0, pars$s0  , pars$loss     , pars$hoss,  pars$p.loss, pars$p.hoss, tau.min = pars$tau.min, tau.max = pars$tau.max)}
  else if (scaling.method == "point-point") {ptp::params_point_point(tau, tau.lab, pars$tau1, pars$tau2, pars$s1       , pars$s2  ,  pars$p.loss, pars$p.hoss, tau.min = pars$tau.min, tau.max = pars$tau.mas)}
  else if (scaling.method == "point-mean" ) {ptp::params_point_mean( tau, tau.lab, pars$s.mn, pars$s0  , pars$tau0     ,             pars$p.loss, pars$p.hoss                                                )}
  else if (scaling.method == "point-sd"   ) {ptp::params_point_sd(   tau, tau.lab, pars$s.sd, pars$tau0, pars$s0       ,             pars$p.loss, pars$p.hoss                                                )}
  else if (scaling.method == "mean-sd"    ) {ptp::params_mean_sd(    tau, tau.lab, pars$s.mn, pars$s.sd, pars$n.sd.loss, n.sd.hoss = pars$n.sd.hoss                                                          )}
  else if (scaling.method == "arcsin"     ) {ptp::params_arcsin(     tau, tau.lab, pars$K   , pars$tau0, pars$s0       , pars$s.sem                                                                          )}
}

# exported ####

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Calculate \eqn{ g \left( \tau \right) } for the Arcsin Variance Equalizing Scaling Method
#' @description The arcsin variance equalizing transformation method of scaling uses an intermediate step between total raw scores (\eqn{ \tau = x }) and unprocessed scaled scores (\eqn{ u }) as
#' \deqn{ g \left( \tau \right) = \frac{ 1 }{ 2 } \left( \sqrt{ \sin^{ -1 } \frac{ \tau }{ K + 1 } } + \sqrt{ \sin^{ -1 } \frac{ \tau + 1 }{ K + 1 } } \right) }
#' where \eqn{ K } is the maximum total raw score.
#' @section References: Jarjoura, D. (1985). Tolerance intervals for true scores. *Journal of Educational Statistics*, *10*(1), 1-17.
#' \cr\cr               Kolen, M. J. (2006). Scaling and Norming. In R. L. Brennan (Ed.), *Educational Measurement*, 155-196.
#' @param tau One or more underlying score values, which must be on the total raw score scale.
#' @param K The maximum total raw score.
#' @return \eqn{ g \left( \tau \right) }.
#' @export
g_of_tau <- function(tau, K) {
  term1 <- base::sqrt(base::asin( tau      / (K + 1)))
  term2 <- base::sqrt(base::asin((tau + 1) / (K + 1)))
  0.5 * (term1 + term2)
}

#' @encoding UTF-8
#' @family scaling_helpers
#' @family clip
#' @title Copy the Complete Lookup Table or an Extract of the Lookup Table to the System Clipboard
#' @param x The result of call to \code{\link{sim_scale}} or \code{\link{sim_twin_scale}}.
#' @param excerpt Logical scalar indicating whether to copy the entire lookup table (`FALSE`) vs. the first nine lines of the lookup table, a row consisting of vertical ellipsis characters, and the last nine rows of the lookup table (`TRUE`).
#' @return `NULL` (called for side effect of copying a value to the clipboard).
#' @export
clip_lookup <- function(x, excerpt = TRUE) {
  lookup <- x$lookup                                                                                                     # get the lookup table
  if (excerpt) {                                                                                                         # IF only an excerpt should be returned
    nr <- base::nrow(lookup)                                                                                             # : get the number of rows
    nc <- base::ncol(lookup)                                                                                             # : get the number of columns
    top <- lookup[       1:9 , ]                                                                                         # : get the first nine rows
    bot <- lookup[(nr - 8):nr, ]                                                                                         # : get the last nine rows
    dots <- lookup[1, ]                                                                                                  # : get a single row
    dots[1, 1:nc] <- "⋮"                                                                                                 # : and replace its values with a vertical ellipsis
    lookup <- rbind(top, dots, bot)                                                                                      # : row bind the first nine rows, the row of vertical dots, and the last nine rows
  }                                                                                                                      # END IF
  clipr::write_clip(lookup)                                                                                              # write the result to the clipboard
}

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Linearly Transform Underlying Score Values to Unprocessed Scaled Scores
#' @description Transforms underlying score values (\eqn{ \tau }) to unprocessed scaled score values (\eqn{ u }).
#' @param tau Numeric vector of underlying score values (\eqn{ \tau })
#' @param scaling.params List of scaling parameters resulting from a call to \code{\link{params_loss_hoss}}, \code{\link{params_piecewise}}, \code{\link{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, \code{\link{params_mean_sd}}, or \code{\link{params_asin_vet}}.
#' @return A numeric vector of length `length(tau)`.
#' @export
tau2u <- function(tau, scaling.params) {
  scaling.method <- scaling.params$scaling.method                                                                        # extract the scaling method
  tau <- ptp::atoms(tau)                                                                                                 # reduce tau to a naked atomic vector
  if (scaling.method == "piecewise") {                                                                                   # IF method is piecewise
    u <- base::rep(NA_real_, base::length(tau))                                                                          # : preallocate unprocessed scaled score vector
    nSegs <- base::length(scaling.params$tau0) + 1                                                                       # : get the number of segments to be scaled piecewise
    for (i in 1:nSegs) {                                                                                                 # : FOR each segment
      L <- scaling.params$L[i]                                                                                           # : : get the lower bound of the segment in the tau metric
      R <- scaling.params$R[i]                                                                                           # : : get the upper bound of the segment in the tau metric
      A <- scaling.params$A[i]                                                                                           # : : get the slope scaling constant for the segment
      B <- scaling.params$B[i]                                                                                           # : : get the intercept scaling constant for the segment
      j <- tau >= L & tau <= R                                                                                           # : : index values of tau the lie within the segment
      j[base::is.na(j)] <- F                                                                                             # : : unindex any missing values
      u[j] <- B + A * tau[j]                                                                                             # : : store the unprocessed scaled score values for the indexed values of tau
    }                                                                                                                    # : END FOR
  } else if (scaling.method == "arcsin") {                                                                               # ELSE if method is arcsin
    g <- ptp::g_of_tau(tau, scaling.params$K)                                                                            # : calculate intermediate step g(x)
    u <- scaling.params$B + scaling.params$A * (g - scaling.params$g0)                                                   # : calculate unprocessed scaled scores using formula in Jarjoura
  } else {u <- scaling.params$B + scaling.params$A * tau}                                                                # ELSE transform tau directly
  u                                                                                                                      # return the result
}

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Convert Standard Errors of Equating from Raw Score Metric to Scaled Score Metric
#' @param x.new Vector of all possible new-form total raw score values.
#' @param see.x Vector of standard errors of equating of length `length(x.new)` in the raw score metric.
#' @param scaling.params List of scaling parameters resulting from a call to \code{\link{params_loss_hoss}}, \code{\link{params_piecewise}}, \code{\link{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, \code{\link{params_mean_sd}}, or \code{\link{params_asin_vet}}.
#' @return A numeric vector of length `length(x.new)` containing standard errors of equating in the scaled score metric.
#' @export
see_x2s <- function(x.new, see.x, scaling.params) {
  scaling.method <- scaling.params$scaling.method                                                                        # extract the scaling method
  if (scaling.method == "piecewise") {                                                                                   # IF method is piecewise
    see.u <- base::rep(NA_real_, base::length(x.new))                                                                    # : preallocate std err of equating vector in the scaled score metric
    nSegs <- base::length(scaling.params$tau0) + 1                                                                       # : get the number of segments to be scaled piecewise
    for (i in 1:nSegs) {                                                                                                 # : FOR each segment
      L <- scaling.params$L[i]                                                                                           # : : get the lower bound of the segment in the raw-score metric
      R <- scaling.params$R[i]                                                                                           # : : get the upper bound of the segment in the raw-score metric
      A <- scaling.params$A[i]                                                                                           # : : get the slope scaling constant for the segment
      j <- see.x >= L & x.new <= R                                                                                       # : : index values of raw score the lie within the segment
      j[base::is.na(j)] <- F                                                                                             # : : unindex any missing values
      see.u[j] <- A * see.x[j]                                                                                           # : : multiply raw-score SEE values by A to place on scaled score metreic
    }                                                                                                                    # : END FOR
  } else if (scaling.method == "arcsin") {                                                                               # ELSE if method is arcsin
    ref.g <- ptp::g_of_tau(x.new, scaling.params$K)                                                                      # : calculate intermediate step g(x)
    see.u <- scaling.params$A * (ref.g - scaling.params$g0)                                                              # : multiply by A to put in scaled score units
  } else {see.u <- scaling.params$A * see.x}                                                                             # ELSE transform to scaled score units directly
  see.u                                                                                                                  # return the result
}

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Transform Unprocessed Scaled Scores to Reportable Scaled Scores
#' @description Transforms unprocessed scaled scores (\eqn{ u }) to reportable scaled scores (\eqn{s}) as `s = round(min(hoss, max(loss, u)))`.
#' @param u Numeric vector of unprocessed scaled scores \eqn{ u }.
#' @param scaling.params List resulting from a call to \code{\link{params_loss_hoss}}, \code{\link{params_piecewise}}, \code{\link{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, \code{\link{params_mean_sd}}.
#' @return An integer vector of length `length(u)`.
#' @export
u2s <- function(u, scaling.params) {base::as.integer(base::round(base::pmax(scaling.params$loss, base::pmin(scaling.params$hoss, u))))}

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Calculate Values of `tau` to Be Mapped to `hoss` and `loss`
#' @section Mapping `loss` onto `tau`: `t.loss` is the score on the underlying score scale (`tau`) that is mapped to `loss`. It is calculated as described in the following table:
#' \tabular{ll}{
#'      CONDITION      \tab CALCULATION                                     \cr
#'      `p.loss < 0`   \tab `tau.loss = quantile(tau, abs(p.loss))`         \cr
#'      `p.loss > 0`   \tab `tau.loss = tau.min - p.loss * (tau.max - tau.min)`
#' }
#' This means the following *on the test form for which* `tau.min` *and* `tau.max` *were defined*:
#' \itemize{
#'   \item When `p.loss < 0`, the bottom of the range of reportable scaled scores is capped, ensuring that approximately `(100 * abs(p.loss))` percent of scores will be equal to `loss`.
#'   \item When `p.loss > 0`, the bottom of the range of reportable scaled scores is expanded by `(100 * p.loss)` percent of its original range, ensuring that all scaled scores will be greater than `loss`.
#' }
#' @section Mapping `hoss` onto `tau`: `t.hoss` is the score on the underlying score scale (`tau`) that is mapped to `hoss`. It is calculated as described in the following table:
#' \tabular{ll}{
#'      CONDITION      \tab CALCULATION                                     \cr
#'      `p.hoss < 0`   \tab `tau.hoss = quantile(tau, 1 - abs(p.hoss))`     \cr
#'      `p.hoss > 0`   \tab `tau.hoss = tau.max + p.hoss * (tau.max - tau.min)`
#' }
#' This means the following *on the test form for which* `tau.min` *and* `tau.max` *were defined*:
#' \itemize{
#'   \item When `p.hoss < 0`, the top of the range of reportable scaled scores is capped, ensuring that approximately `(100 * (1 - abs(p.hoss)))` percent of scores will be equal to `hoss`.
#'   \item When `p.hoss > 0`, the top of the range of reportable scaled scores is expanded by `(100 * p.hoss)` percent of its original range, ensuring that all scaled scores will be less than `hoss`.
#' }
#' @param tau Numeric vector of values on the underlying score scale (\eqn{ \tau }).
#' @param loss,hoss Positive integer scalars less giving the lower and upper bounds on reportable scaled scores, respectively (`loss` must be less than `hoss`).
#' @param p.loss,p.hoss Numeric scalar proportions specifying the degree of capping (`p.loss < 0`, `p.hoss < 0`) or expansion (`p.loss > 0`, `p.hoss > 0`) of the reportable score scale on the bottom and top ends, respectively.
#' @param tau.min,tau.max Numeric scalar minimum and maximum underlying score scale values, respectively. `t.max` and `t.max` are ignored when `p.loss < 0` and `p.hoss < 0`, respectively. Default values are the minimum and maximum non-infinite observed scores on the underlying score scale. However, the observed values may not give enough range. For example, it may be desirable to anchor the scale to a score of zero on the bottom end and/or a perfect score on the top end, but it is possible that those scores are not observed.
#' @export
tau_loss <- function(tau, p.loss, tau.min = NULL, tau.max = NULL) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}                            # if no value of tau has been specified as the minimum, make it the minimum observed value
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}                            # if no value of tau has been specified as the maximum, make it the maximum observed value
  if (p.loss < 0) {ptp::atoms(stats::quantile(tau, base::abs(p.loss)))}                                                  # IF capping is specified: cap at the specified quantile
  else {tau.min - p.loss * (tau.max - tau.min)}                                                                          # ELSE decrease value by [p.loss] times the range of tau
}

#' @rdname tau_loss
#' @export
tau_hoss <- function(tau, p.hoss, tau.min, tau.max) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}                            # if no value of tau has been specified as the minimum, make it the minimum observed value
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}                            # if no value of tau has been specified as the maximum, make it the maximum observed value
  if (p.hoss < 0) {ptp::atoms(stats::quantile(tau, 1 - base::abs(p.hoss)))}                                              # IF capping is specified: cap at the specified quantile
  else {tau.max + p.hoss * (tau.max - tau.min)}                                                                          # ELSE increase value by [p.hoss] times the range of tau
}

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Create a Total Raw Score / Reportable Scaled Score Mapping Tibble
#' @param s Numeric vector of \eqn{ n_p } reportable scaled scores (\eqn{ s }).
#' @param x Numeric vector of \eqn{ n_p } total raw scores (\eqn{ x }).
#' @param quiet Logical scalar indicating whether to suppress user update message.
#' @return A \code{\link[tibble]{tibble}} with the variables
#' ```
#'   $s     ... Unique reportable scaled scores in ascending order.
#'   $x.min ... Minimum total raw score value associated with [s].
#'   $x.max ... Maximum reportable scaled score value associated with [s].
#' ```
#' @export
score_map <- function(s, x, quiet = F) {
  if (!quiet) {ptp::say("Build total raw score to reportable scaled score map")}                                         # update user
  j <- !base::is.na(x) & !base::is.na(s) & !base::is.infinite(x) & !base::is.infinite(s)                                 # index non-missing, finite cases on both [s] and [x]
  x <- x[j]                                                                                                              # reduce [x] to just the indexed values
  s <- s[j]                                                                                                              # reduce [s] to just the indexed values
  us <- base::sort(base::unique(s))                                                                                      # get sorted, unique values of [s]
  y <- tibble::tibble(s = us, x.min = NA_integer_, x.max = NA_integer_)                                                  # preallocate the results tibble
  for (i in 1:ptp::N(us)) {                                                                                              # FOR each unique value of [s]
    ix <- x[s == us[i]]                                                                                                  # : get values of [x] associated with the unique value of [s]
    if (ptp::N(ix) > 0) {                                                                                                # : IF there are any
      y$x.min[i] <- ptp::min0(ix)                                                                                        # : : store the minimum value of [x] associated with the unique value of [x]
      y$x.max[i] <- ptp::max0(ix)                                                                                        # : : store the maximum value of [x] associated with the unique value of [x]
    }                                                                                                                    # : END IF
  }                                                                                                                      # END IF
  y
}
