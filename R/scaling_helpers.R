# internals ####

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Internal Function to Expand Abbreviations for Scaling Methods
#' @inheritParams sim_scales
#' @return Character scalar
update_method <- function(method) {
  method <- ptp::replace_chars(base::tolower(method), " _.", "-")
  if      (method == "lh" ) {method <- "loss-hoss"  }
  else if (method == "pw" ) {method <- "piecewise"  }
  else if (method == "pp" ) {method <- "point-point"}
  else if (method == "pm" ) {method <- "point-mean" }
  else if (method == "ps" ) {method <- "point-sd"   }
  else if (method == "ms" ) {method <- "mean-sd"    }
  else if (method == "arc") {method <- "arcsin"     }
  method
}

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Internal Function to Translate Aliases for Dichotomous IRT Models
#' @inheritParams sim_scales
#' @return Character scalar
update_model <- function(model) {
  model <- base::toupper(model)
  if      (model %in% base::c("1", "ONE")) {model <- "1PL"}
  else if (model %in% base::c("2", "TWO")) {model <- "2PL"}
  model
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
clip_lookup <- function(scale, excerpt = TRUE) {
  lookup <- scale$lookup                                                                                                 # get the lookup table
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
#' @param params List resulting from a call to \code{\link{params_loss_hoss}}, \code{\link{params_piecewise}}, \code{\link{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, \code{\link{params_mean_sd}}, or \code{\link{params_asin_vet}}.
#' @return A numeric vector of length `length(tau)`.
#' @export
tau2u <- function(tau, params) {
  method <- params$method                                                                                                # extract the scaling method
  tau <- ptp::atoms(tau)                                                                                                 # reduce tau to a naked atomic vector
  if (method == "piecewise") {                                                                                           # IF method is piecewise
    u <- base::rep(NA_real_, base::length(tau))                                                                          # : preallocate unprocessed scaled score vector
    nSegs <- base::length(params$tau0) + 1                                                                               # : get the number of segments to be scaled piecewise
    for (i in 1:nSegs) {                                                                                                 # : FOR each segment
      L <- params$L[i]                                                                                                   # : : get the lower bound of the segment in the tau metric
      R <- params$R[i]                                                                                                   # : : get the upper bound of the segment in the tau metric
      A <- params$A[i]                                                                                                   # : : get the slope scaling constant for the segment
      B <- params$B[i]                                                                                                   # : : get the intercept scaling constant for the segment
      j <- tau >= L & tau <= R                                                                                           # : : index values of tau the lie within the segment
      j[base::is.na(j)] <- F                                                                                             # : : unindex any missing values
      u[j] <- B + A * tau[j]                                                                                             # : : store the unprocessed scaled score values for the indexed values of tau
    }                                                                                                                    # : END FOR
  } else if (method == "arcsin") {                                                                                       # ELSE if method is arcsin
    g <- ptp::g_of_tau(tau, params$K)                                                                                    # : calculate intermediate step g(x)
    u <- params$B + params$A * (g - params$g0)                                                                           # : calculate unprocessed scaled scores using formula in Jarjoura
  } else {u <- params$B + params$A * tau}                                                                                # ELSE transform tau directly
  u                                                                                                                      # return the result
}

#' @encoding UTF-8
#' @family scaling_helpers
#' @title Transform Unprocessed Scaled Scores to Reportable Scaled Scores
#' @description Transforms unprocessed scaled scores (\eqn{ u }) to reportable scaled scores (\eqn{s}) as `s = round(min(hoss, max(loss, u)))`.
#' @param u Numeric vector of unprocessed scaled scores \eqn{ u }.
#' @param params List resulting from a call to \code{\link{params_loss_hoss}}, \code{\link{params_piecewise}}, \code{\link{params_point_point}}, \code{\link{params_point_mean}}, \code{\link{params_point_sd}}, \code{\link{params_mean_sd}}.
#' @return An integer vector of length `length(u)`.
#' @export
u2s <- function(u, params) {base::as.integer(base::round(base::pmax(params$loss, base::pmin(params$hoss, u))))}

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
  if (p.loss < 0) {ptp::atoms(stats::quantile(tau, base::abs(p.loss)))} else {tau.min - p.loss * (tau.max - tau.min)}    # if [p.loss] specifies capping at a quantile, do it, otherwise decrease by [p.loss] times the range of tau
}

#' @rdname tau_loss
#' @export
tau_hoss <- function(tau, p.hoss, tau.min, tau.max) {
  if (base::is.null(tau.min)) {tau.min <- base::min(tau[!base::is.infinite(tau)], na.rm = T)}                             # if no value of tau has been specified as the minimum, make it the minimum observed value
  if (base::is.null(tau.max)) {tau.max <- base::max(tau[!base::is.infinite(tau)], na.rm = T)}                             # if no value of tau has been specified as the maximum, make it the maximum observed value
  if (p.hoss < 0) {ptp::atoms(stats::quantile(tau, 1 - base::abs(p.hoss)))} else {tau.max + p.hoss * (tau.max - tau.min)} # if [p.hoss] specifies capping at a quantile, do it, otherwise increase by [p.hoss] times the range of tau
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
