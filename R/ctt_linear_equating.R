#' @encoding UTF-8
#' @family equating
#' @family ctt
#' @title Conduct Single Group (SG) or Equivalent Groups (EG) Total Raw Score Equating
#' @description Conducts a new-form to reference-form total raw score equating for a single group or equivalent groups where equating is conducted as
#' \deqn{ x_{ new,equated } = A x_{ new } + B }
#' where \eqn{ A = \hat{ \sigma }_{x_{ ref } } / \hat{ \sigma }_{x_{ new } } } and \eqn{ B = \hat{ \mu }_{ x_{ ref } } / \hat{ \mu }_{ x_{ new } } }.
#' @param x.new Total raw scores on the new form.
#' @param x.ref Total raw scores on the reference form.
#' @param X Item score matrix.
#' @param drop Integer vector indexing the columns of `X` not included in new-form scores.
#' @param add Integer vector indexing the columns of `X` not included in reference-form scores.
#' @param quiet Logical scalar indicating whether to suppress progress update messages.
#' @return A list with the following elements:
#' ```
#'   $ x.star    [x.new] equated to the scale of [x.ref]
#'   $ x.new     The value of argument [x.new]
#'   $ x.ref     The value of argument [x.ref]
#'   $ params    A list of equating parameters
#'     $ type      The value of argument [type]
#'     $ A         The calculated slope equating constant
#'     $ B         The calculated intercept equating constant
#'     $ new.mean  The mean of [x.new]
#'     $ ref.mean  The mean of [x.ref]
#'     $ new.sd    The standard deviation of [x.new]
#'     $ ref.sd    The standard deviation of [x.ref]
#'     $ drop      Integer vector of dropped items, for [ctt_lin_equate_p2w] only
#'     $ add       Integer vector of added items, for [ctt_lin_equate_w2p] only
#' ```
#' @export
ctt_linear_equating <- function() {utils::help("ctt_linear_equating", package = "ptp")}

#' @describeIn ctt_linear_equating Conducts a new-form to reference-form total raw score equating for a single group or equivalent groups.
#' @export
ctt_lin_equate_sg <- function(x.new, x.ref, quiet = F) {
  if (!quiet) {ptp::say("Conduct a single-group total-raw-score equating")}                                              # user update
  rMean <- ptp::mean0(x.ref)                                                                                             # calculate the reference-form mean
  nMean <- ptp::mean0(x.new)                                                                                             # calculate the new-form mean
  rSD   <- ptp::sd0(x.ref)                                                                                               # calculate the reference-form SD
  nSD   <- ptp::sd0(x.new)                                                                                               # calculate the new-form SD
  A     <- rSD / nSD                                                                                                     # calculate the equating slope
  B     <- rMean - A * nMean                                                                                             # calculate the equating intercept
  xEq   <- x.new * A + B                                                                                                 # calculate new-form scores equated to the reference-form scale
  base::list(x.star = xEq, x.new = x.new, x.ref = x.ref, params = base::list(A = A, B = B, new.mean = nMean, ref.mean = rMean, new.sd = nSD, ref.sd = rSD))
}

#' @describeIn ctt_linear_equating Conducts a single-group, part-to-whole, total raw score equating.
#' @export
ctt_lin_equate_p2w <- function(X, drop, quiet = F) {
  if (!quiet) {ptp::say("Conduct a single-group, part-to-whole, total-raw-score equating")}
  to.drop <- drop
  base::rm(drop)
  x.ref <- ptp::rsums0(X)
  x.new <- x.ref - ptp::rsums0(X[ , to.drop, drop = F])
  y <- ptp::ctt_lin_equate("part-to-whole", x.new, x.ref, quiet = T)
  y$params <- base::c(y$params, base::list(drop = to.drop))
  y
}

#' @describeIn ctt_linear_equating Conducts a single-group, whole-to-part, total raw score equating.
#' @export
ctt_lin_equate_w2p <- function(X, add, quiet = F) {
  if (!quiet) {ptp::say("Conduct a single-group, whole-to-part, total-raw-score equating")}
  x.new <- ptp::rsums0(X)
  x.ref <- x.new - ptp::rsums0(X[ , add, drop = F])
  y <- ptp::ctt_lin_equate("whole-to-part", x.new, x.ref, quiet = T)
  y$params <- base::c(y$params, base::list(add = add))
  y
}

#' @describeIn ctt_linear_equating Conducts a single-group, total raw score equating to account for changes to scoring procedures.
#' @export
ctt_lin_equate_scoring <- function(x.new, x.ref, quiet = F) {
  if (!quiet) {ptp::say("Conduct single-group equating to account for changes to scoring procedure")}
  ptp::ctt_lin_equate("scoring-change", x.new, x.ref, quiet = T)
}
