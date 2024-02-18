#' @encoding UTF-8
#' @family pcm_functions
#' @title Functions to Calculate ICCCs, ICIFs, ICCs, IIFs, TCCs, TIFs, and CSEMs Under the Partial Credit Model (pcm)
#' @description These functions are based on a parameterization of the PCM model with item category thresholds defined as the location at which the item category characteristic curve for item score \eqn{ s } crosses the item category characteristic curve of the next lower item score.
#'
#' ## The PCM Model
#'
#' For this parameterization of the PCM model, the probability of scoring in item category \eqn{ s = 0 } of item \eqn{ i } given \eqn{ \theta } is
#'
#' \deqn{ P_{ i0 } \left( \theta \right) = 1 / \left[ 1 + \sum_{ r = 1 }^{ m_i } e^{ \sum_{ k = 1 }^{ r } \left( \theta - b_{ ik } \right) } \right] }
#'
#' and the probability of scoring in each item score category \eqn{ s > 0 } of item \eqn{ i } given \eqn{ \theta } is
#'
#' \deqn{ P_{ is } \left( \theta \right) = e^{ \sum_{ k = 1 }^{ s } \left( \theta - b_{ ik } \right) } / \left[ 1 + \sum_{ r = 1 }^{ m_i } e^{ \sum_{ k = 1 }^{ r } \left( \theta - b_{ ik } \right) } \right] }
#'
#' where \eqn{ m } is the maximum item score (assuming a score category of 0, which means that the number of item score categories is \eqn{ m_i + 1 }).
#' \cr
#' \cr The overall item score probability matrix \eqn{ P_i } is an \eqn{ n_{ \theta } } by \eqn{ m + 1 } matrix where column \eqn{ s + 1 } contains the item category characteristic curve (ICCC) for item score category \eqn{ s }.
#'
#' ## Item Category Characteristic Curves (ICCCs)
#'
#' The ICCC for item score category \eqn{ s } of item \eqn{ i } is defined simply as \eqn{ P_{ is } \left( \theta \right) }. The collection of ICCCs is gathered into the \eqn{ n_{ \theta } } by \eqn{ m + 1 } item score probability matrix \eqn{ P_i } where \eqn{ P_{ is } \left( \theta \right) } is located in column \eqn{ s + 1 }.
#'
#' ## Item Characteristic Curve (ICC)
#'
#' The overall ICC for item \eqn{ i } is defined as \eqn{ E_i \left( X | \theta \right ) = \sum_{ s = 1 }^{ m } s P_{ is } \left( \theta \right) }.
#'
#' ## Item Information Function (IIF)
#'
#' The overall IIF for item \eqn{ i } is defined, following Donoghue (1994), as \eqn{ I_i \left( \theta \right) = D^2 \left( \sum_{ s = 0 }^{ m_i } s^2 P_{ is } \left( \theta \right) - \left[ \sum_{ s = 0 }^{ m_i } s P_{ is } \left( \theta \right) \right]^2 \right) }.
#'
#' ## Item Category Information Functions (ICIFs)
#'
#' The ICIF for score category \eqn{ s } of item \eqn{ i } is defined, following Yen & Fitzpatrick (2006), as \eqn{ I_{ is } \left( \theta \right) = P_{ is } \left( \theta \right) I_i \left( \theta \right) }. The collection of ICIFs is gathered into an \eqn{ n_{ \theta } } by \eqn{ m_i + 1 } item score information matrix \eqn{ I_i \left( \theta \right) } where \eqn{ I_{ is } \left( \theta \right) } is located in column \eqn{ s + 1 }.
#'
#' ## Test Characteristic Curve (TCC)
#'
#' The TCC is defined as \eqn{ E \left( x | \theta \right) = \sum_{ i = 1 }^{ n_i } E_i \left( X_i | \theta \right) }.
#'
#' ## Test Information Function (TIF)
#'
#' The TIF is defined as \eqn{ I \left( \theta \right) = \sum_{ i = 1 }^{ n_i } I_i \left( \theta \right) }.
#'
#' ## Conditional Standard Error of Measurement (CSEM)
#'
#' The CSEM is defined as \eqn{ SE \left( \theta \right) = 1 / \sqrt{ I \left( \theta \right) } }.
#'
#' @section References: Donoghue, J., D. (1994). An empirical examination of the IRT information of polytomously scored reading items under the generalized partial credit Model. *Journal of Educational Measurement. 31*(4), pp. 295-311.
#' \cr\cr Yen, W. M, Fitzpatrick, A. R. (2006). Item Response Theory. In R. L. Brennan (Ed.), *Educational Measurement* (4th ed., pp. 111-153). Praeger Publishers: Westport, CT.
#' @param inheritParams gpcm
#' @return See descriptions of each function in this family,
#' @export
pcm <- function() {utils::help("pcm", package = "ptp")}

#' @describeIn pcm Calculates and returns \eqn{ P_i }.
#' @export
pcm_probs <- function(t, b, D = 1.702) {ptp::gpcm_probs(t, b, 1, D = D)}

#' @describeIn pcm An alias for `pcm_probs`.
#' @export
pcm_icccs <- function(t, b, D = 1.702) {ptp::gpcm_iccs(t, b, 1, D = D)}

#' @describeIn pcm Calculates and returns \eqn{ P_{ is } \left( \theta \right) }.
#' @export
pcm_iccc <- function(t, b, s, D = 1.702) {ptp::gpcm_iccc(t, b, 1, s, D = D)}

#' @describeIn pcm Calculates and returns \eqn{ E_i \left( X | \theta \right ) }.
#' @export
pcm_icc <- function(t, b, D = 1.702) {ptp::gpcm_icc(t, b, 1, D = D)}

#' @describeIn pcm Calculates and returns \eqn{ I_i }.
#' @export
pcm_icifs <- function(t, b, D = 1.702) {ptp::gpcm_icifs(t, b, 1, D = D)}

#' @describeIn pcm Calculates and returns \eqn{ I_{ is } \left( \theta \right) }.
#' @export
pcm_icif <- function(t, b, s, D = 1.702) {ptp::gpcm_icif(t, b, 1, s, D = D)}

#' @describeIn pcm Calculates and returns \eqn{ I_i \left( \theta \right) }.
#' @export
pcm_iif <- function(t, b, D = 1.702) {ptp::gpcm_iif(t, b, 1, D = D)}

#' @describeIn pcm Calculates overall ICCs for an arbitrary number (\eqn{ n }) of items, returning an \eqn{ n_{ \theta } } by \eqn{ n } matrix.
#' @export
pcm_iccs <- function(t, b, D = 1.702) {ptp::gpcm_iccs(t, b, base::rep(1, ptp::N(b)), D = D)}

#' @describeIn pcm Calculates overall IIFs for an arbitrary number (\eqn{ n }) of items, returning an \eqn{ n_{ \theta } } by \eqn{ n } matrix.
#' @export
pcm_iifs <- function(t, b, D = 1.702) {ptp::gpcm_iifs(t, b, base::rep(1, ptp::N(b)), D = D)}

#' @describeIn pcm Calculates and returns \eqn{ E \left( x | \theta \right) }.
#' @export
pcm_tcc <- function(t, b, D = 1.702) {ptp::gpcm_tcc(t, b, base::rep(1, ptp::N(b)), D = D)}

#' @describeIn pcm Calculates and returns \eqn{ I \left( \theta \right) }.
#' @export
pcm_tif <- function(t, b, D = 1.702) {ptp::gpcm_tif(t, b, base::rep(1, ptp::N(b)), D = D)}

#' @describeIn pcm Calculates and returns \eqn{ SE \left( \theta \right)}.
#' @export
pcm_csem <- function(t, b, D = 1.702) {ptp::gpcm_csem(t, b, base::rep(1, ptp::N(b)), D = D)}
