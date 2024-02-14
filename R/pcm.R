# pcm_item ####

#' @encoding UTF-8
#' @name pcm_item
#' @family pcm
#' @title Calculate Partial Credit Model (PCM) Item-Specific Item Characteristic Curves (ICCs), Item Information Functions (IIFs), Item Category Characteristic Curves (ICCCs), or Item Category Information Functions (ICIFs).
#' @description Calculates PCM ICCs, IIFs, ICCCs, or ICIFs for test composed solely of constructed response items.
#' \cr\cr Note that the parameterization of the PCM model is based on item category thresholds defined as the location at which the item score characteristic curve for item score category \eqn{ s } crosses the item score characteristic curve of the next lower item score category \eqn{ s - 1 }.
#' \cr\cr **References**
#' \cr\cr Donoghue, J., D. (1994). An empirical examination of the IRT information of Polytomously Scored Reading Items Under the Generalized Partial Credit Model. *Journal of Educational Measurement. 31*(4), pp. 295-311.
#' \cr\cr Yen, W. M, Fitzpatrick, A. R. (2006). Item Response Theory. In R. L. Brennan (Ed.). *Educational Measurement* (4th ed., pp. 111-153). Praeger Publishers: Westport, CT.
#' @inheritParams gpcm_item
#' @return An \eqn{ n_{ p } } by \eqn{ n_{ m + 1 } } matrix of score probabilities.
pcm_item <- function() {utils::help("pcm_item", package = "ptp")}

#' @describeIn pcm_item Calculates an item score probability matrix \eqn{ P } for \eqn{ n_p } persons/test takers and \eqn{ m + 1 } item score categories items (accounting for a zero score category) using the following steps:
#' \enumerate{
#'   \item Calculate an \eqn{ n_p } by \eqn{ 1 } matrix of probabilities of each test taker \eqn{ j } scoring in the zero item-score category (\eqn{ s = 0 }) as \eqn{ P_{ i0j } = 1 / \left( 1 + \sum_{ r = 1 }^{ m } e^{ \sum_{ k = 1 }^{ r } \left( \theta_j - b_{ k } \right) } \right) }.
#'   \item Calculate an \eqn{ n_p } by \eqn{ m } matrix of probabilities of each test taker \eqn{ j } scoring in each non-zero item-score category \eqn{ s } of each item \eqn{ i } as \eqn{ P_{ isj } = e ^ { \sum_{ k = 1 }^{ s } \left( \theta_j - b_{ k } \right) } / \left( 1 + \sum_{ r = 1 }^{ m } e^{ \sum_{ k = 1 }^{ r } \left( \theta_j - b_{ k } \right) } \right) }.
#'   \item Bind the \eqn{ n_p } by \eqn{ m } matrix to the \eqn{ n_p } by \eqn{ 1 } matrix
#' }
#' @export
pcm_probs <- function(t, b, D = 1.702) {ptp::gpcm_probs(t, b, 1, D = D)}

#' @describeIn pcm_item Alias for `pcm_probs`.
#' @export
pcm_icccs <- function(t, b, D = 1.702) {ptp::gpcm_probs(t, b, 1, D = D)}

#' @describeIn pcm_item Calculates a PCM item category characteristic curve for item score \eqn{ x } (see description).
#' @export
pcm_iccc <- function(t, b, s, D = 1.702) {ptp::gpcm_probs(t, b, 1, D = D)[ , s + 1]}

#' @describeIn pcm_item Calculates a overall PCM item characteristic curve (ICC) as \eqn{ E \left( X | \theta \right ) = \sum_{ s = 1 }^{ m } k P \left( X = s | \theta \right) }.
#' @export
pcm_icc <- function(t, b, a, D = 1.702) {ptp::gpcm_icc(t, b, 1, D = D)}

#' @describeIn pcm_item Calculates a PCM item score information function for a single item score category \eqn{ s } as \eqn{ I_s \left( \theta \right) = P \left( X = s | \theta \right) I \left( \theta \right) } following Yen & Fitzpatric (2006).
#' @export
pcm_icif <- function(t, b, s, D = 1.702) {ptp::gpcm_icif(t, b, 1, s, D = D)}

#' @describeIn pcm_items Calculates ICIFs for each of item score category \eqn{ a } of a PCM item as as \eqn{ I_s \left( \theta \right) = P \left( X = s | \theta \right) I \left( \theta \right) } following Yen & Fitzpatric (2006).
#' @export
pcm_icifs <- function(t, b, D = 1.702) {ptp::gpcm_icifs(t, b, 1, D = D)}

# pcm_items ####

#' @encoding UTF-8
#' @name pcm_items
#' @family pcm
#' @title Calculate Partial Credit Model (PCM) Item Characteristic Curves (ICCs) and Item Information Functions (IIFs)
#' @description Calculate either ICCs or IIFs for a collection of PCM item parameters.
#' @inheritParams gpcm_items
#' @return An \eqn{ n_p } by \eqn{ n_i } numeric matrix with the ICC or the IIF for item \eqn{ i } in column \eqn{ i }.
pcm_items <- function() {utils::help("pcm_items", package = "ptp")}

#' @describeIn pcm_items Build an ICC for each of multiple items.
#' @export
pcm_iccs <- function(t, b, D = 1.702) {ptp::gpcm_iccs(t, b, 1, D = D)}

#' @describeIn pcm_items Build an IIF for each of multiple items.
#' @export
pcm_iifs <- function(t, b, D = 1.702) {ptp::gpcm_iifs(t, b, 1, D = D)}
#' @describeIn pcm_items Calculates ICCs for each of \eqn{ n_i } items.
#' @export
pcm_iccs <- function(t, b, D = 1.702) {ptp::gpcm_iccs(t, b, 1, D = D)}

#' @describeIn pcm_item Calculates an overall PCM item information function (IIF) for item \eqn{ i } as \eqn{ I_i \left( \theta \right) = D^2 a_i^2 \left[ \sum_{ k = 0 }^{ m_j } k^2 P_{ ik } \left( \theta \right) - \left( \sum){ k = 0 }^{ m_i } k P_{ ik } \left( \theta \right)^2 \right] } following Donoghue (1994).
#' @export
pcm_iif <- function(t, b, D = 1.702) {ptp::gpcm_iif(t, b, 1, D = D)}

# pcm_test ####

#' @encoding UTF-8
#' @name pcm_test
#' @family pcm
#' @title Calculate a Partial Credit Model (PCM) Test Characteristic Curve (TCC) or Test Information Function (TIF)
#' @description Calculate a PCM TCC or TIF for a test composed solely of \eqn{ n_i } constructed response items.
#' \cr\cr Note that this parameterization of the PCM model is based on item category thresholds defined as the location at which the item score characteristic curve for item score \eqn{ s } crosses the item score characteristic curve of the next lower item score.
#' @inheritParams gpcm_test
#' @return A numeric vector of length \eqn{ n_p }.
pcm_test <- function() {utils::help("pcm_test", package = "ptp")}

#' @describeIn pcm_test Calculates a PCM TCC by calculating item characteristic curves (ICCs) for all items and summing across items.
#' @export
pcm_tcc <- function(t, b, D = 1.702) {ptp::gpcm_tc(t, b, 1, D = D)}

#' @describeIn pcm_test Calculates a PCM TIF by calculating item information functions (IIFs) for all items and summing across items.
#' @export
pcm_tif <- function(t, b, D = 1.702) {ptp::gpcm_tif(t, b, 1, D = D)}

