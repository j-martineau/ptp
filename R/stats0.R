#' @encoding UTF-8
#' @name stats0
#' @family stats
#' @title Calculate Basic Statistics, Removing `NA` Values
#' @description Calculate min, max, mean, variance, standard deviation, sum, correlation, row sum, column mean, row mean, column SD, and row SD statistics ignoring `NA` values.
#' @param ... An arbitrary number of objects, flattened into a single atomic vector of numeric values.
#' @param x Numeric matrix (for `rsums0`). Numeric vector otherwise.
#' @param y Numeric vector.
#' @param m Integer scalar indicating the highest power-moment to be calculated (and the length of the return value).
#' @return For `rsums0` and `pwr_moms0`, a numeric vector. Otherwise, a numeric scalar.
#' @export
min0 <- function(...) {base::min(ptp::atoms(...), na.rm = T)}

#' @rdname stats0
#' @export
max0 <- function(...) {base::max(ptp::atoms(...), na.rm = T)}

#' @rdname stats0
#' @export
mean0 <- function(...) {base::mean(ptp::atoms(...), na.rm = T)}

#' @rdname stats0
#' @export
var0 <- function(...) {stats::var(ptp::atoms(...), na.rm = T)}

#' @rdname stats0
#' @export
sd0 <- function(...) {stats::sd(ptp::atoms(...), na.rm = T)}

#' @rdname stats0
#' @export
sum0 <- function(...) {base::sum(ptp::atoms(...), na.rm = T)}

#' @rdname stats0
#' @export
cor0 <- function(x, y) {stats::cor(x, y = y, use = "complete.obs")}

#' @rdname stats0
#' @export
rsums0 <- function(x) {ptp::atoms(base::rowSums(x, na.rm = T))}

#' @rdname stats0
#' @export
cmeans0 <- function(x) {ptp::atoms(base::colMeans(x, na.rm = T))}

#' @rdname stats0
#' @export
rmeans0 <- function(x) {ptp::atoms(base::rowMeans(x, na.rm = T))}

#' @rdname stats0
#' @export
csds0 <- function(x) {ptp::atoms(base::apply(x, 2, stats::sd, na.rm = T))}

#' @rdname stats0
#' @export
rsds0 <- function(x) {ptp::atoms(base::apply(x, 1, stats::sd, na.rm = T))}

#' @encoding UTF-8
#' @family stats
#' @title Calculating Frequencies of Integer-valued Variables
#' @description Calculates the frequency of integer-valued variables for the values `min.x` to `max.x` ensuring that zero-frequency values are included.
#' @param min.x Minimum integer value of `x`.
#' @param max.x Maximum integer value of `x`.
#' @return `n0` returns an integer vector of `min.x - max.x + 1` frequencies.
#' \cr\cr `tab0` returns a two-column data frame of the following structure
#' ```
#'   $ x  The vector `x.min:x.max`
#'   $ n  The frequencies associated with `$ x`.
#' ```
#' @export
intN0 <- function() {utils::help("intN0", package = "ptp")}

#' @describeIn intN0 Calculate a vector of frequencies of the values `x.min:x.max`.
#' @export
n0 <- function(x, min.x, max.x) {ptp::atoms(base::table(base::c(x, min.x:max.x))) - 1}

#' @describeIn intN0 Calculate a vector of frequencies of the values `x.min:x.max`.
#' @export
tab0 <- function(x, min.x, max.x) {tibble::tibble(x = x.min:x.max, n = ptp::n0(x, min.x, max.x))}

#' @encoding UTF-8
#' @rdname power_moms
#' @family stats
#' @title Calculate Up to Power-Moment `m` from Raw Data
#' @description **`pwr_moms0`** calculates the first `m` power-moments of `x` where the \eqn{ m }-th power-moment is calculated as the following:
#' \deqn{ \frac{ \sum_{ i = 1 }^{ N } \left( x - \bar{ x }_{ i } \right)^{ m } }{ N \sigma^{ m } } }
#' \cr\cr **`pwr_moms_from_freqs`** calculates the first `m` power-moments of `x` where the \eqn{ m }-th power moment is calculated as
#' \deqn{ \sum_{ k } x_{ k }^{ m } n_{ k } / N }
#' where \tabular{lrll}{
#'      \tab \eqn{ k }       \tab    \tab is an indicator for attainable total raw score value (\eqn{ x }), \cr
#'      \tab \eqn{ x_{ k } } \tab    \tab is the \eqn{ k }-th value of \eqn{ x },                           \cr
#'      \tab \eqn{ n_{ k } } \tab    \tab is the frequency of the \eqn{ k }-th value of \eqn{ x }, and      \cr
#'      \tab \eqn{ N }       \tab    \tab is \eqn{ \sum_{ k } n_{ k } }.
#' }
#' @param x Numeric vector.
#' @param n Numeric vector of frequencies.
#' @param m Integer scalar indicating the highest power-moment to be calculated (and the length of the return value).
#' @return A numeric vector of length `m`
#' @export
power_moments0 <- function(x, m) {
  x <- ptp::atoms(x)
  x <- x[!base::is.na(x)]
  n <- base::length(x)
  y <- NULL
  for (m in 1:m) {y <- base::c(y, base::sum(x ^ m) / n)}
  y
}

#' @rdname power_moms
#' @export
power_moments_from_freqs <- function(x, n, m) {
  x <- ptp::atoms(x)
  n <- ptp::atoms(n)
  N <- base::sum(n)
  y <- NULL
  for (m in 1:m) {y <- base::c(y, base::sum(n * x ^ m) / N)}
  y
}
