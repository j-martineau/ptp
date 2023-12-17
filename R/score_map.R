#' @encoding UTF-8
#' @family scaling
#' @title Create a Total Raw Score / Reportable Scaled Score Mapping Tibble
#' @param s Numeric vector of \eqn{ n_p } reportable scaled scores (\eqn{ s }).
#' @param x Numeric vector of \eqn{ n_p } total raw scores (\eqn{ x }).
#' @return A \code{\link[tibble]{tibble}} with the variables
#' ```
#'   $s     ... Unique reportable scaled scores in ascending order.
#'   $x.min ... Minimum total raw score value associated with [s].
#'   $x.max ... Maximum reportable scaled score value associated with [s].
#' ```
#' @export
score_map <- function(s, x) {
  base::cat("\nBuild total raw score to reportable scaled score map")
  j <- !base::is.na(x) & !base::is.na(s) & !base::is.infinite(x) & !base::is.infinite(s)
  x <- x[j]
  s <- s[j]
  us <- base::sort(base::unique(s))
  out <- tibble::tibble(s = us, x.min = NA_integer_, x.max = NA_integer_)
  for (i in 1:base::length(us)) {
    ix <- x[s == us[i]]
    if (base::length(ix) > 0) {
      out$x.min[i] <- base::min(ix)
      out$x.max[i] <- base::max(ix)
  }}
  out
}
