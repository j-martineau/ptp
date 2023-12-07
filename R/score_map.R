#' @encoding UTF-8
#' @title Create Scoring Total Raw Score / Reportable Scaled Score Mapping Tibble
#' @param s Numeric vector of \eqn{N_{person}} reportable scaled scores.
#' @param x Numeric vector of \eqn{N_{person}} total raw scores.
#' @return A \code{\link[tibble]{tibble}} with the variables
#' ```
#'   $s     ... Unique reportable scaled scores in ascending order.
#'   $x.min ... Minimum total raw score value associated with [s].
#'   $x.max ... Maximum reportable scaled score value associated with [s].
#' ```
#' @export
score_map <- function(s, x) {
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
