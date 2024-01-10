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
  base::cat("\nBuild total raw score to reportable scaled score map")                                                    # update user
  j <- !base::is.na(x) & !base::is.na(s) & !base::is.infinite(x) & !base::is.infinite(s)                                 # index non-missing, finite cases on both [s] and [x]
  x <- x[j]                                                                                                              # reduce to just the indexed values
  s <- s[j]
  us <- base::sort(base::unique(s))                                                                                      # get sorted, unique values of [s]
  y <- tibble::tibble(s = us, x.min = NA_integer_, x.max = NA_integer_)                                                  # preallocate the results tibble
  for (i in 1:base::length(us)) {                                                                                        # FOR each unique value of [s]
    ix <- x[s == us[i]]                                                                                                  # : get values of [x] associated with the unique value of [s]
    if (base::length(ix) > 0) {                                                                                          # : IF there are any
      y$x.min[i] <- base::min(ix)                                                                                        # : : store the minimum value of [x] associated with the unique value of [x]
      y$x.max[i] <- base::max(ix)                                                                                        # : : store the maximum value of [x] associated with the unique value of [x]
  }}                                                                                                                     # END IF : END FOR
  y
}
