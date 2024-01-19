#' @encoding UTF-8
#' @family utilities
#' @title Reduce all arguments to an atomic vector of component atomic values
#' @param ... Any arguments.
#' @return An atomic vector.
#' @export
atoms <- function(...) {
  y <- base::as.vector(base::unlist(base::list(...), T, F))                                                              # get a vector of all atomic values contained in [...] args
  base::attributes(y) <- NULL                                                                                            # remove all attributes
  y
}

#' @encoding UTF-8
#' @family utilities
#' @title Single-Value `ifelse` Test
#' @description Expects a logical scalar `test` argument but can handle any value. If `test` is a logical scalar `TRUE`, returns `yes`. Otherwise returns `no`. `yes` and `no` need not be scalar or of the same length.
#' @param test Expects a logical scalar, but can handle any value.
#' @param yes An object to be returned if `test` is logical scalar `TRUE`.
#' @param no An object to be returned if `test` is anything but logical scalar `TRUE`.
#' @return An object.
#' @export
fork <- function(test, yes, no) {if (base::isTRUE(test)) {yes} else {no}}

#' @encoding UTF-8
#' @family utilities
#' @title Get the Value of a `...` Argument Given a Default Value
#' @description If there is a `...` argument named `lab`, return its value, otherwise return the default value.
#' @param lab The name of a `...` argument to search for.
#' @param default The default value for the `...` argument `lab`.
#' @param ... Arguments to be searched for a variable named `lab`.
#' @return Returns `list(...)[[lab]]` if there is a `...` argument named `lab`. Returns `default` if there is not.
#' @export
fdot <- function(lab, default, ...) {dots <- base::list(...); ptp::fork(lab %in% base::names(dots), dots[[lab]], default)}

#' @encoding UTF-8
#' @family utilities
#' @title Remove All Plots from the Current Graphics Device
#' @return `NULL` (called for the effect of clearing plots).
#' @export
xplot <- function() {grDevices::graphics.off()}

#' @encoding UTF-8
#' @family utilities
#' @title Save/Load an R Object
#' @param x For `save_obj`, the unquoted name of an R object in the calling environment. For `load_obj`, the unqouted name of an object to be loaded into the calling environment (stored with the same name as a file).
#' @param dir Character vector directory in which to save/from which to load `x`.
#' @param sub.dir Optional character vector of sub-directories in `dir` in which to save/from which to load `x`.
#' @return `NULL` (called for the side effect of saving an object to a file).
#' @export
save_obj <- function(x, dir = getwd(), sub.dir = NULL) {
  browser()
  base::on.exit(base::gc(verbose = F))                                                                                   # housekeeping
  sep <- base::.Platform$file.sep                                                                                        # directory separator
  name <- base::as.character(base::match.call())[2]                                                                      # get quoted name from unquoted name
  if (!base::exists(name, envir = base::parent.frame(), inherits = F)) {                                                 # IF there is no object of that name in the calling environment
    base::stop(base::paste0("There is no object named '", name, "' in the calling environment."))                        # : thrown an error
  }                                                                                                                      # END IF
  dir <- base::paste0(ptp::atoms(dir, sub.dir), collapse = sep)                                                          # append sub-directories
  if (!base::dir.exists(dir)) {stop(base::paste0("The specified directory '", dir, "' does not exist."))}                # IF the specified directory does not exist: throw an error
  file <- base::paste0(dir, sep, name, ".Robj")                                                                          # construct the complete file path
  base::save(list = name, file = file, envir = base::parent.frame())                                                     # save the object
}

#' @rdname save_obj
#' @export
load_obj <- function(x, dir = getwd(), sub.dir = NULL) {
  base::on.exit(base::gc(verbose = F))                                                                                   # housekeeping
  sep <- base::.Platform$file.sep                                                                                        # directory separator
  name <- base::as.character(base::match.call())[2]                                                                      # get quoted name from unquoted name
  file <- base::paste0(base::paste0(ptp::atoms(dir, sub.dir, name), collapse = sep), ".Robj")                            # construct the complete file path
  if (!base::file.exists(file)) {stop(base::paste0("The specified file '", file, "' does not exist."))}                  # IF the file does not exist: throw an error
  base::load(file, envir = base::parent.frame())                                                                         # load the object
}

#' @encoding UTF-8
#' @family utilities
#' @title Get the Name of the Calling Function
#' @description Gets the name of the calling function. When called from the command line, returns `'command.line'`.
#' @return A character scalar.
#' @export
caller <- function() {
  x <- base::rev(base::as.character(base::sys.calls()))
  if (base::length(x) < 3) {return("command.line")}
  x <- x[3]
  i <- ptp::atoms(base::regexpr("(", x, fixed = T))
  base::substr(x, 1, i - 1)
}

#' @encoding UTF-8
#' @family utilities
#' @title Conduct Garbage Collection and Clear All Graphics
#' @export
cleanup <- function() {
  xplot()
  base::gc()
}

#' @encoding UTF-8
#' @family utilities
#' @title Wrappers for `sprintf`
#' @description Functions in this family take a template in `x` and inserts numeric values from `...` using the minimum number of decimal places possible to format all values in `...` (with an upper bound of 3 on the number of decimal places). The character `%` serves as the escape sequence in `fmt`.
#' \cr\cr **`spf`** is a thin wrapper for \code{\link[base]{sprintf}} in that it functions exactly the same.
#' \cr\cr **`spfs`** is a wrapper for \code{\link[base]{sprintf}} that expects as many escape sequences in `fmt` as there are atomic values in `...`. This function returns a character scalar.
#' \cr\cr **`spfv`** is a wrapper for \code{\link[base]{sprintf}} that expects a single escape sequence in `fmt`. This function returns a character vector with as many values as there are atomic values in `...`.
#' @param x A character scalar template with escape sequence `'%'` where each value of `...` will be inserted, formatted with decimal places matching the granularity of the collection of all values in `...`.
#' @param ... One or more numeric values with the number of values equal to the number of escape sequences in `x`. \code{\link[=atoms]{Atomized}} (reduced) to an atomic vector with no attributes.
#' @return A character scalar (`spfs`) or a character vector (`spfv`).
#' @examples
#' scalar.template <- "My guesses are %, %, and %."
#' vector.template <- "My guess is %."
#'
#' spfs(scalar.template, 0, 1, 100)
#' spfs(scalar.template, 0, 1, 1.2)
#' spfs(scalar.template, 1, pi, exp(1))
#'
#' spfv(vector.template, 0, 1, 100)
#' spfv(vector.template, 0, 1, 1.2)
#' spfv(vector.template, 1, pi, exp(1))
#' @export
spfs <- function(fmt, ...) {
  vals <- ptp::atoms(base::list(...))
  if      (base::all(base::round(vals, digits = 0) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.0f", fmt, fixed = T)}
  else if (base::all(base::round(vals, digits = 1) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.1f", fmt, fixed = T)}
  else if (base::all(base::round(vals, digits = 2) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.2f", fmt, fixed = T)}
  else                                                                       {fmt <- base::gsub("%", "%0.3f", fmt, fixed = T)}
  code <- base::paste0("base::sprintf(fmt, ", base::paste0(vals, collapse = ", "), ")")
  base::eval(base::parse(text = code))
}

#' @rdname spfs
#' @export
spfv <- function(fmt, ...) {
  vals <- ptp::atoms(base::list(...))
  if      (base::all(base::round(vals, digits = 0) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.0f", fmt, fixed = T)}
  else if (base::all(base::round(vals, digits = 1) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.1f", fmt, fixed = T)}
  else if (base::all(base::round(vals, digits = 2) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.2f", fmt, fixed = T)}
  else                                                                       {fmt <- base::gsub("%", "%0.3f", fmt, fixed = T)}
  base::sprintf(fmt, vals)
}

#' @rdname spfs
#' @export
spf <- base::sprintf

#' @encoding UTF-8
#' @family utilities
#' @title Split Strings into Constituent Characters
#' @description \code{\link[=atoms]{Atomizes}} `...`, collapses the result into a character scalar, and returns a character vector of elements each containing each single character of the result.
#' @param ... Any objects (all atomic elements are converted to mode character).
#' @return A character vector of single-character values.
#' @export
chars <- function(...) {
  x <- ptp::atoms(...)
  x <- base::as.character(x)
  x <- base::paste0(x, collapse = "")
  ptp::atoms(base::strsplit(x, "", fixed = T))
}

#' @encoding UTF-8
#' @family utilities
#' @title Single-Functionality Wrapper for `gsub`
#' @description Substitutes replacement characters (`new`) for specific characters (`old`) in `x`.
#' @param x An atomic character object.
#' @param old A character scalar containing all characters to be replaced.
#' @param new A character scalar containing either `1` character or the same number of characters as `old`.
#' @return An atomic character object of structure identical to `x`.
#' @export
replace_chars <- function(x, old, new) {
  old  <- ptp::chars(old)
  new  <- ptp::chars(new)
  nNew <- base::length(new)
  nOld <- base::length(old)
  if (nNew == 1) {new <- base::rep(new, nOld)}
  for (i in 1:nOld) {x <- base::gsub(old[i], new[i], x, fixed = T)}
  x
}

#' @encoding UTF-8
#' @name stats0
#' @title Calculate Basic Statistics, Removing `NA` Values
#' @description Calculate min, max, mean, variance, standard deviation, sum, correlation, and row sum statistics ignoring `NA` values.
#' \cr\cr **`pwr_moms0`** calculates the power-moments of `x`
#' and any remaining moments \eqn{ m } as \eqn{ \frac{ \sum_{ i = 1 }^{ N } \left( x - \bar{ x }_{ i } \right)^{ m } }{ N \sigma^{ m } } }.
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
rsums0 <- function(x) {base::rowSums(x, na.rm = T)}

#' @rdname stats0
#' @export
pwr_moms0 <- function(x, m) {
  x <- x[!base::is.na(x)]
  n <- base::length(x)
  y <- NULL
  for (m in 1:m) {y <- base::c(y, base::sum(x ^ m) / n)}
  y
}

#' @encoding UTF-8
#' @title Calculate Power Moments from Frequency Distribution
#' @description The \eqn{ m }-th power-moment is calculated as \eqn{ \sum_{ k } x_{ k }^{ m } n_{ k } / N } where
#' \tabular{lrll}{
#'      \tab \eqn{ k }       \tab    \tab is an indicator for attainable total raw score value (\eqn{ x }), \cr
#'      \tab \eqn{ x_{ k } } \tab    \tab is the \eqn{ k }-th value of \eqn{ x },                           \cr
#'      \tab \eqn{ n_{ k } } \tab    \tab is the frequency of the \eqn{ k }-th value of \eqn{ x }, and      \cr
#'      \tab \eqn{ N }       \tab    \tab is \eqn{ \sum_{ k } n_{ k } }.
#' }
#' @param x Numeric vector \eqn{ x }.
#' @param n Numeric vector \eqn{ n }.
#' @param m Integer scalar maximum power moment to calculate.
#' @return A numeric vector of length `m`.
#' @export
pwr_moms_from_freqs <- function(x, n, m) {
  N <- base::sum(n)
  y <- NULL
  for (m in 1:m) {y <- base::c(y, base::sum(n * x ^ m) / N)}
  y
}
