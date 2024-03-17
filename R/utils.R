#' @encoding UTF-8
#' @family ptp_utils
#' @title Print a message to the console
#' @param ... Any arguments (reduced and collapsed to a character scalar for printing to the console). When no arguments are supplied, prints a single dot ('.').
#' @return `NULL`
#' @export
say <- function(...) {base::cat(ptp::fork(base::...length() == 0, ".", ptp::p0("\n", ptp::collapse(...))))}

#' @encoding UTF-8
#' @family ptp_utils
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
#' @family ptp_utils
#' @title Thin Wrapper for \code{\link[base]{length}}
#' @export
N <- base::length

#' @encoding UTF-8
#' @family ptp_utils
#' @title Thin Wrapper for \code{\link[base]{paste0}}
#' @export
p0 <- base::paste0

#' @encoding UTF-8
#' @family ptp_utils
#' @title Thin wrapper for \code{\link[base]{as.character}}.
#' @export
as_chr <- base::as.character

#' @encoding UTF-8
#' @family ptp_utils
#' @title Single-Value `ifelse` Test
#' @description Expects a logical scalar `test` argument but can handle any value. If `test` is a logical scalar `TRUE`, returns `yes`. Otherwise returns `no`. `yes` and `no` need not be scalar or of the same length.
#' @param test Expects a logical scalar, but can handle any value.
#' @param yes An object to be returned if `test` is logical scalar `TRUE`.
#' @param no An object to be returned if `test` is anything but logical scalar `TRUE`.
#' @return An object.
#' @export
fork <- function(test, yes, no) {if (base::isTRUE(test)) {yes} else {no}}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Get the Value of a `...` Argument Given a Default Value
#' @description If there is a `...` argument named `lab`, return its value, otherwise return the default value.
#' @param lab The name of a `...` argument to search for.
#' @param def The default value for the `...` argument `lab`.
#' @param ... Arguments to be searched for a variable named `lab`.
#' @return Returns `list(...)[[lab]]` if there is a `...` argument named `lab`. Returns `def` if there is not.
#' @export
fdot <- function(lab, def, ...) {dots <- base::list(...); ptp::fork(lab %in% base::names(dots), dots[[lab]], def)}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Remove All Plots from the Current Graphics Device
#' @param ... Optional plots to be rendered to the active graphical device.
#' @return `NULL` (called for the effect of clearing plots).
#' @export
xplot <- function(...) {
  grDevices::graphics.off()
  if (base::...length() > 0) {base::print(base::list(...))}
  base::gc()
  base::cat("")
}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Save/Load an R Object
#' @param x For `save_obj`, the unquoted name of an R object in the calling environment. For `load_obj`, the unqouted name of an object to be loaded into the calling environment (stored with the same name as a file).
#' @param dir Character vector directory in which to save/from which to load `x`.
#' @param sub.dir Optional character vector of sub-directories in `dir` in which to save/from which to load `x`.
#' @return `NULL` (called for the side effect of saving an object to a file).
#' @export
save_obj <- function(x, dir = getwd(), sub.dir = NULL) {
  base::on.exit(base::gc(verbose = F))                                                                                   # housekeeping
  sep <- base::.Platform$file.sep                                                                                        # directory separator
  name <- ptp::as_chr(base::match.call())[2]                                                                             # get quoted name from unquoted name
  if (!base::exists(name, envir = base::parent.frame(), inherits = F)) {                                                 # IF there is no object of that name in the calling environment
    base::stop(ptp::p0("There is no object named '", name, "' in the calling environment."))                             # : thrown an error
  }                                                                                                                      # END IF
  dir <- ptp::p0(ptp::atoms(dir, sub.dir), collapse = sep)                                                               # append sub-directories
  if (!base::dir.exists(dir)) {stop(ptp::p0("The specified directory '", dir, "' does not exist."))}                     # IF the specified directory does not exist: throw an error
  file <- ptp::p0(dir, sep, name, ".Robj")                                                                               # construct the complete file path
  base::save(list = name, file = file, envir = base::parent.frame())                                                     # save the object
}

#' @rdname save_obj
#' @export
load_obj <- function(x, dir = getwd(), sub.dir = NULL) {
  base::on.exit(base::gc(verbose = F))                                                                                   # housekeeping
  sep <- base::.Platform$file.sep                                                                                        # directory separator
  name <- ptp::as_chr(base::match.call())[2]                                                                             # get quoted name from unquoted name
  file <- ptp::p0(ptp::p0(ptp::atoms(dir, sub.dir, name), collapse = sep), ".Robj")                                      # construct the complete file path
  if (!base::file.exists(file)) {stop(ptp::p0("The specified file '", file, "' does not exist."))}                       # IF the file does not exist: throw an error
  base::load(file, envir = base::parent.frame())                                                                         # load the object
}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Get the Name of the Calling Function
#' @description Gets the name of the calling function. When called from the command line, returns `'command.line'`. Caution: this function should be called on its own line of code rather than being embedded in some other function call (e.g., `caller()` rather than `print(caller())`)
#' @return A character scalar.
#' @export
caller <- function() {
  x <- base::rev(ptp::as_chr(base::sys.calls()))                                                                         # get the function call stack
  if (ptp::N(x) < 3) {return("command.line")}                                                                            # less than three calls: called from command line
  x <- x[3]                                                                                                              # get the third call (the environment in which this function was called)
  i <- ptp::max0(0, ptp::atoms(base::gregexpr(":", x, fixed = T)))                                                       # locate the last colon
  j <- ptp::atoms(base::regexpr("(", x, fixed = T))                                                                      # locate the "("
  base::substr(x, i + 1, j - 1)                                                                                          # return just the part after any colon and before the "("
}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Get the Name of the Calling Function
#' @description Gets the name of the calling function. When called from the command line, returns `'command.line'`.
#' @return A character scalar.
#' @export
caller2 <- function() {
  x <- base::rev(ptp::as_chr(base::sys.calls()))                                                                         # get the function call stack
  if (ptp::N(x) < 3) {return("command.line")}                                                                            # less than three calls: called from command line
  x <- x[3]                                                                                                              # get the third call (the environment in which this function was called)
  i <- ptp::max0(0, ptp::atoms(base::gregexpr(":", x, fixed = T)))                                                       # locate the last colon
  j <- ptp::atoms(base::regexpr("(", x, fixed = T))                                                                      # locate the "("
  base::substr(x, i + 1, j - 1)                                                                                          # return just the part after any colon and before the "("
}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Remove Objects (if indicated) and Do Garbage Collection
#' @param ... Objects to be removed from the calling environment.
#' @return `NULL` (called for side effect of removing objects and calling for garbage collection to free memory).
#' @export
release <- function(...) {
  if (base::...length() > 0) {                                                                                           # IF any objects are to be deleted
    x <- base::as.character(base::match.call())                                                                          # : get the function call as text
    x <- x[2:base::length(x)]                                                                                            # : remove the function name
    Code <- base::paste0("rm(", uj::g(", ", x), ")")                                                                     # : build code to remove objects specified in [...]
    base::eval.parent(base::parse(text = Code), n = 1)                                                                   # : evaluate code in the calling environment
  }                                                                                                                      # END
  base::gc(verbose = F)                                                                                                  # garbage collection
}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Remove Any Specified Objects, Clear All Graphics, and Conduct Garbage Collection to Free Memory
#' @param ... Objects to be removed from the calling environment.
#' @return `NULL` (called for side effect of removing objects, clearing all plots, and calling for garbage collection to free memory).
#' @export
cleanup <- function(...) {
  grDevices::graphics.off()                                                                                              # clear all plots
  if (base::...length() > 0) {                                                                                           # IF any objects are to be deleted
    x <- base::as.character(base::match.call())                                                                          # : get the function call as text
    x <- x[2:base::length(x)]                                                                                            # : remove the function name
    Code <- base::p0("rm(", ptp::p0(x, collapse = ", "), ")")                                                            # : build code to remove objects specified in [...]
    base::eval.parent(base::parse(text = Code), n = 1)                                                                   # : evaluate code in the calling environment
  }                                                                                                                      # END
  base::gc(verbose = F)                                                                                                  # garbage collection
  base::cat("\f")                                                                                                        # clear the console
}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Wrappers for `sprintf`
#' @description Functions in this family take a template in `x` and inserts numeric values from `...` using the minimum number of decimal places possible to format all values in `...` (with an upper bound of 3 on the number of decimal places). The character `%` serves as the escape sequence in `fmt`.
#' \cr\cr **`spf`** is a thin wrapper, functioning exactly the same as \code{\link[base]{sprintf}}.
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
  vals <- ptp::atoms(base::list(...))                                                                                          # get the values to be inserted into the format
  if      (base::all(base::round(vals, digits = 0) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.0f", fmt, fixed = T)} # if      0 decimal places are needed, substitute a zero-decimal escape sequence in place of the
  else if (base::all(base::round(vals, digits = 1) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.1f", fmt, fixed = T)} # else if 1 decimal place  is  needed, ...1-decimal...
  else if (base::all(base::round(vals, digits = 2) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.2f", fmt, fixed = T)} # else if 2 decimal places are needed, ...2-decimal...
  else                                                                       {fmt <- base::gsub("%", "%0.3f", fmt, fixed = T)} # otherwise                            ...4-decimal...
  code <- ptp::p0("base::sprintf(fmt, ", ptp::p0(vals, collapse = ", "), ")")                                                  # create meta-code to call sprintf
  base::eval(base::parse(text = code))                                                                                         # run the meta-code
}

#' @rdname spfs
#' @export
spfv <- function(fmt, ...) {
  vals <- ptp::atoms(base::list(...))                                                                                          # get the values to be inserted into the format
  if      (base::all(base::round(vals, digits = 0) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.0f", fmt, fixed = T)} # if      0 decimal places are needed, substitute a zero-decimal escape sequence in place of the
  else if (base::all(base::round(vals, digits = 1) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.1f", fmt, fixed = T)} # else if 1 decimal place  is  needed, ...1-decimal...
  else if (base::all(base::round(vals, digits = 2) == base::round(vals, 4))) {fmt <- base::gsub("%", "%0.2f", fmt, fixed = T)} # else if 2 decimal places are needed, ...2-decimal...
  else                                                                       {fmt <- base::gsub("%", "%0.3f", fmt, fixed = T)} # otherwise                            ...4-decimal...
  base::sprintf(fmt, vals)                                                                                                     # call sprintf to insert the values
}

#' @rdname spfs
#' @export
spf <- base::sprintf

#' @encoding UTF-8
#' @family ptp_utils
#' @title Split Strings into Constituent Characters
#' @description \code{\link[=atoms]{Atomizes}} `...`, collapses the result into a character scalar, and returns a character vector of elements each containing each single character of the result.
#' @param ... Any objects (all atomic elements are converted to mode character).
#' @return A character vector of single-character values.
#' @export
chars <- function(...) {ptp::atoms(base::strsplit(ptp::p0(ptp::as_chr(ptp::atoms(...)), collapse = ""), "", fixed = T))}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Collapse All Atomic Values in `...` to Create a Character Scalar
#' @description Creates a single-element list object with the value of argument `x` and names the single element by flattening all atomic elements of `...` into a character scalar.
#' @param x An object to become the single element of the resulting list.
#' @param ... Objects to be flattened into a character scalar via `paste0(atoms(...), collapse = "")` and to be applied as the name of the single-element of the resulting list.
#' @return A named single-element list.
#' @export
collapse <- function(...) {ptp::p0(ptp::atoms(...), collapse = "")}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Single-Functionality Wrapper for \code{\link[base:strsplit]{base::strsplit}} Combined with \code{\link[stringr:str_trim]{stringr::str_trim}}.
#' @description Flattens `x` into a character vector, splits all resulting values along the delimiter in `d` using fixed values, sflattens the result into a character vector, strips leading and trailing spaces from each value, and returns the result.
#' @param x Character scalar or vector to be split along the delimiter in `d`.
#' @param d Character scalar delimiter to use for splitting `x`.
#' @return Character vector.
#' @export
ss <- function(x, d = "|") {stringr::str_trim(ptp::atoms(base::strsplit(x, d, fixed = T)), side = "both")}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Single-Functionality Wrapper for `gsub`
#' @description Substitutes replacement characters (`new`) for specific characters (`old`) in `x`.
#' @param x An atomic character object.
#' @param old A character scalar containing all characters to be replaced.
#' @param new A character scalar containing either `1` character or the same number of characters as `old`.
#' @return An atomic character object of structure identical to `x`.
#' @export
replace_chars <- function(x, old, new) {
  old  <- ptp::chars(old)                                                                                                # split the string of characters to be replaced into individual characters
  new  <- ptp::chars(new)                                                                                                # split the string of characters to replace old values into individual characters
  nNew <- ptp::N(new)                                                                                                    # the number of new chars
  nOld <- ptp::N(old)                                                                                                    # the number of old chars
  if (nNew == 1) {new <- base::rep(new, nOld)}                                                                           # recycle new if needed
  for (i in 1:nOld) {x <- base::gsub(old[i], new[i], x, fixed = T)}                                                      # FOR each old character to replace: replace it with the new character
  x
}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Create a Named Single-Element List
#' @description Creates a single-element list object with the value of argument `x` and names the single element by flattening all atomic elements of `...` into a character scalar.
#' @param x An object to become the single element of the resulting list.
#' @param ... Objects to be flattened into a character scalar via `paste0(atoms(...), collapse = "")` and to be applied as the name of the single-element of the resulting list.
#' @return A named single-element list.
#' @export
named_scalar_list <- function(x, ...) {x <- base::list(x); base::names(x) <- ptp::collapse(...); x}

#' @encoding UTF-8
#' @family ptp_utils
#' @title Create a String of Spaces of a Given Length
#' @param n The number of spaces to collapse into a string.
#' @return A character scalar of `n` spaces.
#' @export
spaces <- function(n) {ptp::collapse(base::rep(" ", n))}
