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
  dir <- base::paste0(ptp::atoms(dir, sub.dir), collapse = sep)                                                       # append sub-directories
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
#' @title Garbage Collection/Cleanup
#' @export
cleanup <- function() {base::gc()}

#' @encoding UTF-8
#' @family utilities
#' @title Run Text as Code
#' @param x Character vector to be collapsed into a character scalar and interpreted as R code.
#' @return `NULL`. Called for side effect of running code built from a character vector.
#' @export
cleanup <- function() {base::gc()}
