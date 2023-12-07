#' @encoding UTF-8
#' @family est_irt
#' @title Prepare an Item Score Matrix for Analysis
#' @description Ensures that `rownames(X)` contain unique person IDs and `colnames(X)` contain unique item IDs.
#' @param X An \eqn{N_p} (number of persons) by \eqn{N_i} (number of items) matrix of dichotomous item responses where \eqn{N_p} is the number of persons and \eqn{N_i} is the number of items
#' @return The argument `X` with unique row names and unique column names containing, respectively, person IDs and item IDs.
#' @export
prep_X <- function(X) {
  nP    <- base::nrow(X)                                                                                                 # number of persons is number of rows
  nI    <- base::ncol(X)                                                                                                 # number of items   is number of columns
  pLab  <- base::rownames(X)                                                                                             # row    names are person labels
  iLab  <- base::colnames(X)                                                                                             # column names are item   labels
  upLab <- base::unique(pLab)                                                                                            # unique person labels
  uiLab <- base::unique(iLab)                                                                                            # unique item labels
  defP  <- !base::is.null(pLab)                                                                                          # whether person labels are defined
  defI  <- !base::is.null(iLab)                                                                                          # whether item   labels are defined
  okP   <- base::length(pLab) == base::length(upLab)                                                                     # whether person labels are unique
  okI   <- base::length(iLab) == base::length(uiLab)                                                                     # whether item labels are unique
  if (!defP | !okP) {base::rownames(X) <- base::paste0("person.", 1:nP)}                                                 # IF person labels are missing or non-unique, give default person labels
  if (!defI | !okI) {base::colnames(X) <- base::paste0("item."  , 1:nI)}                                                 # IF item   labels are missing or non-unique, give default item labels
  X
}

#' @encoding UTF-8
#' @family est_irt
#' @title Estimate a Dichotomous 1PL/Rasch IRT Model
#' @description Uses \code{\link[mirt]{mirt}} to estimate the following dichotomous 1PL/Rasch IRT model: \deqn{P\left(x_{ij}=1|\hat{\theta}_j,\hat{b}_i\right)=\left(1+e^{-\left(\hat{\theta}_j-\hat{b}_i\right)}\right)^{-1}}
#' @param X An \eqn{N_p} (number of persons) by \eqn{N_i} (number of items) matrix of dichotomous item responses.
#' @return A 2-element list where `$t` is a vector of person \eqn{\theta}-parameter estimates and `$b` is a vector of item \eqn{b}-parameter estimates.
#' @export
est_1pl <- function(X) {
  base::cat("\n| Estimate dichotomous 1PL/Rasch IRT model")                                                              # update user
  base::cat("\n| | Prepare item score matrix")                                                                           # update user
  ptp::prep_X(X)                                                                                                      # prep [X] for analysis
  base::cat("\n| | Estimate the model\n\n")                                                                              # update user
  model <- mirt::mirt(data = X, model = 1, itemtype = "Rasch")                                                           # estimate a dichotomous Rasch model
  base::cat("\n| | Calculate thetas")                                                                                    # update user
  t <- ptp::atoms(mirt::fscores(model))                                                                               # calculate theta values
  base::cat("\n| | Extract b-parameters")                                                                                # update user
  p <- mirt::coef(model, IRTpars = T)                                                                                    # extract item parameters
  b <- NULL                                                                                                              # start a running list of b-parameters
  for (i in 1:base::ncol(X)) {b <- base::c(b, p[[i]][1, "b"])}                                                           # add values to the running list
  base::list(t = t, b = b)                                                                                               # return the result
}

#' @encoding UTF-8
#' @family est_irt
#' @title Estimate a Dichotomous 2-PL IRT Model
#' @description Uses \code{\link[mirt]{mirt}} to estimate the following dichotomous 2-parameter logistic IRT model: \deqn{P\left(x_{ij}=1|\hat{\theta}_j,\hat{a}_i,\hat{b}_i\right)=\left(1+e^{-\hat{a}_{i}\left(\hat{\theta}_j-\hat{b}_i\right)}\right)^{-1}}
#' @inheritParams est_1pl
#' @return A 3-element list where `$t` is a vector of person \eqn{\theta}-parameter estimates, `$b` is a vector of item \eqn{b}-parameter estimates, and `$a` is a vector of item \eqn{a}-parameter estimates.
#' @export
est_2pl <- function(X) {
  base::cat("\n| Estimate dichotomous 2-PL IRT model")                                                                   # update user
  base::cat("\n| | Prepare item score matrix")                                                                           # update user
  ptp::prep_X(X)                                                                                                      # prep [X] for analysis
  base::cat("\n| | Estimate the model\n\n")                                                                              # update user
  model <- mirt::mirt(data = X, model = 1, itemtype = "2PL")                                                             # estimate a 2PL IRT model
  base::cat("\n| | Calculate thetas")                                                                                    # update user
  t <- ptp::atoms(mirt::fscores(model))                                                                               # calculate theta values
  base::cat("\n| | Extract estimated a- and b-parameters")                                                               # update user
  p <- mirt::coef(model, IRTpars = T)                                                                                    # extract item parameters
  a <- b <- NULL                                                                                                         # initialize a and b vectors
  for (i in 1:base::ncol(X)) {a <- base::c(a, p[[i]][1, "a"]) ; b <- base::c(b, p[[i]][1, "b"])}                         # FOR each item: extract and store a and b values
  base::list(t = t, a = a, b = b)
}

#' @encoding UTF-8
#' @family est_irt
#' @title Estimate a Dichotomous 2-PL IRT Model
#' @description Uses \code{\link[mirt]{mirt}} to estimate the following dichotomous 2-parameter logistic IRT model: \deqn{P\left(x_{ij}=1|\hat{\theta}_j,\hat{a}_i,\hat{b}_i\right)=\left(1+e^{-\hat{a}_{i}\left(\hat{\theta}_j-\hat{b}_i\right)}\right)^{-1}}
#' @inheritParams est_1pl
#' @return A 3-element list where `$t` is a vector of person \eqn{\theta}-parameter estimates, `$b` is a vector of item \eqn{b}-parameter estimates, and `$a` is a vector of item \eqn{a}-parameter estimates.
#' @export
est_exp <- function(X) {
  base::cat("\n| Estimate dichotomous 2-PL IRT model")                                                                   # update user
  base::cat("\n| | Prepare item score matrix")                                                                           # update user
  ptp::prep_X(X)                                                                                                      # prep [X] for analysis
  base::cat("\n| | Estimate the model\n\n")                                                                              # update user
  model <- mirt::mirt(data = X, model = 1, itemtype = "2PL")                                                             # estimate a 2PL IRT model
  base::cat("\n| | Calculate thetas")                                                                                    # update user
  t <- ptp::atoms(mirt::fscores(model))                                                                               # calculate theta values
  base::cat("\n| | Extract estimated a- and b-parameters")                                                               # update user
  p <- mirt::coef(model, IRTpars = T)                                                                                    # extract item parameters
  a <- b <- NULL                                                                                                         # initialize a and b vectors
  for (i in 1:base::ncol(X)) {a <- base::c(a, p[[i]][1, "a"]) ; b <- base::c(b, p[[i]][1, "b"])}                         # FOR each item: extract and store a and b values
  base::list(t = t, a = a, b = b)
}
