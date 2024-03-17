# subtitles ####

#' @encoding UTF-8
#' @family plot_utils
#' @title Create Subtitles for Simulated Equating and Scaling Plots
#' @param x A list resulting form a call to a \code{\link{sim_ctt_linear_equating_and_scaling}} function.
#' @param eq.params A named list of equating parameters.
#' @param sc.params A named list of scaling parameters.
#' @return Character scalar subtitle.
#' @export
.sub_sim_equate_scale <- function(x) {
  ni.ref <- x$sim.settings$ni.refresh
  ni.ref <- ptp::fork(base::is.null(ni.ref), 0, ni.ref)
  scaling.method <- x$scaling.method
  np.ni <- ptp::spfs(" = (%, %)", x$sim.settings$np, x$sim.settings$ni)
  blank <- ""
  scp <- x$scaling.params
  eqp <- x$equating.params
  tau <- " = x"
  fit <- " = CTT"
  gen <- ptp::p0(" = ", x$gen.model)
  met <- ptp::p0(" = ", scaling.method)
  A <- ptp::spf( " = %0.3f" , eqp$A)
  B <- ptp::spf( " = %0.3f" , eqp$B)
  if (ptp::N(ni.ref) > 0) {ni.ref <- ptp::p0(" = (", ni.ref, ")")}
  if ("tau.min" %in% base::names(scp)) {taus <- ptp::spfs(" = (%, %)", scp$tau.min, scp$tau.max)}
  if ("p.loss" %in% base::names(scp)) {p.xoss <- ptp::spfs(" = (%, %)", scp$p.loss , scp$p.hoss)}
  if ("loss" %in% base::names(scp)) {xoss <- ptp::spfs(" = (%, %)", scp$loss , scp$hoss )}
  if (scaling.method == "piecewise") {
    tau0 <- ptp::p0(" = (", ptp::p0(ptp::spfv("%", scp$tau0), collapse = ", "), ")")
    s0 <- ptp::p0(" = (", ptp::p0(ptp::spfv("%", scp$s0  ), collapse = ", "), ")")
  } else if ("tau0" %in% base::names(scp)) {tau.s.0 <- ptp::spfs(" = (%, %)", scp$tau0, scp$s0)}
  if (scaling.method == "point-point") {
    tau.s.1 <- ptp::spfs(" = (%, %)", scp$tau1, scp$s1)
    tau.s.2 <- ptp::spfs(" = (%, %)", scp$tau2, scp$s2)
  } else if (scaling.method == "mean-sd") {
    s.mn.sd <- ptp::spfs(" = (%, %)", scp$s.mn, scp$s.sd)
    n.sd.l <- ptp::spfs(" = (%)", scp$n.sd.loss)
    n.sd.h <- ptp::spfs(" = (%)", scp$n.sd.hoss)
  } else if (scaling.method == "arcsin") {
    s.sem <- ptp::spfs(" = (%)", scp$s.sem)
    K <- ptp::spfs(" = (%)", scp$K    )
  } else if (scaling.method == "point-mean") {s.mn <- ptp::spfs(" = (%)", scp$s.mn)}
  else if (scaling.method == "point-sd") {s.sd <- ptp::spfs(" = (%)", scp$s.sd)}
  if (scaling.method == "loss-hoss") {
    y <- tibble::tribble(~col, ~lab                , ~val   ,
                         1   , "underlying scale"  , tau    ,
                         1   , "generating model"  , gen    ,
                         1   , "fitted model"      , fit    ,
                         1   , "scaling method"    , met    ,
                         1   , "(A.equate)"        , A      ,
                         2   , "(tau.min, tau.max)", taus   ,
                         2   , "(p.loss, p.hoss)"  , p.xoss ,
                         2   , "(loss, hoss)"      , xoss   ,
                         2   , "(np, ni)"          , np.ni  ,
                         2   , "(B.equate)"        , B      )
  } else if (scaling.method == "piecewise") {
    y <- tibble::tribble(~col, ~lab                , ~val   ,
                         1   , "underlying scale"  , tau    ,
                         1   , "generating model"  , gen    ,
                         1   , "fitted model"      , fit    ,
                         1   , "scaling method"    , met    ,
                         1   , "(A.equate)"        , A      ,
                         1   , "(B.equate)"        , B      ,
                         2   , "(tau.min, tau.max)", taus   ,
                         2   , "(p.loss, p.hoss)"  , p.xoss ,
                         2   , "(loss, hoss)"      , xoss   ,
                         2   , "(tau0)"            , tau0   ,
                         2   , "(s0)"              , s0     ,
                         2   , "(np, ni)"          , np.ni  )
  } else if (scaling.method == "point-point") {
    y <- tibble::tribble(~col, ~lab                , ~val   ,
                         1   , "underlying scale"  , tau    ,
                         1   , "generating model"  , gen    ,
                         1   , "fitted model"      , fit    ,
                         1   , "scaling method"    , met    ,
                         1   , "(A.equate)"        , A      ,
                         1   , "(B.equate)"        , B      ,
                         2   , "(tau.min, tau.max)", taus   ,
                         2   , "(p.loss, p.hoss)"  , p.xoss ,
                         2   , "(tau1, s1)"        , tau.s.1,
                         2   , "(tau2, s2)"        , tau.s.2,
                         2   , "(np, ni)"          , np.ni  ,
                         2   , blank               , blank  )
  } else if (scaling.method == "point-mean") {
    y <- tibble::tribble(~col, ~lab                , ~val   ,
                         1   , "underlying scale"  , tau    ,
                         1   , "generating model"  , gen    ,
                         1   , "fitted model"      , fit    ,
                         1   , "scaling method"    , met    ,
                         1   , "(A.equate)"        , A      ,
                         2   , "(p.loss, p.hoss)"  , p.xoss ,
                         2   , "(tau0, s0)"        , tau.s.0,
                         2   , "(np, ni)"          , np.ni  ,
                         2   , "(s.mn)"            , s.mn   ,
                         2   , "(B.equate)"        , B      )
  } else if (scaling.method == "point-sd") {
    y <- tibble::tribble(~col, ~lab                , ~val   ,
                         1   , "underlying scale"  , tau    ,
                         1   , "generating model"  , gen    ,
                         1   , "fitted model"      , fit    ,
                         1   , "scaling method"    , met    ,
                         1   , "(A.equate)"        , A      ,
                         2   , "(p.loss, p.hoss)"  , p.xoss ,
                         2   , "(tau0, s0)"        , tau.s.0,
                         2   , "(np, ni)"          , np.ni  ,
                         2   , "(s.sd)"            , s.sd   ,
                         2   , "(B.equate)"        , B      )
  } else if (scaling.method == "mean-sd") {
    y <- tibble::tribble(~col, ~lab                , ~val   ,
                         1   , "underlying scale"  , tau    ,
                         1   , "generating model"  , gen    ,
                         1   , "fitted model"      , fit    ,
                         1   , "scaling method"    , met    ,
                         1   , "(A.equate)"        , A      ,
                         2   , "(s.mn, s.sd)"      , s.mn.sd,
                         2   , "(n.sd.loss)"       , n.sd.l ,
                         2   , "(n.sd.hoss)"       , n.sd.h ,
                         2   , "(np, ni)"          , np.ni  ,
                         1   , "(B.equate)"        , B      )
  } else if (scaling.method == "arcsin"     ) {
    y <- tibble::tribble(~col, ~lab                , ~val   ,
                         1   , "underlying scale"  , tau    ,
                         1   , "generating model"  , gen    ,
                         1   , "fitted model"      , fit    ,
                         1   , "scaling method"    , met    ,
                         1   , "(A.equate)"        , A      ,
                         2   , "(tau0, s0)"        , tau.s.0,
                         2   , "(np, ni)"          , np.ni  ,
                         2   , "(s.sem)"           , s.sem  ,
                         2   , "(K)"               , K      ,
                         2   , "(B.equate)"        , B      )
  }
  if (ni.ref > 0) {
    newRow <- tibble::tibble(col = 1, lab = "(ni.refresh)", val = ni.ref)
    if (scaling.method != "point-point") {
      blankRow <- tibble::tibble(col = 2, lab = blank, val = blank)
      y <- base::rbind(y[ , y$col == 1], blankRow, y[ , y$col == 2], newRow)
    } else {y <- base::rbind(y[ , 1:(base::nrow(y) - 1)], newRow)}
  }
  i1    <- y$col == 1
  i2    <- y$col == 2
  labs1 <- ptp::p0(" ", ptp::atoms(y$lab[i1]))
  labs2 <- ptp::p0(" ", ptp::atoms(y$lab[i2]))
  vals1 <- ptp::atoms(y$val[i1])
  vals2 <- ptp::atoms(y$val[i2])
  labs1 <- stringr::str_pad(labs1, base::max(base::nchar(labs1)), side = "left")
  labs2 <- stringr::str_pad(labs2, base::max(base::nchar(labs2)), side = "left")
  vals1 <- stringr::str_pad(vals1, base::max(base::nchar(vals1)), side = "right")
  vals2 <- stringr::str_pad(vals2, base::max(base::nchar(vals2)), side = "right")
  ptp::p0(labs1, vals1, " |", labs2, vals2)
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Create Plot Subtitles Based on Simulation Settings
#' @description Creates a subtitle describing simulation settings for use in plotting. Formatted to appear correctly with monospaced font.
#' @param x A list resulting from a call to \code{\link{sim_scale}} or \code{\link{sim_twin_scale}}.
#' @return Character scalar.
#' @export
.sub_sim <- function(x) {
  if (x$sim.settings$fit.model == "CTT") {
    y <- tibble::tribble(
      ~col, ~lab              , ~val                                                                              ,
      1   , "underlying scale", " = x"                                                                            ,
      1   , "generating model", " = 1PL"                                                                          ,
      1   , "fitted model"    , " = CTT"                                                                          ,
      2   , "(np, ni)"        , ptp::spfs(" = (%, %)"   , x$sim.settings$np, x$sim.settings$ni                   ),
      2   , "(mt, st, gt)"    , ptp::spfs(" = (%, %, %)", x$sim.settings$mt, x$sim.settings$st, x$sim.settings$gt),
      2   , "(mb, sb, gb)"    , ptp::spfs(" = (%, %, %)", x$sim.settings$mb, x$sim.settings$sb, x$sim.settings$gb)
    )
  } else if (x$sim.settings$fit.model == "1PL") {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                                              ,
      1   , "underlying scale"  , " = θ-hat"                                                                        ,
      1   , "generating model"  , " = 1PL"                                                                          ,
      1   , "fitted model"      , " = 1PL"                                                                          ,
      2   , "(np, ni)"          , ptp::spfs(" = (%, %)"   , x$sim.settings$np, x$sim.settings$ni                   ),
      2   , "(mt, st, gt)"      , ptp::spfs(" = (%, %, %)", x$sim.settings$mt, x$sim.settings$st, x$sim.settings$gt),
      2   , "(mb, sb, gb)"      , ptp::spfs(" = (%, %, %)", x$sim.settings$mb, x$sim.settings$sb, x$sim.settings$gb)
    )
  } else if (x$sim.settings$fit.model == "2PL") {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                                               ,
      1   , "underlying scale"  , " = θ-hat"                                                                         ,
      1   , "generating model"  , " = 2PL"                                                                           ,
      1   , "fitted model"      , " = 2PL"                                                                           ,
      1   , ""                  , ""                                                                                 ,
      2   , "(np, ni)"          , ptp::spfs(" = (%, %)"   , x$sim.settings$np, x$sim.settings$ni                    ),
      2   , "(mt, st, gt)"      , ptp::spfs(" = (%, %, %)", x$sim.settings$mt, x$sim.settings$st, x$sim.settings$gt ),
      2   , "(mb, sb, gb)"      , ptp::spfs(" = (%, %, %)", x$sim.settings$mb, x$sim.settings$sb, x$sim.settings$gb ),
      2   , "(ma, sa, rab)"     , ptp::spfs(" = (%, %, %)", x$sim.settings$ma, x$sim.settings$sa, x$sim.settings$rab)
    )
  } else {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                                               ,
      1   , "underlying scale"  , " = E(θ-hat|x)"                                                                    ,
      1   , "generating model"  , " = 2PL"                                                                           ,
      1   , "fitted model"      , " = 2PL"                                                                           ,
      1   , ""                  , ""                                                                                 ,
      2   , "(np, ni)"          , ptp::spfs(" = (%, %)"   , x$sim.settings$np, x$sim.settings$ni                    ),
      2   , "(mt, st, gt)"      , ptp::spfs(" = (%, %, %)", x$sim.settings$mt, x$sim.settings$st, x$sim.settings$gt ),
      2   , "(mb, sb, gb)"      , ptp::spfs(" = (%, %, %)", x$sim.settings$mb, x$sim.settings$sb, x$sim.settings$gb ),
      2   , "(ma, sa, rab)"     , ptp::spfs(" = (%, %, %)", x$sim.settings$ma, x$sim.settings$sa, x$sim.settings$rab)
    )
  }
  i1    <- y$col == 1
  i2    <- y$col == 2
  labs1 <- base::paste0(" ", ptp::atoms(y$lab[i1]))
  labs2 <- base::paste0(" ", ptp::atoms(y$lab[i2]))
  vals1 <- ptp::atoms(y$val[i1])
  vals2 <- ptp::atoms(y$val[i2])
  labs1 <- stringr::str_pad(labs1, base::max(base::nchar(labs1)), side = "left")
  labs2 <- stringr::str_pad(labs2, base::max(base::nchar(labs2)), side = "left")
  vals1 <- stringr::str_pad(vals1, base::max(base::nchar(vals1)), side = "right")
  vals2 <- stringr::str_pad(vals2, base::max(base::nchar(vals2)), side = "right")
  base::paste0(labs1, vals1, " |", labs2, vals2)
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Create Plot Subtitles Based on Simulation Settings and Scaling Parameters
#' @description Creates a subtitle describing minimal simulation settings and all scaling parameters for use in plotting. Formatted to appear correctly with monospaced font.
#' @param x A list resulting from a call to \code{\link{sim_scale}} or \code{\link{sim_twin_scale}}.
#' @return Character scalar.
#' @export
.sub_scale <- function(x) {
  tau <- ptp::fork(x$sim.settings$fit.model == "CTT", " = x", ptp::fork(x$sim.settings$fit.model == "ETX", " = E(θ-hat|x)", " = θ-hat"))

  if (x$scaling.params$scaling.method == "loss-hoss") {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                                      ,
      1   , "underlying scale"  , tau                                                                       ,
      1   , "generating model"  , ptp::p0(  " = "      , x$sim.settings$gen.model                          ),
      1   , "fitted model"      , ptp::p0(  " = "      , x$sim.settings$fit.model                          ),
      1   , "scaling method"    , ptp::p0(  " = "      , "loss-hoss"                                       ),
      2   , "(tau.min, tau.max)", ptp::spfs(" = (%, %)", x$scaling.params$tau.min, x$scaling.params$tau.max),
      2   , "(p.loss, p.hoss)"  , ptp::spfs(" = (%, %)", x$scaling.params$p.loss , x$scaling.params$p.hoss ),
      2   , "(loss, hoss)"      , ptp::spfs(" = (%, %)", x$scaling.params$loss   , x$scaling.params$hoss   ),
      2   , "(np, ni)"          , ptp::spfs(" = (%, %)", x$sim.settings$np       , x$sim.settings$ni       )
    )
  } else if (x$scaling.params$scaling.method == "piecewise") {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                                                        ,
      1   , "underlying scale"  , tau                                                                                         ,
      1   , "generating model"  , ptp::p0(  " = "      , x$sim.settings$gen.model                                            ),
      1   , "fitted model"      , ptp::p0(  " = "      , x$sim.settings$fit.model                                            ),
      1   , "scaling method"    , ptp::p0(  " = "      , "piecewise"                                                         ),
      1   , "(np, ni)"          , ptp::spfs(" = (%, %)", x$sim.settings$np       , x$sim.settings$ni                         ),
      2   , "(tau.min, tau.max)", ptp::spfs(" = (%, %)", x$scaling.params$tau.min, x$scaling.params$tau.max                  ),
      2   , "(p.loss, p.hoss)"  , ptp::spfs(" = (%, %)", x$scaling.params$p.loss , x$scaling.params$p.hoss                   ),
      2   , "(loss, hoss)"      , ptp::spfs(" = (%, %)", x$scaling.params$loss   , x$scaling.params$hoss                     ),
      2   , "(tau0)"            , ptp::p0(  " = ("     , ptp::p0(ptp::spfv("%", x$scaling.params$tau0), collapse = ", "), ")"),
      2   , "(s0)"              , ptp::p0(  " = ("     , ptp::p0(ptp::spfv("%", x$scaling.params$s0  ), collapse = ", "), ")")
    )
  } else if (x$scaling.params$scaling.method == "point-point") {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                                       ,
      1   , "underlying scale"  , tau                                                                        ,
      1   , "generating model"  , ptp::p0(  " = "      , x$sim.settings$gen.model                           ),
      1   , "fitted model"      , ptp::p0(  " = "      , x$sim.settings$fit.model                           ),
      1   , "scaling method"    , ptp::p0(  " = "      , "point-point"                                      ),
      1   , ""                  , ptp::p0(  ""         , ""                                                 ),
      2   , "(tau.min, tau.max)", ptp::spfs(" = (%, %)", x$scaling.params$tau.min , x$scaling.params$tau.max),
      2   , "(p.loss, p.hoss)"  , ptp::spfs(" = (%, %)", x$scaling.params$p.loss  , x$scaling.params$p.hoss ),
      2   , "(tau1, s1)"        , ptp::spfs(" = (%, %)", x$scaling.params$tau1    , x$scaling.params$s1     ),
      2   , "(tau2, s2)"        , ptp::spfs(" = (%, %)", x$scaling.params$tau2    , x$scaling.params$s2     ),
      2   , "(np, ni)"          , ptp::spfs(" = (%, %)", x$sim.settings$np        , x$sim.settings$ni       )
    )
  } else if (x$scaling.params$scaling.method == "point-mean") {
    y <- tibble::tribble(
      ~col, ~lab              , ~val                                                                    ,
      1   , "underlying scale", tau                                                                     ,
      1   , "generating model", ptp::p0(  " = "      , x$sim.settings$gen.model                        ),
      1   , "fitted model"    , ptp::p0(  " = "      , x$sim.settings$fit.model                        ),
      1   , "scaling method"  , ptp::p0(  " = "      , "point-mean"                                    ),
      2   , "(p.loss, p.hoss)", ptp::spfs(" = (%, %)", x$scaling.params$p.loss, x$scaling.params$p.hoss),
      2   , "(tau0, s0)"      , ptp::spfs(" = (%, %)", x$scaling.params$tau0  , x$scaling.params$s0    ),
      2   , "(np, ni)"        , ptp::spfs(" = (%, %)", x$sim.settings$np      , x$sim.settings$ni      ),
      2   , "(s.mn)"          , ptp::spfs(" = (%)"   , x$scaling.params$s.mn                           ),
    )
  } else if (x$scaling.params$scaling.method == "point-sd") {
    y <- tibble::tribble(
      ~col, ~lab              , ~val                                                                    ,
      1   , "underlying scale", tau                                                                     ,
      1   , "generating model", ptp::p0(  " = "      , x$sim.settings$gen.model                        ),
      1   , "fitted model"    , ptp::p0(  " = "      , x$sim.settings$fit.model                        ),
      1   , "scaling method"  , ptp::p0(  " = "      , "point-sd"                                      ),
      2   , "(p.loss, p.hoss)", ptp::spfs(" = (%, %)", x$scaling.params$p.loss, x$scaling.params$p.hoss),
      2   , "(tau0, s0)"      , ptp::spfs(" = (%, %)", x$scaling.params$tau0  , x$scaling.params$s0    ),
      2   , "(np, ni)"        , ptp::spfs(" = (%, %)", x$sim.settings$np      , x$sim.settings$ni      ),
      2   , "(s.sd)"          , ptp::spfs(" = (%)"   , x$scaling.params$s.sd                           ),
    )
  } else if (x$scaling.params$scaling.method == "mean-sd") {
    y <- tibble::tribble(
      ~col, ~lab              , ~val                                                                 ,
      1   , "underlying scale", tau                                                                  ,
      1   , "generating model", ptp::p0(  " = "      , x$sim.settings$gen.model                     ),
      1   , "fitted model"    , ptp::p0(  " = "      , x$sim.settings$fit.model                     ),
      1   , "scaling method"  , ptp::p0(  " = "      , "mean-sd"                                    ),
      1   , ""                , ptp::p0(  ""         , ""                                           ),
      2   , "(n.sd.loss)"     , ptp::spfs(" = (%)"   , x$scaling.params$n.sd.loss                   ),
      2   , "(n.sd.hoss)"     , ptp::spfs(" = (%)"   , x$scaling.params$n.sd.hoss                   ),
      2   , "(np, ni)"        , ptp::spfs(" = (%, %)", x$sim.settings$np         , x$sim.settings$ni),
      2   , "(s.mn)"          , ptp::spfs(" = (%)"   , x$scaling.params$s.mn                        ),
      2   , "(s.sd)"          , ptp::spfs(" = (%)"   , x$scaling.params$s.sd                        )
    )
  } else if (x$scaling.params$scaling.method == "arcsin") {
    y <- tibble::tribble(
      ~col, ~lab              , ~val                                                                 ,
      1   , "underlying scale", tau                                                                  ,
      1   , "generating model", ptp::p0(  " = "      , x$sim.settings$gen.model                     ),
      1   , "fitted model"    , ptp::p0(  " = "      , x$sim.settings$fit.model                     ),
      1   , "scaling method"  , ptp::p0(  " = "      , "arcsin"                                     ),
      2   , "(tau0, s0)"      , ptp::spfs(" = (%, %)", x$scaling.params$tau0   , x$scaling.params$s0),
      2   , "(np, ni)"        , ptp::spfs(" = (%, %)", x$sim.settings$np       , x$sim.settings$ni  ),
      2   , "(s.sem)"         , ptp::spfs(" = (%)"   , x$scaling.params$s.sem                       ),
      2   , "(K)"             , ptp::spfs(" = (%)"   , x$scaling.params$K                           ),
    )
  }
  i1    <- y$col == 1
  i2    <- y$col == 2
  labs1 <- ptp::p0(" ", ptp::atoms(y$lab[i1]))
  labs2 <- ptp::p0(" ", ptp::atoms(y$lab[i2]))
  vals1 <- ptp::atoms(y$val[i1])
  vals2 <- ptp::atoms(y$val[i2])
  labs1 <- stringr::str_pad(labs1, base::max(base::nchar(labs1)), side = "left")
  labs2 <- stringr::str_pad(labs2, base::max(base::nchar(labs2)), side = "left")
  vals1 <- stringr::str_pad(vals1, base::max(base::nchar(vals1)), side = "right")
  vals2 <- stringr::str_pad(vals2, base::max(base::nchar(vals2)), side = "right")
  ptp::p0(labs1, vals1, " |", labs2, vals2)
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Create Item-Level Plot Subtitles for CTT Analysis of a Simulated Multiple Choice Test
#' @description Creates a subtitle describing simulation settings for use in plotting. Formatted to appear correctly with monospaced font.
#' @param x A list resulting from a call to a \code{\link{sim_ctt_mc}} function or a call to \code{\link{ctt_mc_problems}}.
#' @param i Integer scalar item number for which to create the plot subtitle.
#' @return Character scalar.
#' @export
.sub_ctt_mc <- function(x, i) {

  # internal function to format a data table
  fmt <- function(.x, .extra = "") {
    .pad <- "  "
    for (.k in 1:base::max(.x$col)) {
      .iK   <- .x$col == .k
      .labs <- base::paste0(.x$lab[.iK])
      .side <- .x$side[.iK][1]
      .len  <- base::max(base::nchar(.labs)) + ptp::fork(.extra == "", 1, 0)
      .labs <- stringr::str_pad(.labs, .len, side = .side)
      .labs <- base::paste0(.pad, .labs)
      .odd  <- (.k / 2) != base::round(.k / 2)
      .sub  <- ptp::fork(.k == 1, .labs, ptp::fork(.odd, base::paste0(.sub, .labs), base::paste0(.sub, .labs, .extra)))
    }
    base::paste0(.sub, collapse = "\n")
  }

  # internal function to format to a specified number of decimal places
  float <- function(.x, .n) {
    .ok      <- !base::is.na(.x) & !base::is.nan(.x)
    .fmt     <- base::paste0("%0.", .n, "f")
    .x[ .ok] <- ptp::spf(.fmt, .x[.ok])
    .x[!.ok] <- "-"
    .x
  }

  # value labels for second data table
  ipLab    <- "Average Item Score"         ;  ivLab   <- "Item Score Variance"
  irbLab   <- "Biserial Correlation"       ;  irpbLab <- "Point-Biserial Correlation"
  awLab    <- "Alpha with this item"       ;  awoLab  <- "Alpha without this item"

  # values for second data table
  itemP    <- ptp::spf("%0.3f", x$p[  i])  ;  itemVar <- ptp::spf("%0.3f", x$vi[i])
  itemRpb  <- ptp::spf("%0.3f", x$rpb[i])  ;  itemRb  <- ptp::spf("%0.3f", x$rb[i])
  alphaW   <- ptp::spf("%0.3f", x$alpha )  ;  alphaWO <- ptp::spf("%0.3f", x$alpha.without[i])

  # first data table
  opts     <- base::c(x$x$options, "Omt (o)", "NR  (n)", "TOTAL")                                                        # row labels for first data table
  nOpts    <- base::length(opts)                                                                                         # number of data rows in first table
  nrA      <- nOpts + 2                                                                                                  # total number of rows in first table (with 2 header rows)
  key      <- x$x$keys[i]                                                                                                # the item key
  totN     <- ptp::sum0(ptp::atoms(x$n.opt[i, ]))                                                                        # the number of test takers
  optNs    <- base::c(ptp::atoms(x$n.opt[  i, ])      , totN)  ;  optNs    <- float(optNs  , 0)                          # response option frequencies
  optPs    <- base::c(ptp::atoms(x$p.opt[  i, ]) * 100, 100 )  ;  optPs    <- float(optPs  , 2)                          # response option proportions
  optMns   <- base::c(ptp::atoms(x$mn.opt[ i, ])      , x$mx)  ;  optMns   <- float(optMns , 2)                          # response option criterion score means
  optSDs   <- base::c(ptp::atoms(x$sd.opt[ i, ])      , x$sx)  ;  optSDs   <- float(optSDs , 2)                          # response option criterion score SDs
  optTops  <- base::c(ptp::atoms(x$p.top10[i, ]) * 100, 100 )  ;  optTops  <- float(optTops, 2)                          # response option top 10% proportion choosing
  optRpbs  <- base::c(ptp::atoms(x$rpb.opt[i, ])      , NA  )  ;  optRpbs  <- float(optRpbs, 3)                          # response option point-biserial
  optRbs   <- base::c(ptp::atoms(x$rb.opt[ i, ])      , NA  )  ;  optRbs   <- float(optRbs , 3)                          # response option biserial
  j        <- opts == key                                                                                                # index number of keyed response
  R        <- "right"                                                                                                    # right-justification abbrev
  L        <- "left"                                                                                                     # left-justification abbrev
  opts[ j] <- base::paste0("*", opts[ j])                                                                                # prefix the keyed response with an asterisk
  opts[!j] <- base::paste0(" ", opts[!j])                                                                                # prefix the incorrect responses with an space
  headA1   <- base::c(" "       , " ", " "   , "CRIT", "CRIT", "TOP", "OPTION", "OPTION")                                # first row of column headers
  headA2   <- base::c("RESPONSE", "N", "%TOT", "MEAN", "SD"  , "10%", "R.PBIS", "R.BIS" )                                # second row of column headers
  labA1    <- base::c(headA1[1], headA2[1], opts   )  ;  colA1 <- base::rep(1, nrA)  ;  sideA1 <- base::rep(R, nrA)      # data table A, col 1 labels, col nums, and justification
  labA2    <- base::c(headA1[2], headA2[2], optNs  )  ;  colA2 <- base::rep(2, nrA)  ;  sideA2 <- base::rep(L, nrA)      # data table A, col 2 labels, col nums, and justification
  labA3    <- base::c(headA1[3], headA2[3], optPs  )  ;  colA3 <- base::rep(3, nrA)  ;  sideA3 <- base::rep(L, nrA)      # data table A, col 3 labels, col nums, and justification
  labA4    <- base::c(headA1[4], headA2[4], optMns )  ;  colA4 <- base::rep(4, nrA)  ;  sideA4 <- base::rep(L, nrA)      # data table A, col 4 labels, col nums, and justification
  labA5    <- base::c(headA1[5], headA2[5], optSDs )  ;  colA5 <- base::rep(5, nrA)  ;  sideA5 <- base::rep(L, nrA)      # data table A, col 5 labels, col nums, and justification
  labA6    <- base::c(headA1[6], headA2[6], optTops)  ;  colA6 <- base::rep(6, nrA)  ;  sideA6 <- base::rep(L, nrA)      # data table A, col 6 labels, col nums, and justification
  labA7    <- base::c(headA1[7], headA2[7], optRpbs)  ;  colA7 <- base::rep(7, nrA)  ;  sideA7 <- base::rep(L, nrA)      # data table A, col 7 labels, col nums, and justification
  labA8    <- base::c(headA1[8], headA2[8], optRbs )  ;  colA8 <- base::rep(8, nrA)  ;  sideA8 <- base::rep(L, nrA)      # data table A, col 8 labels, col nums, and justification
  labB1    <- base::c(ipLab    , irbLab   , awLab  )  ;  colB1 <- base::rep(1, 3  )  ;  sideB1 <- base::rep(R, 3  )      # data table B, col 1 labels, col nums, and justification
  labB2    <- base::c(itemP    , itemRb   , alphaW )  ;  colB2 <- base::rep(2, 3  )  ;  sideB2 <- base::rep(L, 3  )      # data table B, col 2 labels, col nums, and justification
  labB3    <- base::c(ivLab    , irpbLab  , awoLab )  ;  colB3 <- base::rep(3, 3  )  ;  sideB3 <- base::rep(R, 3  )      # data table B, col 3 labels, col nums, and justification
  labB4    <- base::c(itemVar  , itemRpb  , alphaWO)  ;  colB4 <- base::rep(4, 3  )  ;  sideB4 <- base::rep(L, 3  )      # data table B, col 4 labels, col nums, and justification
  A <- tibble::tibble(lab  = base::c( labA1,  labA2,  labA3,  labA4,  labA5,  labA6,  labA7,  labA8),                    # data table A in tibble form
                      col  = base::c( colA1,  colA2,  colA3,  colA4,  colA5,  colA6,  colA7,  colA8),
                      side = base::c(sideA1, sideA2, sideA3, sideA4, sideA5, sideA6, sideA7, sideA8))
  B <- tibble::tibble(lab  = base::c( labB1,  labB2,  labB3,  labB4),                                                    # data table B in tibble form
                      col  = base::c( colB1,  colB2,  colB3,  colB4),
                      side = base::c(sideB1, sideB2, sideB3, sideB4))
  base::paste0("\n", fmt(A), "\n\n", fmt(B, .extra = "   "), "\n ")                                                      # format the data tables and collapse everything into a character scalar subtitle
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Build a Subtitle for a 1PL, 2PL, or 3PL Item-Level Plot
#' @param b Numeric vector of \eqn{ b }-parameters.
#' @param a Optional numeric vector of \eqn{ a }-parameters.
#' @param c Optional numeric vector of \eqn{ c }-parameters.
#' @param D Numeric scaling constant (default ensures close similarity to normal rather than logistic IRT).
#' @param d Integer scalar number of decimal points to retain.
#' @return Character scalar.
#' @export
.sub_xpl_item <- function(b, a = NULL, c = NULL, D = 1.702, d = 3) {
  mod <- ptp:::infer_mod(a = a, c = c)                                                                                   # infer the model
  sgn <- b < 0                                                                                                           # whether to include the sign in formats
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  tb <- ptp::p0("b = ", ptp::fork(sgn, "" , ""), "%0.", d, "f")                                                          # sprintf template
  ta <- ptp::p0("a = ", ptp::fork(sgn, " ", ""), "%0.", d, "f")                                                          # sprintf template
  tc <- ptp::p0("c = ", ptp::fork(sgn, " ", ""), "%0.", d, "f")                                                          # sprintf template
  tD <- ptp::p0("D = ", ptp::fork(sgn, " ", ""), "%0.", d, "f")                                                          # sprintf template
  if      (mod == "1PL") {y <- base::c(ptp::spf(tb, b), ptp::spf(tD, D), " "            , " "            )}              # IF there is no a-parameter, format only b-parameter
  else if (mod == "2PL") {y <- base::c(ptp::spf(tb, b), ptp::spf(ta, a), ptp::spf(tD, D), " "            )}              # ELSE IF there is no c-parameter, format only a- and b-parameters
  else                   {y <- base::c(ptp::spf(tb, b), ptp::spf(ta, a), ptp::spf(tc, c), ptp::spf(tD, D))}              # ELSE format all three
  ptp::p0(y, collapse = "\n")                                                                                            # separate formatted parameters with newlines
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Build a Subtitle for a 1PL, 2PL, or 3PL Multi-Item, Item-Level Plot
#' @param b Numeric vector of \eqn{ b }-parameters.
#' @param a Optional numeric vector of \eqn{ a }-parameters.
#' @param c Optional numeric vector of \eqn{ c }-parameters.
#' @param D Numeric scaling constant (default ensures close similarity to normal rather than logistic IRT).
#' @param d Integer scalar number of decimal points to retain.
#' @return Character scalar.
#' @export
.sub_xpl_items <- function(b, a = NULL, c = NULL, D = 1.702, d = 2) {
  mod <- ptp:::infer_mod(a = a, c = c)                                                                                             # infer the model
  D   <- ptp:::D_value(D)                                                                                                          # validate arg
  ni  <- ptp:::ni_xpl(b, a = a, c = c)                                                                                             # the number of items
  nb  <- ptp::N(b)  ;  na  <- ptp::N(a)  ;  nc  <- ptp::N(c)                                                                       # numbers of b, a, and c params
  sgn <- nb > 1                                                                                                                    # whether to include the sign in single value formats
  SGN <- ptp::fork(nb == 1, b < 0, F)                                                                                              # whether to include the sign in single value formats
  tb  <- ptp::p0("%"    , ptp::fork(sgn, "+", ""), "0.", d, "f")                                                                   # template for formatting multiple b-params
  ta  <- ptp::p0("%"    , ptp::fork(sgn, " ", ""), "0.", d, "f")                                                                   # template for formatting multiple a-params
  tc  <- ptp::p0("%"    , ptp::fork(sgn, " ", ""), "0.", d, "f")                                                                   # template for formatting multiple c-params
  tB  <- ptp::p0("%"    , ptp::fork(SGN, "+", ""), "0.", d, "f")                                                                   # template for formatting single b-params
  tA  <- ptp::p0("%"    , ptp::fork(SGN, " ", ""), "0.", d, "f")                                                                   # template for formatting single a-params
  tC  <- ptp::p0("%"    , ptp::fork(SGN, " ", ""), "0.", d, "f")                                                                   # template for formatting single c-params
  tD  <- ptp::p0("D = %", ptp::fork(SGN, " ", ""), "0.", d, "f")                                                                   # template for formatting D scaling constant
  D   <- ptp::spf(tD, D)                                                                                                           # final formatting of the D parameter
  if (ni > 9) {                                                                                                                    # IF there are more than 9 items
    i <- 1:5                                                                                                                       # : index the first five parameters
    j <- (ni - 3):ni                                                                                                               # : index the last four parameters
    b <- base::c(ptp::spf(tb, b[i]), "...", ptp::spf(tb, b[j]))                                                                    # : format the first five b's, ellipsis, format last four b's
    a <- ptp::fork(mod == "1PL", " ", ptp::fork(na == 1, ptp::spf(tA, a), base::c(ptp::spf(ta, a[i]), "...", ptp::spf(ta, a[j])))) # : format the first five c's, ellipsis, format last four c's
    c <- ptp::fork(mod != "3PL", " ", ptp::fork(nc == 1, ptp::spf(tC, c), base::c(ptp::spf(tc, c[i]), "...", ptp::spf(tc, c[j])))) # : format the first five c's, ellipsis, format last four c's
  } else {                                                                                                                         # ELSE
    b <- ptp::fork(nb == 1, ptp::spf(tB, b), ptp::spf(tb, b))                                                                      # : format the first five b's, ellipsis, format last four b's
    a <- ptp::fork(mod == "1PL", " ", ptp::fork(na == 1, ptp::spf(tA, a), ptp::spf(ta, a)))                                        # : format the first five c's, ellipsis, format last four a's
    c <- ptp::fork(mod != "3PL", " ", ptp::fork(nc == 1, ptp::spf(tC, c), ptp::spf(tc, c)))                                        # : format the first five c's, ellipsis, format last four c's
  }                                                                                                                                # END IF
  b <- ptp::fork(nb > 1, ptp::p0("b = {", ptp::p0(b, collapse = ", "), "}"), ptp::p0("b = ", b))                                   # final formatting of b-parameters
  a <- ptp::fork(mod == "1PL", a, ptp::fork(na > 1, ptp::p0("a = {", ptp::p0(a, collapse = ", "), "}"), ptp::p0("a = ", a)))       # final formatting of a-parameters
  c <- ptp::fork(mod != "3PL", c, ptp::fork(nc > 1, ptp::p0("c = {", ptp::p0(c, collapse = ", "), "}"), ptp::p0("c = ", c)))       # final formatting of c-parameters
  if      (mod == "1PL") {ptp::p0(base::c(b, D, a, c), collapse = "\n")}                                                           # collapse the subtitle into a character scalar
  else if (mod == "2PL") {ptp::p0(base::c(b, a, D, c), collapse = "\n")}
  else                   {ptp::p0(base::c(b, a, c, D), collapse = "\n")}
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Build a Subtitle for a 1PL, 2PL, or 3PL Test-Level Plot
#' @inheritParams .sub_xpl_items
#' @return Character scalar.
#' @export
.sub_xpl_test <- function(b, a = NULL, c = NULL, D = 1.702, d = 2) {
  mod <- ptp:::infer_mod(a = a, c = c)
  D   <- ptp:::D_value(D)                                                                                                # validate arg
  ni  <- ptp:::ni_xpl(b, a = a, c = c)                                                                                   # number of items
  tb  <- ptp::p0("%+0.", d, "f")                                                                                         # template for formatting b-parameter
  tx  <- ptp::p0(" %0.", d, "f")                                                                                         # template for formatting all other parameters
  tD  <- "D = %"                                                                                                         # template for formatting D scaling constant
  if (ni > 9) {                                                                                                          # IF there are more than 9 items
    i <- 1:5                                                                                                             # : index the first five parameters
    j <- (ni - 3):ni                                                                                                     # : index the last four parameters
    b <- base::c(ptp::spf(tb, b[i]), "...", ptp::spf(tb, b[j]))                                                          # : format the first five b's, ellipsis, format last four b's
    a <- ptp::fork(mod == "1PL", " ", base::c(ptp::spf(tx, a[i]), "...", ptp::spf(tx, a[j])))                            # : IF there are any a's, format the first five, ellipsis, format the last four
    c <- ptp::fork(mod != "3PL", " ", base::c(ptp::spf(tx, c[i]), "...", ptp::spf(tx, c[j])))                            # : IF there are any a's, format the first five, ellipsis, format the last four
  } else {                                                                                                               # ELSE
    b <- ptp::spf(tb, b)                                                                                                 # : format all b's
    a <- ptp::fork(mod == "1PL", " ", ptp::spf(tx, a))                                                                   # : IF there are any a's, format them
    c <- ptp::fork(mod != "3PL", " ", ptp::spf(tx, c))                                                                   # : IF there are any c's, format them
  }                                                                                                                      # END IF
  b <- ptp::p0("b = {", ptp::p0(b, collapse = ", "), "}")                                                                # final formatting of b-parameters
  if (mod != "1PL") {a <- ptp::p0("a = {", ptp::p0(a, collapse = ", "), "}")}                                            # final formatting of any a-parameters
  if (mod == "3PL") {c <- ptp::p0("c = {", ptp::p0(c, collapse = ", "), "}")}                                            # final formatting of any c-parameters
  D <- ptp::spfs(tD, D)                                                                                                  # final formatting of the D parameter
  ptp::fork(mod == "1PL", ptp::p0(base::c(b, D, a, c), collapse = "\n"),                                                 # collect all labels and newline separate them
  ptp::fork(mod == "2PL", ptp::p0(base::c(b, a, D, c), collapse = "\n"),
  ptp::p0(base::c(b, a, c, D), collapse = "\n")))
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Build 1PL, 2PL, and 3PL Item Labels Using Variable Item Parameter Values
#' @inheritParams .sub_xpl_items
#' @param extra Optional character scalar extra level to include.
#' @return Character vector of `length(b) + length(extra)` values.
#' @export
.labs_xpl_items <- function(b, a = NULL, c = NULL, d = 2, extra = NULL) {
  ni  <- ptp:::ni_xpl(b, a = a, c = c)                                                                                   # number of items
  nb  <- ptp::N(b)  ;  na  <- ptp::N(a)  ;  nc  <- ptp::N(c)                                                             # numbers of item parameters
  t   <- ptp::p0(base::c("b", "a", "c"), " = %0.", d, "f")                                                               # sprintf template
  y   <- ptp::fork(nb > 1, ptp::spf(t[1], b), base::rep("", ni))                                                         # if there is more than one b-param, format them, otherwise initialize return value as a vector of blank strings
  if (na > 1) {y <- ptp::p0(y, ptp::fork(y[1] != "", ", ", ""), ptp::spf(t[2], a))}                                      # if there is more than one a-param, format and append them, otherwise append blank strings
  if (nc > 1) {y <- ptp::p0(y, ptp::fork(y[1] != "", ", ", ""), ptp::spf(t[3], c))}                                      # if there is more than one c-param, format and append them, otherwise append blank strings
  y   <- base::c(y, ptp::fork(base::is.null(extra), NULL, extra))                                                        # add an extra label if supplied
  base::factor(y, levels = y, ordered = T)                                                                               # as factor to ensure ordering matches given item parameters
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Create a Subtitle for a Partial Credit Model (PCM) Item-Specific Plot
#' @description Creates a subtitle describing item parameters for use in plotting. Formatted to appear correct with monospaced font.
#' @param b Numeric vector of item category thresholds.
#' @param D Numeric scaling constant.
#' @param d Number of decimal places to retain.
#' @return Character scalar.
#' @export
.sub_pcm_item <- function(b, D = 1.702, d = 3) {
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  nb <- ptp::N(b)                                                                                                        # number of item category [b]-param thresholds
  tb <- ptp::p0("%0.", d, "f")                                                                                           # sprintf template for [b] parameters
  tD <- ptp::p0("D = %0.", d, "f")                                                                                       # sprintf template for [D] scaling constant
  b  <- ptp::spf(tb, b)                                                                                                  # format each [b]-parameter value
  b  <- ptp::fork(nb > 7, base::c(b[1:4], "...", b[(nb - 2):nb]), b)                                                     # IF there are more then 7, substitute first four, then ellipsis, then last four ELSE keep them all
  b  <- ptp::p0("b = {", ptp::p0(b, collapse = ", "), "}")                                                               # final formatting of [b] parameters
  D  <- ptp::spf(tD, D)                                                                                                  # formatted [D] scaling constant
  ptp::p0(base::c(b, D), collapse = "\n")                                                                                # separate formatted subtitle elements with newlines
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Create a Subtitle for a Partial Credit Model (PCM) Testwide Plot
#' @description Creates a subtitle describing item parameters for use in plotting. Formatted to appear correct with monospaced font.
#' @param b List of numeric vectors of item category thresholds.
#' @inheritParams .sub_pcm_item
#' @return Character scalar.
#' @export
.sub_pcm_test <- function(b, D = 1.702, d = 3) {
  nb <- ptp::N(b)                                                                                                        # number of items
  b  <- ptp::p0("b = {b(1), ..., b(", nb, ")}")                                                                          # formatted b values
  tD <- ptp::p0("D = %0.", d, "f")                                                                                       # sprintf template for [D] scaling constant
  D  <- ptp::spf(tD, D)                                                                                                  # formatted [D] scaling constant
  ptp::p0(base::c(b, D), collapse = "\n")                                                                                # separate formatted subtitle elements with newlines
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Create a Subtitle for a Generalized Partial Credit Model (GPCM) Item-Specific Plot
#' @description Creates a subtitle describing item parameters for use in plotting. Formatted to appear correct with monospaced font.
#' @inheritParams .sub_pcm_item
#' @param a Numeric scalar item discrimination.
#' @param d Number of decimal places to retain.
#' @return Character scalar.
#' @export
.sub_gpcm_item <- function(b, a, D = 1.702, d = 3) {
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  nb <- ptp::N(b)                                                                                                        # number of item score [b]-param thresholds
  tb <- ptp::p0("%0.", d, "f")                                                                                           # sprintf template for [b] parameters
  ta <- ptp::p0("a = %0.", d, "f")                                                                                       # sprintf template for [a] parameter
  tD <- ptp::p0("D = %0.", d, "f")                                                                                       # sprintf template for [D] scaling constant
  b  <- ptp::spf(tb, b)                                                                                                  # format each [b]-parameter value
  b  <- ptp::fork(nb > 7, base::c(b[1:4], "...", b[(nb - 2):nb]), b)                                                     # IF there are more then 7, substitute first four, then ellipsis, then last four ELSE keep them all
  b  <- ptp::p0("b = {", ptp::p0(b, collapse = ", "), "}")                                                               # final formatting of [b] parameters
  a  <- ptp::spf(ta, a)                                                                                                  # formatted [a] parameter
  D  <- ptp::spf(tD, D)                                                                                                  # formatted [D] scaling constant
  ptp::p0(base::c(b, a, D), collapse = "\n")                                                                             # separate formatted subtitle elements with newlines
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Create a Subtitle for a Generalized Partial Credit Model (GPCM) Testwide Plot
#' @description Creates a subtitle describing item parameters for use in plotting. Formatted to appear correct with monospaced font.
#' @param a Numeric vector item discrimination.
#' @inheritParams .sub_gpcm_test
#' @return Character scalar.
#' @export
.sub_gpcm_test <- function(b, a, D = 1.702, d = 3) {
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  na <- ptp::N(a)                                                                                                        # number of items
  b  <- ptp::p0("b = {b(1), ..., b(", na, ")}")                                                                          # formatted b values
  tD <- ptp::p0("D = %0.", d, "f")                                                                                       # sprintf template for [D] scaling constant
  ta <- ptp::p0("%0.", d, "f")                                                                                           # sprintf template for [a] parameter
  a  <- ptp::fork(na > 7, base::c(ptp::spf(ta, a[1:4]), "...", ptp::spf(ta, a[(na - 2):na])), ptp::spf(ta, a))           # IF there are more then 7, substitute first four, then ellipsis, then last four
  a  <- ptp::p0("a = {", ptp::p0(a, collapse = ", "), "}")                                                               # final formatting of [b] parameters
  D  <- ptp::spf(tD, D)                                                                                                  # formatted [D] scaling constant
  ptp::p0(base::c(b, a, D), collapse = "\n")                                                                             # separate formatted subtitle elements with newlines
}

# aesthetics ####
#
#' @encoding UTF-8
#' @family plot_utils
#' @title Package-Specific Color Palette
#' @param n The number of colors to place in the palette.
#' @param nu The number of unique colors to place in the palette (max value is 6).
#' @return Character vector of color names of length `n`.
#' @export
ptp_colors <- function(n, nu = 6) {base::rep(base::c("blue", "#FF9510", "magenta2", "limegreen", "red", "cyan4")[1:base::min(6, nu)], n)[1:n]}

#' @encoding UTF-8
#' @family plot_utils
#' @title Package-Specific Shape Palette
#' @param n The number of shapes to place in the palette.
#' @param nu The number of unique shapes to place in the palette (max value is 5).
#' @return Character vector of color names of length `n`.
#' @export
ptp_shapes <- function(n, nu = 5) {base::rep(base::c(0, 1, 2, 5, 6)[1:base::min(5, nu)], n)[1:n]}

#' @encoding UTF-8
#' @family plot_utils
#' @title Package-Specific Linetype Palette
#' @param n The number of linetypes to place in the palette.
#' @param nu The number of unique linetypes to place in the palette (max value is 4).
#' @return Character vector of linetype specifiers of length `n`.
#' @export
ptp_linetypes <- function(n, nu = 4) {base::rep(base::c(2, 4, 5, 6)[1:base::min(4, nu)], n)[1:n]}

# axis breaks ####

#' @encoding UTF-8
#' @family plot_utils
#' @name axis_breaks
#' @title Functions to Create Axis Tick (break) Values
#' @param ni Integer scalar number of items.
#' @param max.n Integer scalar maximum frequency.
#' @param max.e Numeric scalar maximum conditional standard error of measurement value.
#' @param max.i Numeric scalar maximum item or test information value.
#' @param min.t,max.t Numeric scalar minimum and maximum \eqn{ \theta } values.
#' @return A numeric vector.
#' @export
axis_breaks <- function() {utils::help("axis_breaks", package = "ptp")}

#' @describeIn axis_breaks Frequency breaks.
#' @export
nbrks <- function(max.n) {
  max.n <- base::max(1, base::ceiling(max.n))
  n     <- 10
  y     <- base::pretty(0:max.n, n = n)
  down  <- TRUE
  while (base::any(y != base::round(y))) {
    if (n == 1) {down <- F}
    if (down) {n <- n - 1} else {n <- n + 1}
    y <- base::pretty(0:max.n, n = n)
  }
  y
}

#' @describeIn axis_breaks Probability breaks (0 to 1 in increments of 0,1).
#' @export
pbrks <- function() {base::seq(0, 1, by = 0.1)}

#' @describeIn axis_breaks No more than 15 \eqn{ \theta } breaks.
#' @export
tbrks <- function(min.t, max.t) {base::pretty(base::seq(min.t, max.t, length.out = 11), n = 8)}

#' @describeIn axis_breaks Approximately 11 total raw score breaks.
#' @export
xbrks <- function(ni) {base::pretty(0:ni, n = 10)}

#' @describeIn axis_breaks Approximately 11 information breaks.
#' @export
ibrks <- function(max.i) {base::pretty(base::seq(0, max.i, length.out = 100), n = 10)}

#' @describeIn axis_breaks Approximately 11 information breaks.
#' @export
ebrks <- function(max.e) {base::pretty(base::seq(0, max.e, length.out = 100), n = 10)}

# scaling ####

#' @encoding UTF-8
#' @family plot_utils
#' @title Scale Values Relative to a Plot Region
#' @description Scales a vector of values to a plot location given the minimum and maximum possible non-scaled values, the location of the left/bottom edge of the plot region, and the location of the right/top edge of the plot region.
#' @param x A numeric vector of values to be scaled to the plot region.
#' @param min.val A numeric scalar minimum possible non-scaled value (i.e., the location of the left/bottom edge).
#' @param max.val A numeric scalar maximum possible non-scaled value (i.e., the location of the right/top edge).
#' @param reg.min A numeric scalar minimum possible scaled region value.
#' @param reg.max A numeric scalar maximum possible scaled region value.
#' @return The rescaled vector `x`.
#' @export
scale_reg <- function(x, min.val, max.val, reg.min, reg.max) {
  reg.prp <- (x - min.val) / (max.val - min.val)                                                                         # each element of [x]'s value as a proportion of the distance from [min.val] to [max.val]
  reg.rng <- reg.max - reg.min                                                                                           # the range of possible locations (from [region.min] to [region.max])
  reg.min + reg.prp * reg.rng                                                                                            # the rescaled value is the equivalent value as a proportion from the min possible location to the max possible location
}

# final processing ####

#' @encoding UTF-8
#' @family plot_utils
#' @title Plot Processing Arguments
#' @param test Character scalar test name (shown in the plot caption).
#' @param abb Character scalar test name abbreviation.
#' @param plot Logical scalar indicating whether to plot the results of analyses.
#' @param quiet Logical scalar indicating whether to suppress progress update messages.
#' @param max.t Numeric scalar maximum value of \eqn{ \theta } for which to produce plots.
#' @param dir Character scalar directory in which to save files.
#' @param sub.dir Optional character scalar sub-directory in which to save files.
#' @param title Optional character scalar plot title.
#' @param sub Optional character scalar plot subtitle.
#' @param x.lab Optional character scalar x-axis title.
#' @param y.lab Optional character scalar y-axis title.
#' @param var Character scalar name of the variable to be plotted.
#' @param x.var Character scalar name of the variable to be plotted on the x-axis.
#' @param y.var Character scalar name of the variable to be plotted on the y-axis.
#' @param border `NA` or a character scalar color specification.
#' @param identity Logical scalar indicating whether an identity line has been added to the plot.
#' @param blank Logical scalar indicating whether the plot is drawn on a blank canvas.
#' @param panel Logical scalar indicating whether to draw a boundary around the plot panel.
#' @param pos Logical scalar indicating where to display the legend.
#' @param hide Logical scalar indicating whether to hide the legend label.
#' @param cex Numeric scalar multiplier for font size.
#' @param h,w Numeric scalar plot height and width, respectively, in inches.
#' @param dev Character scalar plotting device to use for saving plot files.
#' @param dpi Integer scalar dots per inch of resolution.
#' @param return Logical scalar indicating whether to return the ggplot object instead of saving it.
#' @param map.w Width of the total raw score to reportable scaled score mapping plot.
#' @param no.labs Logical scalar indicating that all labels (title, subtitle, axis titles) have already been applied.
plotting_args <- function() {utils::help("plotting_args", package = "ptp")}

#' @encoding UTF-8
#' @family plot_utils
#' @title Save a `ggplot` Plot Object to the Working Directory
#' @details Plot height is calculated as `ph * (h - xh)` and plot width is calculated as `pw * (w - xw)`.
#' @param p Named list of `ggplot` plot objects (names are used as the root of file names for saving plots to PDF format).
#' @inheritParams plotting_args
#' @return `NULL` (called for the side effect of saving a plot)
#' @export
process_plots <- function(p, quiet = F, abb = NULL, dir = getwd(), sub.dir = NULL, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!base::dir.exists(dir)) {stop(ptp::p0("The specified directory [dir = '", dir, "'] does not exist."))}             # IF the base directory does not exist, thrown an error
  sep <- base::.Platform$file.sep                                                                                        # the platform-specific file/directory separator
  dir <- ptp::p0(ptp::atoms(dir, sub.dir), collapse = sep)                                                               # build the complete directory in which to save plots
  if (!base::dir.exists(dir)) {base::dir.create(dir, recursive = T)}                                                     # IF the sub directories don't exist, create them
  if (!quiet & ptp::N(p) > 1) {ptp::say("Render and/or save requested plots")}                                           # major user update
  files <- base::names(p)                                                                                                # plot file names
  for (i in 1:ptp::N(files)) {                                                                                           # FOR each plot
    if (!quiet) {ptp::say()}                                                                                             # : minor user update
    P <- p[[i]]                                                                                                          # : extract the plot
    file <- ptp::p0(base::c(abb, files[i]), collapse = " ")                                                              # : get its name
    path <- ptp::p0(dir, sep, file, ".", dev)                                                                            # : build the path for saving the plot
    ggplot2::ggsave(path, plot = P, device = dev, dpi = dpi, width = w, height = h, units = "in")                        # : save the plot
  }                                                                                                                      # END FOR
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Polish the Appearance of a `ggplot` Plot Object
#' @description Attach title, subtitle, axis titles, and/or caption and apply common thematic plot elements.
#' @inheritParams plotting_args
#' @param p A `ggplot` plot object.
#' @return The argument `p` with any titling annotations attached and common thematic elements applied.
#' @export
polish_plot <- function(p, quiet = F, test = NULL, title = NULL, sub = NULL, x.lab = NULL, y.lab = NULL, border = "black", identity = F, blank = F, no.labs = F, panel = T, pos = "right", hide = F, cex = 1) {
  if (!quiet) {ptp::say()   }                                                                                             # minor user update
  if (base::is.list(sub)) {                                                                                               # IF a subtitle is specified as a (named) list
    labels <- base::names(sub)                                                                                            # : get the value labels
    values <- base::unlist(sub, T, F)                                                                                     # : atomize the elements of sub (the values)
    sub    <- ptp::p0("  ", labels, " = ", values)                                                                        # : paste each element into a '<label>: <value>' pair
    sub    <- base::c(sub, " ")                                                                                           # : add non-breaking space for a trailing blank line
    sub    <- ptp::p0(sub, collapse = "\n")                                                                               # : collapse into a multiline subtitle
  } else if (base::is.character(sub)) {sub <- ptp::p0(ptp::p0(sub, collapse = "\n"), "\n")}                               # ELSE if subtitle is specified as a character object, collapse using newlines and add a blank line
  else {sub <- " "}                                                                                                       # ELSE subtitle is just a non-breaking space (to ensure space between title and plot panel)
  if (!no.labs) {                                                                                                         # IF high-level labels have not yet been attached
    noX <- base::is.null(x.lab)                                                                                           # : whether the x-axis title is missing
    noY <- base::is.null(y.lab)                                                                                           # : whether the y-axis title is missing
    identity <- identity | (noX & noY)                                                                                    # : act as if identity line has been added if no axis titles are supplied
    if (identity) {p <- p + ggplot2::labs(                      title = title, subtitle = sub, caption = test)}           # : IF identity line has been added, attach titling annotations without x-axis and y-axis (already attached by [add_identity])
    else if (noX) {p <- p + ggplot2::labs(           y = y.lab, title = title, subtitle = sub, caption = test)}           # : ELSE IF no x-axis title, attach titling annotations without it
    else if (noY) {p <- p + ggplot2::labs(x = x.lab,            title = title, subtitle = sub, caption = test)}           # : ELSE IF no y-axis title, attach titling annotations without it
    else          {p <- p + ggplot2::labs(x = x.lab, y = y.lab, title = title, subtitle = sub, caption = test)}           # : ELSE attach titling annotations
  }                                                                                                                       # END IF
  if (blank) {                                                                                                            # IF the plot should be drawn on a blank canvas
    p <- p + ggplot2::theme_void()                                                                                        # : set the base plot theme to the void theme (no standard annotations)
    p <- p + ggplot2::theme(                                                                                              # : MODIFY the theme to
      plot.background  = ggplot2::element_rect(color =  border , fill = "grey95", linewidth = 2),                         # :     ...format the plot background
      title            = ggplot2::element_text(color = "black" , face = "bold"  , size = cex * 12),                       # :     ...format the plot title
      plot.subtitle    = ggplot2::element_text(color = "grey25", face = "plain" , size = cex *  9 , family = "mono"),     # :     ...format the plot subtitle
      plot.caption     = ggplot2::element_text(color = "grey40", face = "italic", size = cex * 10),                       # :     ...format the plot caption
      legend.title     = ptp::fork(hide, ggplot2::element_blank(), ggplot2::element_text(size = cex * 10)),               # :     ...either suppress the legend title or not
      legend.text      = ggplot2::element_text(size = cex * 9),                                                           # :     ...either suppress the legend title or not
      panel.background = ggplot2::element_blank(),                                                                        # :     ...suppress the panel background
      axis.title       = ggplot2::element_blank(),                                                                        # :     ...suppress axis titles
      axis.ticks       = ggplot2::element_blank(),                                                                        # :     ...suppress axis tick marks
      axis.text        = ggplot2::element_blank(),                                                                        # :     ...suppress axis tick labels
      panel.grid       = ggplot2::element_blank(),                                                                        # :     ...suppress panel grid lines
      legend.position  = pos                                                                                              # :     ...locate the legend
    )                                                                                                                     # : END MODIFY
  } else {                                                                                                                # ELSE
    p <- p + ggplot2::theme_linedraw()                                                                                    # : set the base plot theme to the ggplot linedraw theme
    if (!panel) {                                                                                                         # : IF the panel background should be invisible
      p <- p + ggplot2::theme(                                                                                            # : : MODIFY the theme to
        plot.title.position = "plot",                                                                                     # : :    ...position the title to the left edge
        plot.background  = ggplot2::element_rect(color = border, fill = "grey95", linewidth = 2),                         # : :    ...format the plot background
        panel.background = ggplot2::element_rect(color = "grey95", fill = "grey95", linewidth = 1),                       # : :    ...format the panel background to be invisible
        plot.title       = ggplot2::element_text(color = "black" , face = "bold"  , size = cex * 12),                     # : :    ...format the plot title
        axis.title       = ggplot2::element_text(color = "black" , face = "bold"  , size = cex * 11),                     # : :    ...format the axis titles
        plot.subtitle    = ggplot2::element_text(color = "grey25", face = "plain" , size = cex *  9 , family = "mono"),   # : :    ...format the plot subtitle
        plot.caption     = ggplot2::element_text(color = "grey40", face = "italic", size = cex * 10),                     # : :    ...format the plot caption
        panel.border     = ggplot2::element_rect(color =  NA     , fill =  NA),                                           # : :    ...suppress the panel border
        legend.title     = ptp::fork(hide, ggplot2::element_blank(), ggplot2::element_text(size = cex * 10)),             # : :    ...either suppress the legend title or not
        legend.text      = ggplot2::element_text(size = cex * 9),                                                         # : :    ...either suppress the legend title or not
        axis.text        = ggplot2::element_blank(),                                                                      # : :    ...suppress axis tick labels
        axis.ticks       = ggplot2::element_blank(),                                                                      # : :    ...suppress axis tick marks
        panel.grid       = ggplot2::element_blank(),                                                                      # : :    ...suppress panel grid lines
        legend.position  = pos                                                                                            # : :   ...locate the legend
      )                                                                                                                   # : : END MODIFY
    } else {                                                                                                              # : ELSE
      p <- p + ggplot2::theme(                                                                                            # : : MODIFY the theme to
        plot.title.position = "plot",                                                                                     # : :    ...position the title to the left edge
        plot.background  = ggplot2::element_rect(color = border , fill = "grey95", linewidth = 2),                        # : :    ...format the plot background
        panel.background = ggplot2::element_rect(color = "black" , fill = "white" , linewidth = 1),                       # : :    ...format the panel background
        panel.border     = ggplot2::element_rect(color = "black" , fill =  NA     , linewidth = 1),                       # : :    ...suppress the panel border
        plot.title       = ggplot2::element_text(color = "black" , face = "bold"  , size = cex * 12),                     # : :    ...format the plot title
        axis.title       = ggplot2::element_text(color = "black" , face = "bold"  , size = cex * 11),                     # : :    ...format the axis titles
        plot.subtitle    = ggplot2::element_text(color = "grey25", face = "plain" , size = cex *  9 , family = "mono"),   # : :    ...format the plot subtitle
        plot.caption     = ggplot2::element_text(color = "grey40", face = "italic", size = cex * 10),                     # : :    ...format the plot caption
        panel.grid.major = ggplot2::element_line(color = "grey80", linewidth = 0.1),                                      # : :    ...format the major panel grid lines
        panel.grid.minor = ggplot2::element_line(color = "grey90", linewidth = 0.1),                                      # : :    ...format the minor panel grid lines
        legend.title     = ptp::fork(hide, ggplot2::element_blank(), ggplot2::element_text(size = cex * 10)),             # : :   ...either suppress the legend title or not
        legend.text      = ggplot2::element_text(size = cex * 9),                                                         # : :    ...either suppress the legend title or not
        legend.position  = pos                                                                                            # : :   ...locate the legend
      )                                                                                                                   # : : END MODIFY
    }                                                                                                                     # : END IF
  }                                                                                                                       # END IF
  p
}

#' @encoding UTF-8
#' @family plot_utils
#' @title Add an Identity Line to a Plot
#' @description Adds an identity line to a plot and ensures that the identity line runs throught bottom-left and top-right corners of the plot panel.
#' @param p A `ggplot` plot object.
#' @param x,y All x and y values to be plotted.
#' @param x.lab,y.lab Character scalar x-axis and y-axis titles.
#' @param lw Positive numeric scalar linewidth.
#' @return `p` with the added identity line.
#' @export
add_identity <- function(p, x, y, x.lab, y.lab, lw = 0.2) {
  minVal <- ptp::min0(x, y)                                                                                              # joint x-/y-axis minimum observed value
  maxVal <- ptp::max0(x, y)                                                                                              # joint x-/y-axis maximum observed value
  pad    <- (maxVal - minVal) / 50                                                                                       # the magnitude of a 2% pad on the min and max values
  lims   <- base::c(minVal - pad, maxVal + pad)                                                                          # joint min and max value (including 2% pads)
  p <- p + ggplot2::scale_x_continuous(name = x.lab, limits = lims, expand = ggplot2::expansion())                       # make sure the x-axis runs from the joint min to the joint max value
  p <- p + ggplot2::scale_y_continuous(name = y.lab, limits = lims, expand = ggplot2::expansion())                       # make sure the y-axis runs from the joint min to the joint max value
  p + ggplot2::geom_abline(slope = 1, intercept = 0, color = "grey25", linewidth = lw)                                   # add the identity line
}
