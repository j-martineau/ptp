#' @encoding UTF-8
#' @family plot_subtitles
#' @family pm
#' @title Create a Subtitle for a Partial Credit Model (PCM) Item-Specific Plot
#' @description Creates a subtitle describing item parameters for use in plotting. Formatted to appear correct with monospaced font.
#' @param b Numeric vector of item category thresholds.
#' @param D Numeric scaling constant.
#' @param sub Optional additional line of text for the subtitle.
#' @param d Number of decimal places to retain for item category \eqn{ b }-parameter thresholds.
#' @return Character scalar.
#' @export
pcm_item_subtitle <- function(b, D = 1.702, sub = NULL, d = 3) {
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  nb <- ptp::N(b)                                                                                                        # number of item category [b]-param thresholds
  tb <- ptp::p0("%0.", d, "f")                                                                                           # sprintf template for [b] parameters
  tD <- ptp::p0("D = %0.", d, "f")                                                                                       # sprintf template for [D] scaling constant
  b  <- ptp::spf(tb, b)                                                                                                  # format each [b]-parameter value
  b  <- ptp::fork(nb > 7, base::c(b[1:4], "...", b[(nb - 2):nb]), b)                                                     # IF there are more then 7, substitute first four, then ellipsis, then last four ELSE keep them all
  b  <- ptp::p0("b = {", ptp::p0(b, collapse = ", "), "}")                                                               # final formatting of [b] parameters
  D  <- ptp::spf(tD, D)                                                                                                  # formatted [D] scaling constant
  ptp::p0(base::c(sub, b, D), collapse = "\n")                                                                           # separate formatted subtitle elements with newlines
}

#' @encoding UTF-8
#' @family plot_subtitles
#' @family pcm
#' @title Create a Subtitle for a Partial Credit Model (PCM) Testwide Plot
#' @description Creates a subtitle describing item parameters for use in plotting. Formatted to appear correct with monospaced font.
#' @param b List of numeric vectors of item category thresholds.
#' @param D Numeric scaling constant.
#' @param sub Optional additional line of text for the subtitle.
#' @param d Number of decimal places to retain for item category \eqn{ b }-parameter thresholds.
#' @return Character scalar.
#' @export
pcm_test_subtitle <- function(b,  D = 1.702, sub = NULL, d = 3) {
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  b  <- ptp::p0("b = {b(1), ..., b(", ptp::N(b), ")}")                                                                   # formatted b values
  tD <- ptp::p0("D = %0.", d, "f")                                                                                       # sprintf template for [D] scaling constant
  D  <- ptp::spf(tD, D)                                                                                                  # formatted [D] scaling constant
  ptp::p0(base::c(sub, b, D), collapse = "\n")                                                                           # separate formatted subtitle elements with newlines
}

#' @encoding UTF-8
#' @family plot_subtitles
#' @family gpcm
#' @title Create a Subtitle for a Generalized Partial Credit Model (GPCM) Item-Specific Plot
#' @description Creates a subtitle describing item parameters for use in plotting. Formatted to appear correct with monospaced font.
#' @param b Numeric vector of item score thresholds.
#' @param a Numeric scalar item discrimination.
#' @param D Numeric scaling constant.
#' @param sub Optional additional line of text for the subtitle.
#' @param d Number of decimal places to retain for item score \eqn{ b }-parameter thresholds.
#' @return Character scalar.
#' @export
gpcm_item_subtitle <- function(b, a, D = 1.702, sub = NULL, d = 3) {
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
  ptp::p0(base::c(sub, b, a, D), collapse = "\n")                                                                        # separate formatted subtitle elements with newlines
}

#' @encoding UTF-8
#' @family plot_subtitles
#' @family gpcm
#' @title Create a Subtitle for a Generalized Partial Credit Model (GPCM) Testwide Plot
#' @description Creates a subtitle describing item parameters for use in plotting. Formatted to appear correct with monospaced font.
#' @param b List of numeric vectors of item score thresholds.
#' @param a Numeric vector item discrimination.
#' @param D Numeric scaling constant.
#' @param sub Optional additional line of text for the subtitle.
#' @param d Number of decimal places to retain for item score \eqn{ b }-parameter thresholds.
#' @return Character scalar.
#' @export
gpcm_test_subtitle <- function(b, a, D = 1.702, sub = NULL, d = 3) {
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  na <- ptp::N(a)                                                                                                        # number of items
  b  <- ptp::p0("b = {b(1), ..., b(", na, ")}")                                                                          # formatted b values
  tD <- ptp::p0("D = %0.", d, "f")                                                                                       # sprintf template for [D] scaling constant
  ta <- ptp::p0("%0.", d, "f")                                                                                           # sprintf template for [a] parameter
  a  <- ptp::fork(na > 7, base::c(ptp::spf(ta, a[1:4]), "...", ptp::spf(ta, a[(na - 2):na])), ptp::spf(ta, a))           # IF there are more then 7, substitute first four, then ellipsis, then last four
  a  <- ptp::p0("a = {", ptp::p0(a, collapse = ", "), "}")                                                               # final formatting of [b] parameters
  D  <- ptp::spf(tD, D)                                                                                                  # formatted [D] scaling constant
  ptp::p0(base::c(sub, b, a, D), collapse = "\n")                                                                        # separate formatted subtitle elements with newlines
}

#' @encoding UTF-8
#' @family plot_subtitles
#' @family ctt_mc
#' @title Create Item-Level Plot Subtitles for CTT Analysis of a Simulated Multiple Choice Test
#' @description Creates a subtitle describing simulation settings for use in plotting. Formatted to appear correctly with monospaced font.
#' @param x A list resulting from a call to a \code{\link{sim_ctt_mc}} function or a call to \code{\link{ctt_mc_problems}}.
#' @param i Integer scalar item number for which to create the plot subtitle.
#' @return Character scalar.
#' @export
ctt_mc_subtitles <- function(x, i) {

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
#' @family plot_subtitles
#' @family sim_irt
#' @title Create Plot Subtitles Based on Simulation Settings
#' @description Creates a subtitle describing simulation settings for use in plotting. Formatted to appear correctly with monospaced font.
#' @param scale A list resulting from a call to \code{\link{sim_scale}} or \code{\link{sim_twin_scale}}.
#' @return Character scalar.
#' @export
simulation_subtitles <- function(scale) {
  if (scale$settings$model == "CTT") {
    y <- tibble::tribble(
      ~col, ~lab              , ~val                                                                              ,
      1   , "underlying scale", " = x"                                                                            ,
      1   , "generating model", " = 1PL"                                                                          ,
      1   , "estimated model" , " = CTT"                                                                          ,
      2   , "(np, ni)"        , ptp::spfs(" = (%, %)"   , scale$settings$np, scale$settings$ni                   ),
      2   , "(mt, st, gt)"    , ptp::spfs(" = (%, %, %)", scale$settings$mt, scale$settings$st, scale$settings$gt),
      2   , "(mb, sb, gb)"    , ptp::spfs(" = (%, %, %)", scale$settings$mb, scale$settings$sb, scale$settings$gb)
    )
  } else if (scale$settings$model == "1PL") {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                                              ,
      1   , "underlying scale"  , " = theta-hat"                                                                    ,
      1   , "generating model"  , " = 1PL"                                                                          ,
      1   , "estimated model"   , " = 1PL"                                                                          ,
      2   , "(np, ni)"          , ptp::spfs(" = (%, %)"   , scale$settings$np, scale$settings$ni                   ),
      2   , "(mt, st, gt)"      , ptp::spfs(" = (%, %, %)", scale$settings$mt, scale$settings$st, scale$settings$gt),
      2   , "(mb, sb, gb)"      , ptp::spfs(" = (%, %, %)", scale$settings$mb, scale$settings$sb, scale$settings$gb)
    )
  } else if (scale$settings$model == "2PL") {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                                               ,
      1   , "underlying scale"  , " = theta-hat"                                                                     ,
      1   , "generating model"  , " = 2PL"                                                                           ,
      1   , "estimated model"   , " = 2PL"                                                                           ,
      1   , ""                  , ""                                                                                 ,
      2   , "(np, ni)"          , ptp::spfs(" = (%, %)"   , scale$settings$np, scale$settings$ni                    ),
      2   , "(mt, st, gt)"      , ptp::spfs(" = (%, %, %)", scale$settings$mt, scale$settings$st, scale$settings$gt ),
      2   , "(mb, sb, gb)"      , ptp::spfs(" = (%, %, %)", scale$settings$mb, scale$settings$sb, scale$settings$gb ),
      2   , "(ma, sa, rab)"     , ptp::spfs(" = (%, %, %)", scale$settings$ma, scale$settings$sa, scale$settings$rab)
    )
  } else {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                                               ,
      1   , "underlying scale"  , " = E(theta-hat|x)"                                                                ,
      1   , "generating model"  , " = 2PL"                                                                           ,
      1   , "estimated model"   , " = 2PL"                                                                           ,
      1   , ""                  , ""                                                                                 ,
      2   , "(np, ni)"          , ptp::spfs(" = (%, %)"   , scale$settings$np, scale$settings$ni                    ),
      2   , "(mt, st, gt)"      , ptp::spfs(" = (%, %, %)", scale$settings$mt, scale$settings$st, scale$settings$gt ),
      2   , "(mb, sb, gb)"      , ptp::spfs(" = (%, %, %)", scale$settings$mb, scale$settings$sb, scale$settings$gb ),
      2   , "(ma, sa, rab)"     , ptp::spfs(" = (%, %, %)", scale$settings$ma, scale$settings$sa, scale$settings$rab)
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
#' @family plot_subtitles
#' @family scaling
#' @title Create Plot Subtitles Based on Simulation Settings and Scaling Parameters
#' @description Creates a subtitle describing minimal simulation settings and all scaling parameters for use in plotting. Formatted to appear correctly with monospaced font.
#' @param scale A list resulting from a call to \code{\link{sim_scale}} or \code{\link{sim_twin_scale}}.
#' @return Character scalar.
#' @export
scaling_subtitles <- function(scale) {
  tau <- ptp::fork(scale$settings$model == "CTT", " = x", ptp::fork(scale$settings$model == "ETX", " = E(theta-hat|x)", " = theta-hat"))

  if (scale$params$method == "loss-hoss") {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                              ,
      1   , "underlying scale"  , tau                                                               ,
      1   , "generating model"  , ptp::p0(  " = "      , scale$settings$gen                        ),
      1   , "estimated model"   , ptp::p0(  " = "      , scale$settings$model                      ),
      1   , "scaling method"    , ptp::p0(  " = "      , "loss-hoss"                               ),
      2   , "(tau.min, tau.max)", ptp::spfs(" = (%, %)", scale$params$tau.min, scale$params$tau.max),
      2   , "(p.loss, p.hoss)"  , ptp::spfs(" = (%, %)", scale$params$p.loss , scale$params$p.hoss ),
      2   , "(loss, hoss)"      , ptp::spfs(" = (%, %)", scale$params$loss   , scale$params$hoss   ),
      2   , "(np, ni)"          , ptp::spfs(" = (%, %)", scale$settings$np   , scale$settings$ni   )
    )
  } else if (scale$params$method == "piecewise") {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                                                    ,
      1   , "underlying scale"  , tau                                                                                     ,
      1   , "generating model"  , ptp::p0(  " = "      , scale$settings$gen                                              ),
      1   , "estimated model"   , ptp::p0(  " = "      , scale$settings$model                                            ),
      1   , "scaling method"    , ptp::p0(  " = "      , "piecewise"                                                     ),
      1   , "(np, ni)"          , ptp::spfs(" = (%, %)", scale$settings$np, scale$settings$ni                            ),
      2   , "(tau.min, tau.max)", ptp::spfs(" = (%, %)", scale$params$tau.min, scale$params$tau.max                      ),
      2   , "(p.loss, p.hoss)"  , ptp::spfs(" = (%, %)", scale$params$p.loss , scale$params$p.hoss                       ),
      2   , "(loss, hoss)"      , ptp::spfs(" = (%, %)", scale$params$loss   , scale$params$hoss                         ),
      2   , "(tau0)"            , ptp::p0(  " = ("     , ptp::p0(ptp::spfv("%", scale$params$tau0), collapse = ", "), ")"),
      2   , "(s0)"              , ptp::p0(  " = ("     , ptp::p0(ptp::spfv("%", scale$params$s0  ), collapse = ", "), ")")
    )
  } else if (scale$params$method == "point-point") {
    y <- tibble::tribble(
      ~col, ~lab                , ~val                                                              ,
      1   , "underlying scale"  , tau                                                               ,
      1   , "generating model"  , ptp::p0(  " = "      , scale$settings$gen                        ),
      1   , "estimated model"   , ptp::p0(  " = "      , scale$settings$model                      ),
      1   , "scaling method"    , ptp::p0(  " = "      , "point-point"                             ),
      1   , ""                  , ptp::p0(  ""         , ""                                        ),
      2   , "(tau.min, tau.max)", ptp::spfs(" = (%, %)", scale$params$tau.min, scale$params$tau.max),
      2   , "(p.loss, p.hoss)"  , ptp::spfs(" = (%, %)", scale$params$p.loss , scale$params$p.hoss ),
      2   , "(tau1, s1)"        , ptp::spfs(" = (%, %)", scale$params$tau1   , scale$params$s1     ),
      2   , "(tau2, s2)"        , ptp::spfs(" = (%, %)", scale$params$tau2   , scale$params$s2     ),
      2   , "(np, ni)"          , ptp::spfs(" = (%, %)", scale$settings$np, scale$settings$ni      )
    )
  } else if (scale$params$method == "point-mean") {
    y <- tibble::tribble(
      ~col, ~lab              , ~val                                                            ,
      1   , "underlying scale", tau                                                             ,
      1   , "generating model", ptp::p0(  " = "      , scale$settings$gen                      ),
      1   , "estimated model" , ptp::p0(  " = "      , scale$settings$model                    ),
      1   , "scaling method"  , ptp::p0(  " = "      , "point-mean"                            ),
      2   , "(p.loss, p.hoss)", ptp::spfs(" = (%, %)", scale$params$p.loss, scale$params$p.hoss),
      2   , "(tau0, s0)"      , ptp::spfs(" = (%, %)", scale$params$tau0  , scale$params$s0    ),
      2   , "(np, ni)"        , ptp::spfs(" = (%, %)", scale$settings$np  , scale$settings$ni  ),
      2   , "(s.mn)"          , ptp::spfs(" = (%)"   , scale$params$s.mn                       ),
    )
  } else if (scale$params$method == "point-sd") {
    y <- tibble::tribble(
      ~col, ~lab              , ~val                                                            ,
      1   , "underlying scale", tau                                                             ,
      1   , "generating model", ptp::p0(  " = "      , scale$settings$gen                      ),
      1   , "estimated model" , ptp::p0(  " = "      , scale$settings$model                    ),
      1   , "scaling method"  , ptp::p0(  " = "      , "point-sd"                              ),
      2   , "(p.loss, p.hoss)", ptp::spfs(" = (%, %)", scale$params$p.loss, scale$params$p.hoss),
      2   , "(tau0, s0)"      , ptp::spfs(" = (%, %)", scale$params$tau0  , scale$params$s0    ),
      2   , "(np, ni)"        , ptp::spfs(" = (%, %)", scale$settings$np  , scale$settings$ni  ),
      2   , "(s.sd)"          , ptp::spfs(" = (%)"   , scale$params$s.sd                       ),
    )
  } else if (scale$params$method == "mean-sd") {
    y <- tibble::tribble(
      ~col, ~lab              , ~val                                                          ,
      1   , "underlying scale", tau                                                           ,
      1   , "generating model", ptp::p0(  " = "   , scale$settings$gen                       ),
      1   , "estimated model" , ptp::p0(  " = "   , scale$settings$model                     ),
      1   , "scaling method"  , ptp::p0(  " = "   , "mean-sd"                                ),
      1   , ""                , ptp::p0(  ""      , ""                                       ),
      2   , "(n.sd.loss)"     , ptp::spfs(" = (%)", scale$params$n.sd.loss                   ),
      2   , "(n.sd.hoss)"     , ptp::spfs(" = (%)", scale$params$n.sd.hoss                   ),
      2   , "(np, ni)"        , ptp::spfs(" = (%, %)", scale$settings$np  , scale$settings$ni),
      2   , "(s.mn)"          , ptp::spfs(" = (%)", scale$params$s.mn                        ),
      2   , "(s.sd)"          , ptp::spfs(" = (%)", scale$params$s.sd                        )
    )
  } else if (scale$params$method == "arcsin") {
    y <- tibble::tribble(
      ~col, ~lab              , ~val                                                        ,
      1   , "underlying scale", tau                                                         ,
      1   , "generating model", ptp::p0(  " = "      , scale$settings$gen                  ),
      1   , "estimated model" , ptp::p0(  " = "      , scale$settings$model                ),
      1   , "scaling method"  , ptp::p0(  " = "      , "arcsin"                            ),
      2   , "(np, ni)"        , ptp::spfs(" = (%, %)", scale$settings$np, scale$settings$ni),
      2   , "(x0, s0)"        , ptp::spfs(" = (%, %)", scale$params$x0  , scale$params$s0  ),
      2   , "(s.sem)"         , ptp::spfs(" = (%)"   , scale$params$s.sem                  ),
      2   , "(K)"             , ptp::spfs(" = (%)"   , scale$params$K                      ),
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
#' @family plot_subtitles
#' @family xpl
#' @title Build a Subtitle for a 1PL, 2PL, or 3PL Multi-Item, Item-Level Plot
#' @param b Numeric vector of \eqn{ b }-parameters.
#' @param a Optional numeric vector of \eqn{ a }-parameters.
#' @param c Optional numeric vector of \eqn{ c }-parameters.
#' @param D Numeric scaling constant (default ensures close similarity to normal rather than logistic IRT).
#' @param d Integer scalar number of decimal points to retain.
#' @param sub Optional character scalar additional line of the subtitle.
#' @return Character scalar.
xpl_item_subtitle <- function(b, a = NULL, c = NULL, D = 1.702, sub = NULL, d = 3) {
  mod <- ptp:::infer_mod(a = a, c = c)                                                                                   # infer the model
  sgn <- b < 0                                                                                                           # whether to include the sign in formats
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  tb <- ptp::p0("b = ", ptp::fork(sgn, "+", ""), "%0.", d, "f")                                                          # sprintf template
  ta <- ptp::p0("a = ", ptp::fork(sgn, " ", ""), "%0.", d, "f")                                                          # sprintf template
  tc <- ptp::p0("c = ", ptp::fork(sgn, " ", ""), "%0.", d, "f")                                                          # sprintf template
  tD <- ptp::p0("D = ", ptp::fork(sgn, " ", ""), "%0.", d, "f")                                                          # sprintf template
  if      (mod == "1PL") {y <- base::c(ptp::spf(tb, b), ptp::spf(tD, D), " "            , " "            )}              # IF there is no a-parameter, format only b-parameter
  else if (mod == "2PL") {y <- base::c(ptp::spf(tb, b), ptp::spf(ta, a), ptp::spf(tD, D), " "            )}              # ELSE IF there is no c-parameter, format only a- and b-parameters
  else                   {y <- base::c(ptp::spf(tb, b), ptp::spf(ta, a), ptp::spf(tc, c), ptp::spf(tD, D))}              # ELSE format all three
  ptp::p0(base::c(sub, y), collapse = "\n")                                                                              # separate formatted parameters with newlines
}

#' @encoding UTF-8
#' @family plot_subtitles
#' @family xpl
#' @title Build a Subtitle for a 1PL, 2PL, or 3PL Item-Level Plot
#' @param b Numeric scalar \eqn{ b }-parameter.
#' @param a Optional numeric scalar \eqn{ a }-parameter.
#' @param c Optional numeric scalar \eqn{ c }-parameter.
#' @param D Numeric scaling constant (default ensures close similarity to normal rather than logistic IRT).
#' @param d Integer scalar number of decimal points to retain.
#' @param sub Optional character scalar additional line of the subtitle.
#' @return Character scalar.
xpl_items_subtitle <- function(b, a = NULL, c = NULL, D = 1.702, sub = NULL, d = 2) {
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
  if      (mod == "1PL") {ptp::p0(base::c(sub, b, D, a, c), collapse = "\n")}                                                      # collapse the subtitle into a character scalar
  else if (mod == "2PL") {ptp::p0(base::c(sub, b, a, D, c), collapse = "\n")}
  else                   {ptp::p0(base::c(sub, b, a, c, D), collapse = "\n")}
}

#' @encoding UTF-8
#' @family plot_subtitles
#' @family xpl
#' @title Build a Subtitle for a 1PL, 2PL, or 3PL Test-Level Plot
#' @param b Numeric vector of \eqn{ b }-parameters.
#' @param a Optional numeric vector of \eqn{ a }-parameters.
#' @param c Optional numeric vector of \eqn{ c }-parameters.
#' @param D Numeric scaling constant (default ensures close similarity to normal rather than logistic IRT).
#' @param d Integer scalar number of decimal points to retain.
#' @param sub Optional character scalar additional line of the subtitle.
#' @return Character scalar.
xpl_test_subtitle <- function(b, a = NULL, c = NULL, D = 1.702, sub = NULL, d = 2) {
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
  ptp::fork(mod == "1PL", ptp::p0(base::c(sub, b, D, a, c), collapse = "\n"),                                            # collect all labels and newline separate them
            ptp::fork(mod == "2PL", ptp::p0(base::c(sub, b, a, D, c), collapse = "\n"),
                      ptp::p0(base::c(sub, b, a, c, D), collapse = "\n")))
}

#' @encoding UTF-8
#' @family subtitles
#' @family plots
#' @family xpl
#' @title Build 1PL, 2PL, and 3PL Item Labels Using Variable Item Parameter Values
#' @param b Numeric vector of \eqn{ b }-parameters.
#' @param a Optional numeric vector of \eqn{ a }-parameters.
#' @param c Optional numeric vector of \eqn{ c }-parameters.
#' @param d Integer scalar number of decimal points of precision.
#' @param extra Optional character scalar extra level to include.
#' @return Character vector of `length(b) + length(extra)` values.
xpl_item_labels <- function(b, a = NULL, c = NULL, d = 2, extra = NULL) {
  ni  <- ptp:::ni_xpl(b, a = a, c = c)                                                                                   # number of items
  nb  <- ptp::N(b)  ;  na  <- ptp::N(a)  ;  nc  <- ptp::N(c)                                                             # numbers of item parameters
  t   <- ptp::p0(base::c("b", "a", "c"), " = %0.", d, "f")                                                               # sprintf template
  y   <- ptp::fork(nb > 1, ptp::spf(t[1], b), base::rep("", ni))                                                         # if there is more than one b-param, format them, otherwise initialize return value as a vector of blank strings
  if (na > 1) {y <- ptp::p0(y, ptp::fork(y[1] != "", ", ", ""), ptp::spf(t[2], a))}                                      # if there is more than one a-param, format and append them, otherwise append blank strings
  if (nc > 1) {y <- ptp::p0(y, ptp::fork(y[1] != "", ", ", ""), ptp::spf(t[3], c))}                                      # if there is more than one c-param, format and append them, otherwise append blank strings
  y   <- base::c(y, ptp::fork(base::is.null(extra), NULL, extra))                                                        # add an extra label if supplied
  base::factor(y, levels = y, ordered = T)                                                                               # as factor to ensure ordering matches given item parameters
}
