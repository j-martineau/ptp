#' @encoding UTF-8
#' @family plots
#' @family xpl
#' @title Generate IRT Data for \eqn{ n }
#' @description Includes an annotated 1PL, 2PL, and 3PL ICC plot for a random item, a TIF, a CSEM curve, plots demonstrating the effects of differences in item parameters, non-annotated ICCs for all items, and IIFs for all items.
#' @param t Numeric vector of \eqn{ n_p } person \eqn{ \hat{ \theta } } values.
#' @param b Numeric vector of \eqn{ n_i } item \eqn{ \hat{ b } } values.
#' @param a Numeric vector of \eqn{ n_i } item \eqn{ \hat{ a } } values.
#' @param a Numeric vector of \eqn{ n_i } item \eqn{ \hat{ c } } values.
#' @inheritParams sim_1pl
#' @inheritParams plotting_args
#' @return `NULL` (called for side effect of building and saving plots).
#' @export
plot_xpl_param_effects <- function(test, abb, t, b, a, c, D = 1.702, quiet = F, dir = getwd(), sub.dir = "xpl_param_effects", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  effects <- function(.t, .b, .a = NULL, .c = NULL) {
    zeroA     <- ptp::N(.a) == 0        ;  zeroC <- ptp::N(.c) == 0                                                      ## whether there are 0 a and c values
    oneB      <- ptp::N(.b) == 1        ;  oneA  <- ptp::N(.a) == 1        ;  oneC  <- ptp::N(.c) == 1                   ## whether there are 1 a, b, and c values
    multB     <- ptp::N(.b) >= 2        ;  multA <- ptp::N(.a) >= 2        ;  multC <- ptp::N(.c) >= 2                   ## whether there are 2+ a, b, and c values
    B1        <- multB & zeroA & zeroC  ;  B2    <- multB & oneA  & zeroC  ;  B3    <- multB & oneA  & oneC              ## whether only b varies by 1, 2, and 3PL model
    A2        <- oneB  & multA & zeroC  ;  A3    <- oneB  & multA & oneC   ;  C3    <- oneB  & oneA  & multC             ## whether only a varies by 2 and 3PL model, and whether only c varies for 3 PL
    BA3       <- multB & multA & oneC   ;  BC3   <- multB & oneA  & multC  ;  AC3   <- oneB  & multA & multC             ## whether only b and a, b and c, or a and c vary for 3PL
    All2      <- multB & multA & zeroC  ;  All3  <- multB & multA & multC                                                ## whether all params vary for 2PL and 3PL
    defB      <- ptp::fork(oneB, b == 0, F)                                                                              ## whether b and a params are the default values
    defA      <- ptp::fork(oneA, a == 1, F)
    titleICCs <- ptp::fork(B1  , "Effect of b-Parameters on 1PL ICCs",                                                   ## ICC plot label depends on what params vary and what model
                 ptp::fork(B2  , "Effect of b-Parameters on 2PL ICCs",
                 ptp::fork(B3  , "Effect of b-Parameters on 3PL ICCs",
                 ptp::fork(A2  , "Effect of a-Parameters on 2PL ICCs",
                 ptp::fork(A3  , "Effect of a-Parameters on 3PL ICCs",
                 ptp::fork(C3  , "Effect of c-Parameters on 3PL ICCs",
                 ptp::fork(BA3 , "Effect of b- and a-Parameters on 3PL ICCs",
                 ptp::fork(BC3 , "Effect of b- and c-Parameters on 3PL ICCs",
                 ptp::fork(AC3 , "Effect of a- and c-Parameters on 3PL ICCs",
                 ptp::fork(All2, "Effect of b- and a-Parameters on 2PL ICCs",
                 ptp::fork(All3, "Effect of b-, a-, and c-Parameters on 3PL ICCs",
                 stop("Unrecognized combination of a, b, and c parameters."))))))))))))
    fileICCs  <- ptp::fork(B1  , "effect_of_b_on_1pl_iccs",                                                              ## ICC test name abbreviation
                 ptp::fork(B2  , "effect_of_b_on_2pl_iccs",
                 ptp::fork(B3  , "effect_of_b_on_3pl_iccs",
                 ptp::fork(A2  , "effect_of_a_on_2pl_iccs",
                 ptp::fork(A3  , "effect_of_a_on_3pl_iccs",
                 ptp::fork(C3  , "effect_of_c_on_3pl_iccs",
                 ptp::fork(BA3 , "effect_of_ba_on_3pl iccs",
                 ptp::fork(BC3 , "effect_of_bc_on_3pl iccs",
                 ptp::fork(AC3 , "effect_of_ac_on_3pl iccs",
                 ptp::fork(All2, "effect_of_ba_on_2pl iccs",
                 ptp::fork(All3, "effect_of_bac_on_3pl iccs",
                 stop("Unrecognized combination of a, b, and c parameters."))))))))))))
    withT     <- ptp::fork(B2 & defA       , "",                                                                         ## suffix if there is are non-default, single params
                 ptp::fork(A2 & defB       , "",
                 ptp::fork(C3 & defA & defB, "",
                 ptp::fork(B2 | BC3        , " (with constant a)",
                 ptp::fork(A2 | AC3        , " (with constant b)",
                 ptp::fork(BA3             , " (with constant c)",
                 ptp::fork(B3              , " (with constant a and c)",
                 ptp::fork(A3              , " (with constant b and c)",
                 ptp::fork(C3              , " (with constant a and b)", "")))))))))
    withF     <- ptp::fork(B2 & defA       , "",                                                                         ## suffix if there is are non-default, single params
                 ptp::fork(A2 & defB       , "",
                 ptp::fork(C3 & defA & defB, "",
                 ptp::fork(B2 | BC3        , "_constant_a" ,
                 ptp::fork(A2 | AC3        , "_constant_b" ,
                 ptp::fork(BA3             , "_constant_c" ,
                 ptp::fork(B3              , "_constant_ac",
                 ptp::fork(A3              , "_constant_bc",
                 ptp::fork(C3              , "_constant_ab", "")))))))))
    titleICCs <- ptp::p0(titleICCs, withT)
    fileICCs  <- ptp::p0(fileICCs , withF)
    titleIIFs <- base::gsub("ICC", "IIF", titleICCs, fixed = T)
    fileIIFs  <- base::gsub("icc", "iif", fileICCs , fixed = T)                                                          ## replace ICC with IIF for IIF plot titles
    if (!quiet) {ptp::say(update)}                                                                                       ## update if specified
    ptp::plot_xpl_iccs(test, abb, .t, .b, a = .a, c = .c, D = D, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi, .title = titleICCs, .file = fileICCs)
    ptp::plot_xpl_iifs(test, abb, .t, .b, a = .a, c = .c, D = D, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi, .title = titleIIFs, .file = fileIIFs)
  }

  if (!quiet) {ptp::say("DEMONSTRATIONS OF ITEM PARAMETER EFFECTS")}
  D <- ptp:::D_value(D)
  i <- base::sample(1:ptp::N(b), 1)                                                                                      # sample one item for parameter effect plots

  effects(t, b)                                                                                                          # 1PL effect of differences in just b
  effects(t, 0   , .a = a,  )                                                                                            # 2PL effect of differences in just a (with default b)
  effects(t, b   , .a = a[i])                                                                                            #                           ...just b (with non-default a)
  effects(t, b[i], .a = a   )                                                                                            #                           ...just a (with non-default b)
  effects(t, b   , .a = a   )                                                                                            #                           ...a and b
  effects(t, 0   , .a = 1   , .c = c   )                                                                                 # 3PL effect of differences in just c (with default b and a)
  effects(t, b   , .a = a[i], .c = c[i])                                                                                 #                           ...just b (with non-default a and c)
  effects(t, b[i], .a = a   , .c = c[i])                                                                                 #                           ...just a (with non-default b and c)
  effects(t, b[i], .a = a[i], .c = c   )                                                                                 #                           ...just c (with non-default b and a)
  effects(t, b   , .a = a   , .c = c[i])                                                                                 #                           ...b and a (with non-default c)
  effects(t, b   , .a = a[i], .c = c   )                                                                                 #                           ...b and c (with non-default a)
  effects(t, b[i], .a = a   , .c = c   )                                                                                 #                           ...a and c (with non-default b)
  effects(t, b   , .a = a   , .c = c   )                                                                                 #                           ...a, b, and c
}
