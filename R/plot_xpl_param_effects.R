#' @encoding UTF-8
#' @family xpl
#' @title Generate IRT Data for 1PL, 2PL, and 3PL to Demonstrate Effects of IRT Model Parameters
#' @description Includes an annotated 1PL, 2PL, and 3PL ICC plot for a random item, a TIF, a CSEM curve, plots demonstrating the effects of differences in item parameters, non-annotated ICCs for all items, and IIFs for all items.
#' @param max.t Numeric scalar maximum value of \eqn{ \theta } to plot (generates evenly spaced \eqn{ \theta }s in the interval `[-max.t, max.t]`.)
#' @param b Numeric vector of \eqn{ n_i } item \eqn{ \hat{ b } } values.
#' @param a Numeric vector of \eqn{ n_i } item \eqn{ \hat{ a } } values.
#' @param a Numeric vector of \eqn{ n_i } item \eqn{ \hat{ c } } values.
#' @inheritParams plotting_args
#' @return `NULL` (called for side effect of building and saving plots).
#' @export
plot_xpl_param_effects <- function(max.t, b, a, c, D = 1.702, quiet = F, dir = getwd(), sub.dir = "XPL_Param_Effects", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {

  effects <- function(B, A = NULL, C = NULL) {                                                                           #INTERNAL plotting function
    zeroA <- ptp::N(A) == 0              ;  zeroC <- ptp::N(C) == 0                                                      ## : whether there are 0 a and c values
    oneB  <- ptp::N(B) == 1              ;  oneA  <- ptp::N(A) == 1         ;  oneC  <- ptp::N(C) == 1                   ## : whether there are 1 a, b, and c values
    multB <- ptp::N(B) >= 2              ;  multA <- ptp::N(A) >= 2         ;  multC <- ptp::N(C) >= 2                   ## : whether there are 2+ a, b, and c values
    B1    <- multB & zeroA & zeroC       ;  B2    <- multB & oneA  & zeroC  ;  B3    <- multB & oneA  & oneC             ## : whether only b varies by 1, 2, and 3PL model
    A2    <- oneB  & multA & zeroC       ;  A3    <- oneB  & multA & oneC   ;  C3    <- oneB  & oneA  & multC            ## : whether only a varies by 2 and 3PL model, and whether only c varies for 3 PL
    BA3   <- multB & multA & oneC        ;  BC3   <- multB & oneA  & multC  ;  AC3   <- oneB  & multA & multC            ## : whether only b and a, b and c, or a and c vary for 3PL
    All2  <- multB & multA & zeroC       ;  All3  <- multB & multA & multC                                               ## : whether all params vary for 2PL and 3PL
    defB  <- ptp::fork(oneB, b == 0, F)  ;  defA  <- ptp::fork(oneA, a == 1, F)                                          ## : whether b and a params are the default values
    mod   <- ptp::fork(base::is.null(A), "1PL", ptp::fork(base::is.null(C), "2PL", "3PL"))                               ## : infer the XPL model
    tICCs <- ptp::fork(B1, "Effect of b-parameters on 1PL ICCs",                                                         ## : ICC plot label depends on what params vary and what model
               ptp::fork(B2, "Effect of b-parameters on 2PL ICCs",
                 ptp::fork(B3, "Effect of b-parameters on 3PL ICCs",
                   ptp::fork(A2, "Effect of a-parameters on 2PL ICCs",
                     ptp::fork(A3, "Effect of a-parameters on 3PL ICCs",
                       ptp::fork(C3, "Effect of c-parameters on 3PL ICCs",
                         ptp::fork(BA3 , "Effect of b- and a-parameters on 3PL ICCs",
                           ptp::fork(BC3 , "Effect of b- and c-parameters on 3PL ICCs",
                             ptp::fork(AC3 , "Effect of a- and c-parameters on 3PL ICCs",
                               ptp::fork(All2, "Effect of b- and a-parameters on 2PL ICCs",
                                 ptp::fork(All3, "Effect of b-, a-, and c-parameters on 3PL ICCs",
                                   stop("Unrecognized combination of a, b, and c parameters."))))))))))))
    fICCs <- ptp::fork(B1, "Effect of b on 1PL ICCs",                                                                    ## : ICC test name abbreviation
               ptp::fork(B2, "Effect of b on 2PL ICCs",
                 ptp::fork(B3, "Effect of b on 3PL ICCs",
                   ptp::fork(A2 , "Effect of a on 2PL ICCs",
                     ptp::fork(A3 , "Effect of a on 3PL ICCs",
                       ptp::fork(C3, "Effect of c on 3PL ICCs",
                         ptp::fork(BA3, "Effect of b and a on 3PL ICCs",
                           ptp::fork(BC3, "Effect of b and c on 3PL ICCs",
                             ptp::fork(AC3, "Effect of a and c on 3PL ICCs",
                               ptp::fork(All2, "Effect of b and a on 2PL ICCs",
                                 ptp::fork(All3, "Effect of b and a and c on 3PL iccs",
                                   stop("Unrecognized combination of a, b, and c parameters."))))))))))))
    withT <- ptp::fork(B2 & defA, "",                                                                                    ## : suffix if there is are non-default, single params
               ptp::fork(A2 & defB, "",
                 ptp::fork(C3 & defA & defB, "",
                   ptp::fork(B2 | BC3, " (with constant a)",
                     ptp::fork(A2 | AC3, " (with constant b)",
                       ptp::fork(BA3, " (with constant c)",
                         ptp::fork(B3, " (with constant a and c)",
                           ptp::fork(A3, " (with constant b and c)",
                             ptp::fork(C3, " (with constant a and b)", "")))))))))
    withF <- ptp::fork(B2 & defA, "",                                                                                    ## : suffix if there is are non-default, single params
               ptp::fork(A2 & defB, "",
                 ptp::fork(C3 & defA & defB, "",
                   ptp::fork(B2 | BC3, " (constant a)" ,
                     ptp::fork(A2 | AC3, " (constant b)" ,
                       ptp::fork(BA3, " (constant c)" ,
                         ptp::fork(B3, " (constant a and c)",
                           ptp::fork(A3, " (constant b and c)",
                             ptp::fork(C3, " (constant a and b)", "")))))))))
    ni    <- ptp::N(b)
    test  <- ptp::p0("MC Test with ", ni, " Items (simulated via ", mod, ")")                                            ## : build test name
    abb   <- ptp::p0("MC test with ", ni, " items (sim via "      , mod, ")")                                            ## : build plot file name prefix
    tICCs <- ptp::p0(tICCs, withT)                                                                                       ## : title for ICC plots
    fICCs <- ptp::p0(fICCs, withF)                                                                                       ## : file name prefix for ICC plots
    tIIFs <- base::gsub("ICC", "IIF", tICCs, fixed = T)                                                                  ## : replace ICC with IIF for IIF plot titles
    fIIFs <- base::gsub("ICC", "IIF", fICCs , fixed = T)                                                                 ## : replace ICC with IIF for IIF plot file anmes
    if (!quiet) {ptp::say()}                                                                                             ## : update if specified
    ptp::plot_xpl_iccs(test, abb, max.t, B, a = A, c = C, D = D, quiet = quiet, dir = dir, sub.dir = sub.dir, cex = cex, ## : build and process an ICC plot
                       border = border, h = h, w = w, dev = dev, dpi = dpi, .title = tICCs, .file = fICCs              ) ## :   ...
    ptp::plot_xpl_iifs(test, abb, max.t, B, a = A, c = C, D = D, quiet = quiet, dir = dir, sub.dir = sub.dir, cex = cex, ## : build and process an IIF plot
                       border = border, h = h, w = w, dev = dev, dpi = dpi, .title = tIIFs, .file = fIIFs              ) ## :   ...
  }                                                                                                                      ## END SUBFUNCTION

  if (!quiet) {ptp::say("DEMONSTRATIONS OF ITEM PARAMETER EFFECTS")}                                                     # user update
  D <- ptp:::D_value(D)                                                                                                  # validate arg
  i <- base::sample(1:ptp::N(b), 1)                                                                                      # sample one item for parameter effect plots
  effects(b)                                                                                                             # 1PL effect of differences in just b
  effects(0   , A = a,  )                                                                                                # 2PL effect of differences in just a (with zero b)
  effects(b   , A = a[i])                                                                                                #                           ...just b (with constant a not equal to 1)
  effects(b[i], A = a   )                                                                                                #                           ...just a (with constant b not equal to 0)
  effects(b   , A = a   )                                                                                                #                           ...a and b
  effects(0   , A = 1   , C = c   )                                                                                      # 3PL effect of differences in just c (with zero b and a equal to one)
  effects(b   , A = a[i], C = c[i])                                                                                      #                           ...just b (with constant a not equal to 1 and constant c not equal to 0)
  effects(b[i], A = a   , C = c[i])                                                                                      #                           ...just a (with constant b not equal to 0 and constant c not equal to 0)
  effects(b[i], A = a[i], C = c   )                                                                                      #                           ...just c (with constant b not equal to 0 and constant a not equal to 1)
  effects(b   , A = a   , C = c[i])                                                                                      #                           ...b and a (with constant c not equal to 0)
  effects(b   , A = a[i], C = c   )                                                                                      #                           ...b and c (with constant a not equal to 1)
  effects(b[i], A = a   , C = c   )                                                                                      #                           ...a and c (with constant b not equal to 0)
  effects(b   , A = a   , C = c   )                                                                                      #                           ...a, b, and c
}
