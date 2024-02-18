#' @encoding UTF-8
#' @family plots
#' @family xpl
#' @title Generate IRT Data for \eqn{ n }
#' @description Includes an annotated 1PL, 2PL, and 3PL ICC plot for a random item, a TIF, a CSEM curve, plots demonstrating the effects of differences in item parameters, non-annotated ICCs for all items, and IIFs for all items.
#' @param t Optional vector of \eqn{ \theta } values.
#' @param b Optional vector of \eqn{ b } values.
#' @param a Optional vector of \eqn{ a } values.
#' @param c Optional vector of \eqn{ c } values.
#' @param np Integer scalar number of evenly-spaced \eqn{ \theta } values to generate to show the effect of differences in item parameters on ICC and IIF plots.
#' @param ni Integer scalar number of evenly-spaced item-parameter values to generate to show the effect of differences in item parameters on ICC and IIF plots.
#' @param max.t Optional numeric scalar maximum \eqn{ \theta } value for generating evenly-spaced values in the interval `[-max.t, max.t]`.
#' @param max.b Optional numeric scalar maximum \eqn{ b } value for generating evenly-spaced values in the interval `[-max.b, max.b]`.
#' @param min.a,max.a Optional numeric scalar minimum and maximum \eqn{ a } value for generating evenly-spaced values in the interval `[min.a, max.a]`.
#' @param min.c,max.c Numeric scalar minimum and maximum \eqn{ c } value for generating evenly-spaced values in the interval `[min.c, max.c]`.
#' @param interitParams process_plots
#' @return A named list containing all arguments necessary to replicate all plots produced by the call to this function.
#' @export
plot_xpl_param_effects <- function(t = NULL, b = NULL, a = NULL, c = NULL, D = 1.702, np = 10000, ni = 7, max.t = 4, max.b = 2.5, min.a = 0.5, max.a = 2, min.c = 0, max.c = 0.4, sub = NULL, border = "black", cex = 1, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "xpl_param_effects", dev = "png", dpi = 300, .quiet = F) {
  D <- ptp:::D_value(D)                                                                                                  # validate

  effects <- function(.t, .b, .a = NULL, .c = NULL) {
    zeroA   <- ptp::N(.a) == 0        ;  zeroC <- ptp::N(.c) == 0                                                        ## whether there are 0 a and c values
    oneB    <- ptp::N(.b) == 1        ;  oneA  <- ptp::N(.a) == 1        ;  oneC  <- ptp::N(.c) == 1                     ## whether there are 1 a, b, and c values
    multB   <- ptp::N(.b) >= 2        ;  multA <- ptp::N(.a) >= 2        ;  multC <- ptp::N(.c) >= 2                     ## whether there are 2+ a, b, and c values
    B1      <- multB & zeroA & zeroC  ;  B2    <- multB & oneA  & zeroC  ;  B3    <- multB & oneA  & oneC                ## whether only b varies by 1, 2, and 3PL model
    A2      <- oneB  & multA & zeroC  ;  A3    <- oneB  & multA & oneC   ;  C3    <- oneB  & oneA  & multC               ## whether only a varies by 2 and 3PL model, and whether only c varies for 3 PL
    BA3     <- multB & multA & oneC   ;  BC3   <- multB & oneA  & multC  ;  AC3   <- oneB  & multA & multC               ## whether only b and a, b and c, or a and c vary for 3PL
    All2    <- multB & multA & zeroC  ;  All3  <- multB & multA & multC                                                  ## whether all params vary for 2PL and 3PL
    defB    <- ptp::fork(oneB, b == 0, F)                                                                                ## whether b and a params are the default values
    defA    <- ptp::fork(oneA, a == 1, F)
    labICC  <- ptp::fork(B1  , "Effect of b-Parameters on 1PL ICCs",                                                     ## ICC plot label depends on what params vary and what model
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
    with    <- ptp::fork(B2 & defA       , ""                      ,                                                     ## suffix if there is are non-default, single params
               ptp::fork(A2 & defB       , ""                      ,
               ptp::fork(C3 & defA & defB, ""                      ,
               ptp::fork(B2 | BC3        , " with constant a"      ,
               ptp::fork(A2 | AC3        , " with constant b"      ,
               ptp::fork(BA3             , " with constant c"      ,
               ptp::fork(B3              , " with constant a and c",
               ptp::fork(A3              , " with constant b and c",
               ptp::fork(C3              , " with constant a and b", "")))))))))
    labIIF  <- base::gsub("ICCs"       , "IIFs"       , labICC , fixed = T)                                              ## replace ICC with IIF for IIF plot titles
    nameICC <- base::gsub("Parameters ", ""           , labICC , fixed = T)                                              ## create ICC plot file name
    nameICC <- base::gsub("- "         , " "          , nameICC, fixed = T)
    nameICC <- base::gsub("-,"         , ","          , nameICC, fixed = T)
    nameICC <- base::gsub("-"          , " "          , nameICC, fixed = T)
    nameICC <- base::tolower(ptp::p0(nameICC, with))
    nameIIF <- base::gsub("Parameters ", ""           , labIIF , fixed = T)                                              ## create IIF plot file name
    nameIIF <- base::gsub("- "         , " "          , nameIIF, fixed = T)
    nameIIF <- base::gsub("-,"         , ","          , nameIIF, fixed = T)
    nameIIF <- base::gsub("-"          , " "          , nameIIF, fixed = T)
    nameIIF <- base::tolower(ptp::p0(nameIIF, with))
    update  <- base::gsub("ICCs"       , "ICCs & IIFs", labICC , fixed = T)                                              ## create user update message
    update  <- base::gsub("Parameters ", ""           , update , fixed = T)
    update  <- base::gsub("- "         , " "          , update , fixed = T)
    update  <- base::gsub("-,"         , ","          , update , fixed = T)
    update  <- base::gsub("-"          , " "          , update , fixed = T)
    if (!.quiet) {ptp::say(update)}                                                                                      ## update if specified
    test    <- ptp::p0("Simulated ", ni, "-Item MC Test Analyzed via XPL IRT")                                           ## build ICCs and IIFs plots demonstrating differences
    ptp::plot_xpl_iccs(.t, .b, a = .a, c = .c, D = D, test = test, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet, .title = labICC, .name = nameICC)
    ptp::plot_xpl_iifs(.t, .b, a = .a, c = .c, D = D, test = test, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet, .title = labIIF, .name = nameIIF)
  }

  if (!.quiet) {ptp::say("BUILD AND SAVE/RENDER PLOTS DEMONSTRATING 1PL, 2PL, AND 3PL ITEM PARAMETER EFFECTS")}          # user update
  D  <- ptp:::D_value(D)                                                                                                 # validate arg
  t  <- ptp::fork(base::is.null(t),              ptp::even_ts(D = D, n = np, max.t = max.t)                    , t)      # generate evenly spaced thetas, if needed
  b  <- ptp::fork(base::is.null(b),              ptp::even_bs(D = D, n = ni, max.b = max.b)                    , b)      # generate evenly spaced b values, if needed
  a  <- ptp::fork(base::is.null(a), base::sample(ptp::even_as(D = D, n = ni, min.a = min.a, max.a = max.a), ni), a)      # generate evenly spaced a values (and scramble), if needed
  c  <- ptp::fork(base::is.null(a), base::sample(ptp::even_as(D = D, n = ni, min.a = min.a, max.a = max.a), ni), a)      # generate evenly spaced a values (and scramble), if needed
  ni <- ptp::N(b)                                                                                                        #
  i  <- base::sample(1:ni, 1)                                                                                            # sample one item for parameter effect plots


  if (!.quiet) {ptp::say("DEMONSTRATIONS OF ITEM PARAMETER EFFECTS")}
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
