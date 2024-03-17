#' @encoding UTF-8
#' @family equating_and_scaling
#' @name plot_ctt_linear_equating_and_scaling_sp
#' @title Plot the Results of a Classical Test Theory Linear Equating and Scaling Analysis for a Single Population
#' @inheritParams plotting_args
#' @param x The result of a call to a \code{\link{ctt_linear_equating_and_scaling}} or a \code{\link{sim_ctt_linear_equating_and_scaling}} Function
#' @export
plot_ctt_lin_equate_and_scale_sp <- function(test, abb, x, sub = NULL, quiet = F, alpha = 0.2, border = "black", cex = 1, dir = getwd(), sub.dir = "ctt_linear_equating_and_scaling", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 13.13) {
  type      <- x$type
  genMod    <- x$gen.model
  nBoot     <- x$equating.params$n.boot
  data      <- x$scores
  sdU       <- ptp::sd0(data$u.ref[base::is.finite(data$u.ref)])
  see       <- x$equating.params$see
  seeS      <- ptp::see_x2s(see$x.new, see$see, x$scaling.params)
  seeZ      <- tibble::tibble(x.new = see$x.new, see.z = seeS / sdU, n = see$n)
  seeS      <- tibble::tibble(x.new = see$x.new, see.s = seeS      , n = see$n)
  sim       <- "settings" %in% base::names(x)
  isMC      <- genMod != "PCM"
  minX      <- 0
  maxX      <- ptp::fork(sim & isMC, x$settings$ni, ptp::max0(data$x.ref, data$x.new))
  minE      <- ptp::min0(0, data$x.star)
  maxE      <- ptp::max0(data$x.star)
  limsX     <- base::c(0, maxX)
  limsE     <- base::c(base::pmin(minX, minE), base::pmax(maxX, maxE))
  limsU     <- base::c(ptp::min0(data$u.ref, data$u.new), ptp::max0(data$u.ref, data$u.new))
  limsS     <- base::c(x$scaling.params$loss, x$scaling.params$hoss)
  limsSS    <- base::c(0, ptp::max0(seeS$see.s) * 1.1)
  limsSZ    <- base::c(0, ptp::max0(seeZ$see.z) * 1.1)
  xRef      <- base::expression(paste(italic(x[ref])             , " (total raw score)"            ))
  xNew      <- base::expression(paste(italic(x[new])             , " (non-equated total raw score)"))
  uRef      <- base::expression(paste(italic(u[ref])             , " (unprocessed scaled score)"   ))
  uNew      <- base::expression(paste(italic(u[new])             , " (unprocessed scaled score)"   ))
  sRef      <- base::expression(paste(italic(s[ref])             , " (reportable scaled score)"    ))
  sNew      <- base::expression(paste(italic(s[new])             , " (reportable scaled score)"    ))
  eNew      <- base::expression(paste(italic(x), "*"[italic(new)], " (equated total raw score)"    ))
  sSEE      <- "SEE (in scaled score units)"
  zSEE      <- "SEE (in standard deviation units)"
  line2     <- ptp::fork(type == "sn", "\nSiGNET equating design (a single intermediate round)",
               ptp::fork(type == "eg", "\nequivalent-groups equating design"                   ,
               ptp::fork(type == "pw", "\nsingle-group part-to-whole equating design"          ,
               ptp::fork(type == "wp", "\nsingle-group whole-to-part equating design"          ,
               ptp::fork(type == "cb", "\nsingle-group counterbalanced equqting design"        ,
               ptp::fork(type == "cr", "\nsingle-group CR scoring-change equating design"      , ""))))))
  xr.ur.lab <- ptp::p0("Reference-form Raw Scores vs. Unprocessed Scaled Scores"                       , line2)
  xr.sr.lab <- ptp::p0("Reference-form Raw Scores vs. Reportable Scaled Scores"                        , line2)
  ur.sr.lab <- ptp::p0("Reference-form Unprocessed vs. Reportable Scaled Scores"                       , line2)
  xn.en.lab <- ptp::p0("New-form Raw Scores vs. Equated Raw Scores"                                    , line2)
  xn.un.lab <- ptp::p0("New-form Raw Scores vs. Unprocessed Scaled Scores"                             , line2)
  xn.sn.lab <- ptp::p0("New-form Raw Scores vs. Reportable Scaled Scores"                              , line2)
  un.sn.lab <- ptp::p0("New-form Unprocessed vs. Reportable Scaled Scores"                             , line2)
  xr.xn.lab <- ptp::p0("Reference-form vs. New-form Raw Scores"                                        , line2)
  xr.en.lab <- ptp::p0("Reference-form Raw Scores vs. New-Form Equated Raw Scores"                     , line2)
  ur.un.lab <- ptp::p0("Reference-form vs. New-form Unprocessed Scaled Scores"                         , line2)
  sr.sn.lab <- ptp::p0("Reference-form vs. New-form Reportable Scaled Scores"                          , line2)
  see.lab   <- ptp::p0("Standard Error of Equating (SEE) Calculated from ", nBoot, " Bootstrap Samples", line2)
  dataR     <- dplyr::ungroup(dplyr::summarize(dplyr::group_by(data, x.ref, u.ref , s.ref       ), n = dplyr::n()))
  dataN     <- dplyr::ungroup(dplyr::summarize(dplyr::group_by(data, x.new, x.star, u.new, s.new), n = dplyr::n()))
  dataX     <- dplyr::ungroup(dplyr::summarize(dplyr::group_by(data, x.new, x.ref               ), n = dplyr::n()))
  dataE     <- dplyr::ungroup(dplyr::summarize(dplyr::group_by(data, x.ref, x.star              ), n = dplyr::n()))
  dataU     <- dplyr::ungroup(dplyr::summarize(dplyr::group_by(data, u.ref, u.new               ), n = dplyr::n()))
  dataS     <- dplyr::ungroup(dplyr::summarize(dplyr::group_by(data, s.ref, s.new               ), n = dplyr::n()))
  dataM     <- data[ , ptp::ss("x.ref|x.new|s.ref|s.new")]
  ptp::release(data, x)
  p1 <- base::list(
    `scatter(x.ref, u.ref)` = ptp::plot_clean(test, dataR$x.ref, dataR$u.ref , xRef, uRef, n = dataR$n, title = xr.ur.lab, sub = sub, identity = F, quiet = quiet, x.lims = limsE, y.lims = limsU , shape = 16, border = border, cex = cex),
    `scatter(x.ref, s.ref)` = ptp::plot_clean(test, dataR$x.ref, dataR$s.ref , xRef, sRef, n = dataR$n, title = xr.sr.lab, sub = sub, identity = F, quiet = quiet, x.lims = limsE, y.lims = limsS , shape = 16, border = border, cex = cex),
    `scatter(u.ref, s.ref)` = ptp::plot_clean(test, dataR$u.ref, dataR$s.ref , uRef, sRef, n = dataR$n, title = ur.sr.lab, sub = sub, identity = F, quiet = quiet, x.lims = limsU, y.lims = limsS , shape = 16, border = border, cex = cex),
    `scatter(x.new, e.new)` = ptp::plot_clean(test, dataN$x.new, dataN$x.star, xNew, eNew, n = dataN$n, title = xn.en.lab, sub = sub, identity = T, quiet = quiet, x.lims = limsE, y.lims = limsE , shape = 16, border = border, cex = cex),
    `scatter(x.new, u.new)` = ptp::plot_clean(test, dataN$x.new, dataN$u.new , xNew, uNew, n = dataN$n, title = xn.un.lab, sub = sub, identity = F, quiet = quiet, x.lims = limsE, y.lims = limsU , shape = 16, border = border, cex = cex),
    `scatter(x.new, s.new)` = ptp::plot_clean(test, dataN$x.new, dataN$s.new , xNew, sNew, n = dataN$n, title = xn.sn.lab, sub = sub, identity = F, quiet = quiet, x.lims = limsE, y.lims = limsS , shape = 16, border = border, cex = cex),
    `scatter(u.new, s.new)` = ptp::plot_clean(test, dataN$u.new, dataN$s.new , uNew, sNew, n = dataN$n, title = un.sn.lab, sub = sub, identity = F, quiet = quiet, x.lims = limsU, y.lims = limsS , shape = 16, border = border, cex = cex),
    `scatter(x.ref, x.new)` = ptp::plot_clean(test, dataX$x.ref, dataX$x.new , xRef, xNew, n = dataX$n, title = xr.xn.lab, sub = sub, identity = T, quiet = quiet, x.lims = limsE, y.lims = limsE , shape = 16, border = border, cex = cex),
    `scatter(x.ref, e.new)` = ptp::plot_clean(test, dataE$x.ref, dataE$x.star, xRef, eNew, n = dataE$n, title = xr.en.lab, sub = sub, identity = T, quiet = quiet, x.lims = limsE, y.lims = limsE , shape = 16, border = border, cex = cex),
    `scatter(u.ref, u.new)` = ptp::plot_clean(test, dataU$u.ref, dataU$u.new , uRef, uNew, n = dataU$n, title = ur.un.lab, sub = sub, identity = T, quiet = quiet, x.lims = limsU, y.lims = limsU , shape = 16, border = border, cex = cex),
    `scatter(s.ref, s.new)` = ptp::plot_clean(test, dataS$s.ref, dataS$s.new , sRef, sNew, n = dataS$n, title = sr.sn.lab, sub = sub, identity = T, quiet = quiet, x.lims = limsS, y.lims = limsS , shape = 16, border = border, cex = cex),
    `scatter(x.new, see.s)` = ptp::plot_clean(test,  seeS$x.new,  seeS$see.s , xRef, sSEE, n =  seeS$n, title = see.lab  , sub = sub, identity = F, quiet = quiet, x.lims = limsX, y.lims = limsSS, shape = 16, border = border, cex = cex),
    `scatter(x.new, see.z)` = ptp::plot_clean(test,  seeZ$x.new,  seeZ$see.z , xRef, zSEE, n =  seeZ$n, title = see.lab  , sub = sub, identity = F, quiet = quiet, x.lims = limsX, y.lims = limsSZ, shape = 16, border = border, cex = cex)
  )
  ptp::release(dataR, dataN, dataX, dataE, dataU, dataS)
  p2 <- base::list(`equating.map` = ptp::plot_equating_map(test, type, dataM$x.ref, dataM$x.new, dataM$s.ref, dataM$s.new, lims.x = limsX, lims.s = limsS, border = border, cex = cex, quiet = quiet))
  ptp::release(dataM)
  ptp::process_plots(p1, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w    , dev = dev, dpi = dpi)
  ptp::process_plots(p2, quiet = T    , abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = map.w, dev = dev, dpi = dpi)
  ptp::release(p1, p2)
  base::cat("")
}

#' @encoding UTF-8
#' @family equating_and_scaling
#' @title Build an Raw Score to Scaled Score Map for a Linear True Score Equating
#' @inheritParams plotting_args
#' @param x.ref Integer vector of total raw scores on the reference form.
#' @param x.new Integer vector of total raw scores on the new form.
#' @param s.ref Integer vector of reportable scaled scores on the reference form.
#' @param s.new Integer vector of reportable scaled scores on the new form.
#' @param lims.x Two-element integer vector of minimum and maximum total raw scores.
#' @param lims.s Two-element integer vector of minimum and maximum reportable scaled scores.
#' @return A ggplot object.
#' @export
plot_equating_map <- function(test, type, x.ref, x.new, s.ref, s.new, lims.x = NULL, lims.s = NULL, border = "black", cex = 1, quiet = F) {

  NAI <- NA_integer_                                                                                                     # for convenience

  # SUB-FUNCTION TO CALCULATE FREQUENCIES FOR FREQUENCY POLYGONS
  calc_n <- function(x, min, max) {
    all.x    <- min:max                                                        ## all possible values of [x]
    x        <- base::c(x, all.x)                                              ## make sure there is at least one of each possible value
    x        <- base::as.data.frame(base::table(x))                            ## tabulate them and place in a data frame
    x        <- tibble::tibble(val = all.x, n = x$Freq)                        ## store the values
    blank    <- tibble::tibble(val = NAI, n = NAI, .rows = 0)                  ## create a tibble with the right variables, but zero cases
    x$n      <- x$n - 1                                                        ## subtract the added values to get to zero for non-observed [x]
    minObsX  <- ptp::min0(all.x[x$n > 0])                                      ## get the minimum observed score
    maxObsX  <- ptp::max0(all.x[x$n > 0])                                      ## get the maximum observed score
    iBelow   <- all.x < minObsX                                                ## index any rows for scores below the lowest observed scores
    iAbove   <- all.x > maxObsX                                                ## index any rows for scores above the highest observed scores
    iMiddle  <- !(iBelow | iAbove)                                             ## index the rows between the lowest and highest observed scores, inclusive
    xBelow   <- all.x[iBelow ]                                                 ## index any rows for scores below the lowest observed scores
    xAbove   <- all.x[iAbove ]                                                 ## index any rows for scores above the highest observed scores
    anyBelow <- ptp::N(xBelow) > 0                                             ## whether there are any rows for unobserved scores lower than the lowest observed scores
    anyAbove <- ptp::N(xAbove) > 0                                             ## whether there are any rows for unobserved scores higher than the highest observed scores
    addBelow <- tibble::tibble(val = minObsX - 0.5, n = 0)                     ## ensure that the polygon drops to zero between the lowest observed score and the next lower (unobserved) score
    addAbove <- tibble::tibble(val = maxObsX + 0.5, n = 0)                     ## ensure that the polygon drops to zero between the highest observed score and the next higher (unobserved) score
    below    <- base::rbind(ptp::fork(anyBelow, x[iBelow, ], blank), addBelow) ## build rows below the lowest observed score
    above    <- base::rbind(addAbove, ptp::fork(anyAbove, x[iAbove, ], blank)) ## build rows above the highest observed score
    base::rbind(below, x[iMiddle, ], above)                                    ## bind together all data rows in order
  }

  # if limits are not supplied, infer them
  if (base::is.null(lims.x)) {lims.x <- base::c(0                      , ptp::max0(x.ref, x.new))}
  if (base::is.null(lims.s)) {lims.s <- base::c(ptp::min0(s.ref, s.new), ptp::max0(s.ref, s.new))}

  # left, right, bottom, and top edges of plot elements and vertical locations of some plot labeling elements
  r <- base::list(left.labs = 1.30, ref.key   = 1.65, new.key = 3.50, panel     = 12.30, right.ticks = 12.40, caption   = 13.03)
  y <- base::list(ref.label = 0.20, new.label = 0.20, x.panel = 1.45, x         =  2.50, map         = 3.30 , s         =  4.10, s.panel     =  5.15)
  l <- base::list(title     = 0.10, panel     = 1.45, ref.key = 1.45, ref.label =  1.70, new.key     = 3.30 , new.label =  3.55, right.ticks = 12.30, right.labs = 12.45)
  b <- base::list(ref.key   = 0.10, new.key   = 0.10, caption = 0.10, x.panel   =  0.50, x           = 2.40 , map       =  2.63, map.ref     =  2.63, map.new    = 2.63, s       = 4.00, s.panel = 4.20)
  t <- base::list(ref.key   = 0.30, new.key   = 0.30, x.panel = 2.40, x         =  2.60, map         = 3.97 , map.ref   =  3.97, map.new     =  3.97, s          = 4.20, s.panel = 6.10, title   = 6.40)

  # create a description of the type of equating performed and incorporate into the title
  type  <- base::tolower(type)
  type  <- ptp::fork(type == "cb", "Counterbalanced Single-group ", ptp::fork(type == "eg", "Equivalent-groups ", ptp::fork(type == "pw", "Single-group Part-to-whole ", ptp::fork(type == "wp", "Single-group Whole-to-part ", ptp::fork(type == "sg", "a Single Round of SiGNET", "")))))
  title <- ptp::p0("Raw to Scaled Score Maps for ", type, "Equating")

  # ggplot sizing for 11, 12, and 14 point font multiple by the character expansion factor
  font11 <- cex * 11 / ggplot2::.pt
  font12 <- cex * 12 / ggplot2::.pt
  font14 <- cex * 14 / ggplot2::.pt

  # plotting colors for reference and new forms
  refColN    <- scales::alpha("blue" , alpha = 0.75)                                                                     # ref-form outline colors for frequency polygons
  refFillN   <- scales::alpha("blue" , alpha = 0.15)                                                                     # ref-form fill colors for frequency polygons
  refColMap  <- scales::alpha("blue" , alpha = 0.30)                                                                     # ref-form outline colors for mapping polygons
  refFillMap <- scales::alpha("blue" , alpha = 0.15)                                                                     # ref-form fill colors for mapping polygons
  refColLab  <- "blue"                                                                                                   # ref-form colors for legend labels
  newColN    <- scales::alpha("red"  , alpha = 0.75)                                                                     # new-form...
  newFillN   <- scales::alpha("red"  , alpha = 0.15)                                                                     # new-form...
  newColMap  <- scales::alpha("white", alpha = 0.75)                                                                     # new-form...
  newFillMap <- scales::alpha("red"  , alpha = 0.15)                                                                     # new-form...
  newColLab  <- "red"                                                                                                    # new-form...

  # height of the raw score or scaled score panel (for scaling values to the panel regions)
  panelH <- t$s.panel - b$s.panel

  # generate all possible total raw score and scaled score values
  allX <- lims.x[1]:lims.x[2]
  allS <- lims.s[1]:lims.s[2]

  # set the min and max plottable total raw score values and scaled score values
  # (to account for relative width of one per value)
  minX <- lims.x[1] - 0.5
  maxX <- lims.x[2] + 0.5
  minS <- lims.s[1] - 0.5
  maxS <- lims.s[2] + 0.5

  # bottom left and top right of plotting area
  pins <- tibble::tibble(x1 = 0, x2 = 13.13, y1 = 0, y2 = 6.5)

  # build data for total raw score and scaled score rectangles
  # and scale to the total raw score and scaled score frequency panel/region
  xRects <- tibble::tibble(x1 = allX - 0.5, x2 = allX + 0.5, y1 = b$x, y2 = t$x)
  sRects <- tibble::tibble(x1 = allS - 0.5, x2 = allS + 0.5, y1 = b$s, y2 = t$s)
  xRects$x1 <- ptp::scale_reg(xRects$x1, minX, maxX, l$panel, r$panel)
  xRects$x2 <- ptp::scale_reg(xRects$x2, minX, maxX, l$panel, r$panel)
  sRects$x1 <- ptp::scale_reg(sRects$x1, minS, maxS, l$panel, r$panel)
  sRects$x2 <- ptp::scale_reg(sRects$x2, minS, maxS, l$panel, r$panel)

  # calculate total raw score and scaled score frequencies for both forms
  xRefNs <- calc_n(x.ref, lims.x[1], lims.x[2])
  xNewNs <- calc_n(x.new, lims.x[1], lims.x[2])
  sRefNs <- calc_n(s.ref, lims.s[1], lims.s[2])
  sNewNs <- calc_n(s.new, lims.s[1], lims.s[2])

  # set the maximum plottable frequency values to give a small pad between the panel and the maximum observed frequency
  maxNX <- ptp::max0(xRefNs$n, xNewNs$n) * 1.15
  maxNS <- ptp::max0(sRefNs$n, sNewNs$n) * 1.15

  # scale the total raw score and scaled score values to their respective plotting panels
  xRefNs$val <- ptp::scale_reg(xRefNs$val, minX, maxX, l$panel, r$panel)
  xNewNs$val <- ptp::scale_reg(xNewNs$val, minX, maxX, l$panel, r$panel)
  sRefNs$val <- ptp::scale_reg(sRefNs$val, minS, maxS, l$panel, r$panel)
  sNewNs$val <- ptp::scale_reg(sNewNs$val, minS, maxS, l$panel, r$panel)

  # scaled the scaled score frequencies to the scaled score frequency region
  sRefNs$n <- ptp::scale_reg(sRefNs$n, 0, maxNS, b$s.panel, t$s.panel)
  sNewNs$n <- ptp::scale_reg(sNewNs$n, 0, maxNS, b$s.panel, t$s.panel)

  # manually scale the raw score frequencies because they are plotted upside down
  xRefNs$n <- t$x.panel - panelH * xRefNs$n / maxNX
  xNewNs$n <- t$x.panel - panelH * xNewNs$n / maxNX

  # build reference and new form raw to scaled score mapping data frames
  NAR    <- NA_real_
  NAI    <- NA_integer_
  mapRef <- mapNew <- tibble::tibble(x = NAR, y = NAR, s = NAI, min.x = NAI, max.x = NAI, .rows = 0)                     # init data frames to hold ref and new form mapping polygons
  for (s in allS) {                                                                                                      # FOR each scaled score value
    sLeftRef  <- ptp::scale_reg(s - 0.35, minS, maxS, l$panel, r$panel)                                                  # : scale left and right edges of the scaled score values with a small gap between adjacent polygons
    sLeftNew  <- ptp::scale_reg(s - 0.35, minS, maxS, l$panel, r$panel)                                                  # :   ...
    sRightRef <- ptp::scale_reg(s + 0.35, minS, maxS, l$panel, r$panel)                                                  # :   ...
    sRightNew <- ptp::scale_reg(s + 0.35, minS, maxS, l$panel, r$panel)                                                  # :   ...
    yValsRef  <- base::c(t$map.ref, t$map.ref, b$map.ref, b$map.ref)
    yValsNew  <- base::c(t$map.new, t$map.new, b$map.new, b$map.new)                                                     # : vector of y locations for the polygon for top-left, top-right, bot-right, bot-left
    refX   <- x.ref[s.ref == s]                                                                                          # : get ref- and new-form raw scores mapping to the current scaled score
    newX   <- x.new[s.new == s]                                                                                          # :   ...
    refX   <- refX[!base::is.na(refX)]                                                                                   # : remove any NA values
    newX   <- newX[!base::is.na(newX)]                                                                                   # :   ...
    if (ptp::N(refX) > 0) {                                                                                              # : IF there are any matching ref-form raw scores
      xLB    <- ptp::min0(refX)                                                                                          # : : lower bound of matching raw scores
      xUB    <- ptp::max0(refX)                                                                                          # : : upper bound of matching raw scores
      xLeft  <- ptp::scale_reg(xLB - 0.35, minX, maxX, l$panel, r$panel)                                                 # : : get left edge for lower bound
      xRight <- ptp::scale_reg(xUB + 0.35, minX, maxX, l$panel, r$panel)                                                 # : : get right edge for upper bound
      xVals  <- base::c(sLeftRef, sRightRef, xRight, xLeft)                                                              # : : vector of x-values for top-left, top-right, bot-right, bot-left
      mapRef <- base::rbind(mapRef, tibble::tibble(x = xVals, y = yValsRef, s = s, min.x = xLB, max.x = xUB, group = s)) # : : bind the data frame for just this polygon to the overall data frame
    }                                                                                                                    # : END IF
    if (ptp::N(newX) > 0) {                                                                                              # : IF there are any matching new-form raw scores
      xLB    <- ptp::min0(newX)                                                                                          # : : lower bound of matching raw scores
      xUB    <- ptp::max0(newX)                                                                                          # : : upper bound of matching raw scores
      xLeft  <- ptp::scale_reg(xLB - 0.35, minX, maxX, l$panel, r$panel)                                                 # : : get left edge for lower bound
      xRight <- ptp::scale_reg(xUB + 0.35, minX, maxX, l$panel, r$panel)                                                 # : : get right edge for upper bound
      xVals  <- base::c(sLeftNew, sRightNew, xRight, xLeft)                                                              # : : vector of x-values for top-left, top-right, bot-right, bot-left
      mapNew <- base::rbind(mapNew, tibble::tibble(x = xVals, y = yValsNew, s = s, min.x = xLB, max.x = xUB, group = s)) # : : bind the data frame for just this polygon to the overall data frame
    }                                                                                                                    # : END IF
  }                                                                                                                      # END IF

  # create y-axis frequency ticks and tick labels for ref and new forms
  breaksNS  <- base::pretty(0:base::round(maxNS), n = 5);  breaksNS <- breaksNS[breaksNS < maxNS]                        # build frequency breaks for axis labeling for scaled score
  breaksNX  <- base::pretty(0:base::round(maxNX), n = 5);  breaksNX <- breaksNX[breaksNX < maxNX]                        #   ...and raw scores
  breaksN   <- base::c(breaksNS, breaksNX)                                                                               #   ...and combine them into an overall set of breaks
  sTicksY   <- ptp::scale_reg(breaksNS, 0, maxNS, b$s.panel, t$s.panel)                                                  # calculate y-locations of scaled score ticks and labels
  xTicksY   <- t$x.panel - (breaksNX / maxNX) * panelH                                                                   # manually calculate for raw score ticks and labels (since frequencies are upside down)
  ticksY    <- base::c(xTicksY, sTicksY)                                                                                 # combine into an overall set of tick/label vertical locations
  leftLabs  <- base::c("Scaled Score\nFrequencies", "Scaled Scores", "Map", "Raw Scores", "Raw Score\nFrequencies")      # labels to place on the left side
  leftLabsY <- base::c(y$s.panel, y$s, y$map, y$x, y$x.panel)                                                            # and their vertical locations
  refLab    <- "Reference form"
  newLab    <- "New form"

  # create a plot with the bounding pins
  p <- ggplot2::ggplot(data = pins, mapping = ggplot2::aes(xmin = x1, xmax = x2, ymin = y1, ymax = y2))

  # draw a light-grey-filled black-bordered rectangle for the entire plot
  p <- p + ggplot2::geom_rect(color = "black", fill = "grey95", linewidth = 0.5)

  # draw a row of boxex for scaled scores and a row for raw scores
  p <- p + ggplot2::annotate(geom = "rect", xmin = xRects$x1, xmax = xRects$x2, ymin = xRects$y1, ymax = xRects$y2, color = "black", fill = "grey80", linewidth = 0.3)
  p <- p + ggplot2::annotate(geom = "rect", xmin = sRects$x1, xmax = sRects$x2, ymin = sRects$y1, ymax = sRects$y2, color = "black", fill = "grey80", linewidth = 0.3)

  # draw a thicker black box around the row of scaled score boxes and the row of raw score boxes
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$panel, xmax = r$panel, ymin = b$x, ymax = t$x, color = "black", fill = NA, linewidth = 0.4)
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$panel, xmax = r$panel, ymin = b$s, ymax = t$s, color = "black", fill = NA, linewidth = 0.4)

  # draw white-border, white-fill rectangles for the mapping panel, the raw score frequency panel, and the scaled score frequency panel
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$panel, xmax = r$panel, ymin = b$map    , ymax = t$map    , color = "white", fill = "white" , linewidth = 0.4)
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$panel, xmax = r$panel, ymin = b$x.panel, ymax = t$x.panel, color = "white", fill = "white" , linewidth = 0.4)
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$panel, xmax = r$panel, ymin = b$s.panel, ymax = t$s.panel, color = "white", fill = "white" , linewidth = 0.4)

  # draw the total raw score frequency polygons for ref form and new form
  p <- p + ggplot2::annotate(geom = "polygon", x = xRefNs$val, y = xRefNs$n, color = refColN, fill = refFillN, linewidth = 0.3)
  p <- p + ggplot2::annotate(geom = "polygon", x = xNewNs$val, y = xNewNs$n, color = newColN, fill = newFillN, linewidth = 0.3)

  # draw the scaled score frequency polygons for ref form and new form
  p <- p + ggplot2::annotate(geom = "polygon", x = sRefNs$val, y = sRefNs$n, color = refColN, fill = refFillN , linewidth = 0.3)
  p <- p + ggplot2::annotate(geom = "polygon", x = sNewNs$val, y = sNewNs$n, color = newColN, fill = newFillN, linewidth = 0.3)

  # draw the raw to scaled score mapping polygons
  p <- p + ggplot2::annotate(geom = "polygon", x = mapRef$x, y = mapRef$y, color = refColMap, fill = refFillMap, linewidth = 0.15, group = mapRef$group)
  p <- p + ggplot2::annotate(geom = "polygon", x = mapNew$x, y = mapNew$y, color = newColMap, fill = newFillMap, linewidth = 0.15, group = mapNew$group)

  # redraw black borders of the raw score and scaled score frequency panels
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$panel, xmax = r$panel, ymin = b$x.panel, ymax = t$x.panel, color = "black", fill = NA, linewidth = 0.4)
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$panel, xmax = r$panel, ymin = b$s.panel, ymax = t$s.panel, color = "black", fill = NA, linewidth = 0.4)

  # draw a border around the entire plotting (non-labeling) region
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$panel, xmax = r$panel, ymin = b$x.panel, ymax = t$s.panel, color = "black", fill = NA, linewidth = 0.4)

  # draw a white box beneath the ref-form and new-form legend keys to ensure they match the polygon colors (no interference of light grey background)
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$ref.key, xmax = r$ref.key, ymin = b$ref.key, ymax = t$ref.key, color = "white", fill = "white", linewidth = 0.4)
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$new.key, xmax = r$new.key, ymin = b$new.key, ymax = t$new.key, color = "white", fill = "white", linewidth = 0.4)

  # draw appropriately colored and filled legend keys for the reference and new forms
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$ref.key, xmax = r$ref.key, ymin = b$ref.key, ymax = t$ref.key, color = refColN, fill = refFillN, linewidth = 0.4)
  p <- p + ggplot2::annotate(geom = "rect", xmin = l$new.key, xmax = r$new.key, ymin = b$new.key, ymax = t$new.key, color = newColN, fill = newFillN, linewidth = 0.4)

  # add the plot title, left-side labels, legend key labels, caption, and right-side y-axis tick labels
  p <- p + ggplot2::annotate(geom = "text", x = l$title    , y = t$title    , label = title   , hjust = 0, vjust = 1.0, color = "black"  , fontface = "bold"  , size = font14)
  p <- p + ggplot2::annotate(geom = "text", x = r$left.lab , y = leftLabsY  , label = leftLabs, hjust = 1, vjust = 0.5, color = "black"  , fontface = "italic", size = font12)
  p <- p + ggplot2::annotate(geom = "text", x = l$ref.label, y = y$ref.label, label = refLab  , hjust = 0, vjust = 0.5, color = refColLab, fontface = "plain" , size = font11)
  p <- p + ggplot2::annotate(geom = "text", x = l$new.label, y = y$new.label, label = newLab  , hjust = 0, vjust = 0.5, color = newColLab, fontface = "plain" , size = font11)
  p <- p + ggplot2::annotate(geom = "text", x = r$caption  , y = b$caption  , label = test    , hjust = 1, vjust = 0.0, color = "grey40" , fontface = "italic", size = font11)
  p <- p + ggplot2::annotate(geom = "text", x = l$right.lab, y = ticksY     , label = breaksN , hjust = 0, vjust = 0.5, color = "black"  , fontface = "plain" , size = font11)

  # draw the right-side axis ticks
  p <- p + ggplot2::annotate(geom = "segment", x = l$right.tick, xend = r$right.tick, y = ticksY, yend = ticksY, color = "black", linewidth = 0.4)

  # ensure not padding of the plot
  p <- p + ggplot2::scale_x_continuous(expand = base::c(0, 0))
  p <- p + ggplot2::scale_y_continuous(expand = base::c(0, 0))

  # and build the plot on a blank slate
  p + ggplot2::theme_void()
}
