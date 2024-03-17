#' @encoding UTF-8
#' @family scaling
#' @title Visualize the Mapping of Total Raw Scores and Reportable Scaled Scores
#' @param scale List resulting from a call to a \code{\link{sim_ctt}}, \code{\link{sim_one}}, \code{\link{sim_exp}}, or \code{\link{sim_pat}} function.
#' @param sub Optional character scalar plot subtitle.
#' @inheritParams plotting_args
#' @return A `ggplot` plot object.
#' @export
plot_map <- function(test, scale, quiet = F, sub = NULL, dir = getwd(), sub.dir = "scaling", border = "black", cex = 1) {
  if (!quiet) {ptp::say("Build raw-to-scaled score mapping plot")}                                                                                                                       # user update
  title  <- "Total Raw Score to Reportable Scaled Score Map"                                                                                                                             # plot title
  col.x  <- ptp::ptp_colors(1)[1]                                                                                                                                                        # color for total raw scores
  col.s  <- ptp::ptp_colors(2)[2]                                                                                                                                                        # color for reportable scaled scores
  K      <- "black"  ;  K10 <- scales::alpha(K, 0.10)    ;  K50  <- scales::alpha(K, 0.50)  ;  G95 <- "grey95"  ;  W   <- "white"                                                        # color abbreviations for convenience
  X100   <- col.x    ;  X50 <- scales::alpha(100, 0.50)  ;  S100 <- col.s                   ;  S50 <- scales::alpha(S100, 0.50)                                                          #   ...
  pt     <- ggplot2::.pt                                                                                                                                                                 # divisor for converting ggplot text/label geoms to point size rather than native
  lab    <- "Total Raw Score to Reportable Scaled Score Map"                                                                                                                             # get the named list of plotting labels
  lab    <- base::paste0("  ", lab)                                                                                                                                                      # title for this plot (add non-breaking spaces to move away from right edge)
  fitMod <- scale$sim.settings$fit.model                                                                                                                                                 # estimated model
  is2PL  <- fitMod == "2PL"                                                                                                                                                              # whether this is pattern-theta, expected theta, and 1PL theta
  if (is2PL) {                                                                                                                                                                           # IF so
    lookup <- tibble::tibble(x = scale$observeds$x, s = scale$estimates$s)                                                                                                               # : build a lookup table from large vectors
    lookup <- lookup[!base::is.na(lookup$x + lookup$s), ]                                                                                                                                # : remove cases with missing values
    lookup <- dplyr::group_by(lookup, x, s)                                                                                                                                              # : group by both variables
    lookup <- dplyr::summarize(lookup, n = dplyr::n())                                                                                                                                   # : to get a count of each combination
  } else {                                                                                                                                                                               # ELSE
    lookup <- base::data.frame(x = scale$lookup$x, s = scale$lookup$s, n = scale$lookup$n)                                                                                               # : get only the needed variables from the existing lookup table
    lookup <- dplyr::group_by(lookup, x, s)                                                                                                                                              # : group by total raw score and reportable scaled score
    lookup <- dplyr::summarize(lookup, n = sum(n, na.rm = T))                                                                                                                            # : sum the n counts for each group
  }                                                                                                                                                                                      # END IF
  lookup <- dplyr::ungroup(lookup, x, s)                                                                                                                                                 # ungroup the lookup table
  nX     <- base::data.frame(x = lookup$x, n = lookup$n)  ;  nS <- base::data.frame(s = lookup$s, n = lookup$n)                                                                          # [x] and [s] frequency data frames (may have duplicate [x] or [s] values)
  nX     <- dplyr::group_by(nX, x)                        ;  nS <- dplyr::group_by(nS, s)                                                                                                # group by the variable to be plotted
  nX     <- dplyr::summarize(nX, n = sum(n))              ;  nS <- dplyr::summarize(nS, n = sum(n))                                                                                      # sum their n-counts
  nX     <- dplyr::ungroup(nX)                            ;  nS <- dplyr::ungroup(nS)                                                                                                    # ungroup the frequency data frames
  for (i in 1:base::nrow(nS)) {                                                                                                                                                          # FOR EACH reportable scaled score
    sval <- nS$s[i]                                                                                                                                                                      # : get the reportable scaled score value
    nvals <- lookup$n[lookup$s == sval]                                                                                                                                                  # : get the matching rows of lookup table counts
    nS$n[i] <- ptp::sum0(nvals)                                                                                                                                                          # : sum and store the matching counts
  }                                                                                                                                                                                      # END FOR
  # Plotting values (unscaled) and locations (scaled to plot axis limits)
  locMinX    <-  0                                 ;  locMaxX    <-  1                                                                                                                   # the absolute min and max x-axis locations (used to scale all other x-axis values)
  xbLocMinY  <- -2                                 ;  xbLocMaxY  <- -1.5                                                                                                                 # absolute locations of bottom and top of raw score boxes (where raw score labels would go if labeled)
  xbMinValX  <- -0.5                               ;  xbMaxValX  <-  ptp::max0(nX$x) + 0.5                                                                                               # subtract 0.5 from raw score = 0 for the left edge of leftmost box, add 0.5 to raw score = max for the right edge of rightmost box
  xbValsX1   <-  nX$x - 0.5                        ;  xbValsX2   <-  nX$x + 0.5                                                                                                          # subtract 0.5 from each raw score to get its box's left edge, add 0.5 to each raw score to get its box's right edge
  sbLocMinY  <-  1.5                               ;  sbLocMaxY  <-  2                                                                                                                   # absolute locations of bottom and top of scaled score boxes (where scaled score labels would go if labeled)
  sbMinValX  <-  ptp::min0(nS$s) - 0.5             ;  sbMaxValX  <-  ptp::max0(nS$s) + 0.5                                                                                               # subtract 0.5 from scaled score = min for the left edge of leftmost box, add 0.5 to scaled score = max for the right edge of rightmost box
  sbValsX1   <-  nS$s - 0.5                        ;  sbValsX2   <-  nS$s + 0.5                                                                                                          # subtract 0.5 from each scaled score to get its box's left edge, add 0.5 to each scaled score to get its box's right edge
  xfLocMinY  <- -8                                 ;  xfLocMaxY  <- -2.03                                                                                                                # minimum and maximum absolute y-axis locations for raw score frequencies columns/bars
  xfMinValY  <- -ptp::max0(nX$n)                   ;  xfMaxValY  <-  0                                                                                                                   # minimum value for raw score frequencies is the negative of its max frequency (to invert the column chart), maximum value is zero frequency
  xfValsX1   <-  nX$x - 0.5                        ;  xfValsX2   <-  nX$x + 0.5                                                                                                          # subtract 0.5 from each raw score with non-zero frequency for left edge of column; add 0.5 for right edges
  xfValsY1   <- -nX$n                              ;  xfValsY2   <-  0                                                                                                                   # take the negative of each raw score frequency to invert column chart as the minimum column y-value; 0 as max column y-value
  sfLocMinY  <-  2.03                              ;  sfLocMaxY  <-  8                                                                                                                   # minimum and maximum absolute y-axis locations for scaled score frequencies columns/bars
  sfMinValY  <-  0                                 ;  sfMaxValY  <-  ptp::max0(nS$n)                                                                                                     # minimum value for scaled score frequencies is zero; maximum value of scaled score frequency
  sfValsX1   <-  nS$s - 0.5                        ;  sfValsX2   <-  nS$s + 0.5                                                                                                          # subtract 0.5 from each scaled score with non-zero frequency for left edge of column; add 0.5 for right edges
  sfValsY1   <-  0                                 ;  sfValsY2   <-  nS$n                                                                                                                # zero is minimum y-value for each scaled score column; its frequency is its maximum y-value for each column
  lft        <- -0.25                              ;  rgt        <-  1.03                                                                                                                # leftmost and rightmost x-axis locations (bounds on x-axis with pad of 3/100 of range on either side)
  bot        <- -8.48                              ;  top        <-  8.48                                                                                                                # bottommost and topmost y-axis locations (bounds on y-axis with pad of 3/100 of range on either side)
  RngLocX    <-  1                                 ;  RngLocY    <-  sfLocMaxY - xfLocMinY                                                                                               # ranges of x and y locations
  borderX1   <- -0.005                             ;  borderY1   <-  xfLocMinY - 0.05 * RngLocY                                                                                          # left and bottom edges locations of panel border
  borderX2   <-  1.005                             ;  borderY2   <-  sfLocMaxY + 0.05 * RngLocY                                                                                          # right and top edge locations of panel border
  xTickY1    <-  borderY1 - 0.015 * RngLocY        ;  xTickY2    <-  borderY1                                                                                                            # raw score tick vertical starts and stops
  sTickY1    <-  borderY2                          ;  sTickY2    <-  borderY2 + 0.015 * RngLocY                                                                                          # scaled score tick vertical starts and stops
  yTickX1    <-  borderX2                          ;  yTickX2    <-  borderX2 + 0.007 * RngLocX                                                                                          # x-axis tick horizontal starts and stops
  xLabY      <-  borderY1 - 0.025 * RngLocY        ;  sLabY      <-  borderY2 + 0.025 * RngLocY                                                                                          # x- and s-axis label vertical locations
  yLabX      <-  borderX2 + 0.015 * RngLocX                                                                                                                                              # y-axis label horizontal locations
  # Plotting data frames
  PB <- tibble::tibble(x1 = borderX1, x2 = borderX2, y1 = borderY1, y2 = borderY2)                                                                                                       # DF for panel border
  XB <- tibble::tibble(                                                                                                                                                                  # DF for raw score boxes
    x1 = ptp:::scale_reg(xbValsX1, xbMinValX, xbMaxValX, locMinX, locMaxX),                                                                                                              #  scale left edges to the [0, 1] interval for all x-axis locations
    x2 = ptp:::scale_reg(xbValsX2, xbMinValX, xbMaxValX, locMinX, locMaxX),                                                                                                              #  scale right edges...
    y1 = xbLocMinY,                                                                                                                                                                      #  bottom edges do not need scaling
    y2 = xbLocMaxY                                                                                                                                                                       #  top edges do not need scaling
  )                                                                                                                                                                                      # END DF
  SB <- tibble::tibble(                                                                                                                                                                  # DF for scaled score boxes
    x1 = ptp:::scale_reg(sbValsX1, sbMinValX, sbMaxValX, locMinX, locMaxX),                                                                                                              #  scale left edges to the [0, 1] interval for x-axis locations
    x2 = ptp:::scale_reg(sbValsX2, sbMinValX, sbMaxValX, locMinX, locMaxX),                                                                                                              #  scale right edges...
    y1 = sbLocMinY,                                                                                                                                                                      #  bottom edges do not need scaling
    y2 = sbLocMaxY                                                                                                                                                                       #  top edges do not need scaling
  )                                                                                                                                                                                      # END DF
  XF <- tibble::tibble(                                                                                                                                                                  # DF for raw score frequency columns
    x1 = ptp:::scale_reg(xfValsX1, xbMinValX, xbMaxValX, locMinX  , locMaxX  ),                                                                                                          #  scale left edges
    x2 = ptp:::scale_reg(xfValsX2, xbMinValX, xbMaxValX, locMinX  , locMaxX  ),                                                                                                          #  scale right edges
    y1 = ptp:::scale_reg(xfValsY1, xfMinValY, xfMaxValY, xfLocMinY, xfLocMaxY),                                                                                                          #  scale bottom edges
    y2 = ptp:::scale_reg(xfValsY2, xfMinValY, xfMaxValY, xfLocMinY, xfLocMaxY)                                                                                                           #  scale top edges
  )                                                                                                                                                                                      # END DF
  SF <- tibble::tibble(                                                                                                                                                                  # DF for scaled score frequency columns
    x1 = ptp:::scale_reg(sfValsX1, sbMinValX, sbMaxValX, locMinX  , locMaxX  ),                                                                                                          #  scale left edges
    x2 = ptp:::scale_reg(sfValsX2, sbMinValX, sbMaxValX, locMinX  , locMaxX  ),                                                                                                          #  scale right edges
    y1 = ptp:::scale_reg(sfValsY1, sfMinValY, sfMaxValY, sfLocMinY, sfLocMaxY),                                                                                                          #  scale bottom edges
    y2 = ptp:::scale_reg(sfValsY2, sfMinValY, sfMaxValY, sfLocMinY, sfLocMaxY)                                                                                                           #  scale top edges
  )                                                                                                                                                                                      # END DF
  # axis grid and label data frames
  xLabs   <- base::pretty(nX$x            , 10)  ;  xLabs  <-  xLabs[xLabs  >= 0         & xLabs  <=  xbMaxValX]                                                                         # raw score x-axis labels
  sLabs   <- base::pretty(nS$s            , 10)  ;  sLabs  <-  sLabs[sLabs  >= sbMinValX & sLabs  <=  sbMaxValX]                                                                         # scaled score x-axis labels
  xfLabs  <- base::pretty(base::c(0, nX$n),  5)  ;  xfLabs <- xfLabs[xfLabs >= 0         & xfLabs <= -xfMinValY]                                                                         # raw score frequency y-axis labels
  sfLabs  <- base::pretty(base::c(0, nS$n),  5)  ;  sfLabs <- sfLabs[sfLabs >= 0         & sfLabs <=  sfMaxValY]                                                                         # scaled score frequency y-axis labels
  xLocsX  <- ptp:::scale_reg( xLabs , xbMinValX, xbMaxValX, locMinX  , locMaxX  )                                                                                                        # x locations for raw score x-axis ticks
  sLocsX  <- ptp:::scale_reg( sLabs , sbMinValX, sbMaxValX, locMinX  , locMaxX  )                                                                                                        # x locations for scaled-score x-axis ticks
  xfLocsY <- ptp:::scale_reg(-xfLabs, xfMinValY, xfMaxValY, xfLocMinY, xfLocMaxY)                                                                                                        # y locations for raw score frequency y-axis ticks
  sfLocsY <- ptp:::scale_reg( sfLabs, sfMinValY, sfMaxValY, sfLocMinY, sfLocMaxY)                                                                                                        # y locations for raw score frequency y-axis ticks
  XT  <- tibble::tibble(x = xLocsX , xend = x      , y = xTickY1, yend = xTickY2)                                                                                                        # raw score ticks tibble
  ST  <- tibble::tibble(x = sLocsX , xend = x      , y = sTickY1, yend = sTickY2)                                                                                                        # scaled score ticks tibble
  XFT <- tibble::tibble(x = yTickX1, xend = yTickX2, y = xfLocsY, yend = y      )                                                                                                        # raw score frequency ticks tibble
  SFT <- tibble::tibble(x = yTickX1, xend = yTickX2, y = sfLocsY, yend = y      )                                                                                                        # scaled score frequency ticks tibble
  TT  <- base::rbind(XT, ST, XFT, SFT)                                                                                                                                                   # ticks tibble
  XL  <- tibble::tibble(x = xLocsX, y = xLabY  , label = xLabs , color = X100, hjust = 0.5, vjust = 1.0)                                                                                 # raw score grid labels tibble
  SL  <- tibble::tibble(x = sLocsX, y = sLabY  , label = sLabs , color = S100, hjust = 0.5, vjust = 0.0)                                                                                 # scaled score grid labels tibble
  XFL <- tibble::tibble(x = yLabX , y = xfLocsY, label = xfLabs, color = X100, hjust = 0.0, vjust = 0.5)                                                                                 # raw score frequency grid labels tibble
  SFL <- tibble::tibble(x = yLabX , y = sfLocsY, label = sfLabs, color = S100, hjust = 0.0, vjust = 0.5)                                                                                 # scaled score frequency grid labels tibble
  LT  <- base::rbind(XL, SL, XFL, SFL)                                                                                                                                                   # labels tibble for x axes
  # Labels and plotting locations
  lX <- -0.03                                                                                                                                                                            # x location of plotting labels for raw and scaled scores
  lY <- base::c(-4.5 , -1.75 , 0    , 1.75 , 4.5 )                                                                                                                                       # y locations of plotting labels for raw and scaled scores
  lL <- base::c("Frequency",  "Total raw score (x)", "Score map", "Reportable scaled score", "Frequency")                                                                                # labels to be plotted
  lC <- base::c( X100,  X100 , K    , S100 , S100)                                                                                                                                       # colors of plotted labels
  pC <- ptp::fork(is2PL, NA, K50)                                                                                                                                                        # polygon colors (none for pattern-scored)
  pins <- base::data.frame(x = base::c(lft, rgt), y = base::c(bot, top))                                                                                                                 # data frame for plotting invisible dots at anchor points
  # Plotting data frame for raw to scaled score mapping
  MP <- NULL                                                                                                                                                                             # initialize the data frame
  if (is2PL) {                                                                                                                                                                           # IF not a one-to-one lookup table
    xvals <- base::unique(lookup$x[!base::is.na(lookup$x)])                                                                                                                              # get all unique, raw score values
    for (xval in xvals) {                                                                                                                                                                # : FOR each raw score value
      index <- base::which(lookup$x == xval)                                                                                                                                             # : : index matching values from the lookup table
      if (ptp::N(index) > 0) {                                                                                                                                                           # : : IF there are any
        sMin <- ptp::min0(lookup$s[index])                                                                                                                                               # : : : get the minimum associated reportable scaled score
        sMax <- ptp::max0(lookup$s[index])                                                                                                                                               # : : : get the maximum associated reportable scaled score
        BLx  <- ptp:::scale_reg(xval - 0.35, xbMinValX, xbMaxValX, locMinX, locMaxX)                                                                                                     # : : : scale the bottom-left corner x- value
        BRx  <- ptp:::scale_reg(xval + 0.35, xbMinValX, xbMaxValX, locMinX, locMaxX)                                                                                                     # : : : scale the bottom-right corner x- value
        TLx  <- ptp:::scale_reg(sMin - 0.35, sbMinValX, sbMaxValX, locMinX, locMaxX)                                                                                                     # : : : scale the top-left corner x- value
        TRx  <- ptp:::scale_reg(sMax + 0.35, sbMinValX, sbMaxValX, locMinX, locMaxX)                                                                                                     # : : : scale the top-right corner x- value
        BLy  <- BRy <- -1.47                                                                                                                                                             # : : : bottom corner y-locations
        TLy  <- TRy <-  1.47                                                                                                                                                             # : : : top corner y-locations
        temp <- base::data.frame(x = base::c(BLx, TLx, TRx, BRx), y = base::c(BLy, TLy, TRy, BRy), grp = xval)                                                                           # : : : data frame for this mapping polygon
        if (base::is.null(MP)) {MP <- temp} else {MP <- base::rbind(MP, temp)}                                                                                                           # : : : store as result or append to the result
      }                                                                                                                                                                                  # : : END IF
    }                                                                                                                                                                                    # : END FOR
  } else {                                                                                                                                                                               # ELSE
    svals <- lookup$s[!base::is.na(lookup$s)]                                                                                                                                            # : get non-NA scaled score values
    ns <- ptp::N(svals)                                                                                                                                                                  # : the number of reportable scaled score values
    for (i in 1:ns) {                                                                                                                                                                    # : FOR each scaled score value
      sval <- svals[i]                                                                                                                                                                   # : : get its value
      xvals <- lookup$x[lookup$s == sval]                                                                                                                                                # : : get matching raw score values
      if (ptp::N(xvals) > 0) {                                                                                                                                                           # : : IF there are any
        xmin <- ptp::min0(xvals)                                                                                                                                                         # : : : get the min raw score value
        xmax <- ptp::max0(xvals)                                                                                                                                                         # : : : get the max raw score value
        BLx  <- ptp:::scale_reg(xmin - 0.35, xbMinValX, xbMaxValX, locMinX, locMaxX)                                                                                                     # : : : scale the bottom-left corner x- value
        BRx  <- ptp:::scale_reg(xmax + 0.35, xbMinValX, xbMaxValX, locMinX, locMaxX)                                                                                                     # : : : scale the bottom-right corner x- value
        TLx  <- ptp:::scale_reg(sval - 0.35, sbMinValX, sbMaxValX, locMinX, locMaxX)                                                                                                     # : : : scale the top-left corner x- value
        TRx  <- ptp:::scale_reg(sval + 0.35, sbMinValX, sbMaxValX, locMinX, locMaxX)                                                                                                     # : : : scale the top-right corner x- value
        BLy  <- BRy <- -1.47                                                                                                                                                             # : : : bottom corner y-locations
        TLy  <- TRy <-  1.47                                                                                                                                                             # : : : top corner y-locations
        temp <- base::data.frame(x = base::c(BLx, TLx, TRx, BRx), y = base::c(BLy, TLy, TRy, BRy), grp = i)                                                                              # : : : data frame for this mapping polygon
        if (base::is.null(MP)) {MP <- temp} else {MP <- base::rbind(MP, temp)}                                                                                                           # : : : store as result or append to the result
      }                                                                                                                                                                                  # : : END IF
    }                                                                                                                                                                                    # : END FOR
  }                                                                                                                                                                                      # END IF
  p <- ggplot2::ggplot(data = pins, mapping = ggplot2::aes(x = x, y = y))                                                                                                                # initialize plot with pins
  p <- p + ggplot2::geom_point(shape = "."   , color = G95, na.rm = T)                                                                                                                   # plot the pins as grey90 on a grey90 background (see internal function `finish`)
  p <- p + ggplot2::annotate(geom = "text"   , x = lX  , y = lY  , label = lL      , color = lC      , hjust = 1       , vjust = 0.5     , fontface = "bold", size = 14 / pt, na.rm = T) # add left-side axis labels
  p <- p + ggplot2::annotate(geom = "text"   , x = LT$x, y = LT$y, label = LT$label, color = LT$color, hjust = LT$hjust, vjust = LT$vjust                   , size = 10 / pt)            # add y-axis and right x-axis tick labels
  p <- p + ggplot2::annotate(geom = "rect"   , color = K   , fill = W   , xmin = PB$x1, xmax = PB$x2, ymin = PB$y1, ymax = PB$y2, linewidth = 0.20, na.rm = T)                           # draw the panel border
  p <- p + ggplot2::annotate(geom = "rect"   , color = W   , fill = X100, xmin = XB$x1, xmax = XB$x2, ymin = XB$y1, ymax = XB$y2, linewidth = 0.15, na.rm = T)                           # add the raw-score label boxes
  p <- p + ggplot2::annotate(geom = "rect"   , color = W   , fill = S100, xmin = SB$x1, xmax = SB$x2, ymin = SB$y1, ymax = SB$y2, linewidth = 0.15, na.rm = T)                           # add the scaled-score label boxes
  p <- p + ggplot2::annotate(geom = "rect"   , color = X100, fill = X50 , xmin = XF$x1, xmax = XF$x2, ymin = XF$y1, ymax = XF$y2, linewidth = 0.15, na.rm = T)                           # add the raw-score frequency columns
  p <- p + ggplot2::annotate(geom = "rect"   , color = S100, fill = S50 , xmin = SF$x1, xmax = SF$x2, ymin = SF$y1, ymax = SF$y2, linewidth = 0.15, na.rm = T)                           # add the scaled-score frequency columns
  p <- p + ggplot2::annotate(geom = "polygon", color = pC, fill = K10, x = MP$x, y = MP$y, group = MP$grp, linewidth = 0.1, na.rm = T)                                                   # add mapping polygons
  p <- p + ggplot2::annotate(geom = "segment", x = TT$x, xend = TT$xend, y = TT$y, yend = TT$yend, color = K, linewidth = 0.25)                                                          # add ticks
  ptp:::polish_plot(p, title = title, blank = T, test = test, sub = sub, border = border, cex = cex)                                                                                     # polish and return the plot
}

#' @encoding UTF-8
#' @family scaling
#' @title Visualize an Item Score Matrix
#' @description Divides the item score matrix \eqn{ X } (given in the argument `X`) into `ni + 1` row bins and column bins and plots the frequency of correct responses in each combination of row and column bins. Makes sense only if known person \eqn{\theta}-parameters were sorted and known item \eqn{b}-parameters were sorted before generating the item score matrix `X`.
#' @param X A person by item matrix of dichotomous item scores.
#' @inheritParams plotting_args
#' @return A `ggplot` plot object.
#' @export
plot_X <- function(test, X, sub = NULL, quiet = F, border = "black", cex = 1) {
  if (!quiet) {ptp::say("Build item scores plot")}                                                                       # user update
  title <- "  Plot of Item Score Matrix"                                                                                 # plot title
  col <- ptp::ptp_colors(1)                                                                                              # first plotting color only
  np <- base::nrow(X)  ;  ni  <- base::ncol(X)                                                                           # person and item counts
  j  <- base::as.vector(base::c(-0.5, base::matrix(base::rep(1:np, ni), ncol = ni           ), np + 0.5))                # index each value of [x] by person + boundary cases
  i  <- base::as.vector(base::c(-0.5, base::matrix(base::rep(1:ni, np), ncol = ni, byrow = T), ni + 0.5))                # index each value of [x] by item + boundary cases
  p  <- base::data.frame(i = base::as.vector(i), j = base::as.vector(j), x = base::c(1, base::as.vector(X), 1))          # store item, person, and item score as a long data frame rather than matrix
  p  <- p[p$x == 1, 1:2]                                                                                                 # select only correct responses (item scores of 1) and remove item score itself
  p  <- ggplot2::ggplot(data = p, mapping = ggplot2::aes(x = i, y = j))                                                  # initialize a plot with the resulting data
  p  <- p + ggplot2::geom_bin_2d(bins = ni + 1)                                                                          # add hex binning geom to the plot with as many bins per axis as there are items to avoid plot artifacts
  p  <- p + ggplot2::scale_fill_gradient(low = "grey95", high = col)                                                     # set the bin count color scale
  p  <- p + ggplot2::scale_x_continuous(expand = ggplot2::expansion())                                                   # don't pad the plotting panel with whitespace
  p  <- p + ggplot2::scale_y_continuous(expand = ggplot2::expansion())                                                   #   ...
  ptp:::polish_plot(p, title = title, sub = sub, x.lab = "θ", y.lab = "frequency", test = test, panel = F, border = border, cex = cex, quiet = quiet)
}

#' @encoding UTF-8
#' @family scaling
#' @title Visualize a Single Scale or Twin Scales
#' @description Functions to visualize several aspects of scales.
#' @param scale A list resulting from a call to \code{\link{sim_scale}} or \code{\link{sim_twin_scale}}.
#' @param twin.scales A list resulting from a call to \code{\link{sim_twin_scales}}.
#' @inheritParams plotting_args
#' @return `plot_scale` returns either `NULL` (when `return = NULL`) or a named list containing a series of `ggplot2` plot objects visualizing various aspects of scale construction (when `return = FALSE`).
#' \cr\cr  `plot_twin_scales` returns either `NULL` (when `return = NULL`) or a named list with elements `$original` and `$twin` each with the result of calling `plot_scale`.
#' @export
plot_scales <- function() {utils::help("plot_test_scales", package = "ptp")}

#' @describeIn plot_scales Visualizes the following aspects of a scale:
#' \itemize{
#'   \item Known (simulated) item and person parameters.
#'   \item Observed item score matrix.
#'   \item Observed total raw scores.
#'   \item Estimated quantities.
#'   \item Relationships among known, observed, and estimated quantities.
#'   \item Mapping of total raw scores to reportable scaled scores.
#' }
#' @export
plot_scale <- function(test, abb, scale, sub = NULL, quiet = F, dir = getwd(), sub.dir = "scaling", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 13.13) {
  if (!quiet) {ptp::say("Build requested plots")}                                                                        # update user
  simSubs   <- ptp::.sub_sim(scale)                                                                                      # build subtitle for plots of simulated (known, observed, and estimated) values
  sclSubs   <- ptp::.sub_scale(scale)                                                                                    # build subtitle for plots involving scaled values
  genMod    <- scale$sim.settings$gen.model                                                                              # data generating model
  fitMod    <- scale$sim.settings$fit.model                                                                              # estimated model
  sclMet    <- scale$scaling.params$scaling.method                                                                       # scaling method
  abb       <- ptp::collapse(abb, ", gen=", genMod, ", fitted=", fitMod, ", scl.met=", sclMet)                           # create the plot file name prefix
  estimates <- scale$estimates                                                                                           # list of named estimated values
  observeds <- scale$observeds                                                                                           # list of named observed values
  knowns    <- scale$knowns                                                                                              # list of named known values
  if (fitMod == "2PL") {                                                                                                 # IF this is a 2PL model, there is no 1-to-1 lookup table, so build an approximatino
    lookup <- tibble::tibble(x = scale$observeds$x, s = scale$estimates$s)                                               # : create lookup tibble with all observed total raw scores and associated reportable scaled scores
    lookup <- lookup[!base::is.na(lookup$x + lookup$s), ]                                                                # : remove any missing values
    lookup <- dplyr::summarize(dplyr::group_by(lookup, x, s), n = dplyr::n())                                            # : group by values of both and get a count for each combination
  } else {lookup <- scale$lookup}                                                                                        # ELSE just get the lookup data frame
  hasT <- "t" %in% base::names(knowns)                                                                                   # identify whether this is for a simulated data set (i.e., has known theta)
  hasA <- "a" %in% base::names(knowns)                                                                                   # identity whether a simulated data set has a-parameters
  mt   <- scale$sim.settings$mt  ;  ma <- scale$sim.settings$ma  ;  mb <- scale$sim.settings$mb                          # means of sampling distributions
  st   <- scale$sim.settings$st  ;  sa <- scale$sim.settings$sa  ;  sb <- scale$sim.settings$sb                          # standard deviations of sampling distributions

  # INTERNAL FUNCTION TO BUILD A SCORE MAP (DONE FOR ALL SCALES)
  MAP <- function() {ptp::say(); base::list(`score.map(x, s)` = ptp::plot_map(test, scale, sub = simSubs, quiet = quiet, border = border, cex = cex))}

  # INTERNAL FUNCTION TO BUILD A VISUALIZATION OF THE ENTIRE ITEM SCORE MATRIX
  XM <- function() {ptp::say(); base::list(`bin.counts(X)` = ptp::plot_X(test, observeds$X, sub = simSubs, quiet = quiet, border = border, cex = cex))}

  # INTERNAL FUNCTIONS TO BUILD DENSITY PLOTS
  # THD = theta-hat density
  # UD  = unprocessed scaled score density
  # TD = known theta density
  # AD = known a-parameter density
  # BD = known b-parameter density
  THD <- function() {ptp::say();            base::list(`density(t-hat)` = ptp::plot_density(test, estimates$t, "θ-hat"                       , title = "Estimated Density of θ-Hat"                   , sub = simSubs, quiet = quiet, border = border, cex = cex))}
  UD  <- function() {ptp::say();            base::list(`density(u)`     = ptp::plot_density(test, estimates$u, "u (unprocessed scaled score)", title = "Esitmated Density of Unprocessed Scaled Score", sub = simSubs, quiet = quiet, border = border, cex = cex))}
  TD  <- function() {ptp::say(); if (hasT) {base::list(`density(t)`     = ptp::plot_density(test,    knowns$t, "θ"                           , title = "Estimated Density of Known θ-Parameters"      , sub = simSubs, quiet = quiet, border = border, cex = cex))} else {NULL}}
  AD  <- function() {ptp::say(); if (hasT) {base::list(`density(a)`     = ptp::plot_density(test,    knowns$a, "a"                           , title = "Estimated Density of Known a-Parameters"      , sub = simSubs, quiet = quiet, border = border, cex = cex))} else {NULL}}
  BD  <- function() {ptp::say(); if (hasT) {base::list(`density(b)`     = ptp::plot_density(test,    knowns$b, "b"                           , title = "Estimated Density of Known b-Parameters"      , sub = simSubs, quiet = quiet, border = border, cex = cex))} else {NULL}}

  # INTERNAL FUNCTIONS TO BUILD NORMALITY PLOTS OF KNOWN VARIABLES
  # TN = PP/QQ plot of known theta normality
  # AN = PP/QQ plot of known a-parameter normality before transformation
  # BN = PP/QQ plot of known b-parameter normality before transformation
  TN <- function() {ptp::say(); if (hasT) {base::list(`pp_qq_normality(t)` = ptp::plot_normality(test, knowns$t0, mt, st, "t", title = "PP QQ Plots for Known θ-Parameters", sub = simSubs, quiet = quiet, border = border, cex = cex))} else {NULL}}
  AN <- function() {ptp::say(); if (hasA) {base::list(`pp_qq_normality(a)` = ptp::plot_normality(test, knowns$a0, ma, sa, "a", title = "PP QQ Plots for Known a-Parameters", sub = simSubs, quiet = quiet, border = border, cex = cex))} else {NULL}}
  BN <- function() {ptp::say(); if (hasT) {base::list(`pp_qq_normality(b)` = ptp::plot_normality(test, knowns$b0, mb, sb, "b", title = "PP QQ Plots for Known b-Parameters", sub = simSubs, quiet = quiet, border = border, cex = cex))} else {NULL}}

  # INTERNAL FUNCTIONS TO BUILD FREQUENCY COLUMN PLOTS OF ESTIMATED VARIABLES
  # XF = frequency bar chart of total raw scores
  # TF = frequency bar chart of discrete-valued theta-hat (1PL)
  # UF = frequency bar chart of discrete-valued unprocessed scaled score (1PL, ETX)
  # SF = frequency bar chart of reportable scaled scores
  # EF = frequency bar chart of discrete-valued expected theta hat at x (ETX)
  XF <- function() {ptp::say(); base::list(`frequency(x)`     = ptp::plot_column(test, lookup$x, "x (total raw score)"         , title = "Frequency Distribution of Total Raw Scores"             , sub = simSubs, n = lookup$n, quiet = quiet, border = border, cex = cex))}
  TF <- function() {ptp::say(); base::list(`frequency(t-hat)` = ptp::plot_column(test, lookup$t, "θ-hat"                       , title = "Frequency Distribution of θ-Hat"                        , sub = simSubs, n = lookup$n, quiet = quiet, border = border, cex = cex))}
  UF <- function() {ptp::say(); base::list(`frequency(u)`     = ptp::plot_column(test, lookup$u, "u (unprocessed scaled score)", title = "Frequency Distribution of Unprocess Scaled Scores"      , sub = sclSubs, n = lookup$n, quiet = quiet, border = border, cex = cex))}
  SF <- function() {ptp::say(); base::list(`frequency(s)`     = ptp::plot_column(test, lookup$s, "s (reportable scaled score)" , title = "Frequency Distribution of Reportable Scaled Scores"     , sub = sclSubs, n = lookup$n, quiet = quiet, border = border, cex = cex))}
  EF <- function() {ptp::say(); base::list(`frequency(e)`     = ptp::plot_column(test, lookup$e, "E(θ | x)"                    , title = "Frequency Distribution of Expected θ at Total Raw Score", sub = simSubs, n = lookup$n, quiet = quiet, border = border, cex = cex))}

  # INTERNAL FUNCTIONS TO BUILD SCATTERPLOTS OF KNOWN VARIABLES VS THEIR ESTIMATED COUNTERPARTS
  # TT = known theta vs. theta-hat busy scatterplot
  # aa = known a versus a-hat clean scatterplot
  # bb = known b versus b-hat clean scatterplot
  # ab = known b versus known a clean scatterplot
  TT <- function() {ptp::say(); if (hasT) {base::list(`scatter(t, t-hat)` = ptp::plot_busy( test, knowns$t, estimates$t, "θ", "θ-hat", title = "Relationship of Known θ and θ-Hat"        , sub = simSubs, quiet = quiet, border = border, cex = cex, identity = T))} else {NULL}}
  aa <- function() {ptp::say(); if (hasA) {base::list(`scatter(a, a-hat)` = ptp::plot_clean(test, knowns$a, estimates$a, "a", "a-hat", title = "Relationship of Known a and a-Hat"        , sub = simSubs, quiet = quiet, border = border, cex = cex, identity = T))} else {NULL}}
  bb <- function() {ptp::say(); if (hasT) {base::list(`scatter(b, b-hat)` = ptp::plot_clean(test, knowns$b, estimates$b, "b", "b-hat", title = "Relationship of Known b and b-Hat"        , sub = simSubs, quiet = quiet, border = border, cex = cex, identity = T))} else {NULL}}
  ab <- function() {ptp::say(); if (hasA) {base::list(`scatter(a, b)`     = ptp::plot_clean(test, knowns$b,    knowns$a, "b", "a"    , title = "Relationship of Known a- and b-Parameters", sub = simSubs, quiet = quiet, border = border, cex = cex              ))} else {NULL}}

  # INTERNAL FUNCTIONS TO BUILD SCATTERPLOTS OF TWO VARIABLES FROM THE SCORE LOOKUP TABLE
  # es = E(theta-hat|x)           vs. reportable scaled score
  # eu = E(theta-hat|x)           vs. unprocessed scaled score
  # ts = theta-hat                vs. reportable scaled score
  # tu = theta-hat                vs. unprocessed scaled score
  # us = unprocessed scaled score vs. reportable scaled score
  # xe = total raw score          vs. E(theta-hat|x)
  # xs = total raw score          vs. reportable scaled score
  # xt = total raw score          vs. theta-hat
  # xu = total raw score          vs. unprocesse scaled score
  es <- function() {ptp::say(); base::list(`scatter(e, x)`     = ptp::plot_clean(test, lookup$e, lookup$s, "E(θ | x)"                    , "s (reportable scaled score)" , title = "Relationship of E(θ | x) and Reportable Scaled Score"        , sub = sclSubs, quiet = quiet, border = border, cex = cex))}
  eu <- function() {ptp::say(); base::list(`scatter(e, x)`     = ptp::plot_clean(test, lookup$e, lookup$u, "E(θ | x)"                    , "u (unprocessed scaled score)", title = "Relationship of E(θ | x) and Unprocessed Scaled Score"       , sub = sclSubs, quiet = quiet, border = border, cex = cex))}
  ts <- function() {ptp::say(); base::list(`scatter(t-hat, s)` = ptp::plot_clean(test, lookup$t, lookup$s, "θ-hat"                       , "s (reportable scaled score)" , title = "Relationship of θ-hat and Reportable Scaled Score"           , sub = sclSubs, quiet = quiet, border = border, cex = cex))}
  tu <- function() {ptp::say(); base::list(`scatter(t-hat, u)` = ptp::plot_clean(test, lookup$t, lookup$u, "θ-hat"                       , "u (unprocessed scaled score)", title = "Relationship of θ-hat and Unprocessed Scaled Score"          , sub = sclSubs, quiet = quiet, border = border, cex = cex))}
  us <- function() {ptp::say(); base::list(`scatter(u, s)`     = ptp::plot_clean(test, lookup$u, lookup$s, "u (unprocessed scaled score)", "s (reportable scaled score)" , title = "Relationship of Unprocessed Scaled Score and "               , sub = sclSubs, quiet = quiet, border = border, cex = cex))}
  xe <- function() {ptp::say(); base::list(`scatter(x, e), x)` = ptp::plot_clean(test, lookup$x, lookup$e, "x (total raw score)"         , "E(θ | x)"                    , title = "Relationship of Total Raw Score and E(θ | x)"                , sub = simSubs, quiet = quiet, border = border, cex = cex))}
  xs <- function() {ptp::say(); base::list(`scatter(x, s)`     = ptp::plot_clean(test, lookup$x, lookup$s, "x (total raw score)"         , "s (reportable scaled score)" , title = "Relationship of Total Raw Score and Reportable Scaled Score" , sub = sclSubs, quiet = quiet, border = border, cex = cex))}
  xt <- function() {ptp::say(); base::list(`scatter(x, t-hat)` = ptp::plot_clean(test, lookup$x, lookup$t, "x (total raw score)"         , "θ-hat"                       , title = "Relationship of Total Raw Score and θ-hat"                   , sub = simSubs, quiet = quiet, border = border, cex = cex))}
  xu <- function() {ptp::say(); base::list(`scatter(x, u)`     = ptp::plot_clean(test, lookup$x, lookup$u, "x (total raw score)"         , "u (unprocessed scaled score)", title = "Relationship of Total Raw Score and Unprocessed Scaled Score", sub = sclSubs, quiet = quiet, border = border, cex = cex))}

  # INTERNAL FUNCTIONS TO BUILD SCATTERPLOTS OF TWO VARIABLES FROM ALL PERSON ESTIMATES (ONE VARIABLE MUST BE CONTINUOUS)
  # TE = theta-hat                vs. E(theta-hat|x)
  # TS = theta-hat                vs. reportable scaled score
  # TU = theta-hat                vs. unprocessed scaled score
  # US = unprocessed scaled score vs. reportable scaled score
  # XT = total raw score          vs. theta-hat
  # XU = total raw score          vs. unprocessed scaled score
  # XS = total raw score          vs. reportable scaled score
  TE <- function() {ptp::say(); base::list(`scatter(t-hat, e)` = ptp::plot_busy(test, estimates$t, estimates$e, "θ-hat"                       , "E(θ-hat | x)"                , title = "Relationship of θ-hat and E(θ | x)"                          , sub = sclSubs, quiet = quiet, border = border, cex = cex))}
  TS <- function() {ptp::say(); base::list(`scatter(t-hat, s)` = ptp::plot_busy(test, estimates$t, estimates$s, "θ-hat"                       , "s (reportable scaled score)" , title = "Relationship of θ-hat and Reportable Scaled Score"           , sub = sclSubs, quiet = quiet, border = border, cex = cex))}
  TU <- function() {ptp::say(); base::list(`scatter(t-hat, u)` = ptp::plot_busy(test, estimates$t, estimates$u, "θ-hat"                       , "u (unprocessed scaled score)", title = "Relationship of θ-hat and Unprocessed Scaled Score"          , sub = sclSubs, quiet = quiet, border = border, cex = cex))}
  US <- function() {ptp::say(); base::list(`scatter(u, s)`     = ptp::plot_busy(test, estimates$u, estimates$s, "u (unprocessed scaled score)", "s (reportable scaled score)" , title = "Relationship of Unprocessed and Reportable Scaled Scores"    , sub = sclSubs, quiet = quiet, border = border, cex = cex))}
  XT <- function() {ptp::say(); base::list(`scatter(x, t-hat)` = ptp::plot_busy(test, observeds$x, estimates$t, "x (total raw score)"         , "θ-hat"                       , title = "Relationship of Total Raw Score and θ-hat"                   , sub = simSubs, quiet = quiet, border = border, cex = cex))}
  XU <- function() {ptp::say(); base::list(`scatter(x, u)`     = ptp::plot_busy(test, observeds$x, estimates$u, "x (total raw score)"         , "u (unprocessed scaled score)", title = "Relationship of Total Raw Score and Unprocessed Scaled Score", sub = sclSubs, quiet = quiet, border = border, cex = cex))}
  XS <- function() {ptp::say(); base::list(`scatter(x, s)`     = ptp::plot_busy(test, observeds$x, estimates$s, "x (total raw score)"         , "s (reportable scaled score)" , title = "Relationship of Total Raw Score and Reportable Scaled Score" , sub = sclSubs, quiet = quiet, border = border, cex = cex))}

  # BUILD A LIST OF PLOTS APPROPRIATE FOR THE UNDERLYING SCORE SCALE
  if      (fitMod == "CTT") {fitPlots <- base::c(XM(), XF(), SF(), xu(), xs(), us(), UF())}
  else if (fitMod == "1PL") {fitPlots <- base::c(XM(), XF(), SF(), xu(), xs(), us(), UF(), TD(), TN(), TF() , BD(), BN(), TT(), bb(), xt(), tu(), ts())}
  else if (fitMod == "2PL") {fitPlots <- base::c(XM(), XF(), SF(), XU(), XS(), US(), UD(), TD(), TN(), THD(), BD(), BN(), TT(), bb(), XT(), TU(), TS(), AD(), AN(), aa(), ab())}
  else if (fitMod == "ETX") {fitPlots <- base::c(XM(), XF(), SF(), xu(), xs(), us(), UF(), TD(), TN(), EF() , BD(), BN(), TT(), bb(), xe(), eu(), es(), AD(), AN(), aa(), ab(), TE())}
  scoreMap <- MAP()

  # PROCESS THE LIST OF PLOTS
  ptp::process_plots(fitPlots, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w    , dev = dev, dpi = dpi, quiet = quiet)
  ptp::process_plots(scoreMap, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = map.w, dev = dev, dpi = dpi, quiet = T    )

}

#' @describeIn plot_scales Plots twin scales (see \code{\link{sim_twin_scales}}) by:
#' \itemize{
#'   \item Calling `plot_scale` for the original scale `scales$original` (with `"original"` prefixed to the file name if `save = TRUE`).
#'   \item Calling `plot_scale` for the original scale `scales$twin` (with `"twin"` prefixed to the file name if `save = TRUE`).
#' }
#' @export
plot_twin_scales <- function(test, abb, scales, quiet = F, dir = getwd(), sub.dir = "Scaling", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 13.13) {
  caller <- caller(); say(caller, ", test = ", test, ", abb = ", abb)
  if (!quiet) {ptp::say("ORIGINAL SCALE")};  ptp::plot_scale(ptp::p0("Form A of ", test), ptp::p0("Form A of ", abb), scales$original, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
  if (!quiet) {ptp::say("TWIN SCALE"    )};  ptp::plot_scale(ptp::p0("Form B of ", test), ptp::p0("Form A of ", abb), scales$twin    , quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi, map.w = map.w)
}
