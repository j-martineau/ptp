#' @encoding UTF-8
#' @family plots
#' @family scaling
#' @title Visualize the Mapping of Total Raw Scores and Reportable Scaled Scores
#' @param scale List resulting from a call to a \code{\link{sim_ctt}}, \code{\link{sim_one}}, \code{\link{sim_exp}}, or \code{\link{sim_pat}} function.
#' @param col.x A color representation. The color to use for plotting total raw scores.
#' @param col.s A color representation. The color to use for plotting scaled scores.
#' @inheritParams polish_plot
#' @return A `ggplot` plot object.
#' @export
plot_map <- function(scale, sub = NULL, cap = NULL, border = "black", cex = 1, col.x = "darkblue", col.s = "darkorange3") {

  K      <- "black"  ;  K10 <- scales::alpha(K, 0.10)    ;  K50  <- scales::alpha(K, 0.50)  ;  G95 <- "grey95"  ;  W   <- "white"                           # color abbreviations for convenience
  X100   <- col.x    ;  X50 <- scales::alpha(100, 0.50)  ;  S100 <- col.s                   ;  S50 <- scales::alpha(S100, 0.50)                             #   ...
  pt     <- ggplot2::.pt                                                                                                                                    # divisor for converting ggplot text/label geoms to point size rather than native
  l      <- ptp:::plot_labs()                                                                                                                               # get the named list of plotting labels
  lab    <- base::paste0("  ", l$MAP)                                                                                                                       # title for this plot (add non-breaking spaces to move away from right edge)
  mod    <- scale$settings$model                                                                                                                            # estimated model
  is2PL  <- mod == "2PL"                                                                                                                                    # whether this is pattern-theta, expected theta, and 1PL theta
  if (is2PL) {                                                                                                                                              # IF so
    lookup <- tibble::tibble(x = scale$observeds$x, s = scale$estimates$s)                                                                                  # : build a lookup table from large vectors
    lookup <- lookup[!base::is.na(lookup$x + lookup$s), ]                                                                                                   # : remove cases with missing values
    lookup <- dplyr::group_by(lookup, x, s)                                                                                                                 # : group by both variables
    lookup <- dplyr::summarize(lookup, n = dplyr::n())                                                                                                      # : to get a count of each combination
  } else {                                                                                                                                                  # ELSE
    lookup <- base::data.frame(x = scale$lookup$x, s = scale$lookup$s, n = scale$lookup$n)                                                                  # : get only the needed variables from the existing lookup table
    lookup <- dplyr::group_by(lookup, x, s)                                                                                                                 # : group by total raw score and reportable scaled score
    lookup <- dplyr::summarize(lookup, n = sum(n, na.rm = T))                                                                                               # : sum the n counts for each group
  }                                                                                                                                                         # END IF
  lookup <- dplyr::ungroup(lookup, x, s)                                                                                                                    # ungroup the lookup table

  nX     <- base::data.frame(x = lookup$x, n = lookup$n)  ;  nS     <- base::data.frame(s = lookup$s, n = lookup$n)                                         # [x] and [s] frequency data frames (may have duplicate [x] or [s] values)
  nX     <- dplyr::group_by(nX, x)                        ;  nS     <- dplyr::group_by(nS, s)                                                               # group by the variable to be plotted
  nX     <- dplyr::summarize(nX, n = sum(n))              ;  nS     <- dplyr::summarize(nS, n = sum(n))                                                     # sum their n-counts
  nX     <- dplyr::ungroup(nX)                            ;  nS     <- dplyr::ungroup(nS)                                                                   # ungroup the frequency data frames

  for (i in 1:base::nrow(nS)) {                                                                                                                             # FOR EACH reportable scaled score
    sval <- nS$s[i]                                                                                                                                         # : get the reportable scaled score value
    nvals <- lookup$n[lookup$s == sval]                                                                                                                     # : get the matching rows of lookup table counts
    nS$n[i] <- base::sum(nvals, na.rm = T)                                                                                                                  # : sum and store the matching counts
  }                                                                                                                                                         # END FOR

  # Plotting values (unscaled) and locations (scaled to plot axis limits)
  locMinX    <-  0                                 ;  locMaxX    <-  1                                                                                      # the absolute min and max x-axis locations (used to scale all other x-axis values)
  xbLocMinY  <- -2                                 ;  xbLocMaxY  <- -1.5                                                                                    # absolute locations of bottom and top of raw score boxes (where raw score labels would go if labeled)
  xbMinValX  <- -0.5                               ;  xbMaxValX  <-  base::max(nX$x, na.rm = T) + 0.5                                                       # subtract 0.5 from raw score = 0 for the left edge of leftmost box, add 0.5 to raw score = max for the right edge of rightmost box
  xbValsX1   <-  nX$x - 0.5                        ;  xbValsX2   <-  nX$x + 0.5                                                                             # subtract 0.5 from each raw score to get its box's left edge, add 0.5 to each raw score to get its box's right edge
  sbLocMinY  <-  1.5                               ;  sbLocMaxY  <-  2                                                                                      # absolute locations of bottom and top of scaled score boxes (where scaled score labels would go if labeled)
  sbMinValX  <-  base::min(nS$s, na.rm = T) - 0.5  ;  sbMaxValX  <-  base::max(nS$s, na.rm = T) + 0.5                                                       # subtract 0.5 from scaled score = min for the left edge of leftmost box, add 0.5 to scaled score = max for the right edge of rightmost box
  sbValsX1   <-  nS$s - 0.5                        ;  sbValsX2   <-  nS$s + 0.5                                                                             # subtract 0.5 from each scaled score to get its box's left edge, add 0.5 to each scaled score to get its box's right edge
  xfLocMinY  <- -8                                 ;  xfLocMaxY  <- -2.03                                                                                   # minimum and maximum absolute y-axis locations for raw score frequencies columns/bars
  xfMinValY  <- -base::max(nX$n, na.rm = T)        ;  xfMaxValY  <-  0                                                                                      # minimum value for raw score frequencies is the negative of its max frequency (to invert the column chart), maximum value is zero frequency
  xfValsX1   <-  nX$x - 0.5                        ;  xfValsX2   <-  nX$x + 0.5                                                                             # subtract 0.5 from each raw score with non-zero frequency for left edge of column; add 0.5 for right edges
  xfValsY1   <- -nX$n                              ;  xfValsY2   <-  0                                                                                      # take the negative of each raw score frequency to invert column chart as the minimum column y-value; 0 as max column y-value
  sfLocMinY  <-  2.03                              ;  sfLocMaxY  <-  8                                                                                      # minimum and maximum absolute y-axis locations for scaled score frequencies columns/bars
  sfMinValY  <-  0                                 ;  sfMaxValY  <-  base::max(nS$n, na.rm = T)                                                             # minimum value for scaled score frequencies is zero; maximum value of scaled score frequency
  sfValsX1   <-  nS$s - 0.5                        ;  sfValsX2   <-  nS$s + 0.5                                                                             # subtract 0.5 from each scaled score with non-zero frequency for left edge of column; add 0.5 for right edges
  sfValsY1   <-  0                                 ;  sfValsY2   <-  nS$n                                                                                   # zero is minimum y-value for each scaled score column; its frequency is its maximum y-value for each column
  lft        <- -0.25                              ;  rgt        <-  1.03                                                                                   # leftmost and rightmost x-axis locations (bounds on x-axis with pad of 3/100 of range on either side)
  bot        <- -8.48                              ;  top        <-  8.48                                                                                   # bottommost and topmost y-axis locations (bounds on y-axis with pad of 3/100 of range on either side)
  RngLocX    <-  1                                 ;  RngLocY    <-  sfLocMaxY - xfLocMinY
  borderX1   <- -0.005                             ;  borderY1   <-  xfLocMinY - 0.05 * RngLocY                                                             # left and bottom edges locations of panel border
  borderX2   <-  1.005                             ;  borderY2   <-  sfLocMaxY + 0.05 * RngLocY                                                             # right and top edge locations of panel border
  xTickY1    <-  borderY1 - 0.015 * RngLocY        ;  xTickY2    <-  borderY1
  sTickY1    <-  borderY2                          ;  sTickY2    <-  borderY2 + 0.015 * RngLocY
  yTickX1    <-  borderX2                          ;  yTickX2    <-  borderX2 + 0.007 * RngLocX
  xLabY      <-  borderY1 - 0.025 * RngLocY        ;  sLabY      <-  borderY2 + 0.025 * RngLocY
  yLabX      <-  borderX2 + 0.015 * RngLocX

  # Plotting data frames
  PB <- tibble::tibble(x1 = borderX1, x2 = borderX2, y1 = borderY1, y2 = borderY2)                                                                          # DF for panel border
  XB <- tibble::tibble(                                                                                                                                     # DF for raw score boxes
    x1 = ptp:::scale_reg(xbValsX1, xbMinValX, xbMaxValX, locMinX, locMaxX),                                                                                 #  scale left edges to the [0, 1] interval for all x-axis locations
    x2 = ptp:::scale_reg(xbValsX2, xbMinValX, xbMaxValX, locMinX, locMaxX),                                                                                 #  scale right edges...
    y1 = xbLocMinY,                                                                                                                                         #  bottom edges do not need scaling
    y2 = xbLocMaxY                                                                                                                                          #  top edges do not need scaling
  )                                                                                                                                                         # END DF
  SB <- tibble::tibble(                                                                                                                                     # DF for scaled score boxes
    x1 = ptp:::scale_reg(sbValsX1, sbMinValX, sbMaxValX, locMinX, locMaxX),                                                                                 #  scale left edges to the [0, 1] interval for x-axis locations
    x2 = ptp:::scale_reg(sbValsX2, sbMinValX, sbMaxValX, locMinX, locMaxX),                                                                                 #  scale right edges...
    y1 = sbLocMinY,                                                                                                                                         #  bottom edges do not need scaling
    y2 = sbLocMaxY                                                                                                                                          #  top edges do not need scaling
  )                                                                                                                                                         # END DF
  XF <- tibble::tibble(                                                                                                                                     # DF for raw score frequency columns
    x1 = ptp:::scale_reg(xfValsX1, xbMinValX, xbMaxValX, locMinX  , locMaxX  ),                                                                             #  scale left edges
    x2 = ptp:::scale_reg(xfValsX2, xbMinValX, xbMaxValX, locMinX  , locMaxX  ),                                                                             #  scale right edges
    y1 = ptp:::scale_reg(xfValsY1, xfMinValY, xfMaxValY, xfLocMinY, xfLocMaxY),                                                                             #  scale bottom edges
    y2 = ptp:::scale_reg(xfValsY2, xfMinValY, xfMaxValY, xfLocMinY, xfLocMaxY)                                                                              #  scale top edges
  )                                                                                                                                                         # END DF
  SF <- tibble::tibble(                                                                                                                                     # DF for scaled score frequency columns
    x1 = ptp:::scale_reg(sfValsX1, sbMinValX, sbMaxValX, locMinX  , locMaxX  ),                                                                             #  scale left edges
    x2 = ptp:::scale_reg(sfValsX2, sbMinValX, sbMaxValX, locMinX  , locMaxX  ),                                                                             #  scale right edges
    y1 = ptp:::scale_reg(sfValsY1, sfMinValY, sfMaxValY, sfLocMinY, sfLocMaxY),                                                                             #  scale bottom edges
    y2 = ptp:::scale_reg(sfValsY2, sfMinValY, sfMaxValY, sfLocMinY, sfLocMaxY)                                                                              #  scale top edges
  )                                                                                                                                                         # END DF

  # axis grid and label data frames
  xLabs   <- base::pretty(nX$x            , 10)  ;  xLabs  <-  xLabs[xLabs  >= 0         & xLabs  <=  xbMaxValX]                                            # raw score x-axis labels
  sLabs   <- base::pretty(nS$s            , 10)  ;  sLabs  <-  sLabs[sLabs  >= sbMinValX & sLabs  <=  sbMaxValX]                                            # scaled score x-axis labels
  xfLabs  <- base::pretty(base::c(0, nX$n),  5)  ;  xfLabs <- xfLabs[xfLabs >= 0         & xfLabs <= -xfMinValY]                                            # raw score frequency y-axis labels
  sfLabs  <- base::pretty(base::c(0, nS$n),  5)  ;  sfLabs <- sfLabs[sfLabs >= 0         & sfLabs <=  sfMaxValY]                                            # scaled score frequency y-axis labels
  xLocsX  <- ptp:::scale_reg( xLabs , xbMinValX, xbMaxValX, locMinX  , locMaxX  )                                                                           # x locations for raw score x-axis ticks
  sLocsX  <- ptp:::scale_reg( sLabs , sbMinValX, sbMaxValX, locMinX  , locMaxX  )                                                                           # x locations for scaled-score x-axis ticks
  xfLocsY <- ptp:::scale_reg(-xfLabs, xfMinValY, xfMaxValY, xfLocMinY, xfLocMaxY)                                                                           # y locations for raw score frequency y-axis ticks
  sfLocsY <- ptp:::scale_reg( sfLabs, sfMinValY, sfMaxValY, sfLocMinY, sfLocMaxY)                                                                           # y locations for raw score frequency y-axis ticks

  XT  <- tibble::tibble(x = xLocsX , xend = x      , y = xTickY1, yend = xTickY2)                                                                           # raw score ticks tibble
  ST  <- tibble::tibble(x = sLocsX , xend = x      , y = sTickY1, yend = sTickY2)                                                                           # scaled score ticks tibble
  XFT <- tibble::tibble(x = yTickX1, xend = yTickX2, y = xfLocsY, yend = y      )                                                                           # raw score frequency ticks tibble
  SFT <- tibble::tibble(x = yTickX1, xend = yTickX2, y = sfLocsY, yend = y      )                                                                           # scaled score frequency ticks tibble
  TT  <- base::rbind(XT, ST, XFT, SFT)                                                                                                                      # ticks tibble

  XL  <- tibble::tibble(x = xLocsX, y = xLabY  , label = xLabs , color = X100, hjust = 0.5, vjust = 1.0)                                                    # raw score grid labels tibble
  SL  <- tibble::tibble(x = sLocsX, y = sLabY  , label = sLabs , color = S100, hjust = 0.5, vjust = 0.0)                                                    # scaled score grid labels tibble
  XFL <- tibble::tibble(x = yLabX , y = xfLocsY, label = xfLabs, color = X100, hjust = 0.0, vjust = 0.5)                                                    # raw score frequency grid labels tibble
  SFL <- tibble::tibble(x = yLabX , y = sfLocsY, label = sfLabs, color = S100, hjust = 0.0, vjust = 0.5)                                                    # scaled score frequency grid labels tibble
  LT  <- base::rbind(XL, SL, XFL, SFL)                                                                                                                      # labels tibble for x axes

  # Labels and plotting locations
  lX <- 0                                                                                                                                                   # x location of plotting labels for raw and scaled scores
  lY <- base::c(-4.5 , -1.75 , 0    , 1.75 , 4.5 )                                                                                                          # y locations of plotting labels for raw and scaled scores
  lL <- base::c( l$mf,  l$mrs, l$map, l$mss, l$mf)                                                                                                          # labels to be plotted
  lC <- base::c( X100,  X100 , K    , S100 , S100)                                                                                                          # colors of plotted labels
  pC <- ptp::fork(is2PL, NA, K50)                                                                                                                           # polygon colors (none for pattern-scored.)
  pins <- base::data.frame(x = base::c(lft, rgt), y = base::c(bot, top))                                                                                    # data frame for plotting invisible dots at anchor points

  # Plotting data frame for raw to scaled score mapping
  MP <- NULL                                                                                                                                                # initialize the data frame
  if (is2PL) {                                                                                                                                              # IF not a one-to-one lookup table
    xvals <- base::unique(lookup$x[!base::is.na(lookup$x)])                                                                                                 # get all unique, raw score values
    for (xval in xvals) {                                                                                                                                   # : FOR each raw score value
      index <- base::which(lookup$x == xval)                                                                                                                # : : index matching values from the lookup table
      if (base::length(index) > 0) {                                                                                                                        # : : IF there are any
        sMin <- base::min(lookup$s[index], na.rm = T)                                                                                                       # : : : get the minimum associated reportable scaled score
        sMax <- base::max(lookup$s[index], na.rm = T)                                                                                                       # : : : get the maximum associated reportable scaled score
        BLx  <- ptp:::scale_reg(xval - 0.35, xbMinValX, xbMaxValX, locMinX, locMaxX)                                                                        # : : : scale the bottom-left corner x- value
        BRx  <- ptp:::scale_reg(xval + 0.35, xbMinValX, xbMaxValX, locMinX, locMaxX)                                                                        # : : : scale the bottom-right corner x- value
        TLx  <- ptp:::scale_reg(sMin - 0.35, sbMinValX, sbMaxValX, locMinX, locMaxX)                                                                        # : : : scale the top-left corner x- value
        TRx  <- ptp:::scale_reg(sMax + 0.35, sbMinValX, sbMaxValX, locMinX, locMaxX)                                                                        # : : : scale the top-right corner x- value
        BLy  <- BRy <- -1.47                                                                                                                                # : : : bottom corner y-locations
        TLy  <- TRy <-  1.47                                                                                                                                # : : : top corner y-locations
        temp <- base::data.frame(x = base::c(BLx, TLx, TRx, BRx), y = base::c(BLy, TLy, TRy, BRy), grp = xval)                                              # : : : data frame for this mapping polygon
        if (base::is.null(MP)) {MP <- temp} else {MP <- base::rbind(MP, temp)}                                                                              # : : : store as result or append to the result
      }                                                                                                                                                     # : : END IF
    }                                                                                                                                                       # : END FOR
  } else {                                                                                                                                                  # ELSE
    svals <- lookup$s[!base::is.na(lookup$s)]                                                                                                               # : get non-NA scaled score values
    ns <- base::length(svals)                                                                                                                               # : the number of reportable scaled score values
    for (i in 1:ns) {                                                                                                                                       # : FOR each scaled score value
      sval <- svals[i]                                                                                                                                      # : : get its value
      xvals <- lookup$x[lookup$s == sval]                                                                                                                   # : : get matching raw score values
      if (base::length(xvals) > 0) {                                                                                                                        # : : IF there are any
        xmin <- base::min(xvals, na.rm = T)                                                                                                                 # : : : get the min raw score value
        xmax <- base::max(xvals, na.rm = T)                                                                                                                 # : : : get the max raw score value
        BLx  <- ptp:::scale_reg(xmin - 0.35, xbMinValX, xbMaxValX, locMinX, locMaxX)                                                                        # : : : scale the bottom-left corner x- value
        BRx  <- ptp:::scale_reg(xmax + 0.35, xbMinValX, xbMaxValX, locMinX, locMaxX)                                                                        # : : : scale the bottom-right corner x- value
        TLx  <- ptp:::scale_reg(sval - 0.35, sbMinValX, sbMaxValX, locMinX, locMaxX)                                                                        # : : : scale the top-left corner x- value
        TRx  <- ptp:::scale_reg(sval + 0.35, sbMinValX, sbMaxValX, locMinX, locMaxX)                                                                        # : : : scale the top-right corner x- value
        BLy  <- BRy <- -1.47                                                                                                                                # : : : bottom corner y-locations
        TLy  <- TRy <-  1.47                                                                                                                                # : : : top corner y-locations
        temp <- base::data.frame(x = base::c(BLx, TLx, TRx, BRx), y = base::c(BLy, TLy, TRy, BRy), grp = i)                                                 # : : : data frame for this mapping polygon
        if (base::is.null(MP)) {MP <- temp} else {MP <- base::rbind(MP, temp)}                                                                              # : : : store as result or append to the result
      }                                                                                                                                                     # : : END IF
    }                                                                                                                                                       # : END FOR
  }                                                                                                                                                         # END IF

  # Build the plot
  p <- ggplot2::ggplot(data = pins, mapping = ggplot2::aes(x = x, y = y))                                                                                      # initialize plot with pins
  p <- p + ggplot2::geom_point(shape = "."   , color = G95, na.rm = T)                                                                                         # plot the pins as grey90 on a grey90 background (see internal function `finish`)
  p <- p + ggplot2::annotate(geom = "text"   , x = lX, y = lY, label = lL, color = lC, hjust = 1, vjust = 0.5, fontface = "bold", size = 14 / pt, na.rm = T)   # add left-side axis labels
  p <- p + ggplot2::annotate(geom = "text"   , x = LT$x, y = LT$y, label = LT$label, color = LT$color, hjust = LT$hjust, vjust = LT$vjust, size = 10 / pt)     # add y-axis and right x-axis tick labels
  p <- p + ggplot2::annotate(geom = "rect"   , color = K   , fill = W   , xmin = PB$x1, xmax = PB$x2, ymin = PB$y1, ymax = PB$y2, linewidth = 0.2, na.rm = T)  # draw the panel border
  p <- p + ggplot2::annotate(geom = "rect"   , color = W   , fill = X100, xmin = XB$x1, xmax = XB$x2, ymin = XB$y1, ymax = XB$y2, linewidth = 0.15, na.rm = T) # add the raw-score label boxes
  p <- p + ggplot2::annotate(geom = "rect"   , color = W   , fill = S100, xmin = SB$x1, xmax = SB$x2, ymin = SB$y1, ymax = SB$y2, linewidth = 0.15, na.rm = T) # add the scaled-score label boxes
  p <- p + ggplot2::annotate(geom = "rect"   , color = X100, fill = X50 , xmin = XF$x1, xmax = XF$x2, ymin = XF$y1, ymax = XF$y2, linewidth = 0.15, na.rm = T) # add the raw-score frequency columns
  p <- p + ggplot2::annotate(geom = "rect"   , color = S100, fill = S50 , xmin = SF$x1, xmax = SF$x2, ymin = SF$y1, ymax = SF$y2, linewidth = 0.15, na.rm = T) # add the scaled-score frequency columns
  p <- p + ggplot2::annotate(geom = "polygon", color = pC, fill = K10, x = MP$x, y = MP$y, group = MP$grp, linewidth = 0.1, na.rm = T)                         # add mapping polygons
  p <- p + ggplot2::annotate(geom = "segment", x = TT$x, xend = TT$xend, y = TT$y, yend = TT$yend, color = K, linewidth = 0.25)                                # add ticks
  p <- ptp:::polish_plot(p, lab = lab, blank = T, sub = sub, border = border, cex = cex)
}

#' @encoding UTF-8
#' @family plots
#' @family scaling
#' @title Visualize the Item Score Matrix
#' @description Divides the item score matrix \eqn{ X } (given in the argument `X`) into `ni + 1` row bins and column bins and plots the frequency of correct responses in each combination of row and column bins. Makes sense only if known person \eqn{\theta}-parameters were sorted and known item \eqn{b}-parameters were sorted before generating the item score matrix `X`.
#' @param X A person by item matrix of dichotomous item scores.
#' @param col A color representation for filling the combined person-item bins according to count of correct responses.
#' @inheritParams polish_plot
#' @return A `ggplot` plot object.
#' @export
plot_X <- function(X, lab, x.lab, y.lab, sub = NULL, cap = NULL, border = "black", cex = 1, col = "darkblue") {
  np <- base::nrow(X)  ;  ni  <- base::ncol(X)  ;                                                                        # person and item counts
  j  <- base::as.vector(base::c(-0.5, base::matrix(base::rep(1:np, ni), ncol = ni           ), np + 0.5))                # index each value of [x] by person + boundary cases
  i  <- base::as.vector(base::c(-0.5, base::matrix(base::rep(1:ni, np), ncol = ni, byrow = T), ni + 0.5))                # index each value of [x] by item + boundary cases
  p  <- base::data.frame(i = base::as.vector(i), j = base::as.vector(j), x = base::c(1, base::as.vector(X), 1))          # store item, person, and item score as a long data frame rather than matrix
  p  <- p[p$x == 1, 1:2]                                                                                                 # select only correct responses (item scores of 1) and remove item score itself
  p  <- ggplot2::ggplot(data = p, mapping = ggplot2::aes(x = i, y = j))                                                  # initialize a plot with the resulting data
  p  <- p + ggplot2::geom_bin_2d(bins = ni + 1)                                                                          # add hex binning geom to the plot with as many bins per axis as there are items to avoid plot artifacts
  p  <- p + ggplot2::scale_fill_gradient(low = "grey95", high = col)                                                     # set the bin count color scale
  p  <- p + ggplot2::scale_x_continuous(expand = ggplot2::expansion())                                                   # don't pad the plotting panel with whitespace
  p  <- p + ggplot2::scale_y_continuous(expand = ggplot2::expansion())                                                   #   ...
  p  <- ptp:::polish_plot(p, lab = lab, sub = sub, x.lab = x.lab, y.lab = y.lab, cap = cap, panel = F, border = border, cex = cex)
}

#' @encoding UTF-8
#' @family plots
#' @family scaling
#' @title Visualize a Single Scale or Twin Scales
#' @description `plot_scale` visualizes the following:
#' \itemize{
#'   \item Known (simulated) item and person parameters.
#'   \item Observed item score matrix.
#'   \item Observed total raw scores.
#'   \item Estimated quantities.
#'   \item Relationships among known, observed, and estimated quantities.
#'   \item Mapping of total raw scores to reportable scaled scores.
#' }
#' `plot_twin_scales` does the following:
#' \itemize{
#'   \item Calls `plot_scale` for the original scale `scales$original` (with `"original"` prefixed to the file name if `save = TRUE`).
#'   \item Calls `plot_scale` for the original scale `scales$twin` (with `"twin"` prefixed to the file name if `save = TRUE`).
#'   \item If `return = TRUE`, compiles the resulting plots into a list with elements `$original` and `$twin`.
#' }
#' @param scale A list resulting from a call to \code{\link{sim_scale}} or \code{\link{sim_twin_scale}}.
#' @param scales A list resulting from a call to \code{\link{sim_twin_scales}}.
#' @param return Logical scalar indicating whether to return a list of plots (warning: the size of the return object may cause subsequent performance issues for R).
#' @param col.x,col.t,col.u,col.s,col.ab Scalar color representations. Used, respectively, for plotting item and total raw scores, \eqn{\theta} and \eqn{\hat{\theta}}, unfinished scaled scores (\eqn{u}), reportable scaled scores (\eqn{s}), and item parameters (\eqn{a}, \eqn{b}, \eqn{\hat{a}}, and \eqn{\hat{b}}).
#' @inheritParams polish_plot
#' @inheritParams process_plots
#' @return `plot_scale` returns either `NULL` (when `return = NULL`) or a named list containing a series of `ggplot2` plot objects visualizing various aspects of scale construction (when `return = FALSE`).
#' \cr\cr  `plot_twin_scales` returns either `NULL` (when `return = NULL`) or a named list with elements `$original` and `$twin` each with the result of calling `plot_scale`.
#' @export
plot_scale <- function(scale, cap = NULL, return = FALSE, print = FALSE, save = TRUE, prefix = NULL, dir = getwd(), sub.dir = NULL, h = NULL, w = NULL, cex = 1, border = NA, col.x = "darkblue", col.t = "darkcyan", col.u = "darkmagenta", col.s = "darkorange3", col.ab = "orangered4", dev = "png", dpi = 300) {

  base::cat("\n\nBuild requested plots")                                                                                 # update user
  simSubs <- ptp::simulation_subtitles(scale)                                                                            # build subtitle for plots of simulated (known, observed, and estimated) values
  sclSubs <- ptp::scaling_subtitles(scale)                                                                               # build subtitle for plots involving scaled values

  # EXTRACT NEEDED ELEMENTS OF [scale]
  mod    <- scale$settings$model                                                                                         # estimated model
  met    <- base::sub("_", ".", scale$params$method, fixed = T)                                                          # scaling method
  tau    <- scale$params$tau                                                                                             # underlying score scale
  prefix <- base::paste0(ptp::atoms("scale", mod, met, prefix), collapse = "_")                                          # create the plot file name prefix
  E      <- scale$estimates                                                                                              # list of named estimated values
  O      <- scale$observeds                                                                                              # list of named observed values
  K      <- scale$knowns                                                                                                 # list of named known values
  if (mod == "2PL") {                                                                                                    # IF this is a 2PL model, there is no 1-to-1 lookup table, so build an approximatino
    L <- tibble::tibble(x = scale$observeds$x, s = scale$estimates$s)                                                    # : create tibble with all observed total raw scores and associated reportable scaled scores
    L <- L[!base::is.na(L$x + L$s), ]                                                                                    # : remove any missing values
    L <- dplyr::summarize(dplyr::group_by(L, x, s), n = dplyr::n())                                                      # : group by values of both and get a count for each combination
  } else {L <- scale$lookup}                                                                                             # ELSE just get the lookup data frame
  l      <- ptp::plot_labs()                                                                                             # list of named plot labels (names are codes for longer strings)
  t      <- "t" %in% base::names(K)                                                                                      # identify whether this is for a simulated data set (i.e., has known theta)
  a      <- "a" %in% base::names(K)                                                                                      # identity whether a simulated data set has a-parameters
  mt     <- scale$settings$mt  ;  ma <- scale$settings$ma  ;  mb <- scale$settings$mb                                    # means of sampling distributions
  st     <- scale$settings$st  ;  sa <- scale$settings$sa  ;  sb <- scale$settings$sb                                    # standard deviations of sampling distributions

  # INTERNAL FUNCTION TO BUILD A SCORE MAP (DONE FOR ALL SCALES)
  MAP <- function() {base::cat("."); base::list(MAP = ptp::set_groups(ptp::plot_map(scale, sub = sclSubs, cap = cap, border = border, cex = cex, col.x = col.x, col.s = col.s), group = "scaling", sub.group = tau, sub.sub.group = "map"))}

  # INTERNAL FUNCTION TO BUILD A VISUALIZATION OF THE ENTIRE ITEM SCORE MATRIX
  XM <- function() {base::cat("."); base::list(XM = ptp::set_groups(ptp::plot_X(O$X, lab = l$X, x.lab = l$Xx, y.lab = l$Xy, sub = simSubs, cap = cap, border = border, cex = cex, col = col.x), group = "scaling", sub.group = tau, sub.sub.group = "X"))}

  # INTERNAL FUNCTIONS TO BUILD DENSITY PLOTS OF ESTIMATED VARIABLES
  # THD = theta-hat density
  # UD  = unprocessed scaled score density
  THD <- function() {base::cat("."); base::list(THD = ptp::set_groups(ptp::plot_density(E$t, lab = l$THD, x.lab = l$th, sub = simSubs, cap = cap, border = border, cex = cex, col = col.t), group = "scaling", sub.group = tau, sub.sub.group = "density"))}
  UD <- function() {base::cat("."); base::list(UD = ptp::set_groups(ptp::plot_density(E$u, lab = l$UD, x.lab = l$u , sub = simSubs, cap = cap, border = border, cex = cex, col = col.u), group = "scaling", sub.group = tau, sub.sub.group = "density"))}

  # INTERNAL FUNCTIONS TO BUILD DENSITY PLOTS OF KNOWN VARIABLES
  # TD = known theta density
  # AD = known a-parameter density
  # BD = known b-parameter density
  TD <- function() {base::cat("."); if (t) {base::list(TD = ptp::set_groups(ptp::plot_density(K$t, lab = l$TD, x.lab = l$t, sub = simSubs, cap = cap, border = border, cex = cex, col = col.t ), group = "scaling", sub.group = tau, sub.sub.group = "density"))} else {NULL}}
  AD <- function() {base::cat("."); if (t) {base::list(AD = ptp::set_groups(ptp::plot_density(K$a, lab = l$AD, x.lab = l$a, sub = simSubs, cap = cap, border = border, cex = cex, col = col.ab), group = "scaling", sub.group = tau, sub.sub.group = "density"))} else {NULL}}
  BD <- function() {base::cat("."); if (t) {base::list(BD = ptp::set_groups(ptp::plot_density(K$b, lab = l$BD, x.lab = l$b, sub = simSubs, cap = cap, border = border, cex = cex, col = col.ab), group = "scaling", sub.group = tau, sub.sub.group = "density"))} else {NULL}}

  # INTERNAL FUNCTIONS TO BUILD NORMALITY PLOTS OF KNOWN VARIABLES
  # TN = PP/QQ plot of known theta normality
  # AN = PP/QQ plot of known a-parameter normality before transformation
  # BN = PP/QQ plot of known b-parameter normality before transformation
  TN <- function() {base::cat("."); if (t) {base::list(TN = ptp::set_groups(ptp::plot_normality(K$t0, "t", mt, st, sub = simSubs, border = border, cex = cex, col1 = col.t , col2 = col.x), group = "scaling", sub.group = tau, sub.sub.group = "normality"))} else {NULL}}
  AN <- function() {base::cat("."); if (a) {base::list(AN = ptp::set_groups(ptp::plot_normality(K$a0, "a", ma, sa, sub = simSubs, border = border, cex = cex, col1 = col.ab, col2 = col.x), group = "scaling", sub.group = tau, sub.sub.group = "normality"))} else {NULL}}
  BN <- function() {base::cat("."); if (t) {base::list(BN = ptp::set_groups(ptp::plot_normality(K$b0, "b", mb, sb, sub = simSubs, border = border, cex = cex, col1 = col.ab, col2 = col.x), group = "scaling", sub.group = tau, sub.sub.group = "normality"))} else {NULL}}

  # INTERNAL FUNCTIONS TO BUILD FREQUENCY COLUMN PLOTS OF ESTIMATED VARIABLES
  # XF = frequency bar chart of total raw scores
  # TF = frequency bar chart of discrete-valued theta-hat (1PL)
  # UF = frequency bar chart of discrete-valued unprocessed scaled score (1PL, ETX)
  # SF = frequency bar chart of reportable scaled scores
  # EF = frequency bar chart of discrete-valued expected theta hat at x (ETX)
  XF <- function() {base::cat("."); base::list(XF = ptp::set_groups(ptp::plot_column(L$x, lab = l$XF, x.lab = l$x , sub = simSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.x), group = "scaling", sub.group = tau, sub.sub.group = "frequency"))}
  TF <- function() {base::cat("."); base::list(TF = ptp::set_groups(ptp::plot_column(L$t, lab = l$TF, x.lab = l$th, sub = simSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.t), group = "scaling", sub.group = tau, sub.sub.group = "frequency"))}
  UF <- function() {base::cat("."); base::list(UF = ptp::set_groups(ptp::plot_column(L$u, lab = l$UF, x.lab = l$u , sub = sclSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.u), group = "scaling", sub.group = tau, sub.sub.group = "frequency"))}
  SF <- function() {base::cat("."); base::list(SF = ptp::set_groups(ptp::plot_column(L$s, lab = l$SF, x.lab = l$s , sub = sclSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.s), group = "scaling", sub.group = tau, sub.sub.group = "frequency"))}
  EF <- function() {base::cat("."); base::list(EF = ptp::set_groups(ptp::plot_column(L$e, lab = l$EF, x.lab = l$et, sub = simSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.t), group = "scaling", sub.group = tau, sub.sub.group = "frequency"))}

  # INTERNAL FUNCTIONS TO BUILD SCATTERPLOTS OF KNOWN VARIABLES VS THEIR ESTIMATED COUNTERPARTS
  # TT = known theta vs. theta-hat busy scatterplot
  # aa = known a versus a-hat clean scatterplot
  # bb = known b versus b-hat clean scatterplot
  # ab = known b versus known a clean scatterplot
  TT <- function() {base::cat("."); if (t) {base::list(TT = ptp::set_groups(ptp::plot_busy( K$t, E$t, lab = l$TT, x.lab = l$t, y.lab = l$th, sub = simSubs, cap = cap, border = border, cex = cex, col = col.t , identity = T), group = "scaling", sub.group = tau, sub.sub.group = "busy.scatter" ))} else {NULL}}
  aa <- function() {base::cat("."); if (t) {base::list(AA = ptp::set_groups(ptp::plot_clean(K$a, E$a, lab = l$AA, x.lab = l$a, y.lab = l$ah, sub = simSubs, cap = cap, border = border, cex = cex, col = col.ab, identity = T), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))} else {NULL}}
  bb <- function() {base::cat("."); if (t) {base::list(BB = ptp::set_groups(ptp::plot_clean(K$b, E$b, lab = l$BB, x.lab = l$b, y.lab = l$bh, sub = simSubs, cap = cap, border = border, cex = cex, col = col.ab, identity = T), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))} else {NULL}}
  ab <- function() {base::cat("."); if (t) {base::list(AB = ptp::set_groups(ptp::plot_clean(K$b, K$a, lab = l$AB, x.lab = l$b, y.lab = l$a , sub = simSubs, cap = cap, border = border, cex = cex, col = col.ab              ), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))} else {NULL}}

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
  es <- function() {base::cat("."); base::list(ES = ptp::set_groups(ptp::plot_clean(L$e, L$s, lab = l$ES, x.lab = l$e , y.lab = l$s , sub = sclSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.s), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))}
  eu <- function() {base::cat("."); base::list(EU = ptp::set_groups(ptp::plot_clean(L$e, L$u, lab = l$EU, x.lab = l$e , y.lab = l$u , sub = sclSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.u), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))}
  ts <- function() {base::cat("."); base::list(TS = ptp::set_groups(ptp::plot_clean(L$t, L$s, lab = l$TS, x.lab = l$th, y.lab = l$s , sub = sclSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.s), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))}
  tu <- function() {base::cat("."); base::list(TU = ptp::set_groups(ptp::plot_clean(L$t, L$u, lab = l$TU, x.lab = l$th, y.lab = l$u , sub = sclSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.u), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))}
  us <- function() {base::cat("."); base::list(US = ptp::set_groups(ptp::plot_clean(L$u, L$s, lab = l$US, x.lab = l$u , y.lab = l$s , sub = sclSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.s), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))}
  xe <- function() {base::cat("."); base::list(XE = ptp::set_groups(ptp::plot_clean(L$x, L$e, lab = l$XE, x.lab = l$x , y.lab = l$e , sub = simSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.t), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))}
  xs <- function() {base::cat("."); base::list(XS = ptp::set_groups(ptp::plot_clean(L$x, L$s, lab = l$XS, x.lab = l$x , y.lab = l$s , sub = sclSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.s), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))}
  xt <- function() {base::cat("."); base::list(XT = ptp::set_groups(ptp::plot_clean(L$x, L$t, lab = l$XT, x.lab = l$x , y.lab = l$th, sub = simSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.t), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))}
  xu <- function() {base::cat("."); base::list(XU = ptp::set_groups(ptp::plot_clean(L$x, L$u, lab = l$XU, x.lab = l$x , y.lab = l$u , sub = sclSubs, cap = cap, n = L$n, border = border, cex = cex, col = col.u), group = "scaling", sub.group = tau, sub.sub.group = "clean.scatter"))}

  # INTERNAL FUNCTIONS TO BUILD SCATTERPLOTS OF TWO VARIABLES FROM ALL PERSON ESTIMATES (ONE VARIABLE MUST BE CONTINUOUS)
  # TE = theta-hat                vs. E(theta-hat|x)
  # TS = theta-hat                vs. reportable scaled score
  # TU = theta-hat                vs. unprocessed scaled score
  # US = unprocessed scaled score vs. reportable scaled score
  # XT = total raw score          vs. theta-hat
  # XU = total raw score          vs. unprocessed scaled score
  # XS = total raw score          vs. reportable scaled score
  TE <- function() {base::cat("."); base::list(TE = ptp::set_groups(ptp::plot_busy(E$t, E$e, lab = l$TE, x.lab = l$th, y.lab = l$e , sub = sclSubs, cap = cap, border = border, cex = cex, col = col.s), group = "scaling", sub.group = tau, sub.sub.group = "busy.scatter"))}
  TS <- function() {base::cat("."); base::list(TS = ptp::set_groups(ptp::plot_busy(E$t, E$s, lab = l$TS, x.lab = l$th, y.lab = l$s , sub = sclSubs, cap = cap, border = border, cex = cex, col = col.s), group = "scaling", sub.group = tau, sub.sub.group = "busy.scatter"))}
  TU <- function() {base::cat("."); base::list(TU = ptp::set_groups(ptp::plot_busy(E$t, E$u, lab = l$TU, x.lab = l$th, y.lab = l$u , sub = sclSubs, cap = cap, border = border, cex = cex, col = col.u), group = "scaling", sub.group = tau, sub.sub.group = "busy.scatter"))}
  US <- function() {base::cat("."); base::list(US = ptp::set_groups(ptp::plot_busy(E$u, E$s, lab = l$US, x.lab = l$u , y.lab = l$s , sub = sclSubs, cap = cap, border = border, cex = cex, col = col.s), group = "scaling", sub.group = tau, sub.sub.group = "busy.scatter"))}
  XT <- function() {base::cat("."); base::list(XT = ptp::set_groups(ptp::plot_busy(O$x, E$t, lab = l$XT, x.lab = l$x , y.lab = l$th, sub = simSubs, cap = cap, border = border, cex = cex, col = col.t), group = "scaling", sub.group = tau, sub.sub.group = "busy.scatter"))}
  XU <- function() {base::cat("."); base::list(XU = ptp::set_groups(ptp::plot_busy(O$x, E$u, lab = l$XU, x.lab = l$x , y.lab = l$u , sub = sclSubs, cap = cap, border = border, cex = cex, col = col.u), group = "scaling", sub.group = tau, sub.sub.group = "busy.scatter"))}
  XS <- function() {base::cat("."); base::list(XS = ptp::set_groups(ptp::plot_busy(O$x, E$s, lab = l$XS, x.lab = l$x , y.lab = l$s , sub = sclSubs, cap = cap, border = border, cex = cex, col = col.s, shape = 1), group = "scaling", sub.group = tau, sub.sub.group = "busy.scatter"))}

  # BUILD A LIST OF PLOTS APPROPRIATE FOR THE UNDERLYING SCORE SCALE
  if      (mod == "CTT") {y <- base::c(XM(), XF(), SF(), xu(), xs(), us(), MAP(), UF())}
  else if (mod == "1PL") {y <- base::c(XM(), XF(), SF(), xu(), xs(), us(), MAP(), UF(), TD(), TN(), TF() , BD(), BN(), TT(), bb(), xt(), tu(), ts())}
  else if (mod == "ETX") {y <- base::c(XM(), XF(), SF(), xu(), xs(), us(), MAP(), UF(), TD(), TN(), EF() , BD(), BN(), TT(), bb(), xe(), eu(), es(), AD(), AN(), aa(), ab(), TE())}
  else                   {y <- base::c(XM(), XF(), SF(), XU(), XS(), US(), MAP(), UD(), TD(), TN(), THD(), BD(), BN(), TT(), bb(), XT(), TU(), TS(), AD(), AN(), aa(), ab())}

  # RENAME THE PLOT TO HAVE THE ELEMENT OF [plot_labs()] WITH NAME MATCHING THE FUNCTION NAME
  labs <- base::names(y)
  for (i in 1:base::length(y)) {labs[i] <- l[[labs[i]]]}
  base::names(y) <- labs

  # PROCESS (PRINT?, SAVE?) AND RETURN THE LIST OF PLOTS
  ptp::process_plots(y, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi)
  base::cat("\nDONE!\n\n")
  if (return) {y} else {NULL}

}

#' @rdname plot_scale
#' @export
plot_twin_scales <- function(scales, cap = NULL, return = FALSE, print = FALSE, save = TRUE, prefix = NULL, dir = getwd(), sub.dir = NULL, h = NULL, w = NULL, cex = 1, border = NA, col.x = "darkblue", col.t = "darkcyan", col.u = "darkmagenta", col.s = "darkorange3", col.ab = "orangered4", dev = "png", dpi = 300) {
  oPrefix  <- base::paste0(base::c(prefix, "original"), collapse = "_")
  tPrefix  <- base::paste0(base::c(prefix, "twin"    ), collapse = "_")
  base::cat("\nORIGINAL SCALE");  original <- ptp::plot_scale(scales$original, cap = cap, return = return, print = print, save = save, prefix = oPrefix, dir = dir, sub.dir = sub.dir, h = h, w = w, cex = cex, border = border, col.x = col.x, col.t = col.t, col.u = col.u, col.s = col.s, col.ab = col.ab, dev = dev, dpi = dpi)
  base::cat("\nTWIN SCALE"    );  twin     <- ptp::plot_scale(scales$twin    , cap = cap, return = return, print = print, save = save, prefix = tPrefix, dir = dir, sub.dir = sub.dir, h = h, w = w, cex = cex, border = border, col.x = col.x, col.t = col.t, col.u = col.u, col.s = col.s, col.ab = col.ab, dev = dev, dpi = dpi)
  if (return) {base::list(original = original, twin = twin)}
}
