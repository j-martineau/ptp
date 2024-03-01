#' @encoding UTF-8
#' @family equating_and_scaling
#' @name plot_ctt_linear_equating_and_scaling
#' @title Plot the Results of a Classical Test Theory Linear Equating and Scaling Analysis
#' @inheritParams plotting_args
#' @param x The result of a call to a \code{\link{ctt_linear_equating_and_scaling}} or a \code{\link{sim_ctt_linear_equating_and_scaling}} Function
#' @export
plot_ctt_lin_equate_and_scale <- function(test, abb, x, quiet = F, alpha = 0.05, border = "black", cex = 1, dir = getwd(), sub.dir = "linear_equating_and_scaling", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 12.33) {
  type   <- x$type
  method <- x$method
  model  <- x$model
  sub    <- ptp::fork(base::is.null(model), NULL, base::list(`Generating Model` = model))
  sub    <- base::c(sub, base::list(`Scaling Method` = method))
  data   <- x$scores
  minX   <- 0
  maxX   <- ptp::fork("settings" %in% base::names(x), x$settings$ni, ptp::max0(data$x.ref, data$x.new))
  limsX  <- base::c(minX, maxX)
  limsE  <- base::c(base::min(minX, ptp::min0(data$x.star)), base::max(maxX, ptp::max0(data$x.star)))
  limsU  <- base::c(ptp::min0(data$u.ref, data$u.new      ), ptp::max0(data$u.ref, data$u.new      ))
  limsS  <- base::c(x$sc.params$loss, x$sc.params$hoss)
  xRef   <- base::expression(paste(italic(x[ref])             , " (total raw score)"            ))
  xNew   <- base::expression(paste(italic(x[new])             , " (non-equated total raw score)"))
  uRef   <- base::expression(paste(italic(u[ref])             , " (unprocessed scaled score)"   ))
  uNew   <- base::expression(paste(italic(u[new])             , " (unprocessed scaled score)"   ))
  sRef   <- base::expression(paste(italic(s[ref])             , " (reportable scaled score)"    ))
  sNew   <- base::expression(paste(italic(s[new])             , " (reportable scaled score)"    ))
  xStar  <- base::expression(paste(italic(x), "*"[italic(new)], " (equated total raw score)"    ))
  xxLab  <- "Reference-form vs. New-form Unequated Raw Scores"
  xeLabN <- "Reference-form vs. New-form Equated Raw Scores"
  xuLabR <- "Reference-form Raw Scores vs. Unprocessed Scaled Scores"
  xsLabR <- "Reference-form Raw Scores vs. Reportable Scaled Scores"
  xeLabN <- "New-form Unequated vs. Equated Raw Scores"
  xuLabN <- "New-form Raw Scores vs. Unprocessed Scaled Scores"
  xsLabN <- "New-form Raw Scores vs. Reportable Scaled Scores"
  xuLabR <- "Reference-form Raw Scores vs. Unprocessed Scaled Scores"
  xsLabR <- "Reference-form Raw Scores vs. Reportable Scaled Scores"
  uuLab  <- "Reference-form vs. New-form Unprocessed Scaled Scores"
  ssLab  <- "Reference-form vs. New-form Reportable Scaled Scores"
  plots  <- base::list(
    `scatter(x.ref, x.new)`  = ptp::plot_clean(test, data$x.ref, data$x.new , xRef, xNew , title = xxLab , sub = sub, identity = T, quiet = quiet, x.lims = limsX, y.lims = limsX, shape = 16, alpha = alpha, border = border, cex = cex),
    `scatter(x.ref, x.star)` = ptp::plot_clean(test, data$x.ref, data$x.star, xRef, xStar, title = xeLabN, sub = sub, identity = T, quiet = quiet, x.lims = limsE, y.lims = limsE, shape = 16, alpha = alpha, border = border, cex = cex),
    `scatter(x.ref, u.ref)`  = ptp::plot_clean(test, data$x.ref, data$u.ref , xRef, uRef , title = xuLabR, sub = sub, identity = F, quiet = quiet, x.lims = limsX, y.lims = limsU, shape = 16, alpha = alpha, border = border, cex = cex),
    `scatter(x.new, u.new)`  = ptp::plot_clean(test, data$x.new, data$u.new , xNew, uNew , title = xuLabN, sub = sub, identity = F, quiet = quiet, x.lims = limsX, y.lims = limsU, shape = 16, alpha = alpha, border = border, cex = cex),
    `scatter(x.ref, s.ref)`  = ptp::plot_clean(test, data$x.ref, data$s.ref , xRef, sRef , title = xsLabR, sub = sub, identity = F, quiet = quiet, x.lims = limsX, y.lims = limsS, shape = 16, alpha = alpha, border = border, cex = cex),
    `scatter(x.new, s.new)`  = ptp::plot_clean(test, data$x.new, data$s.new , xNew, sNew , title = xsLabN, sub = sub, identity = F, quiet = quiet, x.lims = limsX, y.lims = limsS, shape = 16, alpha = alpha, border = border, cex = cex),
    `scatter(u.ref, u.new)`  = ptp::plot_clean(test, data$u.ref, data$u.new , uRef, uNew , title = uuLab , sub = sub, identity = T, quiet = quiet, x.lims = limsU, y.lims = limsU, shape = 16, alpha = alpha, border = border, cex = cex),
    `scatter(s.ref, s.new)`  = ptp::plot_clean(test, data$s.ref, data$s.new , sRef, sNew , title = ssLab , sub = sub, identity = T, quiet = quiet, x.lims = limsS, y.lims = limsS, shape = 16, alpha = alpha, border = border, cex = cex)
  )
  eqmap <- base::list(`equating.map` = ptp::plot_equating_map(test, type, data$x.ref, data$x.new, data$s.ref, data$s.new, lims.x = limsX, lims.s = limsS, border = border, cex = cex, quiet = quiet))
  ptp::process_plots(plots, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w    , dev = dev, dpi = dpi)
  ptp::process_plots(eqmap, quiet = T    , abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = map.w, dev = dev, dpi = dpi)
  ptp::release(plots, eqmap)
}

#' @encoding UTF-8
#' @family equating_and_scaling
#' @title Build an Equating Map
#' @inheritParams plotting_args
#' @param x.ref Integer vector of total raw scores on the reference form.
#' @param x.new Integer vector of total raw scores on the new form.
#' @param s.ref Integer vector of reportable scaled scores on the reference form.
#' @param s.new Integer vector of reportable scaled scores on the new form.
#' @param sub Optional named list of subtitle contents.
#' @param lims.x Two-element integer vector of minimum and maximum total raw scores.
#' @param lims.s Two-element integer vector of minimum and maximum reportable scaled scores.
#' @return A ggplot object.
#' @export
plot_equating_map <- function(test, type, x.ref, x.new, s.ref, s.new, lims.x = NULL, lims.s = NULL, border = "black", cex = 1, quiet = F) {
  calc_n <- function(x, min, max) {
    all.x <- min:max
    x <- base::c(x, all.x)
    x <- base::as.data.frame(base::table(x))
    base::colnames(x) <- base::c("val", "n")
    x$n <- x$n - 1
    x$val <- base::as.numeric(x$val)
    x$val <- all.x
    pref <- suff <- x[1 , ]
    pref$val[1] <- min - 0.5
    suff$val[1] <- max + 0.5
    pref$n[1] <- 0
    suff$n[1] <- 0
    base::rbind(pref, x, suff)
  }
  if (base::is.null(lims.x)) {lims.x <- base::c(0                      , ptp::max0(x.ref, x.new))}
  if (base::is.null(lims.s)) {lims.s <- base::c(ptp::min0(s.ref, s.new), ptp::max0(s.ref, s.new))}
  NAI        <- NA_integer_
  NAR        <- NA_real_
  refColN    <- scales::alpha("blue", alpha = 0.75)
  newColN    <- scales::alpha("red" , alpha = 0.75)
  refFillN   <- scales::alpha("blue", alpha = 0.15)
  newFillN   <- scales::alpha("red" , alpha = 0.15)
  refColMap  <- scales::alpha("blue", alpha = 0.50)
  newColMap  <- scales::alpha("red" , alpha = 0.50)
  refFillMap <- scales::alpha("blue", alpha = 0.10)
  newFillMap <- scales::alpha("red" , alpha = 0.10)
  l <- base::list(
    title       =  0.10,
    panel       =  1.45,
    ref.key     =  1.45,
    new.key     =  3.30,
    ref.label   =  1.70,
    new.label   =  3.55,
    right.ticks = 11.50,
    right.labs  = 11.65)
  r <- base::list(
    panel       = 11.50,
    ref.key     =  1.65,
    new.key     =  3.50,
    caption     = 12.23,
    right.ticks = 11.60,
    left.labs   =  1.30)
  t <- base::list(
    title       =  6.40,
    s.panel     =  6.10,
    s           =  4.20,
    map         =  3.97,
    x           =  2.60,
    x.panel     =  2.40,
    ref.key     =  0.30,
    new.key     =  0.30)
  b <- base::list(
    s.panel     =  4.20,
    s           =  4.00,
    map         =  2.63,
    x           =  2.40,
    x.panel     =  0.50,
    ref.key     =  0.10,
    new.key     =  0.10,
    caption     =  0.10)
  y <- base::list(
    s.panel     =  5.15,
    s           =  4.10,
    map         =  3.30,
    x           =  2.50,
    x.panel     =  1.45,
    ref.label   =  0.20,
    new.label   =  0.20)
  panelH     <- t$s.panel - b$s.panel
  allX       <- lims.x[1]:lims.x[2]
  allS       <- lims.s[1]:lims.s[2]
  minX       <- lims.x[1] - 0.5
  maxX       <- lims.x[2] + 0.5
  minS       <- lims.s[1] - 0.5
  maxS       <- lims.s[2] + 0.5
  pins       <- tibble::tibble(x1 = 0, x2 = 12.33, y1 = 0, y2 = 6.5)
  p          <- ggplot2::ggplot(data = pins, mapping = ggplot2::aes(xmin = x1, xmax = x2, ymin = y1, ymax = y2))
  p          <- p + ggplot2::geom_rect(color = "black", fill = "grey95", linewidth = 0.5)
  xRects     <- tibble::tibble(x1 = allX - 0.5, x2 = allX + 0.5, y1 = b$x, y2 = t$x)
  sRects     <- tibble::tibble(x1 = allS - 0.5, x2 = allS + 0.5, y1 = b$s, y2 = t$s)
  xRects$x1  <- ptp::scale_reg(xRects$x1, minX, maxX, l$panel, r$panel)
  xRects$x2  <- ptp::scale_reg(xRects$x2, minX, maxX, l$panel, r$panel)
  sRects$x1  <- ptp::scale_reg(sRects$x1, minS, maxS, l$panel, r$panel)
  sRects$x2  <- ptp::scale_reg(sRects$x2, minS, maxS, l$panel, r$panel)
  p          <- p + ggplot2::annotate(geom = "rect", xmin = xRects$x1, xmax = xRects$x2, ymin = xRects$y1, ymax = xRects$y2, color = "black", fill = "grey80", linewidth = 0.3)
  p          <- p + ggplot2::annotate(geom = "rect", xmin = sRects$x1, xmax = sRects$x2, ymin = sRects$y1, ymax = sRects$y2, color = "black", fill = "grey80", linewidth = 0.3)
  p          <- p + ggplot2::annotate(geom = "rect", xmin = l$panel  , xmax = r$panel  , ymin = b$x      , ymax = t$x      , color = "black", fill = NA      , linewidth = 0.4)
  p          <- p + ggplot2::annotate(geom = "rect", xmin = l$panel  , xmax = r$panel  , ymin = b$s      , ymax = t$s      , color = "black", fill = NA      , linewidth = 0.4)
  p          <- p + ggplot2::annotate(geom = "rect", xmin = l$panel  , xmax = r$panel  , ymin = b$map    , ymax = t$map    , color = "white", fill = "white" , linewidth = 0.4)
  p          <- p + ggplot2::annotate(geom = "rect", xmin = l$panel  , xmax = r$panel  , ymin = b$x.panel, ymax = t$x.panel, color = "white", fill = "white" , linewidth = 0.4)
  p          <- p + ggplot2::annotate(geom = "rect", xmin = l$panel  , xmax = r$panel  , ymin = b$s.panel, ymax = t$s.panel, color = "white", fill = "white" , linewidth = 0.4)
  xRefNs     <- calc_n(x.ref, lims.x[1], lims.x[2])
  xNewNs     <- calc_n(x.new, lims.x[1], lims.x[2])
  sRefNs     <- calc_n(s.ref, lims.s[1], lims.s[2])
  sNewNs     <- calc_n(s.new, lims.s[1], lims.s[2])
  maxNX      <- ptp::max0(xRefNs$n, xNewNs$n) * 1.05
  maxNS      <- ptp::max0(sRefNs$n, sNewNs$n) * 1.05
  xRefNs$val <- ptp::scale_reg(xRefNs$val, minX, maxX, l$panel, r$panel)
  xNewNs$val <- ptp::scale_reg(xNewNs$val, minX, maxX, l$panel, r$panel)
  sRefNs$val <- ptp::scale_reg(sRefNs$val, minS, maxS, l$panel, r$panel)
  sNewNs$val <- ptp::scale_reg(sNewNs$val, minS, maxS, l$panel, r$panel)
  sRefNs$n   <- ptp::scale_reg(sRefNs$n, 0, maxNS, b$s.panel, t$s.panel)
  sNewNs$n   <- ptp::scale_reg(sNewNs$n, 0, maxNS, b$s.panel, t$s.panel)
  xRefNs$n   <- t$x.panel - panelH * xRefNs$n / maxNX
  xNewNs$n   <- t$x.panel - panelH * xNewNs$n / maxNX
  p          <- p + ggplot2::annotate(geom = "polygon", x = xRefNs$val, y = xRefNs$n, color = refColN, fill = refFillN, linewidth = 0.3)
  p          <- p + ggplot2::annotate(geom = "polygon", x = xNewNs$val, y = xNewNs$n, color = newColN, fill = newFillN, linewidth = 0.3)
  p          <- p + ggplot2::annotate(geom = "polygon", x = sRefNs$val, y = sRefNs$n, color = refColN, fill = refFillN, linewidth = 0.3)
  p          <- p + ggplot2::annotate(geom = "polygon", x = sNewNs$val, y = sNewNs$n, color = newColN, fill = newFillN, linewidth = 0.3)
  p          <- p + ggplot2::annotate(geom = "rect", xmin = l$panel, xmax = r$panel, ymin = b$x.panel, ymax = t$x.panel, color = "black", fill = NA, linewidth = 0.4)
  p          <- p + ggplot2::annotate(geom = "rect", xmin = l$panel, xmax = r$panel, ymin = b$s.panel, ymax = t$s.panel, color = "black", fill = NA, linewidth = 0.4)
  p          <- p + ggplot2::annotate(geom = "rect", xmin = l$panel, xmax = r$panel, ymin = b$x.panel, ymax = t$s.panel, color = "black", fill = NA, linewidth = 0.4)
  mapRef <- mapNew <- tibble::tibble(x = NAR, y = NAR, s = NAI, min.x = NAI, max.x = NAI, .rows = 0)
  for (s in allS) {
    sLeft  <- ptp::scale_reg(s - 0.4, minS, maxS, l$panel, r$panel)
    sRight <- ptp::scale_reg(s + 0.4, minS, maxS, l$panel, r$panel)
    yVals  <- base::c(t$map, t$map, b$map, b$map)
    refX   <- x.ref[s.ref == s]
    refX   <- refX[!base::is.na(refX)]
    newX   <- x.new[s.new == s]
    newX   <- newX[!base::is.na(newX)]
    if (ptp::N(refX) > 0) {
      xLB    <- ptp::min0(refX)
      xUB    <- ptp::max0(refX)
      xLeft  <- ptp::scale_reg(xLB - 0.4, minX, maxX, l$panel, r$panel)
      xRight <- ptp::scale_reg(xUB + 0.4, minX, maxX, l$panel, r$panel)
      xVals  <- base::c(sLeft, sRight, xRight, xLeft)
      mapRef <- base::rbind(mapRef, tibble::tibble(x = xVals, y = yVals, s = s, min.x = xLB, max.x = xUB, group = s))
    }
    if (ptp::N(newX) > 0) {
      xLB    <- ptp::min0(newX)
      xUB    <- ptp::max0(newX)
      xLeft  <- ptp::scale_reg(xLB - 0.4, minX, maxX, l$panel, r$panel)
      xRight <- ptp::scale_reg(xUB + 0.4, minX, maxX, l$panel, r$panel)
      xVals  <- base::c(sLeft, sRight, xRight, xLeft)
      mapNew <- base::rbind(mapNew, tibble::tibble(x = xVals, y = yVals, s = s, min.x = xLB, max.x = xUB, group = s))
    }
  }
  p      <- p + ggplot2::annotate(geom = "polygon", x = mapRef$x, y = mapRef$y, group = mapRef$group, color = refColMap, fill = refFillMap, linewidth = 0.3)
  p      <- p + ggplot2::annotate(geom = "polygon", x = mapNew$x, y = mapNew$y, group = mapNew$group, color = newColMap, fill = newFillMap, linewidth = 0.3)
  brksNS <- base::pretty(0:base::round(maxNS), n = 5);  brksNS <- brksNS[brksNS < maxNS]
  brksNX <- base::pretty(0:base::round(maxNX), n = 5);  brksNX <- brksNX[brksNX < maxNX]
  breaks <- base::c(brksNS, brksNX)
  sTickY <- ptp::scale_reg(brksNS, 0, maxNS, b$s.panel, t$s.panel)
  xTickY <- t$x.panel - (brksNX / maxNX) * panelH
  ticksY <- base::c(xTickY, sTickY)
  labs   <- base::c("Scaled Score\nFrequency", "Scaled Score", "Map", "Raw Score", "Raw Score\nFrequency")
  yLocs  <- base::c(y$s.panel, y$s, y$map, y$x, y$x.panel)
  p      <- p + ggplot2::annotate(geom = "segment", x = l$right.tick, xend = r$right.tick, y = ticksY, yend  = ticksY, color = "black", linewidth = 0.4)
  p      <- p + ggplot2::annotate(geom = "text"   , x = l$right.lab , y = ticksY, label = breaks, color = "black", hjust = 0)
  p      <- p + ggplot2::annotate(geom = "text"   , x = r$left.lab  , y = yLocs , label = labs  , color = "black", hjust = 1, fontface = "bold")
  type   <- ptp::fork(type == "SG", "Single-group "               ,
            ptp::fork(type == "EG", "Equivalent-groups "          ,
            ptp::fork(type == "p2w", "Single-group Part-to-whole ",
            ptp::fork(type == "w2p", "Single-group Whole-to-part ", ""))))
  title  <- ptp::p0("Raw to Scale Score Maps for ", type, "Equating")
  p      <- p + ggplot2::annotate(geom = "text", x = l$title  , y = t$title  , label = title, hjust = 0, vjust = 1, color = "black" , fontface = "bold"  )
  p      <- p + ggplot2::annotate(geom = "text", x = r$caption, y = b$caption, label = test , hjust = 1, vjust = 0, color = "grey40", fontface = "italic")
  browser()


}
