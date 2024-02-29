#' @encoding UTF-8
#' @family equating_and_scaling
#' @name plot_ctt_linear_equating_and_scaling
#' @title Plot the Results of a Classical Test Theory Linear Equating and Scaling Analysis
#' @inheritParams plotting_args
#' @param x The result of a call to a \code{\link{ctt_linear_equating_and_scaling}} or a \code{\link{sim_ctt_linear_equating_and_scaling}} Function
#' @export
plot_ctt_lin_equate_and_scale <- function(test, abb, x, quiet = F, alpha = 0.05, border = "black", cex = 1, dir = getwd(), sub.dir = "linear_equating_and_scaling", h = 6.5, w = 6.5, dev = "png", dpi = 300, map.w = 12.33) {
  browser()
  type   <- x$equating$params$type
  method <- ptp::fork(type %in% base::c("EG", "score_change"), x$scales$original$params$method, x$scale$params$method)
  model  <- ptp::fork("settings" %in% base::names(x), "2PL", NULL)
  data   <- x$scores
  minX   <- 0
  maxX   <- ptp::fork("settings" %in% base::names(x), x$settings$ni, ptp::max0(data$x.ref, data$x.new))
  minE   <- base::min(0   , ptp::min0(x$x.star))
  maxE   <- base::max(maxX, ptp::max0(x$x.star))
  minU   <- ptp::min0(x$u.ref, x$u.new)
  maxU   <- ptp::max0(x$u.ref, x$u.new)
  minS   <- ptp::min0(x$s.ref, x$s.new)
  maxS   <- ptp::max0(x$s.ref, x$s.new)
  limsX  <- base::c(minX, maxX)
  limsE  <- base::c(minE, maxE)
  limsS  <- base::c(minS, maxS)
  limsU  <- base::c(minU, maxU)
  xRef   <- base::expression(paste(x[ref]           , " (raw score)"               ))
  xNew   <- base::expression(paste(x[new]           , " (non-equated raw score)"   ))
  xStar  <- base::expression(paste(x[new]^paste("*"), " (equated raw score)"       ))
  uRef   <- base::expression(paste(u[ref]           , " (unprocessed scaled score)"))
  uNew   <- base::expression(paste(u[new]           , " (unprocessed scaled score)"))
  sRef   <- base::expression(paste(s[ref]           , " (reportable scaled score)" ))
  sNew   <- base::expression(paste(s[new]           , " (reportable scaled score)" ))
  xxLab  <- "Reference- vs. New-form Unequated Raw Scores"
  xeLabN <- "Reference- vs. New-form Equated Raw Scores"
  xuLabR <- "Reference-form Raw Scores vs. Unprocessed Scaled Scores"
  xsLabR <- "Reference-form Raw Scores vs. Reportable Scaled Scores"
  xeLabN <- "New-form Unequated vs. Equated Raw Scores"
  xuLabN <- "New-form Raw Scores vs. Unprocessed Scaled Scores"
  xsLabN <- "New-form Raw Scores vs. Reportable Scaled Scores"
  xuLabR <- "Reference-form Raw Scores vs. Unprocessed Scaled Scores"
  xsLabR <- "Reference-form Raw Scores vs. Reportable Scaled Scores"
  uuLab  <- "Reference- vs. New-form Unprocessed Scaled Scores"
  ssLab  <- "Reference- vs. New-form Reportable Scaled Scores"
  plots  <- base::list(
    `scatter(x.ref, x.new)`  = ptp::plot_clean(test, data$x.ref, data$x.new , xRef, xNew , title = xxLab , identity = T, quiet = quiet, x.lims = limsX, y.lims = limsX, alpha = alpha, border = border, cex = cex, quiet = quiet),
    `scatter(x.ref, x.star)` = ptp::plot_clean(test, data$x.ref, data$x.star, xRef, xStar, title = xeLabN, identity = T, quiet = quiet, x.lims = limsE, y.lims = limsE, alpha = alpha, border = border, cex = cex, quiet = quiet),
    `scatter(x.ref, u.ref)`  = ptp::plot_clean(test, data$x.ref, data$u.ref , xRef, uRef , title = xuLabR, identity = T, quiet = quiet, x.lims = limsX, y.lims = limsU, alpha = alpha, border = border, cex = cex, quiet = quiet),
    `scatter(x.new, u.new)`  = ptp::plot_clean(test, data$x.new, data$u.new , xNew, uNew , title = xuLabN, identity = T, quiet = quiet, x.lims = limsX, y.lims = limsU, alpha = alpha, border = border, cex = cex, quiet = quiet),
    `scatter(x.ref, s.ref)`  = ptp::plot_clean(test, data$x.ref, data$s.ref , xRef, sRef , title = xsLabR, identity = T, quiet = quiet, x.lims = limsX, y.lims = limsS, alpha = alpha, border = border, cex = cex, quiet = quiet),
    `scatter(x.new, s.new)`  = ptp::plot_clean(test, data$x.new, data$s.new , xNew, sNew , title = xsLabN, identity = T, quiet = quiet, x.lims = limsX, y.lims = limsS, alpha = alpha, border = border, cex = cex, quiet = quiet),
    `scatter(u.ref, u.new)`  = ptp::plot_clean(test, data$u.ref, data$u.new , uRef, uNew , title = uuLab , identity = T, quiet = quiet, x.lims = limsU, y.lims = limsU, alpha = alpha, border = border, cex = cex, quiet = quiet),
    `scatter(s.ref, s.new)`  = ptp::plot_clean(test, data$s.ref, data$s.new , sRef, sNew , title = ssLab , identity = T, quiet = quiet, x.lims = limsS, y.lims = limsS, alpha = alpha, border = border, cex = cex, quiet = quiet)
  )
  eqMap <- base::list(`equating.map` = ptp::plot_equating_map(test, data$x.ref, data$x.new, data$s.ref, data$s.new, border = border, cex = cex, quiet = quiet))
  ptp::process_plots(plots, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w    , dev = dev, dpi = dpi)
  ptp::process_plots(eqMap, quiet = T    , abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = map.w, dev = dev, dpi = dpi)
  ptp::release(plots, eqMap)
}

plot_equating_map <- function(test, x.ref, x.new, s.ref, s.new, lims.x = NULL, lims.s = NULL, border = "black", cex = 1) {
  if (base::is.null(lims.x)) {lims.x <- base::c(0                      , ptp::max0(x.ref, x.new))}
  if (base::is.null(lims.s)) {lims.s <- base::c(ptp::min0(s.ref, s.new), ptp::max0(s.ref, s.new))}
  NAC    <- NA_character_
  NAI    <- NA_integer_
  NAR    <- NA_real_
  xMidX  <- unqXs <- lims.x[1]:lims.x[2]
  sMidX  <- unqSs <- lims.s[1]:lims.s[2]
  boxH   <-  0.2
  xMidY  <-  1.0
  xBot   <- xMidY - boxH / 2
  xTop   <- xMidY + boxH / 2
  sMidY  <- -1.0
  sBot   <- sMidY - boxH / 2
  sTop   <- sMidY + boxH / 2
  xLeft  <- xMidX - 0.45
  xRight <- xMidX + 0.45
  sLeft  <- sMidX - 0.45
  sRight <- sMidX + 0.45
  mapTop <- sBot - 0.05
  mapBot <- xTop + 0.05
  boxesX <- tibble::tibble(xmin = xLeft, xmax = xRight, ymin = xBot, ymax = xTop)
  boxesS <- tibble::tibble(xmin = sLeft, xmax = sRight, ymin = sBot, ymax = sTop)
  mapR   <- tibble::tibble(x = NAR, y = NAR, form = NAC, group = NAI, .rows = 0)
  mapN   <- tibble::tibble(x = NAR, y = NAR, form = NAC, group = NAI, .rows = 0)
  levs   <- base::c("reference", "new")
  xRefNs <- tibble::tibble(x = unqX, n = 0, form = "reference")
  xNewNs <- tibble::tibble(x = unqX, n = 0, form = "new"      )
  sRefNs <- tibble::tibble(s = unqS, n = 0, form = "reference")
  sNewNs <- tibble::tibble(s = unqS, n = 0, form = "new"      )
  for (i in 1:ptp::N(unqXs)) {
    x <- unqXs[i]
    xRefNs$n[i] <- ptp::N(base::which(x.ref == x))
    xNewNs$n[i] <- ptp::N(base::which(x.new == x))
  }
  for (i in 1:ptp::N(unqSs)) {
    s  <- unqSs[i]
    iR <- s.ref == s
    iN <- s.new == s
    nR <- ptp::N(base::which(iR))
    nN <- ptp::N(base::which(iN))
    sRefNs$n[i] <- nR
    sNewNs$n[i] <- nN
    leftS  <- sLeft[ i]
    rightS <- sRight[i]
    if (nR > 0) {
      minX   <- ptp::min0(x.ref[iR])
      maxX   <- ptp::max0(x.ref[iR])
      leftX  <- xLeft[ minX + 1]
      rightX <- xRight[maxX + 1]
      mapR   <- base::rbind(mapR, tibble::tibble(x = base::c(leftX, leftS, rightS, rightX),
                                                 y = base::c(mapBot, mapTop, mapTop, mapBot),
                                                 form = "reference", group = i))
    }
    if (nN > 0) {
      minX   <- ptp::min0(x.new[iN])
      maxX   <- ptp::max0(x.new[iN])
      leftX  <- xLeft[ minX + 1]
      rightX <- xRight[maxX + 1]
      mapN   <- base::rbind(mapR, tibble::tibble(x = base::c(leftX, leftS, rightS, rightX),
                                                 y = base::c(mapBot, mapTop, mapTop, mapBot),
                                                 form = "new", group = i))
    }
  }
  map    <- base::rbind(mapR  , mapN  )
  xRefNs <- base::rbind(x = )
  xNs <- base::rbind(xRefNs, xNewNs)
  sNs <- base::rbind(sRefNs, sNewNs)
  map$form <- base::factor(map$form, levels = levs, ordered = T)
  xNs$form <- base::factor(xNs$form, levels = levs, ordered = T)
  sNs$form <- base::factor(sNs$form, levels = levs, ordered = T)
}

