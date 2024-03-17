#' @encoding UTF-8
#' @family pcm
#' @title Item- and Test-Level Plots for the Partial Credit Model (PCM)
#' @param max.t Maximum \eqn{ \theta } value for which to plot PCM curves
#' @inheritParams pcm
#' @inheritParams plotting_args
#' @return `NULL` (called for side effect of saving/rendering a plot).
#' @export
plot_pcm <- function() {utils::help("plot_pcm", package = "ptp")}

#' @describeIn plot_pcm Plot a PCM item characteristic curve (ICC).
#' @export
plot_pcm_icc <- function(test, abb, max.t, b, D = 1.702, item = NULL, quiet = F, dir = getwd(), sub.dir = "PCM", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {if (ptp::caller() == "plot_pcm_all") {ptp::say()} else {ptp::say("Build a PCM ICC plot for one item")}}                 # user update
  t     <- ptp::even_ts(n = 5000, max.t = max.t)                                                                                       # generate evenly-spaced thetas from -max.t to max.t
  file  <- ptp::p0(ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " ")), " Partial Credit Model ICC")                       # build plot filename prefix
  title <- ptp::p0(ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " ")), " PCM ICC")                                        # build plot title
  xlab  <- "θ"                                                                                                                         # x-axis title
  ylab  <- "E(item.score | θ)"                                                                                                         # y-axis title
  sub   <- ptp::.sub_pcm_item(b, D = D)                                                                                                # build plot subtitle
  maxX  <- ptp::sum0(ptp::N(b))                                                                                                        # maximum item score
  minT  <- ptp::min0(t)                                                                                                                # minimum theta value
  maxT  <- ptp::max0(t)                                                                                                                # maximum theta value
  exX   <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                    # x-axis expansion controls for ggplot2
  exY   <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                    # y-axis expansion controls for ggplot2
  ex    <- ptp::pcm_icc(t, b, D = D)                                                                                                   # get an [np] by [nc] matrix of of score probabilities
  x     <- tibble::tibble(x = t, y = ex)                                                                                               # build the plotting data frame (theta on x, probability on y, item score as aesthetic mapping)
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                 # init the plot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                    # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                               # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)      # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::xbrks(maxX      ), limits = base::c(0   , maxX), expand = exY)      # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, border = border, cex = cex, pos = "bottom", hide = T) # polish plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                 # store in a named scalar list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                    # ...for processing
}

#' @describeIn plot_pcm Plot a PCM item information function (IIF).
#' @export
plot_pcm_iif <- function(test, abb, max.t, b, D = 1.702, item = NULL, quiet = F, dir = getwd(), sub.dir = "PCM", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {if (ptp::caller() == "plot_pcm_all") {ptp::say()} else {ptp::say("Build a PCM IIF plot for one item")}}                 # user update
  t     <- ptp::even_ts(n = 5000, max.t = max.t)                                                                                       # generate evenly-spaced thetas from -max.t to max.t
  file  <- ptp::p0(ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " ")), " Partial Credit Model IIF")                       # build plot filename prefix
  title <- ptp::p0(ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " ")), " PCM IIF")                                        # build plot title
  xlab  <- "θ"                                                                                                                         # x-axis title
  ylab  <- "I(θ)"                                                                                                                      # y-axis title
  sub   <- ptp::.sub_pcm_item(b, D = D)                                                                                                # build plot subtitle
  minT  <- ptp::min0(t)                                                                                                                # minimum theta value
  maxT  <- ptp::max0(t)                                                                                                                # maximum theta value
  exX   <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                    # x-axis expansion controls for ggplot2
  exY   <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                    # y-axis expansion controls for ggplot2
  ix    <- ptp::pcm_iif(t, b, D = D)                                                                                                   # get an [np] by [nc] matrix of of item score information values
  maxI  <- 1.05 * ptp::max0(ix)                                                                                                        # maximum information value
  x     <- tibble::tibble(x = t, y = ix)                                                                                               # build plotting data frame (theta on x, information on y, )
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                 # init the plot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                    # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                               # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)      # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::xbrks(maxI      ), limits = base::c(0   , maxI), expand = exY)      # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, border = border, cex = cex, pos = "bottom", hide = T) # polish plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                 # store in a named scalar list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                    # ...for processing
}

#' @describeIn plot_pcm Plot PCM item category characteristic curves (ICCCs) for an item.
#' @export
plot_pcm_icccs <- function(test, abb, max.t, b, ..., D = 1.702, item = NULL, quiet = F, dir = getwd(), sub.dir = "PCM", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {if (ptp::caller() == "plot_pcm_all") {ptp::say()} else {ptp::say("Build a plot of ICCCs for one item")}}                # user update
  t     <- ptp::even_ts(n = 5000, max.t = max.t)                                                                                       # generate evenly spaced thetas from -max.t to max.t
  file  <- ptp::p0(ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " ")), " Partial Credit Model ICCCs")                     # build plot filename prefix
  title <- ptp::p0(ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " ")), " PCM ICCCs")                                      # build plot title
  xlab  <- "θ"                                                                                                                         # x-axis titlte
  ylab  <- "P(X | θ)"                                                                                                                  # y-axis title
  sub   <- ptp::.sub_pcm_item(b, D = D)                                                                                                # build plot subtitle
  np    <- ptp::N(t)                                                                                                                   # number of persons
  nb    <- ptp::N(b)                                                                                                                   # number of b-params
  nc    <- nb + 1                                                                                                                      # number of item score categories
  minT  <- ptp::min0(t)                                                                                                                # minimum theta value
  maxT  <- ptp::max0(t)                                                                                                                # maximum theta value
  exX   <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                    # x-axis expansion controls for ggplot2
  exY   <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                    # y-axis expansion controls for ggplot2
  col   <- ptp::ptp_colors(nc)                                                                                                         # get the first [ni] ptp-package colors
  lty   <- ptp::ptp_linetypes(nc)                                                                                                      # get the first [ni] ptp-package linetypes
  levs  <- base::factor(0:nb, levels = 0:nb, ordered = T)                                                                              # ordered factor levels for item scores
  levs  <- base::rep(levs, each = np)                                                                                                  # replicate levels so that there are [np] replicates for each curve
  prob  <- ptp::atoms(ptp::pcm_icccs(t, b, D = D))                                                                                     # get an [np] by [nc] matrix of of score probabilities
  t <- base::rep(t, nc)                                                                                                                # replicate theta for each curve
  x <- tibble::tibble(x = t, y = prob, `Item Score` = levs)                                                                            # build the plotting data frame (theta on x, probability on y, item score for aesthetic mapping)
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y, color = `Item Score`, linetype = `Item Score`))                  # init the plot, mapping color and linetype to item score
  p <- p + ggplot2::geom_hline(yintercept = 0:1, color = "grey60", linetype = "22", linewidth = 0.35)                                  # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                               # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)      # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::pbrks(          ), limits = base::c(0   , 1   ), expand = exY)      # set the y-axis scale
  p <- p + ggplot2::scale_color_manual(values = col)                                                                                   # set the color values
  p <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                # set the linetype values
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, border = border, cex = cex, pos = "bottom", hide = T) # polish plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                 # store in a named scalar list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                    # ...for processing
}

#' @describeIn plot_pcm Plot PCM item category information functions (ICIFs) for an item.
#' @export
plot_pcm_icifs <- function(test, abb, max.t, b, D = 1.702, inc.overall = T, item = NULL, quiet = F, dir = getwd(), sub.dir = "PCM", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {if (ptp::caller() == "plot_pcm_all") {ptp::say()} else {ptp::say("Build a plot of ICIFs for one item")}}                # user update
  t     <- ptp::even_ts(n = 5000, max.t = max.t)                                                                                       # generate evenly spaced thetas from -max.t to max.t
  file  <- ptp::p0(ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " ")), " Partial Credit Model ICIFs")                     # build plot filename prefix
  title <- ptp::p0(ptp::fork(base::is.null(item), "", ptp::p0("Item-", item, " ")), " PCM ICIFs")                                      # build plot title
  xlab <- "θ"                                                                                                                          # x-axis title
  ylab <- "P(X | θ)"                                                                                                                   # y-axis title
  sub  <- ptp::.sub_pcm_item(b, D = D)                                                                                                 # build plot subtitle
  np   <- ptp::N(t)                                                                                                                    # number of persons
  nb   <- ptp::N(b)                                                                                                                    # number of b-params
  nc   <- nb + 1                                                                                                                       # number of item score categories
  minT <- ptp::min0(t)                                                                                                                 # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                 # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                     # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                     # y-axis expansion controls for ggplot2
  col  <- base::c(ptp::ptp_colors(   nc), ptp::fork(inc.overall, "black", NULL))                                                       # get the first [nc] ptp-package colors (add one if overall curve should be included)
  lty  <- base::c(ptp::ptp_linetypes(nc), ptp::fork(inc.overall, 1      , NULL))                                                       # get the first [nc] ptp-package linetypes (add one if overall curve should be included)
  x    <- ptp::pcm_icifs(t, b, D = D)                                                                                                  # get an [np] by [nc] matrix of of item score information values
  levs <- 0:nb                                                                                                                         # item score values
  if (inc.overall) {                                                                                                                   # IF the overall IIF should be included
    x2   <- ptp::pcm_iif(t, b, D = D)                                                                                                  # : get the overall item information function
    levs <- base::c(levs, "overall")                                                                                                   # : add an overall score category
    levs <- base::factor(levs, levels = levs, ordered = T)                                                                             # : levels as ordered factor for item score labeling
    t    <- base::rep(t, nc + 1)                                                                                                       # : replicate theta for each curve
    info <- base::c(ptp::atoms(x), x2)                                                                                                 # : concatenate all information curves
    levs <- base::rep(levs, each = np)                                                                                                 # : replicate levels for each curve
    x    <- tibble::tibble(x = t, y = info, `Item Score` = levs)                                                                       # : store the plotting data with theta on x axis, information on y, aesthetics attached to item score
  } else {                                                                                                                             # ELSE
    levs <- base::factor(levs, levels = levs, ordered = T)                                                                             # : levels as ordered factor for item score labeling
    x    <- tibble::tibble(x = base::rep(t, nc), y = ptp::atoms(x), `Item Score` = base::rep(levs, each = np))                         # : build the plotting data frame (theta on x, probability on y, item score as aesthetic mapping)
  }                                                                                                                                    # END IF
  maxI <- 1.05 * ptp::max0(x$y)                                                                                                        # maximum information value
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y, color = `Item Score`, linetype = `Item Score`))                  # init the plot, mapping color and linetype to item score
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                    # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                               # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)      # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::ibrks(maxI      ), limits = base::c(0   , maxI), expand = exY)      # set the y-axis scale
  p <- p + ggplot2::scale_color_manual(values = col)                                                                                   # set the color values
  p <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                # set the linetype values
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, border = border, cex = cex, pos = "bottom", hide = T) # polish the plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                 # store in a named scalar list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                    # ...for processing
}

#' @describeIn plot_pcm Plot a PCM TCC, optionally with individual item contributions.
#' @export
plot_pcm_tcc <- function(test, abb, max.t, b, D = 1.702, items = F, quiet = F, dir = getwd(), sub.dir = "PCM", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {ptp::say("Build a PCM TCC plot", ptp::fork(items, " with individual item contributions", ""))}                                  # user update
  t     <- ptp::even_ts(n = 5000, max.t = max.t)                                                                                               # generate evenly spaced thetas from -max.t to max.t
  title <- ptp::p0("Partial Credit Model TCC", ptp::fork(!items, "", " (with item contributions)"))                                            # build plot title
  file  <- ptp::p0("PCM TCC", ptp::fork(!items, "", " (with items)"))                                                                          # build plot filename prefix
  xlab  <- "θ"                                                                                                                                 # x-axis title
  ylab  <- "E(X | θ)"                                                                                                                          # y-axis title
  ni    <- ptp::N(b)                                                                                                                           # number of items
  sub   <- ptp::.sub_pcm_test(b, D = D)                                                                                                        # build plot subtitle
  maxX  <- ptp::sum0(base::lengths(b))                                                                                                         # max possible total raw score
  TCC   <- ptp::pcm_tcc(t, b, D = D)                                                                                                           # calculate TCC
  minT  <- ptp::min0(t)                                                                                                                        # minimum theta value
  maxT  <- ptp::max0(t)                                                                                                                        # maximum theta value
  exX   <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                            # x-axis expansion controls for ggplot2
  exY   <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                            # y-axis expansion controls for ggplot2
  if (items) {                                                                                                                                 # IF item contributions should be included
    np   <- ptp::N(t)                                                                                                                          # : number of persons
    labT <- "test characteristic curve"                                                                                                        # : one label for the overall TCC
    labI <- "individual item contribution"                                                                                                     # : one label for each individual item contribution curve
    levs <- base::c(labT, labI)                                                                                                                # : levels for turning labels into ordered factor
    labI <- base::rep(labI, ni)                                                                                                                # : one label for each individual item contribution curve
    labs <- base::factor(base::rep(base::c(labT, labI), each = np), levels = levs, ordered = T)                                                # : labels for every data point (each label replicated for each person) as ordered factor
    grps <- base::rep(base::factor(1:(ni + 1), levels = 1:(ni + 1), ordered = T), each = np)                                                   # : create a group for each item plus the overall TCC to plot each item contribution curve as its own group
    ICCs <- ptp::pcm_iccs(t, b, D = D)                                                                                                         # : calculate all ICCs
    col  <- ptp::ptp_colors(2)                                                                                                                 # : color palette (blue for TCC, orange for item contributions
    col[2] <- scales::alpha(col[2], alpha = 0.25)                                                                                              # : set the opacity of the item contributions color
    for (i in 2:ni) {ICCs[ , i] <- ptp::rsums0(ICCs[ , (i - 1):i])}                                                                            # : FOR each item beyond 1: calculate cumulative sums across lower and current to replace individual ICCs
    x <- tibble::tibble(x = base::rep(t, ni + 1), y = ptp::atoms(TCC, ICCs), lab = labs, grp = grps)                                           # : build plotting data frame
    p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y, color = labs, group = grp))                                            # : init plot
    p <- p + ggplot2::geom_hline(yintercept = base::c(0, maxX), color = "grey60", linetype = "22", linewidth = 0.35)                           # : add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # : add a line geometry
    p <- p + ggplot2::scale_color_manual(values = col)                                                                                         # : set the color values
  } else {                                                                                                                                     # ELSE
    x <- tibble::tibble(x = t, y = TCC)                                                                                                        # : plotting data
    p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                       # : init plot
    p <- p + ggplot2::geom_hline(yintercept = base::c(0, maxX), color = "grey60", linetype = "22", linewidth = 0.35)                           # : add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # : add a line geometry
  }                                                                                                                                            # END IF
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)              # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::xbrks(maxX      ), limits = base::c(0   , maxX), expand = exY)              # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, border = border, cex = cex, pos = "bottom", hide = T)         # polish plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                         # store in a named scalar list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                            # ...for processing
}

#' @describeIn plot_pcm Plot a PCM TIF, optionally with individual item contributions.
#' @export
plot_pcm_tif <- function(test, abb, max.t, b, D = 1.702, items = F, quiet = F, dir = getwd(), sub.dir = "PCM", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {ptp::say("Build a PCM TIF plot", ptp::fork(items, " with individual item contributions", ""))}                                  # user update
  t     <- ptp::even_ts(n = 5000, max.t = max.t)                                                                                               # generate evenly spaced thetas from -max.t to max.t
  title <- ptp::p0("Partial Credit Model TIF", ptp::fork(!items, "", " (with item contributions)"))                                            # build plot title
  file  <- ptp::p0("PCM TIF", ptp::fork(!items, "", " (with items"))                                                                           # build plot filename prefix
  xlab  <- "θ"                                                                                                                                 # x-axis title
  ylab  <- "I(θ)"                                                                                                                              # y-axis title
  ni    <- ptp::N(b)                                                                                                                           # number of items
  sub   <- ptp::.sub_pcm_test(b, D = D)                                                                                                        # build plot subtitle
  TIF   <- ptp::pcm_tif(t, b, D = D)                                                                                                           # calculate TCTIFC
  maxI  <- 1.05 * ptp::max0(TIF)                                                                                                               # minimum information value
  minT  <- ptp::min0(t)                                                                                                                        # minimum theta value
  maxT  <- ptp::max0(t)                                                                                                                        # maximum theta value
  exX   <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                            # x-axis expansion controls for ggplot2
  exY   <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                            # y-axis expansion controls for ggplot2
  if (items) {                                                                                                                                 # IF item contributions should be included
    np   <- ptp::N(t)                                                                                                                          # : number of persons
    labT <- "test information function"                                                                                                        # : one label for the overall TCC
    labI <- "individual item contribution"                                                                                                     # : one label for each individual item contribution curve
    levs <- base::c(labT, labI)                                                                                                                # : levels for turning labels into ordered factor
    labI <- base::rep(labI, ni)                                                                                                                # : one label for each individual item contribution curve
    labs <- base::factor(base::rep(base::c(labT, labI), each = np), levels = levs, ordered = T)                                                # : labels for every data point (each label replicated for each person) as ordered factor
    grps <- base::rep(base::factor(1:(ni + 1), levels = 1:(ni + 1), ordered = T), each = np)                                                   # : create a group for each item plus the overall TCC to plot each item contribution curve as its own group
    IIFs <- ptp::pcm_iifs(t, b, D = D)                                                                                                         # : calculate all IIFs
    col  <- ptp::ptp_colors(2)                                                                                                                 # : color palette (blue for TCC, orange for item contributions
    col[2] <- scales::alpha(col[2], alpha = 0.25)                                                                                              # : set the opacity of the item contributions color
    for (i in 2:ni) {IIFs[ , i] <- ptp::rsums0(IIFs[ , (i - 1):i])}                                                                            # : FOR each item beyond 1: calculate cumulative sums across lower and current to replace individual ICCs
    x <- tibble::tibble(x = base::rep(t, ni + 1), y = ptp::atoms(TIF, IIFs), lab = labs, grp = grps)                                           # : build plotting data frame
    p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y, color = lab, group = grp))                                             # : init plot
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                          # : add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # : add a line geometry
    p <- p + ggplot2::scale_color_manual(values = col)                                                                                         # : set the color values
  } else {                                                                                                                                     # ELSE
    x <- tibble::tibble(x = t, y = TIF)                                                                                                        # : plotting data
    p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                       # : init plot
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                          # : add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # : add a line geometry
  }                                                                                                                                            # END IF
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT,maxT), limits = base::c(minT, maxT), expand = exX)               # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::ibrks(maxI     ), limits = base::c(0   , maxI), expand = exY)               # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, border = border, cex = cex, pos = "bottom", hide = T)         # polish the plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                                         # store in a named scalar list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)                            # ...for processing
}

#' @describeIn plot_pcm Plot a PCM CSEM curve.
#' @export
plot_pcm_csem <- function(test, abb, max.t, b, D = 1.702, quiet = F, dir = getwd(), sub.dir = "PCM", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {ptp::say("Build a PCM CSEM plot")}                                                                                 # user update
  t     <- ptp::even_ts(n = 5000, max.t = max.t)                                                                                  # generate evenly spaced thetas
  title <- "Partial Credit Model CSEM Curve"                                                                                      # plot title
  file  <- "CSEM_PCM"                                                                                                             # plot file name suffix
  xlab  <- "θ"                                                                                                                    # x-axis title
  ylab  <- "SE(θ)"                                                                                                                # y-axis title
  sub  <- ptp::.sub_pcm_test(b, D = D)                                                                                            # build plot subtitle
  CSEM <- ptp::pcm_csem(t, b, D = D)                                                                                              # calculate TCTIFC
  maxE <- 1.05 * ptp::max0(CSEM)                                                                                                  # minimum information value
  minT <- ptp::min0(t)                                                                                                            # minimum theta value
  maxT <- ptp::max0(t)                                                                                                            # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                # y-axis expansion controls for ggplot2
  x <- tibble::tibble(x = t, y = CSEM)                                                                                            # plotting data
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                            # init plot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                               # add horizontal reference line at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                          # add a line geometry
  p <- p + ggplot2::scale_x_continuous(name = xlab, breaks = ptp:::tbrks(minT,maxT), limits = base::c(minT, maxT), expand = exX)  # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ylab, breaks = ptp:::ibrks(maxE     ), limits = base::c(0   , maxE), expand = exY)  # set the y-axis scale
  p <- ptp::polish_plot(p, quiet = quiet, test = test, title = title, sub = sub, border = border, cex = cex)                      # polish plot appearance
  p <- ptp::named_scalar_list(p, file)                                                                                            # store in a named scalar list
  ptp::process_plots(p, quiet = quiet, abb = abb, dir = dir, sub.dir = sub.dir, h = h, w = w, dev = dev, dpi = dpi)               # ...for processing
}

#' @describeIn plot_pcm Builds and processes all of the following PCM plots:
#' \itemize{
#'   \item A test characteristic curve (TCC).
#'   \item A TCC with item contributions.
#'   \item A test information function (TIF).
#'   \item A TIF with item contributions.
#'   \item For each individual item:
#'   \itemize{
#'     \item An item characteristic curve (ICC).
#'     \item A single plot of all item-score characteristic curves (ISCCs).
#'     \item FA single plot of all item-score information functions (ISIFs) with the associated overall item information function (TIF).
#'   }
#' }
#' @export
plot_pcm_all <- function(test, abb, max.t, b, D = 1.702, inc.overall = T, quiet = F, dir = getwd(), sub.dir = "PCM", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300) {
  if (!quiet) {ptp::say("BUILD ALL POSSIBLE PCM PLOTS FOR A CONSTRUCTED-RESPONSE-ONLY TEST")}
  ni <- ptp::N(b)
  ptp::plot_pcm_csem(test, abb, max.t, b, D = D,            quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_pcm_tcc( test, abb, max.t, b, D = D, items = F, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_pcm_tif( test, abb, max.t, b, D = D, items = F, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_pcm_tcc( test, abb, max.t, b, D = D, items = T, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  ptp::plot_pcm_tif( test, abb, max.t, b, D = D, items = T, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  sub.dirs <- ptp::p0(sub.dir, base::.Platform$file.sep, base::c("ICCs", "IIFs", "ICCCs", "ICIFs"))
  if (!quiet) {ptp::say("Build ICC plots for all items"  )}; for (i in 1:ni) {ptp::plot_pcm_icc(  test, abb, max.t, b[[i]], D = D, item = i, quiet = quiet, dir = dir, sub.dir = sub.dirs[1], border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)}
  if (!quiet) {ptp::say("Build IIF plots for all items"  )}; for (i in 1:ni) {ptp::plot_pcm_iif(  test, abb, max.t, b[[i]], D = D, item = i, quiet = quiet, dir = dir, sub.dir = sub.dirs[2], border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)}
  if (!quiet) {ptp::say("Build ICCCs plots for all items")}; for (i in 1:ni) {ptp::plot_pcm_icccs(test, abb, max.t, b[[i]], D = D, item = i, quiet = quiet, dir = dir, sub.dir = sub.dirs[3], border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)}
  if (!quiet) {ptp::say("Build ICIFs plots for all items")}; for (i in 1:ni) {ptp::plot_pcm_icifs(test, abb, max.t, b[[i]], D = D, item = i, quiet = quiet, dir = dir, sub.dir = sub.dirs[4], border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)}
  if (!quiet) {ptp::say("DONE!")}
}

