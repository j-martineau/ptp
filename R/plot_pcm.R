#' @encoding UTF-8
#' @family pcm_functions
#' @title Item- and Test-Level Plots for the Partial Credit Model (PCM)
#' @inheritParams pcm
#' @inheritParams polish_plot
#' @inheritParams process_plots
#' @return `NULL` (called for side effect of saving/rendering a plot).
#' @export
plot_pcm <- function() {utils::help("plot_pcm", package = "ptp")}

#' @describeIn plot_pcm_item Plot a PCM item characteristic curve (ICC).
#' @export
plot_pcm_icc <- function(t, b, D = 1.702, test = NULL, prefix = NULL, item = NULL, sub = NULL, border = "black", cex = 1, save = T, print = F, return = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "pcm_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "pcm")
  test <- ptp::.test(test, "pcm")
  if (!.quiet) {if (ptp::caller() == "plot_pcm_all") {ptp::say(".")} else {ptp::say("Build a PCM ICC plot for one item")}}
  lab  <- ptp:::pcm_lab( "icc", item)                                                                                                     # build plot title
  name <- ptp:::pcm_name("icc", item)                                                                                                     # plot file name (generic default if not provided)
  sub  <- ptp::pcm_item_subtitle(b, D = D, sub = sub)                                                                                     # build plot subtitle
  cap  <- ptp::.cap(test)                                                                                                                 # build plot caption
  maxX <- ptp::sum0(ptp::N(b))                                                                                                            # maximum item score
  minT <- ptp::min0(t)                                                                                                                    # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                    # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                        # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                        # y-axis expansion controls for ggplot2
  ex   <- ptp::pcm_icc(t, b, D = D)                                                                                                       # get an [np] by [nc] matrix of of score probabilities
  x    <- tibble::tibble(x = t, y = ex)                                                                                                   # build the plotting data frame (theta on x, probability on y, item score as aesthetic mapping)
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                    # init the plot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                       # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                  # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t), breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX) # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(e), breaks = ptp:::xbrks(maxX      ), limits = base::c(0   , maxX), expand = exY) # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, .quiet = .quiet)                                  # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                    # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)  # and process
  if (return) {return(p)}
}

#' @describeIn plot_pcm_item Plot a PCM item information function (IIF).
#' @export
plot_pcm_iif <- function(t, b, D = 1.702, test = NULL, prefix = NULL, item = NULL, sub = NULL, border = "black", cex = 1, save = T, print = F, return = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "pcm_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "pcm")
  test <- ptp::.test(test, "pcm")
  if (!.quiet) {if (ptp::caller() == "plot_pcm_all") {ptp::say(".")} else {ptp::say("Build a PCM IIF plot for one item")}}
  lab  <- ptp:::pcm_lab( "iif", item)                                                                                                        # build plot title
  name <- ptp:::pcm_name("iif", item)                                                                                                        # plot file name (generic default if not provided)
  sub  <- ptp::pcm_item_subtitle(b, D = D, sub = sub)                                                                                        # build plot subtitle
  cap  <- ptp::.cap(test)                                                                                                                    # build plot caption
  minT <- ptp::min0(t)                                                                                                                       # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                       # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                           # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                           # y-axis expansion controls for ggplot2
  ix   <- ptp::pcm_iif(t, b, D = D)                                                                                                          # get an [np] by [nc] matrix of of item score information values
  maxI <- 1.05 * ptp::max0(ix)                                                                                                               # maximum information value
  x    <- tibble::tibble(x = t, y = ix)                                                                                                      # build plotting data frame (theta on x, information on y, )
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                       # init the plot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                          # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t   ), breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX) # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(info), breaks = ptp:::ibrks(maxI      ), limits = base::c(0   , maxI), expand = exY) # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, .quiet = .quiet)                                     # polish the plot apparance
  p <- ptp::named_scalar_list(p, name)                                                                                                       # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)     # and process
  if (return) {return(p)}
}

#' @describeIn plot_pcm_item Plot PCM item category characteristic curves (ICCCs) for an item.
#' @export
plot_pcm_icccs <- function(t, b, D = 1.702, test = NULL, prefix = NULL, item = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, return = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "pcm_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "pcm")
  test <- ptp::.test(test, "pcm")
  if (!.quiet) {if (ptp::caller() == "plot_pcm_all") {ptp::say(".")} else {ptp::say("Build a plot of ICCCs for one item")}}
  lab  <- ptp:::pcm_lab( "icccs", item)                                                                                                  # build plot title
  name <- ptp:::pcm_name("icccs", item)                                                                                                  # plot file name (generic default if not provided)
  np   <- ptp::N(t)                                                                                                                      # number of persons
  nb   <- ptp::N(b)                                                                                                                      # number of b-params
  nc   <- nb + 1                                                                                                                         # number of item score categories
  sub  <- ptp::pcm_item_subtitle(b, D = D, sub = sub)                                                                                    # build plot subtitle
  minT <- ptp::min0(t)                                                                                                                   # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                   # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                       # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                       # y-axis expansion controls for ggplot2
  col  <- ptp::ptp_colors(nc)                                                                                                            # get the first [ni] ptp-package colors
  lty  <- ptp::ptp_linetypes(nc)                                                                                                         # get the first [ni] ptp-package linetypes
  levs <- base::factor(0:nb, levels = 0:nb, ordered = T)                                                                                 # ordered factor levels for item scores
  levs <- base::rep(levs, each = np)                                                                                                     # replicate levels so that there are [np] replicates for each curve
  prob <- ptp::atoms(ptp::pcm_icccs(t, b, D = D))                                                                                        # get an [np] by [nc] matrix of of score probabilities
  t    <- base::rep(t, nc)                                                                                                               # replicate theta for each curve
  x    <- tibble::tibble(x = t, y = prob, `Item Score` = levs)                                                                           # build the plotting data frame (theta on x, probability on y, item score for aesthetic mapping)
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y, color = `Item Score`, linetype = `Item Score`))                    # init the plot, mapping color and linetype to item score
  p <- p + ggplot2::geom_hline(yintercept = 0:1, color = "grey60", linetype = "22", linewidth = 0.35)                                    # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                 # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = "θ"       , breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)  # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "P(x | θ)", breaks = ptp:::pbrks(          ), limits = base::c(0   , 1   ), expand = exY)  # set the y-axis scale
  p <- p + ggplot2::scale_color_manual(values = col)                                                                                     # set the color values
  p <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                  # set the linetype values
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, leg.pos = "bottom", .quiet = .quiet)             # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                   # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet) # and process
  if (return) {return(p)}
}

#' @describeIn plot_pcm_item Plot PCM item category information functions (ICIFs) for an item.
#' @export
plot_pcm_icifs <- function(t, b, D = 1.702, inc.overall = T, test = NULL, prefix = NULL, item = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, return = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "pcm_plots", dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {if (ptp::caller() == "plot_pcm_all") {ptp::say(".")} else {ptp::say("Build a plot of ICIFs for one item")}}
  prefix <- ptp::.prefix(prefix, "pcm")
  suffix <- ptp::.suffix("icifs", item)                                                                                                      # plot file name (generic default if not provided)
  title <- ptp::.title("pcm_icifs")                                                                                                      # build plot title
  test <- ptp::.test(test, "pcm")
  np   <- ptp::N(t)                                                                                                                          # number of persons
  nb   <- ptp::N(b)                                                                                                                          # number of b-params
  nc   <- nb + 1                                                                                                                             # number of item score categories
  sub  <- ptp::pcm_item_subtitle(b, D = D, sub = sub)                                                                                        # build plot subtitle
  minT <- ptp::min0(t)                                                                                                                       # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                       # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                           # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                           # y-axis expansion controls for ggplot2
  col  <- base::c(ptp::ptp_colors(   nc), ptp::fork(inc.overall, "black", NULL))                                                             # get the first [nc] ptp-package colors (add one if overall curve should be included)
  lty  <- base::c(ptp::ptp_linetypes(nc), ptp::fork(inc.overall, 1      , NULL))                                                             # get the first [nc] ptp-package linetypes (add one if overall curve should be included)
  x    <- ptp::gpm_icifs(t, b, D = D)                                                                                                        # get an [np] by [nc] matrix of of item score information values
  levs <- 0:nb                                                                                                                               # item score values
  if (inc.overall) {                                                                                                                         # IF the overall IIF should be included
    x2   <- ptp::pcm_iif(t, b, D = D)                                                                                                        # : get the overall item information function
    levs <- base::c(levs, "overall")                                                                                                         # : add an overall score category
    levs <- base::factor(levs, levels = levs, ordered = T)                                                                                   # : levels as ordered factor for item score labeling
    t    <- base::rep(t, nc + 1)                                                                                                             # : replicate theta for each curve
    info <- base::c(ptp::atoms(x), x2)                                                                                                       # : concatenate all information curves
    levs <- base::rep(levs, each = np)                                                                                                       # : replicate levels for each curve
    x    <- tibble::tibble(x = t, y = info, `Item Score` = levs)                                                                             # : store the plotting data with theta on x axis, information on y, aesthetics attached to item score
  } else {                                                                                                                                   # ELSE
    levs <- base::factor(levs, levels = levs, ordered = T)                                                                                   # : levels as ordered factor for item score labeling
    x    <- tibble::tibble(x = base::rep(t, nc), y = ptp::atoms(x), `Item Score` = base::rep(levs, each = np))                               # : build the plotting data frame (theta on x, probability on y, item score as aesthetic mapping)
  }                                                                                                                                          # END IF
  maxI <- 1.05 * ptp::max0(x$y)                                                                                                              # maximum information value
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y, color = `Item Score`, linetype = `Item Score`))                        # init the plot, mapping color and linetype to item score
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                          # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t   ), breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX) # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(info), breaks = ptp:::ibrks(maxI      ), limits = base::c(0   , maxI), expand = exY) # set the y-axis scale
  p <- p + ggplot2::scale_color_manual(values = col)                                                                                         # set the color values
  p <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                      # set the linetype values
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, leg.pos = "bottom", .quiet = .quiet)                 # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                       # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)     # and process
  if (return) {return(p)}
}

#' @describeIn plot_pcm Plot a PCM TCC, optionally with individual item contributions.
#' @export
plot_pcm_tcc <- function(t, b, D = 1.702, items = F, test = NULL, prefix = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "pcm_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "pcm")
  test <- ptp::.test(test, "pcm")
  if (!.quiet) {ptp::say("Build a PCM TCC plot", ptp::fork(items, " with individual item contributions", ""))}
  ni   <- ptp::N(b)                                                                                                                            # number of items
  maxX <- ptp::sum0(base::lengths(b))                                                                                                          # max possible total raw score
  TCC  <- ptp::pcm_tcc(t, b, D = D)                                                                                                            # calculate TCC
  sub  <- ptp::pcm_test_subtitle(b, D = D, sub = sub)                                                                                          # build plot subtitle
  minT <- ptp::min0(t)                                                                                                                         # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                         # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                             # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                             # y-axis expansion controls for ggplot2
  if (items) {                                                                                                                                 # IF item contributions should be included
    name <- "tcc_with_item_contributions"                                                                                                      # : plot file name suffix
    lab  <- "Partial Credit Model Test Characteristic\nCurve with Individual Item Contributions"                                               # : plot title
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
    name <- "tcc"                                                                                                                              # : plot file name suffix
    lab  <- "Partial Credit Model Test Characteristic Curve"                                                                                   # : plot title
    x <- tibble::tibble(x = t, y = TCC)                                                                                                        # : plotting data
    p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                       # : init plot
    p <- p + ggplot2::geom_hline(yintercept = base::c(0, maxX), color = "grey60", linetype = "22", linewidth = 0.35)                           # : add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # : add a line geometry
  }                                                                                                                                            # END IF
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t), breaks = ptp:::tbrks(minT, maxT), limits = base::c(minT, maxT), expand = exX)      # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(e), breaks = ptp:::xbrks(maxX      ), limits = base::c(0   , maxX), expand = exY)      # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, hide.leg.lab = T, leg.pos = "bottom", .quiet = .quiet) # polish the plot appearance, hiding the legend label
  p <- ptp::named_scalar_list(p, name)                                                                                                         # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)       # and process
}

#' @describeIn plot_pcm Plot a PCM TIF, optionally with individual item contributions.
#' @export
plot_pcm_tif <- function(t, b, D = 1.702, items = F, test = NULL, prefix = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "pcm_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "pcm")
  test <- ptp::.test(test, "pcm")
  if (!.quiet) {ptp::say("Build a PCM TIF plot", ptp::fork(items, " with individual item contributions", ""))}
  ni   <- ptp::N(b)                                                                                                                            # number of items
  TIF  <- ptp::pcm_tif(t, b, D = D)                                                                                                            # calculate TCTIFC
  maxI <- 1.05 * ptp::max0(TIF)                                                                                                                # minimum information value
  sub  <- ptp::pcm_test_subtitle(b, D = D, sub = sub)                                                                                          # build plot subtitle
  minT <- ptp::min0(t)                                                                                                                         # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                         # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                             # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                             # y-axis expansion controls for ggplot2
  if (items) {                                                                                                                                 # IF item contributions should be included
    name <- "tcc_with_item_contributions"                                                                                                      # : plot file name suffix
    lab  <- "Partial Credit Model Test Information\nFunction with Individual Item Contributions"                                               # : plot title
    np   <- ptp::N(t)                                                                                                                          # : number of persons
    labT <- "Test Characteristic Curve"                                                                                                        # : one label for the overall TCC
    labI <- "Individual Item Contribution"                                                                                                     # : one label for each individual item contribution curve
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
    name <- "tcc"                                                                                                                              # : plot file name suffix
    lab <- "Partial Credit Model Test Information Function"                                                                                    # : plot title
    x <- tibble::tibble(x = t, y = TIF)                                                                                                        # : plotting data
    p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                       # : init plot
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                          # : add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                                     # : add a line geometry
  }                                                                                                                                            # END IF
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t   ), breaks = ptp:::tbrks(minT,maxT), limits = base::c(minT, maxT), expand = exX)    # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(info), breaks = ptp:::ibrks(maxI     ), limits = base::c(0   , maxI), expand = exY)    # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, hide.leg.lab = T, leg.pos = "bottom", .quiet = .quiet) # polish plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                         # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)       # and process
}

#' @describeIn plot_pcm Plot a PCM CSEM curve.
#' @export
plot_pcm_csem <- function(t, b, D = 1.702, items = F, test = NULL, prefix = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "pcm_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "pcm")
  test <- ptp::.test(test, "pcm")
  if (!.quiet) {ptp::say("Build a PCM CSEM plot")}
  CSEM <- ptp::pcm_tif(t, b, D = D)                                                                                                            # calculate TCTIFC
  maxE <- 1.05 * ptp::max0(CSEM)                                                                                                               # minimum information value
  sub  <- ptp::pcm_test_subtitle(b, D = D, sub = sub)                                                                                          # build plot subtitle
  minT <- ptp::min0(t)                                                                                                                         # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                         # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                             # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                             # y-axis expansion controls for ggplot2
  name <- "csem"                                                                                                                               # : plot file name suffix
  lab <- "Partial Credit Model Conditional\nStandard Error of Measurement"                                                                     # : plot title
  x <- tibble::tibble(x = t, y = CSEM)                                                                                                         # : plotting data
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                         # : init plot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                            # : add horizontal reference line at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                       # : add a line geometry
  p <- p + ggplot2::scale_x_continuous(name = ptp::.lab(t   ), breaks = ptp:::tbrks(minT,maxT), limits = base::c(minT, maxT), expand = exX)    # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = ptp::.lab(csem), breaks = ptp:::ebrks(maxE     ), limits = base::c(0   , maxE), expand = exY)    # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, hide.leg.lab = T, leg.pos = "bottom", .quiet = .quiet) # polish plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                         # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)       # and process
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
plot_pcm_all <- function(t, b, D = 1.702, test = NULL, prefix = NULL, sub = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "pcm_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "pcm")
  test <- ptp::.test(test, "pcm")
  ni <- ptp::N(b)
  if (!.quiet) {ptp::say("BUILD ALL POSSIBLE PCM PLOTS FOR A CONSTRUCTED-RESPONSE-ONLY TEST")}
  ptp::plot_pcm_tcc( t, b, D = D, items = F, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_pcm_tif( t, b, D = D, items = F, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_pcm_tcc( t, b, D = D, items = T, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_pcm_tif( t, b, D = D, items = T, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_pcm_csem(t, b, D = D,            test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet)
  sub.dirs <- ptp::p0(sub.dir, base::.Platform$file.sep, "item_", base::c("ICCs", "IIFs", "ICCCs", "ICIFs"))
  if (!.quiet) {ptp::say("Build ICC plots for all items" )}; for (i in 1:ni) {ptp::plot_pcm_icc(  t, b[[i]], D = D, item = i, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dirs[1], dev = dev, dpi = dpi, .quiet = .quiet)}
  if (!.quiet) {ptp::say("Build IIF plots for all items" )}; for (i in 1:ni) {ptp::plot_pcm_iif(  t, b[[i]], D = D, item = i, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dirs[2], dev = dev, dpi = dpi, .quiet = .quiet)}
  if (!.quiet) {ptp::say("Build ICCC plots for all items")}; for (i in 1:ni) {ptp::plot_pcm_icccs(t, b[[i]], D = D, item = i, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dirs[3], dev = dev, dpi = dpi, .quiet = .quiet)}
  if (!.quiet) {ptp::say("Build ICIF plots for all items")}; for (i in 1:ni) {ptp::plot_pcm_icifs(t, b[[i]], D = D, item = i, test = test, prefix = prefix, sub = sub, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dirs[4], dev = dev, dpi = dpi, .quiet = .quiet)}
  if (!.quiet) {ptp::say("DONE!")}
}

#' @encoding UTF-8
#' @family sim
#' @family pcm_functions
#' @title Simulate a Constructed Response Test from Partial Credit Model (PCM) IRT Parameters, Analyze It via PCM, Plot the Results, and Return the Results
#' @inheritParams sim_pcm
#' @inheritParams plot_pcm
#' @return A list with the following structure:
#' ```
#'   $ test     Character scalar name of the simulated test
#'   $ prefix   Character scalar plot file name prefix for the simulated test
#'   $ t        A vector of [np] theta parameters.
#'   $ b        A list of [ni] vectors of PCMM item [b] parameters.
#'   $ a        A vector of [ni] item [a] parameters
#'   $ X        An [np] by [ni] matrix of item scores.
#'   $ x        A vector of [np] total raw scores
#'   $ settings A named list containing all arguments of this function except for [.quiet]
#' ```
#' @export
plot_sim_pcm_all <- function(test = NULL, prefix = NULL, np = 10000, ni = 12, mt = 0, st = 1, gt = 0, mb = -1, sb = 0.7, gb = 0, D = 1.702, lims.max.x = c(2, 7), m.db = 0.5, s.db = 0.15, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "PCM_plots", dev = "png", dpi = 300, .quiet = F) {
  prefix <- ptp::.prefix(prefix, "pcm")
  test <- ptp::.test(test, "pcm")
  x <- ptp::sim_pcm(test = test, prefix = prefix, np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D, lims.max.x = lims.max.x, m.db = m.db, s.db = s.db, .quiet = .quiet)
  ptp::plot_pcm_all(x$t, x$b, D = D, sub = sub, test = test, prefix = prefix, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, dev = dev, dpi = dpi, .quiet = .quiet)
  x
}
