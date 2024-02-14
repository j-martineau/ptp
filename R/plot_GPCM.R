GPCM_lab <- function(type, item = NULL) {
  prefix <- ptp::fork( base::is.null(item), "", ptp::p0("Item-", item, " "                 ))
  suffix <- ptp::fork(!base::is.null(item), "", ptp::p0(" (", base::sample(1:10000, 1), ")"))
  if      (type == "ICC"  ) {infix <- "GPCM Item Characteristic Curve"}
  else if (type == "IIF"  ) {infix <- "GPCM Item Information Function"}
  else if (type == "ICCCs") {infix <- "GPCM Item Category Characteristic Curves"}
  else                      {infix <- "GPCM Item Category Information Functions"}
  ptp::p0(prefix, infix, suffix)
}

GPCM_name <- function(type, item = NULL) {
  prefix <- ptp::fork( base::is.null(item), "", ptp::p0("Item-", item, " "                 ))
  suffix <- ptp::fork(!base::is.null(item), "", ptp::p0(" (", base::sample(1:10000, 1), ")"))
  if      (type == "ICC"  ) {infix <- "GPCM ICC"}
  else if (type == "IIF"  ) {infix <- "GPCM IIF"}
  else if (type == "ICCCs") {infix <- "GPCM ICCCs"}
  else                      {infix <- "GPCM ICIFs"}
  ptp::p0(prefix, infix, suffix)
}

#' @encoding UTF-8
#' @family IRT
#' @family GPCM
#' @family plots
#' @title Plot Item Score Characteristic Curves from Item Parameters of a Generalized Partial Credit Model (GPCM) Item
#' @inheritParams GPCM_ICCCs
#' @inheritParams polish_plot
#' @inheritParams process_plots
#' @param item Optional integer scalar item number.
#' @return If `return = TRUE`, a `ggplot` object, otherwise `NULL` (called for side effect of saving/rendering the plot).
#' @export
plot_GPCM_ICC <- function(t, b, a, D = 1.702, item = NULL, name = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, return = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "gpcm_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {if (ptp::caller() == "plot_GPCM_all") {ptp::say(".")} else {ptp::say("Build a GPCM item characteristic curve plot for one item")}}
  lab  <- ptp:::GPCM_lab( "ICC", item)                                                                                                   # build plot title
  name <- ptp:::GPCM_name("ICC", item)                                                                                                   # plot file name (generic default if not provided)
  sub  <- ptp::GPCM_item_subtitle(b, a, D = D, sub = sub)                                                                                # build plot subtitle
  maxX <- ptp::sum0(ptp::N(b))                                                                                                           # maximum item score
  minT <- ptp::min0(t)                                                                                                                   # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                   # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                       # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                       # y-axis expansion controls for ggplot2
  ex   <- ptp::GPCM_ICC(t, b, a, D = D)                                                                                                  # get an [np] by [nc] matrix of of score probabilities
  x    <- tibble::tibble(x = t, y = ex)                                                                                                  # build the plotting data frame (theta on x, probability on y, item score as aesthetic mapping)
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                   # init the plot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                      # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                 # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = "θ"     , breaks = ptp:::tbrks(t   ), limits = base::c(minT, maxT), expand = exX)          # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "E(x|θ)", breaks = ptp:::xbrks(maxX), limits = base::c(0   , maxX), expand = exY)          # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, .quiet = .quiet)                                 # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                   # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet) # and process
  if (return) {return(p)}
}

#' @encoding UTF-8
#' @family IRT
#' @family GPCM
#' @family plots
#' @title Plot Item Score Characteristic Curves from Item Parameters of a Generalized Partial Credit Model (GPCM) Item
#' @inheritParams plot_GPCM_ICC
#' @return If `return = TRUE`, a `ggplot` object, otherwise `NULL` (called for side effect of saving/rendering the plot).
#' @export
plot_GPCM_IIF <- function(t, b, a, D = 1.702, item = NULL, name = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, return = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "gpcm_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {if (ptp::caller() == "plot_GPCM_all") {ptp::say(".")} else {ptp::say("Build a GPCM item information function plot for one item")}}
  lab  <- ptp:::GPCM_lab( "IIF", item)                                                                                                   # build plot title
  name <- ptp:::GPCM_name("IIF", item)                                                                                                   # plot file name (generic default if not provided)
  sub  <- ptp::GPCM_item_subtitle(b, a, D = D, sub = sub)                                                                                # build plot subtitle
  minT <- ptp::min0(t)                                                                                                                   # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                   # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                       # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                       # y-axis expansion controls for ggplot2
  ix   <- ptp::GPCM_IIF(t, b, a, D = D)                                                                                                  # get an [np] by [nc] matrix of of item score information values
  maxI <- 1.05 * ptp::max0(ix)                                                                                                           # maximum information value
  x    <- tibble::tibble(x = t, y = ix)                                                                                                  # build plotting data frame (theta on x, information on y, )
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                   # init the plot
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                      # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                 # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = "θ"   , breaks = ptp:::tbrks(t   ), limits = base::c(minT, maxT), expand = exX)            # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "I(θ)", breaks = ptp:::ibrks(maxI), limits = base::c(0   , maxI), expand = exY)            # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, .quiet = .quiet)                                 # polish the plot apparance
  p <- ptp::named_scalar_list(p, name)                                                                                                   # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet) # and process
  if (return) {return(p)}
}

#' @encoding UTF-8
#' @family IRT
#' @family GPCM
#' @family plots
#' @title Plot Item Score Characteristic Curves from Item Parameters of a Generalized Partial Credit Model (GPCM) Item
#' @inheritParams plot_GPCM_IIF
#' @return If `return = TRUE`, a `ggplot` object, otherwise `NULL` (called for side effect of saving/rendering the plot).
#' @export
plot_GPCM_ICCCs <- function(t, b, a, D = 1.702, item = NULL, name = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, return = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "gpcm_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {if (ptp::caller() == "plot_GPCM_all") {ptp::say(".")} else {ptp::say("Build a plot of item category characteristic curves for one item")}}
  lab  <- ptp:::GPCM_lab( "ICCCs", item)                                                                                                 # build plot title
  name <- ptp:::GPCM_name("ICCCs", item)                                                                                                 # plot file name (generic default if not provided)
  np   <- ptp::N(t)                                                                                                                      # number of persons
  nb   <- ptp::N(b)                                                                                                                      # number of b-params
  nc   <- nb + 1                                                                                                                         # number of item score categories
  sub  <- ptp::GPCM_item_subtitle(b, a, D = D, sub = sub)                                                                                # build plot subtitle
  minT <- ptp::min0(t)                                                                                                                   # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                   # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                       # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                       # y-axis expansion controls for ggplot2
  col  <- ptp::ptp_colors(nc)                                                                                                            # get the first [ni] ptp-package colors
  lty  <- ptp::ptp_linetypes(nc)                                                                                                         # get the first [ni] ptp-package linetypes
  levs <- base::factor(0:nb, levels = 0:nb, ordered = T)                                                                                 # ordered factor levels for item scores
  levs <- base::rep(levs, each = np)                                                                                                     # replicate levels so that there are [np] replicates for each curve
  prob <- ptp::atoms(ptp::GPCM_ICCCs(t, b, a, D = D))                                                                                    # get an [np] by [nc] matrix of of score probabilities
  t    <- base::rep(t, nc)                                                                                                               # replicate theta for each curve
  x    <- tibble::tibble(x = t, y = prob, `Item Score` = levs)                                                                           # build the plotting data frame (theta on x, probability on y, item score for aesthetic mapping)
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y, color = `Item Score`, linetype = `Item Score`))                    # init the plot, mapping color and linetype to item score
  p <- p + ggplot2::geom_hline(yintercept = 0:1, color = "grey60", linetype = "22", linewidth = 0.35)                                    # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                 # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = "θ"     , breaks = ptp:::tbrks(t), limits = base::c(minT, maxT), expand = exX)             # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "P(x|θ)", breaks = ptp:::pbrks( ), limits = base::c(0   , 1   ), expand = exY)             # set the y-axis scale
  p <- p + ggplot2::scale_color_manual(values = col)                                                                                     # set the color values
  p <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                  # set the linetype values
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, leg.pos = "bottom", .quiet = .quiet)             # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                   # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet) # and process
  if (return) {return(p)}
}

#' @encoding UTF-8
#' @family IRT
#' @family GPCM
#' @family plots
#' @title Plot Item Score Characteristic Curves from Item Parameters of a Generalized Partial Credit Model (GPCM) Item
#' @inheritParams plot_GPCM_IIF
#' @param inc.overall Logical scalar indicating whether to include the overall item information function on the plot.
#' @return If `return = TRUE`, a `ggplot` object, otherwise `NULL` (called for side effect of saving/rendering the plot).
#' @export
plot_GPCM_ICIFs <- function(t, b, a, D = 1.702, inc.overall = T, item = NULL, name = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, return = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "gpcm_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {if (ptp::caller() == "plot_GPCM_all") {ptp::say(".")} else {ptp::say("Build a plot of item category information functions for one item")}}
  lab  <- ptp:::GPCM_lab( "ICIFs", item)                                                                                                   # build plot title
  name <- ptp:::GPCM_name("ICIFs", item)                                                                                                   # plot file name (generic default if not provided)
  np   <- ptp::N(t)                                                                                                                        # number of persons
  nb   <- ptp::N(b)                                                                                                                        # number of b-params
  nc   <- nb + 1                                                                                                                           # number of item score categories
  sub  <- ptp::GPCM_item_subtitle(b, a, D = D, sub = sub)                                                                                  # build plot subtitle
  minT <- ptp::min0(t)                                                                                                                     # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                     # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                         # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                         # y-axis expansion controls for ggplot2
  col  <- base::c(ptp::ptp_colors(   nc), ptp::fork(inc.overall, "black", NULL))                                                           # get the first [nc] ptp-package colors (add one if overall curve should be included)
  lty  <- base::c(ptp::ptp_linetypes(nc), ptp::fork(inc.overall, 1      , NULL))                                                           # get the first [nc] ptp-package linetypes (add one if overall curve should be included)
  x    <- ptp::GPCM_ICIFs(t, b, a, D = D)                                                                                                  # get an [np] by [nc] matrix of of item score information values
  levs <- 0:nb                                                                                                                             # item score values
  if (inc.overall) {                                                                                                                       # IF the overall IIF should be included
    x2   <- ptp::GPCM_IIF(t, b, a, D = D)                                                                                                  # : get the overall item information function
    levs <- base::c(levs, "overall")                                                                                                       # : add an overall score category
    levs <- base::factor(levs, levels = levs, ordered = T)                                                                                 # : levels as ordered factor for item score labeling
    t    <- base::rep(t, nc + 1)                                                                                                           # : replicate theta for each curve
    info <- base::c(ptp::atoms(x), x2)                                                                                                     # : concatenate all information curves
    levs <- base::rep(levs, each = np)                                                                                                     # : replicate levels for each curve
    x    <- tibble::tibble(x = t, y = info, `Item Score` = levs)                                                                           # : store the plotting data with theta on x axis, information on y, aesthetics attached to item score
  } else {                                                                                                                                 # ELSE
    levs <- base::factor(levs, levels = levs, ordered = T)                                                                                 # : levels as ordered factor for item score labeling
    x    <- tibble::tibble(x = base::rep(t, nc), y = ptp::atoms(x), `Item Score` = base::rep(levs, each = np))                             # : build the plotting data frame (theta on x, probability on y, item score as aesthetic mapping)
  }                                                                                                                                        # END IF
  maxI <- 1.05 * ptp::max0(x$y)                                                                                                            # maximum information value
  p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y, color = `Item Score`, linetype = `Item Score`))                      # init the plot, mapping color and linetype to item score
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                        # add light grey dashed horizontal reference lines at y = 0
  p <- p + ggplot2::geom_line(na.rm = T)                                                                                                   # add a line geometry to the plot
  p <- p + ggplot2::scale_x_continuous(name = "θ"   , breaks = ptp:::tbrks(t   ), limits = base::c(minT, maxT), expand = exX)              # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "I(θ)", breaks = ptp:::ibrks(maxI), limits = base::c(0   , maxI), expand = exY)              # set the y-axis scale
  p <- p + ggplot2::scale_color_manual(values = col)                                                                                       # set the color values
  p <- p + ggplot2::scale_linetype_manual(values = lty)                                                                                    # set the linetype values
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, leg.pos = "bottom", .quiet = .quiet)               # polish the plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                     # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)   # and process
  if (return) {return(p)}
}

#' @encoding UTF-8
#' @name plot_GPCM_test
#' @family GPCM
#' @family plots
#' @title Plot a Generalized Partial Credit model (GPCM) Test Characteristic Curve (TIF) or a Test Information Function (TIF)
#' @description Plot a TCC or a TIFF for a Test Composed Solely of Construct Response Items Modeled with the GPCM IRT model.
#' @inheritParams GPCM_test
#' @inheritParams polish_plot
#' @inheritParams process_plots
#' @param items Logical scalar indicating whether to include individual item contributions.
#' @return `NULL` (called for the side effect of saving and/or rendering plots).
NULL #>

#' @describeIn plot_GPCM_test Plot a GPCM TCC, optionally with individual item contributions.
#' @export
plot_GPCM_TCC <- function(t, b, a, D = 1.702, items = F, name = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "gpcm_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {ptp::say("Build a GPCM TCC plot", ptp::fork(items, " with individual item contributions", ""))}
  ni   <- ptp::N(a)                                                                                                                      # number of items
  maxX <- ptp::sum0(base::lengths(b))                                                                                                    # max possible total raw score
  TCC  <- ptp::GPCM_TCC(t, b, a, D = D)                                                                                                  # calculate TCC
  sub  <- ptp::GPCM_test_subtitle(b, a, D = D, sub = sub)                                                                                # build plot subtitle
  minT <- ptp::min0(t)                                                                                                                   # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                   # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                       # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                       # y-axis expansion controls for ggplot2
  if (items) {                                                                                                                           # IF item contributions should be included
    name <- ptp::fork(base::is.null(name), "GPCM TCC with item contributions", name)                                                     # : build the file name
    lab  <- "Generalized Partial Credit Model Test Characteristic Curve\nwith Individual Item Contributions"                             # : plot title
    np   <- ptp::N(t)                                                                                                                    # : number of persons
    labT <- "Test Characteristic Curve"                                                                                                  # : one label for the overall TCC
    labI <- "Individual Item Contribution"                                                                                               # : one label for each individual item contribution curve
    levs <- base::c(labT, labI)                                                                                                          # : levels for turning labels into ordered factor
    labI <- base::rep(labI, ni)                                                                                                          # : one label for each individual item contribution curve
    labs <- base::factor(base::rep(base::c(labT, labI), each = np), levels = levs, ordered = T)                                          # : labels for every data point (each label replicated for each person) as ordered factor
    grps <- base::rep(base::factor(1:(ni + 1), levels = 1:(ni + 1), ordered = T), each = np)                                             # : create a group for each item plus the overall TCC to plot each item contribution curve as its own group
    ICCs <- ptp::GPCM_ICCs(t, b, a, D = D)                                                                                               # : calculate all ICCs
    col  <- ptp::ptp_colors(2)                                                                                                           # : color palette (blue for TCC, orange for item contributions
    col[2] <- scales::alpha(col[2], alpha = 0.25)                                                                                        # : set the opacity of the item contributions color
    for (i in 2:ni) {ICCs[ , i] <- ptp::rsums0(ICCs[ , (i - 1):i])}                                                                      # : FOR each item beyond 1: calculate cumulative sums across lower and current to replace individual ICCs
    x <- tibble::tibble(x = base::rep(t, ni + 1), y = ptp::atoms(TCC, ICCs), lab = labs, grp = grps)                                     # : build plotting data frame
    p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y, color = labs, group = grp))                                      # : init plot
    p <- p + ggplot2::geom_hline(yintercept = base::c(0, maxX), color = "grey60", linetype = "22", linewidth = 0.35)                     # : add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                               # : add a line geometry
    p <- p + ggplot2::scale_color_manual(values = col)                                                                                   # : set the color values
  } else {                                                                                                                               # ELSE
    name <- ptp::fork(base::is.null(name), "GPCM TCC", name)                                                                             # : build the file name
    lab  <- "Generalized Partial Credit Model Test Characteristic Curve"                                                                 # : plot title
    x <- tibble::tibble(x = t, y = TCC)                                                                                                  # : plotting data
    p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                 # : init plot
    p <- p + ggplot2::geom_hline(yintercept = base::c(0, maxX), color = "grey60", linetype = "22", linewidth = 0.35)                     # : add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                               # : add a line geometry
  }                                                                                                                                      # END IF
  p <- p + ggplot2::scale_x_continuous(name = "θ"     , breaks = ptp:::tbrks(t   ), limits = base::c(minT, maxT), expand = exX)          # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "E(x|θ)", breaks = ptp:::xbrks(maxX), limits = base::c(0   , maxX), expand = exY)          # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, hide.leg.lab = T, leg.pos = "bottom", .quiet = .quiet) # polish the plot appearance, hiding the legend label
  p <- ptp::named_scalar_list(p, name)                                                                                                   # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet) # and process
}

#' @describeIn plot_GPCM_test Plot a GPCM TIF, optionally with individual item contributions.
#' @export
plot_GPCM_TIF <- function(t, b, a, D = 1.702, items = F, name = NULL, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "gpcm_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  if (!.quiet) {ptp::say("Build a GPCM TIF plot", ptp::fork(items, " with individual item contributions", ""))}
  ni   <- ptp::N(a)                                                                                                                      # number of items
  TIF  <- ptp::GPCM_TIF(t, b, a, D = D)                                                                                                  # calculate TCTIFC
  maxI <- 1.05 * ptp::max0(TIF)                                                                                                          # minimum information value
  sub  <- ptp::GPCM_test_subtitle(b, a, D = D, sub = sub)                                                                                # build plot subtitle
  minT <- ptp::min0(t)                                                                                                                   # minimum theta value
  maxT <- ptp::max0(t)                                                                                                                   # maximum theta value
  exX  <- ggplot2::expansion(mult = 0.00, add = 0)                                                                                       # x-axis expansion controls for ggplot2
  exY  <- ggplot2::expansion(mult = 0.02, add = 0)                                                                                       # y-axis expansion controls for ggplot2
  if (items) {                                                                                                                           # IF item contributions should be included
    name <- ptp::fork(base::is.null(name), "GPCM TIF with item contributions", name)                                                     # : build the file name
    lab  <- "Generalized Partial Credit Model Test Information Function\nwith Individual Item Contributions"                             # : plot title
    np   <- ptp::N(t)                                                                                                                    # : number of persons
    labT <- "Test Characteristic Curve"                                                                                                  # : one label for the overall TCC
    labI <- "Individual Item Contribution"                                                                                               # : one label for each individual item contribution curve
    levs <- base::c(labT, labI)                                                                                                          # : levels for turning labels into ordered factor
    labI <- base::rep(labI, ni)                                                                                                          # : one label for each individual item contribution curve
    labs <- base::factor(base::rep(base::c(labT, labI), each = np), levels = levs, ordered = T)                                          # : labels for every data point (each label replicated for each person) as ordered factor
    grps <- base::rep(base::factor(1:(ni + 1), levels = 1:(ni + 1), ordered = T), each = np)                                             # : create a group for each item plus the overall TCC to plot each item contribution curve as its own group
    IIFs <- ptp::GPCM_IIFs(t, b, a, D = D)                                                                                               # : calculate all IIFs
    col  <- ptp::ptp_colors(2)                                                                                                           # : color palette (blue for TCC, orange for item contributions
    col[2] <- scales::alpha(col[2], alpha = 0.25)                                                                                        # : set the opacity of the item contributions color
    for (i in 2:ni) {IIFs[ , i] <- ptp::rsums0(IIFs[ , (i - 1):i])}                                                                      # : FOR each item beyond 1: calculate cumulative sums across lower and current to replace individual ICCs
    x <- tibble::tibble(x = base::rep(t, ni + 1), y = ptp::atoms(TIF, IIFs), lab = labs, grp = grps)                                     # : build plotting data frame
    p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y, color = lab, group = grp))                                       # : init plot
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                    # : add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                               # : add a line geometry
    p <- p + ggplot2::scale_color_manual(values = col)                                                                                   # : set the color values
  } else {                                                                                                                               # ELSE
    name <- ptp::fork(base::is.null(name), "GPCM TIF", name)                                                                             # : build the file name
    lab  <- "Generalized Partial Credit Model Test Information Function"                                                                 # : plot title
    x <- tibble::tibble(x = t, y = TIF)                                                                                                  # : plotting data
    p <- ggplot2::ggplot(data = x, mapping = ggplot2::aes(x = x, y = y))                                                                 # : init plot
    p <- p + ggplot2::geom_hline(yintercept = 0, color = "grey60", linetype = "22", linewidth = 0.35)                                    # : add horizontal reference line at y = 0
    p <- p + ggplot2::geom_line(na.rm = T)                                                                                               # : add a line geometry
  }                                                                                                                                      # END IF
  p <- p + ggplot2::scale_x_continuous(name = "θ"   , breaks = ptp:::tbrks(t   ), limits = base::c(minT, maxT), expand = exX)            # set the x-axis scale
  p <- p + ggplot2::scale_y_continuous(name = "I(θ)", breaks = ptp:::ibrks(maxI), limits = base::c(0   , maxI), expand = exY)            # set the y-axis scale
  p <- ptp::polish_plot(p, lab = lab, sub = sub, cap = cap, border = border, cex = cex, hide.leg.lab = T, leg.pos = "bottom", .quiet = .quiet) # polish plot appearance
  p <- ptp::named_scalar_list(p, name)                                                                                                   # store in a named scalar list
  ptp::process_plots(p, save, print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet) # and process
}

#' @encoding UTF-8
#' @family IRT
#' @family GPCM
#' @family plots
#' @title Build and Process Test-Level and Item-Level Generalized Partial Credit Model (GPCM) Plots Given Person and Item Parameters for a Test Composed Solely of Constructed Response Items
#' @description Builds and processes all of the following GPCM plots:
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
#' @inheritParams plot_GPCM_test
#' @return `NULL` (called for side effect of building and processing plots).
#' @export
plot_GPCM_all <- function(t, b, a, D = 1.702, sub = NULL, cap = NULL, border = "black", cex = 1, save = T, print = F, h = 6.5, w = 6.5, dir = getwd(), sub.dir = "gpcm_plots", prefix = NULL, dev = "png", dpi = 300, .quiet = F) {
  ni <- ptp::N(a)
  if (!.quiet) {ptp::say("BUILD ALL POSSIBLE GPCM PLOTS FOR A CONSTRUCTED-RESPONSE-ONLY TEST")}
  ptp::plot_GPCM_TCC(t, b, a, D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_GPCM_TIF(t, b, a, D = D, items = F, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_GPCM_TCC(t, b, a, D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  ptp::plot_GPCM_TIF(t, b, a, D = D, items = T, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dir, prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)
  sub.dirs <- ptp::p0(sub.dir, base::.Platform$file.sep, "item_", base::c("ICCs", "IIFs", "ICCCs", "ICIFs"))
  if (!.quiet) {ptp::say("Build item characteristic curve plots for all items")};          for (i in 1:ni) {ptp::plot_GPCM_ICC(  t, b[[i]], a[i], D = D, item = i, name = NULL, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dirs[1], prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)}
  if (!.quiet) {ptp::say("Build item information function plots for all items")};          for (i in 1:ni) {ptp::plot_GPCM_IIF(  t, b[[i]], a[i], D = D, item = i, name = NULL, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dirs[2], prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)}
  if (!.quiet) {ptp::say("Build item category characteristic curve plots for all items")}; for (i in 1:ni) {ptp::plot_GPCM_ICCCs(t, b[[i]], a[i], D = D, item = i, name = NULL, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dirs[3], prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)}
  if (!.quiet) {ptp::say("Build item category information function plots for all items")}; for (i in 1:ni) {ptp::plot_GPCM_ICIFs(t, b[[i]], a[i], D = D, item = i, name = NULL, sub = sub, cap = cap, border = border, cex = cex, save = save, print = print, h = h, w = w, dir = dir, sub.dir = sub.dirs[4], prefix = prefix, dev = dev, dpi = dpi, .quiet = .quiet)}
  if (!.quiet) {ptp::say("DONE!")}
}
