#' @encoding UTF-8
#' @family sim_scales
#' @title Get Default Scale Simulation Parameters
#' @description **`sim_scale_default_params`** gets a list of default scaling parameters for each combination of psychometric model and scaling method, depending on simulation settings.
#' \cr\cr **`sim_scale_default_param`** gets the value of a default scaling parameter for a specified psychometric model, scaling method, and scaling parameter name, depending on simulation settings.
#' @param settings A list of simulation settings.
#' @param model Character scalar psychometric model from `c('CTT', '1PL', '2PL', 'ETX')`.
#' @param method Character scalar scaling method from `c('loss_hoss', 'piecewise', 'point_point', 'point_mean', 'point_sd', 'mean_sd', 'arcsin')`.
#' @param param Name of the parameter to retrieve
#' @param value Optional value to be returned rather than looked up if not `NULL`.
#' @return Either a list (`sim_scale_default_params`) or a numeric scalar or vector (`sim_scale_default_param`).
#' @export
sim_scale_default_params <- function(settings) {
  base::list(
    CTT = base::list(
      loss_hoss   = base::list(loss = 100, hoss = 200, p.loss = -0.02, p.hoss = -0.02, tau.min = 0, tau.max = settings$ni),
      piecewise   = base::list(loss = 100, hoss = 200, p.loss = -0.02, p.hoss = -0.02, tau.anchors = base::c(20, 80), s.anchors = base::c(125, 175), tau.min = 0, tau.max = settings$ni),
      point_point = base::list(p.loss = -0.02, p.hoss = -0.02, tau.anchors = base::c(45, 75), s.anchors = base::c(150, 200), tau.min = 0, tau.max = settings$ni),
      point_mean  = base::list(p.loss = -0.02, p.hoss = -0.02, tau.anchor = 25, s.anchor = 100, s.mn = 125),
      point_sd    = base::list(p.loss = -0.02, p.hoss = -0.02, tau.anchor = 40, s.anchor = 500, s.sd = 100),
      mean_sd     = base::list(p.loss = -0.02, p.hoss = -0.02, s.mn = 500, s.sd = 100, n.sd.loss = 3.5, n.sd.hoss = 3.5),
      arcsin      = base::list(s.anchor = 1, x.anchor = 0, sem.s = 2, K = settings$ni)
    ),
    `1PL` = base::list(
      loss_hoss   = base::list(loss = 100, hoss = 200, p.loss = 0.02, p.hoss = 0.02, tau.min = NULL, tau.max = NULL, tau.min = NULL, tau.max = NULL),
      piecewise   = base::list(loss = 100, hoss = 200, p.loss = 0.02, p.hoss = 0.02, tau.anchors = settings$mt + 2.5 * base::c(-settings$st, settings$st) , s.anchors = base::c(125, 175), tau.min = NULL, tau.max = NULL),
      point_point = base::list(p.loss = 0.02, p.hoss = 0.02, tau.anchors = settings$mt + base::c(-settings$st, settings$st) , s.anchors = base::c(150, 200), tau.min = NULL, tau.max = NULL),
      point_mean  = base::list(p.loss = 0.02, p.hoss = 0.02, tau.anchor = settings$mt - settings$st, s.anchor = 100, s.mn = 125),
      point_sd    = base::list(p.loss = 0.02, p.hoss = 0.02, tau.anchor = settings$mt + settings$st, s.anchor = 500, s.sd = 100),
      mean_sd     = base::list(p.loss = 0.02, p.hoss = 0.02, s.mn = 500, s.sd = 100, n.sd.loss = 3.5, n.sd.hoss = 3.5)
    ),
    `2PL` = base::list(
      loss_hoss   = base::list(loss = 100, hoss = 200, p.loss = 0.02, p.hoss = 0.02, tau.min = NULL, tau.max = NULL),
      piecewise   = base::list(loss = 100, hoss = 200, p.loss = 0.02, p.hoss = 0.02, tau.anchors = settings$mt + 2.5 * base::c(-settings$st, settings$st) , s.anchors = base::c(125, 175), tau.min = NULL, tau.max = NULL),
      point_point = base::list(p.loss = 0.02, p.hoss = 0.02, tau.anchors = settings$mt + base::c(-settings$st, settings$st) , s.anchors = base::c(150, 200), tau.min = NULL, tau.max = NULL),
      point_mean  = base::list(p.loss = 0.02, p.hoss = 0.02, tau.anchor = settings$mt - settings$st, s.anchor = 100, s.mn = 125),
      point_sd    = base::list(p.loss = 0.02, p.hoss = 0.02, tau.anchor = settings$mt + settings$st, s.anchor = 500, s.sd = 100),
      mean_sd     = base::list(p.loss = 0.02, p.hoss = 0.02, s.mn = 500, s.sd = 100, n.sd.loss = 3.5, n.sd.hoss = 3.5)
    ),
    ETX = base::list(
      loss_hoss   = base::list(loss = 100, hoss = 200, p.loss = 0.02, p.hoss = 0.02, tau.min = NULL, tau.max = NULL),
      piecewise   = base::list(loss = 100, hoss = 200, p.loss = 0.02, p.hoss = 0.02, tau.anchors = settings$mt + 2.5 * base::c(-settings$st, settings$st) , s.anchors = base::c(125, 175), tau.min = NULL, tau.max = NULL),
      point_point = base::list(p.loss = 0.02, p.hoss = 0.02, tau.anchors = settings$mt + base::c(-settings$st, settings$st) , s.anchors = base::c(150, 200), tau.min = NULL, tau.max = NULL),
      point_mean  = base::list(p.loss = 0.02, p.hoss = 0.02, tau.anchor = settings$mt - settings$st, s.anchor = 100, s.mn = 125),
      point_sd    = base::list(p.loss = 0.02, p.hoss = 0.02, tau.anchor = settings$mt + settings$st, s.anchor = 500, s.sd = 100),
      mean_sd     = base::list(p.loss = 0.02, p.hoss = 0.02, s.mn = 500, s.sd = 100, n.sd.loss = 3.5, n.sd.hoss = 3.5)
    )
  )
}

#' @rdname sim_scale_default_params
#' @export
sim_scale_default_param <- function(model, method, param, settings, value = NULL) {
  if (!base::is.null(value)) {return(value)}
  y <- ptp::sim_scale_default_params(settings)
  y <- y[[model]]
  y <- y[[method]]
  y[[param]]
}

#' @encoding UTF-8
#' @family sim_scales
#' @title Simulate a Single Psychometric Scale, a Twin Scale, or an Original and Twin Scale
#' @description This family of functions simulates item and person psychometric data, estimates a psychometric model, and scales the result.
#' \cr\cr `sim_scale` does this for a single scale and returns the result. See section *details — `sim_scale`*.
#' \cr\cr `sim_twin_scale` takes the result of a call to `sim_scale`, randomly adjusts item difficulty parameters to achieve a specified mean adjustment, follows that change through the rest of the process, and returns a result that is identical in structure to the input scale (the argument `original`) with the only differences being attributable to the change in average item difficulty.  See section *details — `sim_twin_scale`*.
#' \cr\cr `sim_twin_scales` calls `sim_scale`, then calls `sim_twin_scale` with the result, and returns the results of both calls. See section *details — `sim_twin_scales`*.
#' @section Details — `sim_scale`: Generates a set of \eqn{ n_p } known person parameters and \eqn{ n_i } item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
#' \deqn{ P \left( X_{ ij } = 1 | \theta_j, b_i \right) = 1 / \left( 1 + e^{ - \left( \theta_j - b_i \right) } \right) }
#' or a dichotomous 2-parameter logistic item response theory (2PL IRT) model of the form
#' \deqn{ P \left( X_{ ij } = 1 | \theta_j, a_i, b_i \right) = 1 / \left( 1 + e^{ -a_i \left( \theta_j - b_i \right) } \right) }
#' where
#' \tabular{lrll}{
#'      \tab \eqn{ X_{ ij } } \tab    \tab is student \eqn{ j }'s score on item \eqn{ i },             \cr
#'      \tab \eqn{ \theta_j } \tab    \tab is the known latent trait parameter for person \eqn{ j },   \cr
#'      \tab \eqn{ a_i }      \tab    \tab is the known discrimination parameter of item \eqn{ i}, and \cr
#'      \tab \eqn{ b_i }      \tab    \tab is the known difficulty parameter of item \eqn{ i }.
#' }
#' When `model = 'CTT'` or `model = '1PL'`, the data-generating models is the 1PL IRT model where steps in data simulation are as follows:
#' \enumerate{
#'   \item Draw \eqn{ n_p } known values of \eqn{ \theta } as \eqn{ \theta \sim N \left( \mu_{\theta} , \sigma_{\theta} \right) },
#'   \item Draw \eqn{ n_i } known values of \eqn{ b } as \eqn{ b \sim N \left( \mu_b , \sigma_b \right) },
#'   \item Add skewness of \eqn{ \gamma_{\theta} } to known values of \eqn{ \theta }, and
#'   \item Add skewness of \eqn{ \gamma_b } to known values of \eqn{ b }.
#' }
#' When `model = '2PL'` or `model = 'ETX'`, the data-generating model is the 2PL IRT model where steps in data simulation are as follows:
#' \enumerate{
#'   \item Draw \eqn{ n_p } known values of \eqn{ \theta } as \eqn{ \theta \sim N \left( \mu_{\theta} , \sigma_{\theta} \right) }.
#'   \item Draw \eqn{ n_i } known values of \eqn{ a } and \eqn{ b } as \eqn{ N \sim \left[ \left( { \mu_a } \atop { \mu_b } \right), \left( { { \sigma_a^2 } \atop { \rho_{ ab } \sigma_a \sigma_b } } ~ { { \rho_{ ab } \sigma_a \sigma_b } \atop { \sigma_b^2 } } \right) \right] }.
#'   \item Add skewness of \eqn{ \gamma_{\theta} } to known values of \eqn{ \theta },
#'   \item Add skewness of \eqn{ \gamma_b } to known values of \eqn{ b }, and
#'   \item Convert known values of \eqn{ a } to lognormal and rescale to the interval \eqn{ \left[ 0.4, 1.9 \right] }.
#' }
#' From the known parameters, simulates an observed item score matrix (\eqn{ X }) and calculates observed total raw scores (\eqn{ x }).
#' \cr\cr From the observed item score matrix (\eqn{ X }), estimates either a 1PL IRT model (when `model = 'CTT'` or `model = '1PL'`) or a 2PL IRT model (when `model = '2PL'` or `model = 'ETX'`).
#' \cr\cr Selects \eqn{ \tau } as the underlying score scale either \eqn{ x } (when `model = 'CTT'`), \eqn{ \hat{ \theta } } (when `model = '1PL'` or `model = '2PL'`) or expected \eqn{ \hat{ \theta } } given total raw score (i.e., \eqn{ E \left( \hat{ \theta } | x \right) }) when `model = 'ETX'`.
#' \cr\cr Finally, converts \eqn{ \tau } to to unprocessed scaled scores (\eqn{ u }) and converts \eqn{ u } to reportable scaled scores (\eqn{ s }) as described in \code{\link{loss_hoss}}, \code{\link{piecewise}}, \code{\link{point_point}}, \code{\link{point_mean}}, \code{\link{point_sd}}, \code{\link{mean_sd}}, or \code{\link{sin_vet}}, depending on the value of the argument `method`.
#' @section Details — `sim_twin_scale`: Simulates a scale differing minimally from that in the argument `original` via the following steps:
#' \enumerate{
#'   \item Add a random deviate \eqn{ \Delta b \sim N \left( \Delta \mu_b, \Delta \sigma_b \right) } to the known \eqn{ b }-parameter values in `original$knowns$b`,
#'   \item Generate a new observed item score matrix appropriate to `original$settings$model`,
#'   \item Estimate the psychometric model appropriate to `original$settings$model`,
#'   \item Select underlying scores (\eqn{ \tau }) appropriate to `original$settings$model`,
#'   \item Convert \eqn{ \tau } to unprocessed scaled scores (\eqn{ u }) using the scaling method in `original$params$method`,
#'   \item Convert \eqn{ u } to reportable scaled scores (\eqn{ s }),
#'   \item Calculate a new scoring lookup \code{\link[tibble]{tibble}} appropriate to `original$settings$model`, and
#'   \item Calculate a new total raw score to reportable scaled score mapping \code{\link[tibble]{tibble}}.
#' }
#' @section Details — `sim_twin_scales`: Does the following:
#' \enumerate{
#'   \item Simulate an original score scale by calling `sim_scale`,
#'   \item Simulate a twin scale by calling `sim_twin` with the result of step 1, and
#'   \item Store them in a list with elements `$original`, `$twin`, and `$delta = list(d.mb, d.sb)`.
#' }
#' @param model Character scalar psychometric model from `c('CTT', '1PL', '2PL', 'ETX')` for, respectively, classical test theory, 1-parameter logistic item response theory (1PL IRT), 2-parameter logistic item response theory (2PL IRT), and expected \eqn{ \hat { \theta } } given total raw score, or \eqn{ E \left( \hat{ \theta } | x \right) }.
#' @param method Character scalar scaling method from `c('loss_loss', 'piecewise', 'point_point', 'point_mean', 'point_sd', 'mean_sd')`.
#' @param original A list containing a score scale resulting from a call to `sim_scale` or another call to `sim_twin`.
#' @param d.mb \eqn{ \Delta \mu_b }, or the mean of the distribution from which to draw random normal deviates to add to `original$knowns$b`.
#' @param d.sb \eqn{ \Delta \sigma_b }, or the standard deviation of the distribution from which to draw random normal deviates to add to `original$knowns$b`.
#' @param ... Named arguments giving simulation settings and scaling parameters. See sections entitled *dot arguments — simulation settings* and *dot arguments — scaling parameters* for details.
#' @section Dot Arguments — Simulation Settings: Possible simulation settings by value of `model` are as follows:
#' \tabular{lllllllll}{
#'      \tab NAME  \tab    \tab VARIABLE                  \tab    \tab DEFAULT VALUE \tab    \tab APPLICABLE TO MODELS                                         \cr
#'      \tab `np`  \tab    \tab \eqn{ n_p }               \tab    \tab `100000`      \tab    \tab all models.                                                  \cr
#'      \tab `ni`  \tab    \tab \eqn{ n_i }               \tab    \tab `100`         \tab    \tab all models.                                                  \cr
#'      \tab `mt`  \tab    \tab \eqn{ \mu_{ \theta} }     \tab    \tab `0`           \tab    \tab all models.                                                  \cr
#'      \tab `ma`  \tab    \tab \eqn{ \mu_a }             \tab    \tab `0`           \tab    \tab \code{\link[=sim_2PL]{2PL}} and \code{\link[=est_ETX]{ETX}}. \cr
#'      \tab `mb`  \tab    \tab \eqn{ \mu_b }             \tab    \tab `0`           \tab    \tab all models.                                                  \cr
#'      \tab `st`  \tab    \tab \eqn{ \sigma_{ \theta } } \tab    \tab `1`           \tab    \tab all models.                                                  \cr
#'      \tab `sa`  \tab    \tab \eqn{ \sigma_a }          \tab    \tab `0.7`         \tab    \tab \code{\link[=sim_2PL]{2PL}} and \code{\link[=est_ETX]{ETX}}. \cr
#'      \tab `sb`  \tab    \tab \eqn{ \sigma_b }          \tab    \tab `0.2`         \tab    \tab all models.                                                  \cr
#'      \tab `gt`  \tab    \tab \eqn{ \gamma_{ \theta } } \tab    \tab `0`           \tab    \tab all models.                                                  \cr
#'      \tab `gb`  \tab    \tab \eqn{ \gamma_b }          \tab    \tab `0`           \tab    \tab all models.                                                  \cr
#'      \tab `rab` \tab    \tab \eqn{ \rho_{ ab } }       \tab    \tab `0.85`        \tab    \tab \code{\link[=sim_2PL]{2PL}} and \code{\link[=est_ETX]{ETX}}.
#' }
#' Dot arguments `ma`, `sa`, and `rab` are ignored if supplied when `model = 'CTT'` or `model = '1PL'`,.
#' @section Dot Arguments — Scaling Parameters: Possible scaling parameters are as follows given applicability to scaling method in argument `method` (`...` arguments are ignored if they are not applicable to the specified scaling method):
#' \tabular{llllll}{
#'      \tab  NAME         \tab    \tab PARAMETER                                                                \tab    \tab METHODS                                                                      \cr
#'      \tab `loss`        \tab    \tab \eqn{ loss } (lowest observable/reportable) scaled score value).         \tab    \tab \code{\link{loss_hoss}}, \code{\link{piecewise}}.                            \cr
#'      \tab `hoss`        \tab    \tab \eqn{ hoss } (highest observable/reportable) scaled score value).        \tab    \tab \code{\link{loss_hoss}}, \code{\link{piecewise}}.                            \cr
#'      \tab `p.loss`      \tab    \tab \eqn{ p_{loss} } (proportion`*` in the interval `[-0.5, 0.5]`).          \tab    \tab all but \code{\link{mean_sd}}.                                               \cr
#'      \tab `p.hoss`      \tab    \tab \eqn{ p_{hoss} } (proportion`*` in the interval `[-0.5, 0.5]`).          \tab    \tab all but \code{\link{mean_sd}}.                                               \cr
#'      \tab `tau.min`     \tab    \tab Minimum`†` underlying score scale value.                                 \tab    \tab \code{\link{loss_hoss}}, \code{\link{piecewise}}, \code{\link{point_point}}. \cr
#'      \tab `tau.max`     \tab    \tab Maximum`†` underlying score scale value.                                 \tab    \tab \code{\link{loss_hoss}}, \code{\link{piecewise}}, \code{\link{point_point}}. \cr
#'      \tab `tau.anchors` \tab    \tab Vector`‡` of scale anchoring values on the underlying score scale.       \tab    \tab \code{\link{piecewise}}, \code{\link{point_point}}.                          \cr
#'      \tab `tau.anchor`  \tab    \tab Scale anchoring value`✢` on the underlying score scale.                  \tab    \tab \code{\link{point_mean}}, \code{\link{point_sd}}.                            \cr
#'      \tab `s.anchors`   \tab    \tab Vector`‡` of scale anchoring values on the reporting score scale.        \tab    \tab \code{\link{piecewise}}, \code{\link{point_point}}.                          \cr
#'      \tab `s.anchor`    \tab    \tab Scale anchoring value`✢` on the reporting score scale.                   \tab    \tab \code{\link{point_mean}}, \code{\link{point_sd}}, \code{\link{asin_vet}}.    \cr
#'      \tab `s.mn`        \tab    \tab Desired mean of the reporting score scale                                \tab    \tab \code{\link{point_mean}}, \code{\link{mean_sd}}.                             \cr
#'      \tab `s.sd`        \tab    \tab Desired standard deviation of the reporting score scale.                 \tab    \tab \code{\link{point_sd}}, \code{\link{mean_sd}}.                               \cr
#'      \tab `n.sd.loss`   \tab    \tab Location of \eqn{ loss } as number of standard deviations below `$s.mn`. \tab    \tab \code{\link{mean_sd}}.                                                       \cr
#'      \tab `n.sd.hoss`   \tab    \tab Location of \eqn{ hoss } as number of standard deviations above `$s.mn`. \tab    \tab \code{\link{mean_sd}}.                                                       \cr
#'      \tab `K`           \tab    \tab Maximum total raw score.                                                 \tab    \tab \code{\link{asin_vet}}.                                                      \cr
#'      \tab `sem.s`       \tab    \tab Desired standard error of measurement on the reporting scale.            \tab    \tab \code{\link{asin_vet}}.                                                      \cr
#'      \tab `x.anchor`    \tab    \tab Scale anchoring value on the total raw score scale.                      \tab    \tab \code{\link{asin_vet}}.
#' }
#'      `*` These parameters indicate how much to constrain or expand the reporting score scale above and below the values of the underlying score scale mapped to the \eqn{ loss } and \eqn{ hoss }. The absolute value of negative values indicate the minimum proportion of scores that should be capped at \eqn{ loss } or \eqn{ hoss }. Positive values indicate that the \eqn{ loss } or \eqn{ hoss } should be mapped onto be an underlying score value that is \eqn{ 100 p_{ loss } } or \eqn{ 100 p_{ hoss } } percent of the range of the underlying score scale below or above the minimum or maximum underlying score scale value.
#' \cr\cr      `†` These parameters indicate the minimum and maximum possible values of the underlying score scale (which may be more extreme than any observed value of the underlying score scale).
#' \cr\cr      `‡` See the explanation of the arguments with the same names for the \code{\link{piecewise}} and \code{\link{point_point}} scaling methods.
#' \cr\cr      `✢` See the explanation of the arguments with the same names for the \code{\link{point_mean}}, \code{\link{point_sd}}, and \code{\link{asin_vet}} scaling methods.
#' @return `sim_scale` returns a list as described below where each element is present unless otherwise noted (depending on values of `model` and `method`). The list takes the form
#' \tabular{llll}{
#'      \tab `$ knowns`        \tab    \tab **KNOWN PERSON AND ITEM PARAMETERS**                                                                                                                                                         \cr
#'      \tab `  $ t`           \tab    \tab Vector of \eqn{ n_p } known \eqn{ \theta }-parameters in ascending order.                                                                                                                    \cr
#'      \tab `  $ a`           \tab    \tab Vector of \eqn{ n_i } known \eqn{ a }-parameters in ascending order (models \code{\link[=est_2PL]{2PL}} and \code{\link[=est_ETX]{ETX}}).                                                    \cr
#'      \tab `  $ b`           \tab    \tab Vector of \eqn{ n_i } known \eqn{ b }-parameters in ascending order.                                                                                                                         \cr
#'      \tab `  $ A`           \tab    \tab Vector of \eqn{ n_i } known \eqn{ a }-parameters in ascending order (models \code{\link[=est_2PL]{2PL}} and \code{\link[=est_ETX]{ETX}}) before conversion to lognormal and rescaling.       \cr
#'      \tab `$ observeds`     \tab    \tab **OBSERVED ITEM SCORE DATA**                                                                                                                                                                 \cr
#'      \tab `  $ X`           \tab    \tab \eqn{ n_p } by \eqn{ n_i } dichotomous item score matrix.                                                                                                                                    \cr
#'      \tab `  $ x`           \tab    \tab Vector of \eqn{ n_p } total raw score values.                                                                                                                                                \cr
#'      \tab `$ estimates`     \tab    \tab **ESTIMATED PERSON AND ITEM PARAMETERS/SCORES**                                                                                                                                              \cr
#'      \tab `  $ e`           \tab    \tab \eqn{ E \left( \hat{ \theta } | x \right) } (model \code{\link[=est_ETX]{ETX}}).                                                                                                             \cr
#'      \tab `  $ t`           \tab    \tab Estimated \eqn{ n_p } estimated \eqn{ \theta } parameters.                                                                                                                                   \cr
#'      \tab `  $ a`           \tab    \tab Vector of \eqn{ n_i } estimated \eqn{ a }-parameters (models \code{\link[=est_2PL]{2PL}} and \code{\link[=est_ETX]{ETX}}).                                                                   \cr
#'      \tab `  $ b`           \tab    \tab Vector of \eqn{ n_i } estimated \eqn{ b }-parameters.                                                                                                                                        \cr
#'      \tab `  $ u`           \tab    \tab Vector of \eqn{ n_p } unprocessed scaled scores.                                                                                                                                             \cr
#'      \tab `  $ s`           \tab    \tab Vector of \eqn{ n_p } reportable scaled scores.                                                                                                                                              \cr
#'      \tab `  $ t0`          \tab    \tab Estimated \eqn{ n_p } estimated \eqn{ \theta } parameters before adding any requested skewness.                                                                                              \cr
#'      \tab `  $ a0`          \tab    \tab Vector of \eqn{ n_i } estimated \eqn{ a }-parameters (models \code{\link[=est_2PL]{2PL}} and \code{\link[=est_ETX]{ETX}}) before conversion to lognormal and rescaling.                      \cr
#'      \tab `  $ b0`          \tab    \tab Vector of \eqn{ n_i } estimated \eqn{ b }-parameters parameters before adding any requested skewness.                                                                                        \cr
#'      \tab `$ lookup`        \tab    \tab **SCORE LOOKUP TIBBLE** (`NULL` for model \code{\link[=est_2PL]{2PL}}).                                                                                                                      \cr
#'      \tab `  $ e`           \tab    \tab \eqn{ E \left( \hat{ \theta } | x \right) } (model \code{\link[=est_ETX]{ETX}}).                                                                                                             \cr
#'      \tab `  $ t`           \tab    \tab \eqn{ \hat { \theta } } (model \code{\link[=est_1PL]{1PL}}).                                                                                                                                 \cr
#'      \tab `  $ x`           \tab    \tab \eqn{ x } (total raw score).                                                                                                                                                                 \cr
#'      \tab `  $ u`           \tab    \tab \eqn{ u } (unprocessed scaled score).                                                                                                                                                        \cr
#'      \tab `  $ s`           \tab    \tab \eqn{ s } (reportable scaled score).                                                                                                                                                         \cr
#'      \tab `  $ n`           \tab    \tab Number of observations.                                                                                                                                                                      \cr
#'      \tab `$ map`           \tab    \tab **SCORE MAPPING TIBBLE**                                                                                                                                                                     \cr
#'      \tab `  $ s`           \tab    \tab \eqn{ s } (reportable scaled score) in ascending order.                                                                                                                                      \cr
#'      \tab `  $ x.min`       \tab    \tab Minimum \eqn{ x } (total raw score) associated with \eqn{ s }.                                                                                                                               \cr
#'      \tab `  $ x.max`       \tab    \tab Maximum \eqn{ x } (total raw score) associated with \eqn{ s }.                                                                                                                               \cr
#'      \tab `$ params`        \tab    \tab **SCALING PARAMETERS**                                                                                                                                                                       \cr
#'      \tab `  $ method`      \tab    \tab Value of argument `method`.                                                                                                                                                                  \cr
#'      \tab `  $ tau`         \tab    \tab Underlying score scale from `c('x', 't', 'e')`.                                                                                                                                              \cr
#'      \tab `  $ K`           \tab    \tab Maximum possible total raw score \eqn{x} (method \code{\link{asin_vet}}).                                                                                                                    \cr
#'      \tab `  $ A`           \tab    \tab Calculated slope scaling constant (methods \code{\link{loss_hoss}}, \code{\link{point_point}}, \code{\link{point_mean}}, or \code{\link{point_sd}}).                                         \cr
#'      \tab `  $ B`           \tab    \tab Calculated intercept scaling constant. (methods \code{\link{loss_hoss}}, \code{\link{point_point}}, or \code{\link{point_sd}}).                                                              \cr
#'      \tab `  $ As`          \tab    \tab Calculated vector of slope scaling constants (method \code{\link{piecewise}}).                                                                                                               \cr
#'      \tab `  $ As`          \tab    \tab Calculated vector of intercept scaling constants (method \code{\link{piecewise}}).                                                                                                           \cr
#'      \tab `  $ sem.s`       \tab    \tab Value of named `...` argument `sem.s`.                                                                                                                                                       \cr
#'      \tab `  $ sem.g`       \tab    \tab Calculated estimated SEM of intermediate step \eqn{ g } between \eqn{ x } and \eqn{ u } (method \code{\link{asin_vet}})                                                                      \cr
#'      \tab `  $ loss`        \tab    \tab Calculated or supplied lowest observable scaled score value \eqn{ loss }.                                                                                                                    \cr
#'      \tab `  $ hoss`        \tab    \tab Calculated or supplied highest observable scaled score value \eqn{ hoss }.                                                                                                                   \cr
#'      \tab `  $ p.loss`      \tab    \tab Value of named `...` argument `p.loss` representing \eqn{ p_{loss} } (all but method \code{\link{mean_sd}}).                                                                                 \cr
#'      \tab `  $ p.hoss`      \tab    \tab Value of named `...` argument `p.loss` representing \eqn{ p_{hoss} } (all but method \code{\link{mean_sd}}).                                                                                 \cr
#'      \tab `  $ tau.mn`      \tab    \tab Calculated mean of underlying score scale values.                                                                                                                                            \cr
#'      \tab `  $ tau.sd`      \tab    \tab Calculated standard deviation of underlying score scale values.                                                                                                                              \cr
#'      \tab `  $ tau.min`     \tab    \tab Calculated or supplied minimum value of underlying score scale.                                                                                                                              \cr
#'      \tab `  $ tau.max`     \tab    \tab Calculated or supplied maximum value of underlying score scale.                                                                                                                              \cr
#'      \tab `  $ tau.loss`    \tab    \tab Value of underlying score scale (\eqn{ \tau }) mapped to \eqn{ loss } (all but method \code{\link{mean_sd}}).                                                                                \cr
#'      \tab `  $ tau.hoss`    \tab    \tab Value of underlying score scale (\eqn{ \tau }) mapped to \eqn{ hoss } (all but method \code{\link{mean_sd}}).                                                                                \cr
#'      \tab `  $ tau.lefts`   \tab    \tab Vector of left-edge values of underlying score scale \eqn{ \tau } (by segment) (method \code{\link{piecewise}}).                                                                             \cr
#'      \tab `  $ tau.rights`  \tab    \tab Vector of right-edge values of underlying score scale \eqn{ \tau } (by segment) (method \code{\link{piecewise}}).                                                                            \cr
#'      \tab `  $ tau.anchor`  \tab    \tab Value of named `...` argument `tau.anchor` (methods \code{\link{point_mean}} and \code{\link{point_sd}}).                                                                                    \cr
#'      \tab `  $ tau.anchors` \tab    \tab Value of named `...` argument `tau.anchors` (methods \code{\link{piecewise}} and \code{\link{point_point}}).                                                                                 \cr
#'      \tab `  $ s.mn`        \tab    \tab Value of named `...` argument `s.mn` (methods \code{\link{point_mean}}, \code{\link{mean_sd}}).                                                                                              \cr
#'      \tab `  $ s.sd`        \tab    \tab Value of named `...` argument `s.sd` (methods \code{\link{point_sd}}, \code{\link{mean_sd}}).                                                                                                \cr
#'      \tab `  $ s.anchor`    \tab    \tab Value of named `...` argument `s.anchor` (methods \code{\link{point_mean}}, \code{\link{point_sd}}, \code{\link{asin_vet}}).                                                                 \cr
#'      \tab `  $ s.anchors`   \tab    \tab Value of named `...` argument `s.anchors` (methods \code{\link{piecewise}} and \code{\link{point_point}}).                                                                                   \cr
#'      \tab `  $ n.sd.loss`   \tab    \tab Value of named `...` argument `n.sd.loss` (method \code{\link{mean_sd}}).                                                                                                                    \cr
#'      \tab `  $ n.sd.hoss`   \tab    \tab Value of named `...` argument `n.sd.hoss` (method \code{\link{mean_sd}}).                                                                                                                    \cr
#'      \tab `  $ x.anchor`    \tab    \tab Value of named `...` argument `x.anchor` (method \code{\link{asin_vet}}).                                                                                                                    \cr
#'      \tab `$ settings`      \tab    \tab **SIMULATION SETTINGS**                                                                                                                                                                      \cr
#'      \tab `  $ model`       \tab    \tab Value of argument `model`.                                                                                                                                                                   \cr
#'      \tab `  $ gen`         \tab    \tab Data generating psychometric model from `c('1PL', '2PL')`.                                                                                                                                   \cr
#'      \tab `  $ np`          \tab    \tab Value of named `...` argument `np`.                                                                                                                                                          \cr
#'      \tab `  $ ni`          \tab    \tab Value of named `...` argument `ni`.                                                                                                                                                          \cr
#'      \tab `  $ mt`          \tab    \tab Value of named `...` argument `mt`.                                                                                                                                                          \cr
#'      \tab `  $ mb`          \tab    \tab Value of named `...` argument `mb`.                                                                                                                                                          \cr
#'      \tab `  $ st`          \tab    \tab Value of named `...` argument `st`.                                                                                                                                                          \cr
#'      \tab `  $ sb`          \tab    \tab Value of named `...` argument `sb`.                                                                                                                                                          \cr
#'      \tab `  $ gt`          \tab    \tab Value of named `...` argument `gt`.                                                                                                                                                          \cr
#'      \tab `  $ gb`          \tab    \tab Value of named `...` argument `gb`.                                                                                                                                                          \cr
#'      \tab `  $ ma`          \tab    \tab Value of named `...` argument `ma` (models \code{\link[=est_2PL]{2PL}} and \code{\link[=est_ETX]{ETX}}).                                                                                     \cr
#'      \tab `  $ sa`          \tab    \tab Value of named `...` argument `sa` (models \code{\link[=est_2PL]{2PL}} and \code{\link[=est_ETX]{ETX}}).                                                                                     \cr
#'      \tab `  $ rab`         \tab    \tab Value of named `...` argument `rab` (models \code{\link[=est_2PL]{2PL}} and \code{\link[=est_ETX]{ETX}}).
#' }
#' \cr `sim_twin_scale` returns a list identical in structure to the argument `original` with the only differences in content are attributable to a minimal change in average item difficulty.
#' \cr\cr `sim_twin_scales` returns a named list with three elements:
#' \tabular{llll}{
#'      \tab `$original` \tab    \tab A named list containing the result of calling `sim_scale`.                                                                                                                                                                    \cr
#'      \tab             \tab    \tab                                                                                                                                                                                                                               \cr
#'      \tab `$twin`     \tab    \tab A named list identical in structure to `$original` with the only differences attributable to a small change in average item difficulty (resulting from a call to `sim_twin_scale` with the scale represented by `$original`). \cr
#'      \tab             \tab    \tab                                                                                                                                                                                                                               \cr
#'      \tab `$delta`    \tab    \tab A list with two elements (`$d.mb` and `$d.sb`) containing the arguments of the same names.
#' }
#' @export
sim_scale <- function(model, method, ...) {

  base::cat(base::paste0("\n\nSIMULATE ", model, "-BASED DATA SCALED VIA ", base::toupper(method)))

  model  <- base::toupper(model)
  method <- base::tolower(method)
  dots   <- base::list(...)
  labs   <- base::names(dots)

  # abbrevs for convenience
  ctt <- model  == "CTT"      ;  etx <- model  == "ETX"        ;  one <- model  == "1PL" & !ctt
  two <- model == "2PL"       ;  lh  <- method == "loss_hoss"  ;  ar  <- method == "arcsin"
  pw  <- method == "piecewise";  pp  <- method == "point_point";  pm  <- method == "point_mean"
  ps  <- method == "point_sd" ;  ms  <- method == "mean_sd"

  if (!(ctt | one | two | etx)) {stop("Unrecognized psychometric model '", model, '".')}
  if (!(lh  | pw  | ar  | pp | pm | ps | ms)) {stop("Unrecognized scaling method '", method, "'.")}

  # internal function to extract user settings from [...]
  user_settings <- function() {
    dots <- base::list(...)
    labs <- base::names(dots)
    gen  <- ptp::fork(ctt | one, "1PL", "2PL")
    np   <- ptp::fork("np"  %in% labs, dots$np , 100000)
    ni   <- ptp::fork("ni"  %in% labs, dots$ni , 100   )
    mt   <- ptp::fork("mt"  %in% labs, dots$mt , 0     )
    ma   <- ptp::fork("ma"  %in% labs, dots$ma , 0     )
    mb   <- ptp::fork("mb"  %in% labs, dots$mb , 0     )
    st   <- ptp::fork("st"  %in% labs, dots$st , 1     )
    sa   <- ptp::fork("sa"  %in% labs, dots$sa , 0.2   )
    sb   <- ptp::fork("sb"  %in% labs, dots$sb , 0.7   )
    gt   <- ptp::fork("gt"  %in% labs, dots$gt , 0     )
    gb   <- ptp::fork("gb"  %in% labs, dots$gb , 0     )
    rab  <- ptp::fork("rab" %in% labs, dots$rab, 0.85  )
    if (ctt | one) {base::list(model = model, gen = gen, np = np, ni = ni, mt = mt, mb = mb, st = st, sb = sb, gt = gt, gb = gb)}
    else           {base::list(model = model, gen = gen, np = np, ni = ni, mt = mt, ma = ma, mb = mb, st = st, sa = sa, sb = sb, gt = gt, gb = gb, rab = rab)}
  }

  # get user-supplied simulation settings
  settings <- user_settings()

  # internal function to extract user settings from [...]
  user_params <- function() {

    needs.x.anchor    <- needs.K         <- needs.sem.s <- method == "arcsin"
    needs.tau.min     <- needs.tau.max   <- method %in% base::c("loss_hoss" , "piecewise", "point_point")
    needs.loss        <- needs.hoss      <- method %in% base::c("loss_hoss" , "piecewise")
    needs.tau.anchors <- needs.s.anchors <- method %in% base::c("piecewise", "point_point")
    needs.n.sd.loss   <- needs.n.sd.hoss <- method == "mean_sd"
    needs.s.anchor    <- method %in% base::c("point_mean", "point_sd", "arcsin")
    needs.tau.anchor  <- method %in% base::c("point_mean", "point_sd")
    needs.s.mn        <- method %in% base::c("point_mean", "mean_sd")
    needs.s.sd        <- method %in% base::c("point_sd"  , "mean_sd")

    base::c(
      base::list(method                                          = method                                                                                 ),
      base::list(tau                                             = ptp::fork(model == "CTT", "x", ptp::fork(model == "ETX", "e", "t"                    ))),
      base::list(p.loss                                          = ptp::sim_scale_default_param(model, method, "p.loss"     , settings, dots$p.loss      )),
      base::list(p.hoss                                          = ptp::sim_scale_default_param(model, method, "p.hoss"     , settings, dots$p.hoss      )),
      ptp::fork(!needs.hoss       , NULL, base::list(hoss        = ptp::sim_scale_default_param(model, method, "hoss"       , settings, dots$hoss       ))),
      ptp::fork(!needs.loss       , NULL, base::list(loss        = ptp::sim_scale_default_param(model, method, "loss"       , settings, dots$loss       ))),
      ptp::fork(!needs.s.anchors  , NULL, base::list(s.anchors   = ptp::sim_scale_default_param(model, method, "s.anchors"  , settings, dots$s.anchors  ))),
      ptp::fork(!needs.s.anchor   , NULL, base::list(s.anchor    = ptp::sim_scale_default_param(model, method, "s.anchor"   , settings, dots$s.anchor   ))),
      ptp::fork(!needs.s.mn       , NULL, base::list(s.mn        = ptp::sim_scale_default_param(model, method, "s.mn"       , settings, dots$s.mn       ))),
      ptp::fork(!needs.s.sd       , NULL, base::list(s.sd        = ptp::sim_scale_default_param(model, method, "s.sd"       , settings, dots$s.sd       ))),
      ptp::fork(!needs.tau.min    , NULL, base::list(tau.min     = ptp::sim_scale_default_param(model, method, "tau.min"    , settings, dots$tau.min    ))),
      ptp::fork(!needs.tau.max    , NULL, base::list(tau.max     = ptp::sim_scale_default_param(model, method, "tau.max"    , settings, dots$tau.max    ))),
      ptp::fork(!needs.tau.anchors, NULL, base::list(tau.anchors = ptp::sim_scale_default_param(model, method, "tau.anchors", settings, dots$tau.anchors))),
      ptp::fork(!needs.tau.anchor , NULL, base::list(tau.anchor  = ptp::sim_scale_default_param(model, method, "tau.anchor" , settings, dots$tau.anchor ))),
      ptp::fork(!needs.x.anchor   , NULL, base::list(x.anchor    = ptp::sim_scale_default_param(model, method, "x.anchor"   , settings, dots$x.anchor   ))),
      ptp::fork(!needs.sem.s      , NULL, base::list(sem.s       = ptp::sim_scale_default_param(model, method, "sem.s"      , settings, dots$sem.s      ))),
      ptp::fork(!needs.n.sd.loss  , NULL, base::list(n.sd.loss   = ptp::sim_scale_default_param(model, method, "n.sd.loss"  , settings, dots$n.sd.loss  ))),
      ptp::fork(!needs.n.sd.hoss  , NULL, base::list(n.sd.hoss   = ptp::sim_scale_default_param(model, method, "n.sd.hoss"  , settings, dots$n.sd.hoss  ))),
      ptp::fork(!needs.K          , NULL, base::list(K           = ptp::sim_scale_default_param(model, method, "K"          , settings, dots$K          )))
    )

  }

  # get user-supplied scaling parameters
  params <- user_params()

  # simulate known values, extract observed values, estimate
  if (ctt | one) {

    knowns    <- ptp::sim_1PL(np = settings$np, ni = settings$ni, mt = settings$mt, st = settings$st, gt = settings$gt, mb = settings$mb, sb = settings$sb, gb = settings$gb)
    observeds <- base::list(X = knowns$X, x = knowns$x)
    knowns    <- base::list(t = knowns$t, b = knowns$b, t0 = knowns$t0, b0 = knowns$b0)
    estimates <- ptp::est_1PL(observeds$X)

  } else if (two | etx) {

    knowns    <- ptp::sim_2PL(np = settings$np, ni = settings$ni, mt = settings$mt, st = settings$st, gt = settings$gt, mb = settings$mb, sb = settings$sb, gb = settings$gb)
    observeds <- base::list(X = knowns$X, x = knowns$x)
    knowns    <- base::list(t = knowns$t, a = knowns$a, b = knowns$b, t0 = knowns$t0, a0 = knowns$a0, b0 = knowns$b0)
    if (etx) {estimates <- ptp::est_ETX(observeds$X)} else {estimates <- ptp::est_2PL(observeds$X)}

  }

  # extract observed or estimated values on the underlying score scale
  tau <- ptp::fork(ctt, observeds$x, ptp::fork(etx, estimates$e, estimates$t))

  # get full set of scaling parameters
  if      (pp) {params <- ptp::params_point_point(tau, params$tau, params$tau.anchors, params$s.anchors, params$p.loss, params$p.hoss, params$tau.min, params$tau.max)}
  else if (pm) {params <- ptp::params_point_mean(tau, params$tau, params$s.mn, params$s.anchor, params$tau.anchor, params$p.loss, params$p.hoss)}
  else if (lh) {params <- ptp::params_loss_hoss(tau, params$tau, params$loss, params$hoss, params$p.loss, params$p.hoss, tau.min = params$tau.min, tau.max = params$tau.max)}
  else if (pw) {params <- ptp::params_piecewise(tau, params$tau, params$tau.anchors, params$s.anchors, params$loss, params$hoss, params$p.loss, params$p.hoss, params$tau.min, params$tau.max)}
  else if (ps) {params <- ptp::params_point_sd(tau, params$tau, params$s.sd, params$s.anchor, params$tau.anchor, params$p.loss, params$p.hoss)}
  else if (ms) {params <- ptp::params_mean_sd(tau, params$tau, params$s.mn, params$s.sd, params$n.sd.loss, params$n.sd.hoss)}
  else if (ar) {params <- ptp::params_arcsin(tau, params$tau, params$K, params$sem.s, params$s.anchor, params$x.anchor)}
  else         {stop("Unrecognized scaling method '", method, "'")}

  # calculate unprocessed and reportable scaled score values
  estimates$u <- ptp::tau2u(tau, params)
  estimates$s <- ptp::u2s(estimates$u, params)

  # create lookup table
  if      (ctt) {lookup <- ptp::lookup_CTT(observeds$x,              settings$ni, params)}
  else if (one) {lookup <- ptp::lookup_1PL(observeds$x, estimates$t, settings$ni, params)}
  else if (etx) {lookup <- ptp::lookup_ETX(observeds$x, estimates$e, settings$ni, params)}
  else          {lookup <- NULL                                                          }

  # create score mapping table
  map <- ptp::score_map(observeds$x, estimates$s)

  # finalize the results
  base::list(knowns = knowns, observeds = observeds, estimates = estimates, lookup = lookup, map = map, settings = settings, params = params)

}

#' @rdname sim_scale
#' @export
sim_twin_scale <- function(original, d.mb = 0.05, d.sb = 0.05) {

  # for convenience
  x <- original

  # housekeeping because of large data structures
  base::rm(original)
  base::gc()

  # notify user
  base::cat("\n\nSIMULATE A MINIMALLY DIFFERENT VERSION OF A SCALE")

  # extract key lists for convenience
  settings <- x$settings
  params <- x$params
  y <- x

  # abbrevs for convenience
  ctt <-  settings$model == "CTT"          ;  etx <-  settings$model == "ETX"
  one <-  settings$model == "1PL"          ;  two <-  settings$model == "2PL"
  lh  <-  params$method  == "loss_hoss"    ;  pw  <-  params$method  == "piecewise"
  pp  <-  params$method  == "point_point"  ;  pm  <-  params$method  == "point_mean"
  ps  <-  params$method  == "point_sd"     ;  ms  <-  params$method  == "mean_sd"
  ar  <-  params$method  == "arcsin"

  # store the modified mean and standard deviation of b-params
  y$settings$mb <- y$settings$mb + d.mb
  y$settings$sb <- y$settings$sb + d.sb

  # add a random normal deviate to known b-params
  y$knowns$b <- y$knowns$b + stats::rnorm(y$settings$ni, d.mb, d.sb)

  # resimulate the item score, store it, and store the new total raw score vector
  X <- ptp::sim_X(model = y$settings$model, y$knowns$t, y$knowns$b, y$knowns$a)
  y$observeds$X <- X
  y$observeds$x <- base::rowSums(X, na.rm = T)

  # re-estimate the psychometric model
  y$estimates <- ptp::fork(ctt | one, ptp::est_1PL(X), ptp::fork(etx, ptp::est_ETX(X), ptp::est_2PL(X)))

  # re-select the underlying score scale
  tau <- ptp::fork(ctt, y$observeds$x, ptp::fork(etx, y$estimates$e, y$estimates$t))

  # housekeeping because of large data structures
  base::rm(X)
  base::gc()

  # recalculate the full set of scaling parameters
  if      (pp) {params <- ptp::params_point_point(tau, params$tau, params$tau.anchors, params$s.anchors, params$p.loss, params$p.hoss, params$tau.min, params$tau.max)}
  else if (pm) {params <- ptp::params_point_mean(tau, params$tau, params$s.mn, params$s.anchor, params$tau.anchor, params$p.loss, params$p.hoss)}
  else if (lh) {params <- ptp::params_loss_hoss(tau, params$tau, params$loss, params$hoss, params$p.loss, params$p.hoss, tau.min = params$tau.min, tau.max = params$tau.max)}
  else if (pw) {params <- ptp::params_piecewise(tau, params$tau, params$tau.anchors, params$s.anchors, params$loss, params$hoss, params$p.loss, params$p.hoss, params$tau.min, params$tau.max)}
  else if (ps) {params <- ptp::params_point_sd(tau, params$tau, params$s.sd, params$s.anchor, params$tau.anchor, params$p.loss, params$p.hoss)}
  else if (ms) {params <- ptp::params_mean_sd(tau, params$tau, params$s.mn, params$s.sd, params$n.sd.loss, params$n.sd.hoss)}
  else if (ar) {params <- ptp::params_arcsin(tau, params$tau, params$K, params$sem.s, params$s.anchor, params$x.anchor)}

  # store the recalculated set of scaling parameters
  y$params <- params

  # recalculate unprocessed and reportable scaled score values
  y$estimates$u <- ptp::tau2u(tau, params)
  y$estimates$s <- ptp::u2s(y$estimates$u, params)

  # recreate and store lookup table
  if      (ctt) {y$lookup <- ptp::lookup_CTT(y$observeds$x,                settings$ni, params)}
  else if (one) {y$lookup <- ptp::lookup_1PL(y$observeds$x, y$estimates$t, settings$ni, params)}
  else if (etx) {y$lookup <- ptp::lookup_ETX(y$observeds$x, y$estimates$e, settings$ni, params)}
  else          {y$lookup <- NULL                                                              }

  # recreate and store the score mapping table
  y$map <- ptp::score_map(y$observeds$x, y$estimates$s)

  base::list(knowns = y$knowns, observeds = y$observeds, estimates = y$estimates, lookup = ptp::fork(two, NULL, y$lookup), map = y$map, settings = y$settings, params = y$params)

}

#' @rdname sim_scale
#' @export
sim_twin_scales <- function(model, method, d.mb = 0.05, d.sb = 0.05, ...) {
  original <- ptp::sim_scale(model, method, ...)
  twin     <- ptp::sim_twin_scale(original, d.mb, d.sb)
  delta    <- base::list(d.mb = d.mb, d.sb = d.sb)
  base::list(original = original, twin = twin, delta = delta)
}

#' @encoding UTF-8
#' @family sim_scales
#' @title Simulate Scales Using All Combinations of Psychometric Model and Scaling Method
#' @description Simulates scales using default simulation settings and default scaling parameters for all combinations of psychometric model from `c('CTT', '1PL', '2PL', 'ETX')` and scaling method from `c('loss_hoss', 'piecewise', 'point_point', 'point_mean', 'point_sd', 'mean_sd', 'arcsin')`.
#' \cr\cr When `ideal = TRUE`, replaces the default values of `p.loss` and `p.hoss` with zero and ensures that the number of reportable scaled score values is equal to the number of potential total raw score values.
#' @param dir Character scalar directories in which to save simulated datasets and plots. If directories and subdirectories do not exist, creates them to allow for saving data and plot files.
#' @param ideal Logical scalar indicating whether to ensure that each total raw score value maps to a non-truncated reportable scaled score value and the number of potential reportable scaled score values equals the number of potential total raw score values.
#' @return `NULL`. Called for the side effect of generating and saving simulated data and associated plots.
#' @export
sim_all_scales <- function(dir = getwd(), ideal = FALSE) {
  sep      <- base::.Platform$file.sep
  methods0 <- base::c("loss_hoss", "piecewise", "point_point", "point_mean", "point_sd", "mean_sd")
  models   <- base::c("CTT", "1PL", "2PL", "ETX")
  rootdir  <- base::paste0(base::c(dir, "results"), collapse = sep)
  datadir  <- base::paste0(base::c(rootdir, "data"), collapse = sep)
  plotdir  <- base::paste0(base::c(rootdir, "plots"), collapse = sep)
  if (!base::dir.exists(rootdir)) {base::dir.create(rootdir)}
  if (!base::dir.exists(datadir)) {base::dir.create(datadir)}
  if (!base::dir.exists(plotdir)) {base::dir.create(plotdir)}
  for (mod in models) {
    methods <- base::c(methods0, ptp::fork(mod == "CTT", "arcsin", NULL))
    for (met in methods) {
      base::cat(base::paste0("\nPSYCHOMETRIC MODEL = ", mod, ", SCALING METHOD = ", met, "\n"))
      MET  <- base::sub("_", ".", met, fixed = T)
      lab  <- base::paste0(base::c("scale", mod, MET, ptp::fork(ideal, "ideal", NULL), "twins"), collapse = "_")
      obj  <- ptp::fork(ideal, ptp::sim_twin_scales(mod, met, p.loss = 0, p.hoss = 0), ptp::sim_twin_scales(mod, met))
      file <- base::paste0(datadir, sep, lab, ".Robj")
      base::assign(lab, obj)
      base::save(list = lab, file = file)
      base::rm(list = lab)
      base::gc()
      subdir <- base::paste0(mod, "_", MET)
      savdir <- base::paste0(base::c(plotdir, subdir), collapse = sep)
      if (!base::dir.exists(savdir)) {base::dir.create(savdir)}
      ptp::plot_twin_scales(obj, dir = savdir)
      base::rm(obj)
      base::gc()
    }
  }
}
