#' @encoding UTF-8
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
#'      \tab `  $ tau`         \tab    \tab Underlying score scale from `c('x', 't', 'e')`.                                                                                                                                              \cr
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

  base::cat("\n\nSIMULATE", model, "-BASED DATA AND SCALED VIA", method)

  model  <- base::toupper(model)
  method <- base::tolower(method)

  # abbrevs for convenience
  ctt <- model  == "CTT"         ;  etx <- model  == "ETX"
  one <- model  == "1PL" & !ctt  ;  lh  <- method == "loss_hoss"
  pw  <- method == "piecewise"   ;  pp  <- method == "point_point"
  pm  <- method == "point_mean"  ;  ps  <- method == "point_sd"
  ms  <- method == "mean_sd"     ;  av  <- method == "asin_vet"

  # internal function to extract user settings from [...]
  user_settings <- function() {
    dots <- base::list(...)
    labs <- base::names(dots)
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
    if (ctt | one) {base::list(model = model, np = np, ni = ni, mt = mt, mb = mb, st = st, sb = sb, gt = gt, gb = gb)}
    else {base::list(model = model, np = np, ni = ni, mt = mt, ma = ma, mb = mb, st = st, sa = sa, sb = sb, gt = gt, gb = gb, rab = rab)}
  }

  # get user-supplied simulation settings
  settings <- user_settings()

  # internal function to extract user settings from [...]
  user_params <- function() {

    dots              <- base::list(...)
    labs              <- base::names(dots)
    needs.x.anchor    <- needs.K         <- needs.sem.s <- method == "asin_vet"
    needs.tau.min     <- needs.tau.max   <- method %in% base::c("loss_hoss" , "piecewise", "point_point")
    needs.loss        <- needs.hoss      <- method %in% base::c("loss_hoss" , "piecewise")
    needs.tau.anchors <- needs.s.anchors <- method %in% base::c("piecewise", "point_point")
    needs.n.sd.loss   <- needs.n.sd.hoss <- method == "mean_sd"
    needs.tau.anchor  <- method %in% base::c("point_mean", "point_sd", "asin_vet")
    needs.s.anchor    <- method %in% base::c("point_mean", "point_sd")
    needs.s.mn        <- method %in% base::c("point_mean", "mean_sd")
    needs.s.sd        <- method %in% base::c("point_sd"  , "mean_sd")

    value <- function(lab, val, loss = NULL, hoss = NULL) {
      if (base::is.null(val)) {
        if (lab == "loss") {

        } else if (lab == "hoss") {

        } else if (lab == "p.loss"     ) {ptp::fork(ctt, -0.03                       , 0.1                              )}
        else if   (lab == "p.hoss"     ) {ptp::fork(ctt, -0.03                       , 0.1                              )}
        else if   (lab == "tau.min"    ) {ptp::fork(ctt,  0                          , settings$t.mn - 4 * settings$t.sd)}
        else if   (lab == "tau.max"    ) {ptp::fork(ctt, settings$ni                 , settings$t.mn + 4 * settings$t.sd)}
        else if   (lab == "tau.anchors") {ptp::fork(ctt, base::round(settings$ni / 2), settings$t.mn                    )}
        else if   (lab == "tau.anchor" ) {ptp::fork(ctt, base::round(settings$ni / 2), settings$t.mn                    )}
        else if   (lab == "x.anchor"   ) {ptp::fork(ctt, base::round(settings$ni / 2), settings$t.mn                    )}
        else if   (lab == "s.anchors"  ) {base::round((loss + hoss) / 2)                                                 }
        else if   (lab == "s.anchor"   ) {base::round((loss + hoss) / 2)                                                 }
        else if   (lab == "s.mn"       ) {base::round((loss + hoss) / 2)                                                 }
        else if   (lab == "s.sd"       ) {base::round((loss + hoss) / 8)                                                 }
        else if   (lab == "n.sd.loss"  ) {4                                                                              }
        else if   (lab == "n.sd.hoss"  ) {4                                                                              }
      } else {val}
    }

    loss <- value("loss", dots$loss)
    hoss <- value("hoss", dots$hoss)

    base::c(
      base::list(method                                          = method                                             ),
      base::list(p.loss                                          = value("p.loss"     , dots$p.loss                 ) ),
      base::list(p.hoss                                          = value("p.hoss"     , dots$p.hoss                 ) ),
      ptp::fork(!needs.hoss       , NULL, base::list(loss        = loss                                             ) ),
      ptp::fork(!needs.loss       , NULL, base::list(hoss        = hoss                                             ) ),
      ptp::fork(!needs.s.anchors  , NULL, base::list(s.anchors   = value("s.anchors"  , dots$s.anchors  , loss, hoss))),
      ptp::fork(!needs.s.anchor   , NULL, base::list(s.anchor    = value("s.anchor"   , dots$s.anchor   , loss, hoss))),
      ptp::fork(!needs.s.mn       , NULL, base::list(s.mn        = value("s.mn"       , dots$s.mn       , loss, hoss))),
      ptp::fork(!needs.s.sd       , NULL, base::list(s.sd        = value("s.sd"       , dots$s.sd       , hoss, hoss))),
      ptp::fork(!needs.tau.min    , NULL, base::list(tau.min     = value("tau.min"    , dots$tau.min                ))),
      ptp::fork(!needs.tau.max    , NULL, base::list(tau.max     = value("tau.max"    , dots$tau.max                ))),
      ptp::fork(!needs.tau.anchors, NULL, base::list(tau.anchors = value("tau.anchors", dots$tau.anchors            ))),
      ptp::fork(!needs.tau.anchor , NULL, base::list(tau.anchor  = value("tau.anchor" , dots$tau.anchor             ))),
      ptp::fork(!needs.x.anchor   , NULL, base::list(x.anchor    = value("x.anchor"   , dots$x.anchor               ))),
      ptp::fork(!needs.sem.s      , NULL, base::list(sem.s       = value("sem.s"      , dots$sem.s                  ))),
      ptp::fork(!needs.n.sd.loss  , NULL, base::list(n.sd.loss   = value("n.sd.loss"  , dots$n.sd.loss              ))),
      ptp::fork(!needs.n.sd.hoss  , NULL, base::list(n.sd.hoss   = value("n.sd.hoss"  , dots$n.sd.hoss              ))),
      ptp::fork(!needs.K          , NULL, base::list(K           = value("K"          , dots$K                      )))
    )
  }

  # get user-supplied scaling parameters
  params <- user_params(settings)

  # get value of [tau.min] and [tau.max]
  tmin <- ptp::fork(ctt & base::is.null(params$tau.min), 0          , params$tau.min)
  tmax <- ptp::fork(ctt & base::is.null(params$tau.max), settings$ni, params$tau.min)

  # simulate known values, extract observed values, estimate
  if (ctt | one) {
    knowns    <- ptp::sim_1PL(np = settings$np, ni = settings$ni, mt = settings$mt, st = settings$st, gt = settings$gt, mb = settings$mb, sb = settings$sb, gb = settings$gb)
    observeds <- base::list(X = knowns$X, x = knowns$x)
    knowns    <- base::list(t = knowns$t, b = knowns$b)
    estimates <- ptp::est_1PL(observeds$X)
  } else {
    knowns    <- ptp::sim_2PL(np = settings$np, ni = settings$ni, mt = settings$mt, st = settings$st, gt = settings$gt, mb = settings$mb, sb = settings$sb, gb = settings$gb)
    observeds <- base::list(X = knowns$X, x = knowns$x)
    knowns    <- base::list(t = knowns$t, a = knowns$a, b = knowns$b, a.star = knowns$a.star)
    if (etx) {estimates <- ptp::est_ETX(observeds$X)} else {estimates <- ptp::est_2PL(observeds$X)}
  }

  # extract observed or estimated values on the underlying score scale
  tau <- ptp::fork(ctt, observeds$x, ptp::fork(etx, estimates$e, estimates$t))

  # get full set of scaling parameters
  if      (pp) {params <- ptp::params_point_point(tau, params$tau.anchors, params$s.anchors, params$p.loss, params$p.hoss, params$tau.min, params$tau.max)}
  else if (pm) {params <- ptp::params_point_mean(tau, params$s.mn, params$s.anchor, params$tau.anchor, params$p.loss, params$p.hoss)}
  else if (lh) {params <- ptp::params_loss_hoss(tau, params$loss, params$hoss, params$p.loss, params$p.hoss, tau.min = tmin, tau.max = tmax)}
  else if (pw) {params <- ptp::params_piecewise(tau, params$tau.anchors, params$s.anchors, params$loss, params$hoss, params$p.loss, params$p.hoss, params$tau.min, params$tau.max)}
  else if (ps) {params <- ptp::params_point_sd(tau, params$s.sd, params$s.anchor, params$tau.anchor, params$p.loss, params$p.hoss)}
  else if (ms) {params <- ptp::params_mean_sd(tau, params$s.mn, params$s.sd, params$n.sd.loss, params$n.sd.hoss)}
  else         {params <- ptp::params_asin_vet(tau, params$K, params$sem.s, params$s.anchor, params$x.anchor)}

  # calculate unprocessed and reportable scaled score values
  estimates   <- base::list(u = ptp::tau2u(observeds$x, params))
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
sim_twin_scale <- function(original, d.mb, d.sb) {

  # for convenience
  x <- original

  # housekeeping because of large data structures
  base::rm(original)
  base::gc()

  # notify user
  base::cat("\n\nSIMULATE A MINIMALLY DIFFERENT VERSION OF A SCALE")

  # extract key lists for convenience
  settings <- x$settings
  params   <- x$params
  y        <- x

  # abbrevs for convenience
  ctt <-  settings$model == "CTT"         ;  etx <-  settings$model == "ETX"
  one <-  settings$model == "1PL" & !ctt  ;  lh  <-  params$method  == "loss_hoss"
  pw  <-  params$method == "piecewise"    ;  pp  <-  params$method  == "point_point"
  pm  <-  params$method == "point_mean"   ;  ps  <-  params$method  == "point_sd"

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
  if      (pp) {params <- ptp::params_point_point(tau, params$tau.anchors, params$s.anchors, params$p.loss, params$p.hoss, params$tau.min, params$tau.max)}
  else if (pm) {params <- ptp::params_point_mean(tau, params$s.mn, params$s.anchor, params$tau.anchor, params$p.loss, params$p.hoss)}
  else if (lh) {params <- ptp::params_loss_hoss(tau, params$loss, params$hoss, params$p.loss, params$p.hoss, params$tau.min, params$tau.max)}
  else if (pw) {params <- ptp::params_piecewise(tau, params$tau.anchors, params$s.anchors, params$loss, params$hoss, params$p.loss, params$p.hoss, params$tau.min, params$tau.max)}
  else if (ps) {params <- ptp::params_point_sd(tau, params$s.sd, params$s.anchor, params$tau.anchor, params$p.loss, params$p.hoss)}
  else         {params <- ptp::params_mean_sd(tau, params$s.mn, params$s.sd, params$n.sd.loss, params$n.sd.hoss)}

  # store the recalculated set of scaling parameters
  y$params <- params

  # recalculate unprocessed and reportable scaled score values
  y$estimates   <- base::list(u = ptp::tau2u(y$observeds$x, params))
  y$estimates$s <- ptp::u2s(y$estimates$u, params)

  # recreate and store lookup table
  if      (ctt) {y$lookup <- ptp::lookup_CTT(y$observeds$x,                settings$ni, params)}
  else if (one) {y$lookup <- ptp::lookup_1PL(y$observeds$x, y$estimates$t, settings$ni, params)}
  else if (etx) {y$lookup <- ptp::lookup_ETX(y$observeds$x, y$estimates$e, settings$ni, params)}
  else          {y$lookup <- NULL                                                              }

  # recreate and store the score mapping table
  y$map <- ptp::score_map(y$observeds$x, y$estimates$s)

  y
}

#' @rdname sim_scale
#' @export
sim_twin_scales <- function(model, method, d.mb, d.sb, ...) {
  original <- ptp::sim_scale(model, method, ...)
  twin     <- ptp::sim_twin_scale(original, d.mb, d.sb)
  delta    <- base::list(d.mb = d.mb, d.sb = d.sb)
  base::list(original = original, twin = twin, delta = delta)
}

#' @encoding UTF-8
#' @name sim_loss_hoss
#' @title Simulate a Reporting Score Scale Using the *loss-hoss* Method
#' @description This family of functions is a set of convenience functions to simulate a reporting score scale using  method for different combinations of data generating model, estimated psychometric model, and underlying score scale, as follows:
#' \tabular{llllllllll}{
#'      \tab **Scale**             \tab    \tab **Data**                 \tab    \tab **Estimated**            \tab    \tab **Underlying**                                                                  \tab    \tab                                    \cr
#'      \tab **Simulation**        \tab    \tab **Generating**           \tab    \tab **Psychometric**         \tab    \tab **Score**                                                                       \tab    \tab **Scaling**                        \cr
#'      \tab **Function**          \tab    \tab **Model**                \tab    \tab **Model**                \tab    \tab **Scale**                                                                       \tab    \tab **Method**                         \cr
#'      \tab `sim_CTT_loss_hoss`   \tab    \tab \link[=sim_1PL]{1PL IRT} \tab    \tab CTT                      \tab    \tab \eqn{x} (total raw score)                                                       \tab    \tab \link[=loss_hoss]{*loss-hoss*}     \cr
#'      \tab `sim_CTT_piecewise`   \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=piecewise]{*piecewise*}     \cr
#'      \tab `sim_CTT_point_point` \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_point]{*point-point*} \cr
#'      \tab `sim_CTT_point_mean`  \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_mean]{*point-mean*}   \cr
#'      \tab `sim_CTT_point_sd`    \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_sd]{*point-sd*}       \cr
#'      \tab `sim_CTT_mean_sd`     \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=mean_sd]{*mean-sd*}         \cr
#'      \tab `sim_CTT_asin_vet`    \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=asin_vet]{*asin-vet*}       \cr
#'      \tab `sim_1PL_loss_hoss`   \tab    \tab \link[=sim_1PL]{1PL IRT} \tab    \tab \link[=est_1PL]{1PL IRT} \tab    \tab \eqn{ \hat{ \theta }_{ 1PL } }                                                  \tab    \tab \link[=loss_hoss]{*loss-hoss*}     \cr
#'      \tab `sim_1PL_piecewise`   \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=piecewise]{*piecewise*}     \cr
#'      \tab `sim_1PL_point_point` \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_point]{*point-point*} \cr
#'      \tab `sim_1PL_point_mean`  \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_mean]{*point-mean*}   \cr
#'      \tab `sim_1PL_point_sd`    \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_sd]{*point-sd*}       \cr
#'      \tab `sim_1PL_mean_sd`     \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=mean_sd]{*mean-sd*}         \cr
#'      \tab `sim_2PL_loss_hoss`   \tab    \tab \link[=sim_2PL]{2PL IRT} \tab    \tab \link[=est_2PL]{2PL IRT} \tab    \tab \eqn{ \hat{ \theta }_{ 2PL } }                                                  \tab    \tab \link[=loss_hoss]{*loss-hoss*}     \cr
#'      \tab `sim_2PL_piecewise`   \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=piecewise]{*piecewise*}     \cr
#'      \tab `sim_2PL_point_point` \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_point]{*point-point*} \cr
#'      \tab `sim_2PL_point_mean`  \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_mean]{*point-mean*}   \cr
#'      \tab `sim_2PL_point_sd`    \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_sd]{*point-sd*}       \cr
#'      \tab `sim_2PL_mean_sd`     \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=mean_sd]{*mean-sd*}         \cr
#'      \tab `sim_ETX_loss_hoss`   \tab    \tab \link[=sim_2PL]{2PL IRT} \tab    \tab \link[=est_2PL]{2PL IRT} \tab    \tab \eqn{ E \left( \hat{ \theta }_{ 2PL } \right) } `[`see \code{\link{est_ETX}}`]` \tab    \tab \link[=loss_hoss]{*loss-hoss*}     \cr
#'      \tab `sim_ETX_piecewise`   \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=piecewise]{*piecewise*}     \cr
#'      \tab `sim_ETX_point_point` \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_point]{*point-point*} \cr
#'      \tab `sim_ETX_point_mean`  \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_mean]{*point-mean*}   \cr
#'      \tab `sim_ETX_point_sd`    \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=point_sd]{*point-sd*}       \cr
#'      \tab `sim_ETX_mean_sd`     \tab    \tab "                        \tab    \tab "                        \tab    \tab "                                                                               \tab    \tab \link[=mean_sd]{*mean-sd*}
#' }
#' @param np Integer scalar number of persons for whom to simulate data.
#' @param ni Integer scalar number of items for which to simulate data.
#' @inheritParams sim_t
#' @inheritParams sim_ab
#' @inheritParams tau_loss
#' @return See the *value* section of the documentation for \code{\link{sim_scale}}.
#' @export
sim_CTT_loss_hoss <- function(np = 100000, ni = 100, loss = 100, hoss = 200, p.loss = -0.05, p.hoss = -0.05, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0) {ptp::sim_scale("CTT", "loss_hoss", np = np, ni = ni, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = 0, tau.max = ni)}

#' @rdname sim_loss_hoss
#' @export
sim_1PL_loss_hoss <- function(np = 100000, ni = 100, loss = 100, hoss = 200, p.loss = 0.05, p.hoss = 0.05, tau.min = NULL, tau.max = NULL, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0) {ptp::sim_scale("1PL", "loss_hoss", np = np, ni = ni, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max)}

#' @rdname sim_loss_hoss
#' @export
sim_2PL_loss_hoss <- function(np = 100000, ni = 100, loss = 100, hoss = 200, p.loss = 0.05, p.hoss = 0.05, tau.min = NULL, tau.max = NULL, mt = 0, st = 1, gt = 0, ma = 0, sa = 0.2, mb = 0, sb = 1, gb = 0, rab = 0.8) {ptp::sim_scale("2PL", "loss_hoss", np = np, ni = ni, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max)}

#' @rdname sim_loss_hoss
#' @export
sim_ETX_loss_hoss <- function(np = 100000, ni = 100, loss = 100, hoss = 200, p.loss = 0.05, p.hoss = 0.05, tau.min = NULL, tau.max = NULL, mt = 0, st = 1, gt = 0, ma = 0, sa = 0.2, mb = 0, sb = 1, gb = 0, rab = 0.8) {ptp::sim_scale("ETX", "loss_hoss", np = np, ni = ni, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max)}


sim_CTT_loss_hoss_twins <- function(d.mb = 0.05, d.sb = 0.05, np = 100000, ni = 100, loss = 100, hoss = 200, p.loss = -0.05, p.hoss = -0.05, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0) {ptp::sim_twin_scales("CTT", "loss_hoss", d.mb, d.sb, np = np, ni = ni, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = 0, tau.max = ni)}
sim_1PL_loss_hoss_twins <- function(d.mb = 0.05, d.sb = 0.05, np = 100000, ni = 100, loss = 100, hoss = 200, p.loss = 0.05, p.hoss = 0.05, tau.min = NULL, tau.max = NULL, mt = 0, st = 1, gt = 0, mb = 0, sb = 1, gb = 0) {ptp::sim_twin_scales("1PL", "loss_hoss", d.mb, d.sb, np = np, ni = ni, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max)}
sim_2PL_loss_hoss_twins <- function(d.mb = 0.05, d.sb = 0.05, np = 100000, ni = 100, loss = 100, hoss = 200, p.loss = 0.05, p.hoss = 0.05, tau.min = NULL, tau.max = NULL, mt = 0, st = 1, gt = 0, ma = 0, sa = 0.2, mb = 0, sb = 1, gb = 0, rab = 0.8) {ptp::sim_twin_scales("2PL", "loss_hoss", d.mb, d.sb, np = np, ni = ni, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max)}
sim_ETX_loss_hoss_twins <- function(d.mb = 0.05, d.sb = 0.05, np = 100000, ni = 100, loss = 100, hoss = 200, p.loss = 0.05, p.hoss = 0.05, tau.min = NULL, tau.max = NULL, mt = 0, st = 1, gt = 0, ma = 0, sa = 0.2, mb = 0, sb = 1, gb = 0, rab = 0.8) {ptp::sim_twin_scales("ETX", "loss_hoss", d.mb, d.sb, np = np, ni = ni, loss = loss, hoss = hoss, p.loss = p.loss, p.hoss = p.hoss, tau.min = tau.min, tau.max = tau.max)}
