#' @encoding UTF-8
#' @title Get a Vector of Psychometric Models for Simulation
#' @return The character vector `c('CTT', '1PL', '2PL', 'ETX')`.
#' @export
sim_models <- function() {base::c("CTT", "1PL", "2PL", "ETX")}

#' @encoding UTF-8
#' @title Get a Vector of Scaling Methods
#' @return The character vector `c('loss-hoss', 'piecewise', 'point-point', 'point-mean', 'point-sd', 'mean-sd', 'arcsin')`.
#' @export
scaling_methods <- function() {base::c("loss-hoss", "piecewise", "point-point", "point-mean", "point-sd", "mean-sd", "arcsin")}

#' @encoding UTF-8
#' @family scaling
#' @name sim_scaling
#' @title Simulate a One or More Psychometric Scales
#' @description Functions in this family simulate item and person parameters and observed score data, estimate psychometric models, and scale the results either for a single scale, for a twin to an original scale, or both an original scale and a twin scale.
#' @param models Character vector of psychometric models from \code{c('CTT', '\link[est_1PL]{1PL}', '\link[est_2PL]{2PL}', '\link[=est_ETX]{ETX}')} for, respectively, classical test theory, 1-parameter logistic item response theory (1PL IRT), 2-parameter logistic item response theory (2PL IRT), and expected \eqn{ \hat { \theta } } given total raw score, or \eqn{ E \left( \hat{ \theta } | x \right) }. Converted to uppercase to make this argument case insensitive. Also accepts `1` and `'ONE'` for `'1PL'` and accepts `2` and `'TWO'` for `'2PL'`
#' @param methods Character vector of scaling methods from \code{c('\link[=loss_hoss]{loss-hoss}', '\link{piecewise}', '\link[=point_point]{point-point}', \link[=point_mean]{point-mean}'', '\link[=point_sd]{point-sd}', '\link[=mean_sd]{mean-sd}', '\link{arcsin}')}. Converted to lower case and spaces, periods, and underscores are replaced by hyphens to make this argument case insensitive and accepting of values with spaces, periods, and/or underscores rather than hyphens. Abbreviations are also valid where `'lh'` indicates `'loss-hoss'`, `'pw'` indicates `'piecewise'`, `'pp'` indicates `'point-point'`, `'pm'` indicates `'point-mean'`, `'ps'` indicates `'point-sd'`, `'ms'` indicates `'mean-sd'`, and `'arc'` indicates `'arcsin'`. Note that method `'arcsin'` is implemented only for `model = 'CTT'`.
#' @param model Character scalar psychometric model from \code{c('CTT', '\link[est_1PL]{1PL}', '\link[est_2PL]{2PL}', '\link[=est_ETX]{ETX}')} for, respectively, classical test theory, 1-parameter logistic item response theory (1PL IRT), 2-parameter logistic item response theory (2PL IRT), and expected \eqn{ \hat { \theta } } given total raw score, or \eqn{ E \left( \hat{ \theta } | x \right) }. Converted to uppercase to make this argument case insensitive. Also accepts `1` and `'ONE'` for `'1PL'` and accepts `2` and `'TWO'` for `'2PL'`
#' @param method Character scalar scaling method from \code{c('\link[=loss_hoss]{loss-hoss}', '\link{piecewise}', '\link[=point_point]{point-point}', \link[=point_mean]{point-mean}'', '\link[=point_sd]{point-sd}', '\link[=mean_sd]{mean-sd}', '\link{arcsin}')}. Converted to lower case and spaces, periods, and underscores are replaced by hyphens to make this argument case insensitive and accepting of values with spaces, periods, and/or underscores rather than hyphens. Abbreviations are also valid where `'lh'` indicates `'loss-hoss'`, `'pw'` indicates `'piecewise'`, `'pp'` indicates `'point-point'`, `'pm'` indicates `'point-mean'`, `'ps'` indicates `'point-sd'`, `'ms'` indicates `'mean-sd'`, and `'arc'` indicates `'arcsin'`. Note that method `'arcsin'` is implemented only for `model = 'CTT'`.
#' @param original A list containing a score scale resulting from a call to `sim_scale` or another call to `sim_twin`.
#' @param d.mb \eqn{ \mu_{ \Delta b} }, or the mean of the distribution from which to draw random normal deviates to add to `original$knowns$b`.
#' @param d.sb \eqn{ \sigma_{ \Delta b }}, or the standard deviation of the distribution from which to draw random normal deviates to add to `original$knowns$b`.
#' @param D Numeric scalar IRT scaling constant (default value of 1.702 ensures that logistic ICCs closely approximate normal ogive ICCs).
#' @param dir Character scalar directories in which to save simulated datasets and plots. If directories and subdirectories do not exist, creates them to allow for saving data and plot files.
#' @param inheritParams sim_3pl
#' @inheritParams plotting_args
#' @param ... Named arguments giving scaling parameters. See the section entitled *dot arguments — scaling parameters* for details.
#' @section Dot Arguments — Scaling Parameters: Possible scaling parameters are as follows given applicability to scaling method in argument `method` (`...` arguments are ignored if they are not applicable to the specified scaling method or the specified psychometric model):
#' \tabular{llllll}{
#'      \tab  NAME         \tab    \tab PARAMETER                                                                          \tab    \tab METHODS\eqn{ ^1 }                                     \cr
#'      \tab `loss`        \tab    \tab \eqn{ loss } (lowest observable/reportable) scaled score value).                   \tab    \tab \code{\link{lh}}, \code{\link{pw}}.                   \cr
#'      \tab `hoss`        \tab    \tab \eqn{ hoss } (highest observable/reportable) scaled score value).                  \tab    \tab \code{\link{lh}}, \code{\link{pw}}.                   \cr
#'      \tab `p.loss`      \tab    \tab \eqn{ p_{loss} } (proportion\eqn{^2} in the interval `[-0.5, 0.5]`).               \tab    \tab all except \code{\link{ms}}.                          \cr
#'      \tab `p.hoss`      \tab    \tab \eqn{ p_{hoss} } (proportion\eqn{^2} in the interval `[-0.5, 0.5]`).               \tab    \tab all except \code{\link{ms}}.                          \cr
#'      \tab `tau.min`     \tab    \tab Minimum\eqn{ ^3 } underlying score scale value.                                    \tab    \tab \code{\link{lh}}, \code{\link{pw}}, \code{\link{pp}}. \cr
#'      \tab `tau.max`     \tab    \tab Maximum\eqn{ ^3 } underlying score scale value.                                    \tab    \tab \code{\link{lh}}, \code{\link{pw}}, \code{\link{pp}}. \cr
#'      \tab `tau0`        \tab    \tab Scale anchoring value\eqn{ ^4 } or values\eqn{ ^5 } on the underlying score scale. \tab    \tab \code{\link{pw}}, \code{\link{pm}}, \code{\link{ps}}. \cr
#'      \tab `tau1`        \tab    \tab First-point scale-anchoring value on the underlying score scale.                   \tab    \tab \code{\link{pp}}.                                     \cr
#'      \tab `tau2`        \tab    \tab Second-point scale-anchoring value on the underlying score scale.                  \tab    \tab \code{\link{pp}}.                                     \cr
#'      \tab `s0`          \tab    \tab Scale anchoring value\eqn{ ^6 } or values\eqn{ ^5 } on the reporting score scale.  \tab    \tab \code{\link{pw}}, \code{\link{pm}}, \code{\link{ps}}. \cr
#'      \tab `s1`          \tab    \tab First-point scale anchoring value on the reporting score scale.                    \tab    \tab \code{\link{pp}}.                                     \cr
#'      \tab `s2`          \tab    \tab Second-point scale anchoring value on the reporting score scale.                   \tab    \tab \code{\link{pp}}.                                     \cr
#'      \tab `s.mn`        \tab    \tab Desired mean of the reporting score scale                                          \tab    \tab \code{\link{pm}}, \code{\link{ms}}.                   \cr
#'      \tab `s.sd`        \tab    \tab Desired standard deviation of the reporting score scale.                           \tab    \tab \code{\link{ps}}, \code{\link{ms}}.                   \cr
#'      \tab `n.sd.loss`   \tab    \tab Location of \eqn{ loss } as number of standard deviations below `$s.mn`.           \tab    \tab \code{\link{ms}}.                                     \cr
#'      \tab `n.sd.hoss`   \tab    \tab Location of \eqn{ hoss } as number of standard deviations above `$s.mn`.           \tab    \tab \code{\link{ms}}.                                     \cr
#'      \tab `K`           \tab    \tab Maximum total raw score.                                                           \tab    \tab \code{\link{arc}}.                                    \cr
#'      \tab `sem.s`       \tab    \tab Desired standard error of measurement on the reporting scale.                      \tab    \tab \code{\link{arc}}.                                    \cr
#' }
#'     \eqn{ ^1 } lh = loss-hoss, pw = piecewise, pp = point-point, pm = point-mean, ps = point-sd, ms = mean-sd, arc = arcsin.
#' \cr \eqn{ ^2 } These parameters indicate how much to constrain or expand the reporting score scale above and below the values of the underlying score scale mapped to the \eqn{ loss } and \eqn{ hoss }. The absolute value of negative values indicate the minimum proportion of scores that should be capped at \eqn{ loss } or \eqn{ hoss }. Positive values indicate that the \eqn{ loss } or \eqn{ hoss } should be mapped onto be an underlying score value that is \eqn{ 100 p_{ loss } } or \eqn{ 100 p_{ hoss } } percent of the range of the underlying score scale below or above the minimum or maximum underlying score scale value.
#' \cr \eqn{ ^3 } Minimum and maximum possible values of the underlying score scale, which may be more extreme than any observed value of the underlying score scale (or \eqn{ \tau }), particularly when \eqn{ \tau } is total raw score (or \eqn{ x }).
#' \cr \eqn{ ^4 } For the \code{\link[=point_mean]{point-mean}}, \code{\link[=point_sd]{point-sd}}, and \code{\link{arcsin}} methods.
#' \cr \eqn{ ^5 } For the \code{\link{piecewise}} scaling method.
#' \cr \eqn{ ^6 } For the \code{\link[=point_mean]{point-mean}}, \code{\link[=point_sd]{point-sd}}, and \code{\link{arcsin}} methods.
#' @return **`sim_scale`** returns a list as described below where each element is present unless otherwise noted (depending on values of `model` and `method`):
#' \tabular{llllllll}{
#'      \tab **ELEMENT**       \tab    \tab **MODELS**                                               \tab    \tab **METHODS**\eqn{ ^1 }                                                   \tab    \tab **DESCRIPTION**                                                                                   \cr
#'      \tab `$ knowns`        \tab    \tab ALL MODELS                                               \tab    \tab ALL METHODS                                                             \tab    \tab LIST OF KNOWN PERSON AND ITEM PARAMETERS                                                          \cr
#'      \tab `  $ t`           \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Vector of \eqn{ n_p } known \eqn{ \theta }-parameters in ascending order.                         \cr
#'      \tab `  $ a`           \tab    \tab \code{\link[=est_2PL]{2PL}}, \code{\link[=est_ETX]{ETX}} \tab    \tab all except \code{\link{arc}}                                            \tab    \tab Vector of \eqn{ n_i } known \eqn{ a }-parameters in ascending order                               \cr
#'      \tab `  $ b`           \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Vector of \eqn{ n_i } known \eqn{ b }-parameters in ascending order.                              \cr
#'      \tab `  $ t0`          \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Vector of \eqn{ n_p } known \eqn{ \theta } parameters before adding any requested skewness.       \cr
#'      \tab `  $ a0`          \tab    \tab \code{\link[=est_2PL]{2PL}}, \code{\link[=est_ETX]{ETX}} \tab    \tab all except \code{\link{arc}}                                            \tab    \tab Vector of \eqn{ n_i } known \eqn{ a }-parameters before conversion to lognormal and rescaling.    \cr
#'      \tab `  $ b0`          \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Vector of \eqn{ n_i } known \eqn{ b }-parameters parameters before adding any requested skewness. \cr
#'      \tab `$ observeds`     \tab    \tab ALL MODELS                                               \tab    \tab ALL METHODS                                                             \tab    \tab LIST OF OBSERVED ITEM SCORE DATA                                                                  \cr
#'      \tab `  $ X`           \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab \eqn{ n_p } by \eqn{ n_i } dichotomous item score matrix.                                         \cr
#'      \tab `  $ x`           \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Vector of \eqn{ n_p } total raw score values.                                                     \cr
#'      \tab `$ estimates`     \tab    \tab ALL MODELS                                               \tab    \tab ALL METHODS                                                             \tab    \tab LIST OF ESTIMATED PERSON AND ITEM PARAMETERS OR SCORES                                            \cr
#'      \tab `  $ e`           \tab    \tab \code{\link[=est_ETX]{ETX}}                              \tab    \tab all methods                                                             \tab    \tab Vector of \eqn{ n_p } \eqn{ E \left( \hat{ \theta } | x \right) } values.                         \cr
#'      \tab `  $ t`           \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Vector of \eqn{ n_p } \eqn{ \hat{ \theta } } values.                                              \cr
#'      \tab `  $ a`           \tab    \tab \code{\link[=est_2PL]{2PL}}, \code{\link[=est_ETX]{ETX}} \tab    \tab all methods                                                             \tab    \tab Vector of \eqn{ n_i } \eqn{ \hat{ a } } (item discrimination) values                              \cr
#'      \tab `  $ b`           \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Vector of \eqn{ n_i } \eqn{ \hat{ b } } values                                                    \cr
#'      \tab `  $ u`           \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Vector of \eqn{ n_p } \eqn{ u } (unprocessed scaled score) values.                                \cr
#'      \tab `  $ s`           \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Vector of \eqn{ n_p } \eqn{ s } (reportable scaled score) values.                                 \cr
#'      \tab `$ lookup`        \tab    \tab NOT \code{\link[=est_2PL]{2PL}}                          \tab    \tab ALL METHODS                                                             \tab    \tab SCORE LOOKUP TIBBLE                                                                               \cr
#'      \tab `  $ e`           \tab    \tab \code{\link[=est_ETX]{ETX}}                              \tab    \tab all methods                                                             \tab    \tab \eqn{ E \left( \hat{ \theta } | x \right) }.                                                      \cr
#'      \tab `  $ t`           \tab    \tab not \code{\link[=est_2PL]{2PL}}                          \tab    \tab all methods                                                             \tab    \tab \eqn{ \hat { \theta } }.                                                                          \cr
#'      \tab `  $ x`           \tab    \tab not \code{\link[=est_2PL]{2PL}}                          \tab    \tab all methods                                                             \tab    \tab \eqn{ x } (total raw score).                                                                      \cr
#'      \tab `  $ u`           \tab    \tab not \code{\link[=est_2PL]{2PL}}                          \tab    \tab all methods                                                             \tab    \tab \eqn{ u } (unprocessed scaled score).                                                             \cr
#'      \tab `  $ s`           \tab    \tab not \code{\link[=est_2PL]{2PL}}                          \tab    \tab all methods                                                             \tab    \tab \eqn{ s } (reportable scaled score).                                                              \cr
#'      \tab `  $ n`           \tab    \tab not \code{\link[=est_2PL]{2PL}}                          \tab    \tab all methods                                                             \tab    \tab Number of observations.                                                                           \cr
#'      \tab `$ map`           \tab    \tab ALL MODELS                                               \tab    \tab ALL METHODS                                                             \tab    \tab SCORE MAPPING TIBBLE                                                                              \cr
#'      \tab `  $ s`           \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab \eqn{ s } (reportable scaled score) in ascending order.                                           \cr
#'      \tab `  $ x.min`       \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Minimum \eqn{ x } (total raw score) associated with \eqn{ s }.                                    \cr
#'      \tab `  $ x.max`       \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Maximum \eqn{ x } (total raw score) associated with \eqn{ s }.                                    \cr
#'      \tab `$ params`        \tab    \tab ALL MODELS                                               \tab    \tab ALL METHODS                                                             \tab    \tab LIST OF SCALING PARAMETERS                                                                        \cr
#'      \tab `  $ method`      \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of argument `method`.                                                                       \cr
#'      \tab `  $ tau`         \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Underlying score scale from `c('x', 't', 'e')`.                                                   \cr
#'      \tab `  $ A`           \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Calculated slope scaling constant or vector of slope scaling constants.                           \cr
#'      \tab `  $ B`           \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Calculated intercept scaling constant or vector of intercept scaling constants.                   \cr
#'      \tab `  $ K`           \tab    \tab \code{CTT}                                               \tab    \tab \code{\link{arc}}                                                       \tab    \tab Maximum possible total raw score \eqn{ x }.                                                       \cr
#'      \tab `  $ L`           \tab    \tab all models                                               \tab    \tab \code{\link{pw}}                                                        \tab    \tab Vector of left-edge values of underlying score scale \eqn{ \tau } (by segment).                   \cr
#'      \tab `  $ R`           \tab    \tab all models                                               \tab    \tab \code{\link{pw}}                                                        \tab    \tab Vector of right-edge values of underlying score scale \eqn{ \tau } (by segment).                  \cr
#'      \tab `  $ s0`          \tab    \tab all models                                               \tab    \tab \code{\link{pw}}, \code{\link{pm}}, \code{\link{ps}}, \code{\link{arc}} \tab    \tab Value of named `...` argument `s0`.                                                               \cr
#'      \tab `  $ s1`          \tab    \tab all models                                               \tab    \tab \code{\link{pp}}                                                        \tab    \tab Value of named `...` argument `s1`                                                                \cr
#'      \tab `  $ s2`          \tab    \tab all models                                               \tab    \tab \code{\link{pp}}                                                        \tab    \tab Value of named `...` argument `s2`                                                                \cr
#'      \tab `  $ tau0`        \tab    \tab all models                                               \tab    \tab \code{\link{pw}}, \code{\link{pm}}, \code{\link{ps}, \code{\link{arc}}} \tab    \tab Value of named `...` argument `tau0`.                                                             \cr
#'      \tab `  $ tau1`        \tab    \tab all models                                               \tab    \tab \code{\link{pp}}                                                        \tab    \tab Value of named `...` argument `tau1`                                                              \cr
#'      \tab `  $ tau2`        \tab    \tab all models                                               \tab    \tab \code{\link{pp}}                                                        \tab    \tab Value of named `...` argument `tau2`                                                              \cr
#'      \tab `  $ s.mn`        \tab    \tab all models                                               \tab    \tab \code{\link{pm}}, \code{\link{ms}}                                      \tab    \tab Value of named `...` argument `s.mn`.                                                             \cr
#'      \tab `  $ s.sd`        \tab    \tab all models                                               \tab    \tab \code{\link{ps}}, \code{\link{ms}}                                      \tab    \tab Value of named `...` argument `s.sd`.                                                             \cr
#'      \tab `  $ loss`        \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Calculated or supplied lowest observable scaled score value \eqn{ loss }.                         \cr
#'      \tab `  $ hoss`        \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Calculated or supplied highest observable scaled score value \eqn{ hoss }.                        \cr
#'      \tab `  $ g.sem`       \tab    \tab \code{CTT}                                               \tab    \tab \code{\link{arc}}                                                       \tab    \tab Calculated SEM of intermediate step \eqn{ g } (between \eqn{ x } and \eqn{ u }).                  \cr
#'      \tab `  $ s.sem`       \tab    \tab \code{CTT}                                               \tab    \tab \code{\link{arc}}                                                       \tab    \tab Value of named `...` argument `s.sem`.                                                            \cr
#'      \tab `  $ p.loss`      \tab    \tab all models                                               \tab    \tab all except \code{\link{ms}}                                             \tab    \tab Value of named `...` argument `p.loss` representing \eqn{ p_{loss} }.                             \cr
#'      \tab `  $ p.hoss`      \tab    \tab all models                                               \tab    \tab all except \code{\link{ms}}                                             \tab    \tab Value of named `...` argument `p.loss` representing \eqn{ p_{hoss} }.                             \cr
#'      \tab `  $ tau.mn`      \tab    \tab all models                                               \tab    \tab \code{\link{pm}}, \code{\link{ms}}                                      \tab    \tab Calculated mean of underlying score scale values.                                                 \cr
#'      \tab `  $ tau.sd`      \tab    \tab all models                                               \tab    \tab \code{\link{ps}}, \code{\link{ms}}                                      \tab    \tab Calculated standard deviation of underlying score scale values.                                   \cr
#'      \tab `  $ tau.min`     \tab    \tab all models                                               \tab    \tab all except \code{\link{ms}}                                             \tab    \tab Calculated or supplied minimum value of underlying score scale.                                   \cr
#'      \tab `  $ tau.max`     \tab    \tab all models                                               \tab    \tab all except \code{\link{ms}}                                             \tab    \tab Calculated or supplied maximum value of underlying score scale.                                   \cr
#'      \tab `  $ tau.loss`    \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of underlying score scale (\eqn{ \tau }) mapped to \eqn{ loss }.                            \cr
#'      \tab `  $ tau.hoss`    \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of underlying score scale (\eqn{ \tau }) mapped to \eqn{ hoss }.                            \cr
#'      \tab `  $ n.sd.loss`   \tab    \tab all models                                               \tab    \tab \code{\link{ms}}                                                        \tab    \tab Value of named `...` argument `n.sd.loss`.                                                        \cr
#'      \tab `  $ n.sd.hoss`   \tab    \tab all models                                               \tab    \tab \code{\link{ms}}                                                        \tab    \tab Value of named `...` argument `n.sd.hoss`.                                                        \cr
#'      \tab `$ settings`      \tab    \tab ALL MODELS                                               \tab    \tab ALL METHODS                                                             \tab    \tab LIST OF SIMULATION SETTINGS                                                                       \cr
#'      \tab `  $ model`       \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of argument `model`.                                                                        \cr
#'      \tab `  $ gen`         \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Data generating psychometric model from `c('1PL', '2PL')`.                                        \cr
#'      \tab `  $ np`          \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of named `...` argument `np`.                                                               \cr
#'      \tab `  $ ni`          \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of named `...` argument `ni`.                                                               \cr
#'      \tab `  $ mt`          \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of named `...` argument `mt`.                                                               \cr
#'      \tab `  $ st`          \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of named `...` argument `st`.                                                               \cr
#'      \tab `  $ gt`          \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of named `...` argument `gt`.                                                               \cr
#'      \tab `  $ mb`          \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of named `...` argument `mb`.                                                               \cr
#'      \tab `  $ sb`          \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of named `...` argument `sb`.                                                               \cr
#'      \tab `  $ gb`          \tab    \tab all models                                               \tab    \tab all methods                                                             \tab    \tab Value of named `...` argument `gb`.                                                               \cr
#'      \tab `  $ ma`          \tab    \tab \code{\link[=est_2PL]{2PL}}, \code{\link[=est_ETX]{ETX}} \tab    \tab all except \code{\link{arc}}                                            \tab    \tab Value of named `...` argument `ma`.                                                               \cr
#'      \tab `  $ sa`          \tab    \tab \code{\link[=est_2PL]{2PL}}, \code{\link[=est_ETX]{ETX}} \tab    \tab all except \code{\link{arc}}                                            \tab    \tab Value of named `...` argument `sa`.                                                               \cr
#'      \tab `  $ rab`         \tab    \tab \code{\link[=est_2PL]{2PL}}, \code{\link[=est_ETX]{ETX}} \tab    \tab all except \code{\link{arc}}                                            \tab    \tab Value of named `...` argument `rab`.
#' }
#' \eqn{ ^1 } lh = loss-hoss, pw = piecewise, pp = point-point, pm = point-mean, ps = point-sd, ms = mean-sd, and arc = arcsin.
#' \cr\cr\cr **`sim_twin_scale`** returns a list identical in structure to the argument `original` with the only differences in content attributable to a change in average item difficulty.
#' \cr\cr\cr **`sim_twin_scales`** a named list with three elements:
#' \tabular{llll}{
#'      \tab `$original` \tab    \tab A named list containing the result of calling `sim_scale`.                                                                                                                                                                    \cr
#'      \tab             \tab    \tab                                                                                                                                                                                                                               \cr
#'      \tab `$twin`     \tab    \tab A named list identical in structure to `$original` with the only differences attributable to a small change in average item difficulty (resulting from a call to `sim_twin_scale` with the scale represented by `$original`). \cr
#'      \tab             \tab    \tab                                                                                                                                                                                                                               \cr
#'      \tab `$delta`    \tab    \tab A list with two elements (`$d.mb` and `$d.sb`) containing the arguments of the same names.
#' }
#' \cr **`sim_all_scales`** and **`sim_all_maps`** return NULL as they are called for their side effects of simulating scales, saving resulting data, and plotting the results.
#' @export
sim_scaling <- function() {utils::help("sim_scaling", package = "ptp")}

#' @describeIn sim_scaling Generates a set of \eqn{ n_p } known person parameters and \eqn{ n_i } item parameters for a dichotomous 1-parameter logistic item response theory (1PL IRT) model of the form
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
#' \cr\cr Selects \eqn{ \tau } as the underlying score scale either \eqn{ x } (when `model = 'CTT'`), \eqn{ \hat{ \theta } } (when `model = '1PL'` or `model = '2PL'`) or expected \eqn{ \hat{ \theta } } given total raw score, or \eqn{ E \left( \hat{ \theta } | x \right) }, when `model = 'ETX'`.
#' \cr\cr Finally, converts \eqn{ \tau } to to unprocessed scaled scores (\eqn{ u }) and converts \eqn{ u } to reportable scaled scores (\eqn{ s }) as described in \code{\link[=loss_hoss]{loss-hoss}}, \code{\link{piecewise}}, \code{\link[=point_point]{point-point}}, \code{\link[=point_mean]{point-mean}}, \code{\link[=point_sd]{point-sd}}, \code{\link[=mean_sd]{mean-sd}}, or \code{\link{arcsin}}, depending on the value of the argument `method`.
#' \cr\cr See the *Value* section for the return value of this function.
#' @export
sim_scale <- function(model, method, np = 50000, ni = 100, mt = 0, st = 1, gt = 0, rab = 0.7, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, D = 1.702, quiet = F, plot = T, dir = getwd(), sub.dir = "Scaling", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, ...) {
  D      <- ptp:::D_value(D)                                                                                             # validate [D]
  model  <- ptp:::update_model(model)                                                                                    # finalize the model
  method <- ptp:::update_method(method)                                                                                  # finalize the method
  dots   <- base::list(...)                                                                                              # simulation settings and scaling params
  labs   <- base::names(dots)                                                                                            # names of sim scaling params
  if (!quiet) {ptp::say("\nSIMULATE ", model, "-BASED DATA SCALED VIA ", base::toupper(method), " TRANSFORMATION")}      # user update
  ctt <- model  == "CTT"      ;  etx <- model  == "ETX"        ;  one <- model  == "1PL"                                 # abbrevs for convenience
  two <- model  == "2PL"      ;  lh  <- method == "loss-hoss"  ;  arc <- method == "arcsin"                              #   ...
  pw  <- method == "piecewise";  pp  <- method == "point-point";  pm  <- method == "point-mean"                          #   ...
  ps  <- method == "point-sd" ;  ms  <- method == "mean-sd"                                                              #   ...
  if (!(ctt | one | two | etx              )) {stop("Unrecognized psychometric model '", model , '".')}                  # validate [model]
  if (!(lh  | pw  | arc | pp | pm | ps | ms)) {stop("Unrecognized scaling method '"    , method, "'.")}                  # validate [method]
  dots <- base::list(...)                                                                                                # get a list of the [...] args
  labs <- base::names(dots)                                                                                              # get names of [...] args
  gen  <- ptp::fork(ctt | one, "1PL", "2PL")                                                                             # get the data generating IRT model
  sets <- base::list(model = model, gen = gen, np = np, ni = ni, mt = mt, st = st,                                       # store the simulation settings for a 1PL simulation
                     gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, D = D)                                               #   ...
  if (two | etx) {sets <- base::c(sets, base::list(ma  = ma, sa = sa, rab = rab))}                                       # and if appropriate append a-paramter settings and a-b correlation
  K   <-  sets$ni                                                                                                        # max total raw score for arcsine scaling method
  st  <-  sets$st                                                                                                        # standard deviation of theta (sim setting)
  mt  <-  sets$mt                                                                                                        # mean of theta (sim setting)
  px  <-  0.02                                                                                                           # setting to expand range of scale by 2% at each end
  PX  <- -0.01                                                                                                           # setting to cap scale range to truncate for ~1% of scores
  L   <-  100                                                                                                            # LOSS for scaling methods that do not auto-calculate LOSS
  H   <-  200                                                                                                            # HOSS...
  NL  <-  NULL                                                                                                           # abbrev for convenience
  s03 <-  base::c(125, 150, 175)                                                                                         # fixed CTT reporting scale anchoring points for piecewise scaling method
  st3 <-  base::c(-2 * st, st, 2 * st)                                                                                   # fixed IRT underlying...
  t03 <-  base::round(base::c(0.2 * K, 0.6 * K, 0.75 * K))                                                               # fixed CTT underlying...
  pst0 <- base::round(0.40 * K)                                                                                          # fixed CTT underlying scale anchoring point for point-sd method
  pmt0 <- base::round(0.25 * K)                                                                                          # fixed CTT underlying scale anchoring point for point-mean method
  ppt1 <- base::round(0.45 * K)                                                                                          # fixed CTT underlying scale first  anchoring point for point-point method
  ppt2 <- base::round(0.75 * K)                                                                                          # fixed CTT underlying scale second anchoring point for point-point method
  defs <- base::list(                                                                                                    # default values for scaling parameters by psychometric model and scaling method
    `CTT` = base::list(`arcsin`      = base::list(                                                                    K       = K , tau0 = 0       ,                 s0   = 100, s.sem = 2  ),
                       `mean-sd`     = base::list(                    n.sd.loss = 3.5, n.sd.hoss = 3.5,                                                              s.mn = 150, s.sd  = 15 ),
                       `point-sd`    = base::list(                    p.loss    = PX , p.hoss    = PX ,                             tau0 = pst0    ,                 s0   = 150, s.sd  = 15 ),
                       `loss-hoss`   = base::list(loss = L, hoss = H, p.loss    = PX , p.hoss    = PX , tau.min = 0 , tau.max = K                                                           ),
                       `piecewise`   = base::list(loss = L, hoss = H, p.loss    = PX , p.hoss    = PX , tau.min = 0 , tau.max = K , tau0 = t03     ,                 s0   = s03             ),
                       `point-mean`  = base::list(                    p.loss    = PX , p.hoss    = PX ,                             tau0 = pmt0    ,                 s0   = 125, s.mn  = 150),
                       `point-point` = base::list(                    p.loss    = PX , p.hoss    = PX , tau.min = 0 , tau.max = K , tau1 = ppt1    , tau2 = ppt2   , s1   = 145, s2    = 175)),
    `1PL` = base::list(`mean-sd`     = base::list(                    n.sd.loss = 3.5, n.sd.hoss = 3.5,                                                              s.mn = 150, s.sd  = 15 ),
                       `point-sd`    = base::list(                    p.loss    = px , p.hoss    = px ,                             tau0 = mt + st ,                 s0   = 150, s.sd  = 15 ),
                       `loss-hoss`   = base::list(loss = L, hoss = H, p.loss    = px , p.hoss    = px , tau.min = NL, tau.max = NL                                                          ),
                       `piecewise`   = base::list(loss = L, hoss = H, p.loss    = px , p.hoss    = px , tau.min = NL, tau.max = NL, tau0 = mt + st3,                 s0   = s03             ),
                       `point-mean`  = base::list(                    p.loss    = px , p.hoss    = px ,                             tau0 = mt - st ,                 s0   = 125, s.mn  = 150),
                       `point-point` = base::list(                    p.loss    = px , p.hoss    = px , tau.min = NL, tau.max = NL, tau1 = mt - st , tau2 = mt + st, s1   = 145, s2    = 175)),
    `2PL` = base::list(`mean-sd`     = base::list(                    n.sd.loss = 3.5, n.sd.hoss = 3.5,                                                              s.mn = 150, s.sd  = 15 ),
                       `point-sd`    = base::list(                    p.loss    = px , p.hoss    = px ,                             tau0 = mt + st ,                 s0   = 150, s.sd  = 15 ),
                       `loss-hoss`   = base::list(loss = L, hoss = H, p.loss    = px , p.hoss    = px , tau.min = NL, tau.max = NL                                                          ),
                       `piecewise`   = base::list(loss = L, hoss = H, p.loss    = px , p.hoss    = px , tau.min = NL, tau.max = NL, tau0 = mt + st3,                 s0   = s03             ),
                       `point-mean`  = base::list(                    p.loss    = px , p.hoss    = px ,                             tau0 = mt - st ,                 s0   = 125, s.mn  = 150),
                       `point-point` = base::list(                    p.loss    = px , p.hoss    = px , tau.min = NL, tau.max = NL, tau1 = mt - st , tau2 = mt + st, s1   = 145, s2    = 175)),
    `ETX` = base::list(`mean-sd`     = base::list(                    n.sd.loss = 3.5, n.sd.hoss = 3.5,                                                              s.mn = 150, s.sd  = 15 ),
                       `point-sd`    = base::list(                    p.loss    = px , p.hoss    = px ,                             tau0 = mt + st ,                 s0   = 150, s.sd  = 15 ),
                       `loss-hoss`   = base::list(loss = L, hoss = H, p.loss    = px , p.hoss    = px , tau.min = NL, tau.max = NL                                                          ),
                       `piecewise`   = base::list(loss = L, hoss = H, p.loss    = px , p.hoss    = px , tau.min = NL, tau.max = NL, tau0 = mt + st3,                 s0   = s03             ),
                       `point-mean`  = base::list(                    p.loss    = px , p.hoss    = px ,                             tau0 = mt - st ,                 s0   = 125, s.mn  = 150),
                       `point-point` = base::list(                    p.loss    = px , p.hoss    = px , tau.min = NL, tau.max = NL, tau1 = mt - st , tau2 = mt + st, s1   = 145, s2    = 175))
  )
  defs <- defs[[model]][[method]]                                                                                                                            # defaults for the specified psychometric model and scaling method

  # INTERNAL function to get scaling parameters from supplied and/or defaults
  def <- function(param, value = NULL) {
    y <- ptp::fork(!base::is.null(value), value, ptp::fork(param %in% base::names(defs), defs[[param]], NULL))                                               # IF the supplied value is not [NULL]: return it ELSE IF the parameter is appropriate to the model and method: return the default ELSE return [NULL]
    if (!base::is.null(y)) {y <- ptp::named_scalar_list(y, param)}                                                                                           # IF the result is not [NULL]: place it in a named scalar list
    y
  }

  # get scaling parameters
  tau  <- ptp::fork(model == "CTT", "x", ptp::fork(model == "ETX", "e", "t"))                                                                                # infer the underlying score scale
  pars <- base::c(                                                                                                                                           # get all scaling parameters (will be NULL for most)
    base::list(method = method), base::list(tau = tau), def("p.loss", dots$p.loss), def("p.hoss", dots$p.hoss),
    def("tau.min", dots$tau.min), def("tau.max", dots$tau.max), def("hoss", dots$hoss), def("loss", dots$loss),
    def("s.mn", dots$s.mn), def("s.sd", dots$s.sd), def("n.sd.loss", dots$n.sd.loss), def("n.sd.hoss", dots$n.sd.hoss),
    def("tau0", dots$tau0), def("tau1", dots$tau1), def("tau2", dots$tau2), def("s0", dots$s0), def("s1", dots$s1),
    def("s2", dots$s2), def("s.sem", dots$s.sem), def("K", dots$K)
  )

  # simulate known values, extract observed values, estimate
  if (ctt | one) {                                                                                                                                           # IF this is CTT or 1PL
    knowns    <- ptp::sim_1pl(np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, D = D)                                                 # : generate known values
    obs <- base::list(X = knowns$X, x = knowns$x)                                                                                                            # : get observed values
    knowns    <- base::list(t = knowns$t, b = knowns$b, t0 = knowns$t0, b0 = knowns$b0)                                                                      # : reduce known values to IRT params
    est <- ptp::est_1pl(obs$X)                                                                                                                               # : estimate a 1PL model and store
  } else if (two | etx) {                                                                                                                                    # ELSE if this is 2PL or E(theta-hat | x) for 2PL
    knowns    <- ptp::sim_2pl(np = np, ni = ni, mt = mt, st = st, gt = gt, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, rab = rab, D = D)                    # : generate known values
    obs <- base::list(X = knowns$X, x = knowns$x)                                                                                                            # : get observed values
    knowns    <- base::list(t = knowns$t, a = knowns$a, b = knowns$b, t0 = knowns$t0, a0 = knowns$a0, b0 = knowns$b0)                                        # : reduce known values to IRT params
    if (etx) {est <- ptp::est_etx(obs$X, D = D)} else {est <- ptp::est_2pl(obs$X, D = D)}                                                                    # : estimte the called-form IRT model
  }                                                                                                                                                          # END

  # extract observed or estimated values on the underlying score scale
  tau <- ptp::fork(ctt, obs$x, ptp::fork(etx, est$e, est$t))                                                                                                 # extract underlying score values

  # get full set of scaling parameters
  if      (pw ) {pars <- ptp::pw( tau, pars$tau, pars$tau0, pars$s0  , pars$loss     , pars$hoss  , pars$p.loss , pars$p.hoss , pars$tau.min, pars$tau.max)} # IF      piecewise  : calculate piecewise   scaling params
  else if (pp ) {pars <- ptp::pp( tau, pars$tau, pars$tau1, pars$tau2, pars$s1       , pars$s2    , pars$p.loss , pars$p.hoss , pars$tau.min, pars$tau.max)} # ELSE IF point-point: calculate point-point scaling params
  else if (lh ) {pars <- ptp::lh( tau, pars$tau, pars$loss, pars$hoss, pars$p.loss   , pars$p.hoss, pars$tau.min, pars$tau.max)}                             # ELSE IF loss-hoss  : calculate loss-hoss   scaling params
  else if (pm ) {pars <- ptp::pm( tau, pars$tau, pars$s.mn, pars$s0  , pars$tau0     , pars$p.loss, pars$p.hoss)}                                            # ELSE IF point-mean : calculate point-mean  scaling params
  else if (ps ) {pars <- ptp::ps( tau, pars$tau, pars$s.sd, pars$tau0, pars$s0       , pars$p.loss, pars$p.hoss)}                                            # ELSE IF point-sd   : calculate point-sd    scaling params
  else if (ms ) {pars <- ptp::ms( tau, pars$tau, pars$s.mn, pars$s.sd, pars$n.sd.loss, pars$n.sd.hoss)}                                                      # ELSE IF mean-sd    : calculate mean-sd     scaling params
  else if (arc) {pars <- ptp::arc(tau, pars$tau, pars$K   , pars$tau0, pars$s0       , pars$s.sem)}                                                          # ELSE IF arcsine    : calculate arcsine     scaling params
  else          {stop("Unrecognized scaling method '", method, "'")}                                                                                         # ELSE               : throw error
  est$u <- ptp::tau2u(tau, pars)                                                                                                                             # calculate and store unprocessed scaled scores
  est$s <- ptp::u2s(est$u, pars)                                                                                                                             # calculate and store reportable scaled scores
  if      (ctt) {look <- ptp::lookup_ctt(obs$x,        ni, pars, quiet = quiet)}                                                                             # IF      model is CTT             : build CTT lookup table
  else if (one) {look <- ptp::lookup_1pl(obs$x, est$t, ni, pars, quiet = quiet)}                                                                             # ELSE IF model is 1PL             : build 1PL lookuptable
  else if (etx) {look <- ptp::lookup_etx(obs$x, est$e, ni, pars, quiet = quiet)}                                                                             # ELSE IF model is E(theta-hat | x): build ETX lookup table
  else          {look <- NULL}                                                                                                                               # ELSE    (model is 2PL)           : no lookup table needed
  map <- ptp::score_map(obs$x, est$s)                                                                                                                        # build data frame mapping observed scores to reportable scaled scores
  scale <- base::list(knowns = knowns, observeds = obs, estimates = est, lookup = look, map = map, settings = sets, params = pars)
  if (plot) {
    ni   <- scale$settings$ni
    sim  <- ptp::fork(model == "CTT", "1PL", ptp::fork(model == "ETX", "2PL", model))
    test <- ptp::p0("MC Test with ", ni, " items (simulated via ", sim, ")")
    abb  <- ptp::p0("MC test with ", ni, " items (sim via "      , sim, ")")
    ptp::plot_scale(test, abb, y, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)
  }
  scale
}

#' @describeIn sim_scaling Simulates a scale differing minimally from that in the argument `original` via the following steps:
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
#' @export
sim_twin_scale <- function(original, d.mb = 0.05, d.sb = 0.05, quiet = F) {
  if (!quiet) {ptp::say("\nSIMULATE A MINIMALLY DIFFERENT VERSION OF A SCALE")}                                                                                            # user update
  x <- original                                                                                                                                                            # for convenience
  ptp::release(original)                                                                                                                                                   # housekeeping
  sets <- x$settings                                                                                                                                                       # extract simulation settings
  pars <- x$params                                                                                                                                                         # extract scaling parameters
  D    <- sets$D                                                                                                                                                           # get the IRT scaling constant
  y    <- x                                                                                                                                                                # replicate the original to become the twin result
  ctt <-  sets$model   == "CTT"          ;  etx <-  sets$model   == "ETX"                                                                                                  # abbreviations for convenience
  one <-  sets$model   == "1PL"          ;  two <-  sets$model   == "2PL"                                                                                                  #   ...
  lh  <-  pars$method  == "loss-hoss"    ;  pw  <-  pars$method  == "piecewise"                                                                                            #   ...
  pp  <-  pars$method  == "point-point"  ;  pm  <-  pars$method  == "point-mean"                                                                                           #   ...
  ps  <-  pars$method  == "point-sd"     ;  ms  <-  pars$method  == "mean-sd"                                                                                              #   ...
  arc <-  pars$method  == "arcsin"                                                                                                                                         #   ...
  y$settings$mb <- y$settings$mb + d.mb                                                                                                                                    # store modified mean of simulation distribution
  y$settings$sb <- y$settings$sb + d.sb                                                                                                                                    # store modified SD of simulation distribution
  y$knowns$b    <- y$knowns$b + stats::rnorm(y$settings$ni, d.mb, d.sb)                                                                                                    # add random noise to known b-parameters of the magnitude specified
  X             <- ptp::sim_X(y$knowns$t, y$knowns$b, a = y$knowns$a, D = D, quiet = quiet)                                                                                # resimulate the item score matrix
  y$observeds$X <- X                                                                                                                                                       # place it into the container for the twin scale
  y$observeds$x <- ptp::rsums0(X)                                                                                                                                          # calculate and store the total raw score vector
  y$estimates <- ptp::fork(ctt | one, ptp::est_1pl(X, D = D, quiet = quiet), ptp::fork(etx, ptp::est_etx(X, D = D, quiet = quiet), ptp::est_2pl(X, D = D, quiet = quiet))) # re-estimate the model with the new item score matrix
  tau <- ptp::fork(ctt, y$observeds$x, ptp::fork(etx, y$estimates$e, y$estimates$t))                                                                                       # store the underlying scores vector
  ptp::release(X)                                                                                                                                                          # housekeeping
  if      (pw ) {pars <- ptp::pw( tau, pars$tau, pars$tau0, pars$s0  , pars$loss     , pars$hoss     , pars$p.loss , pars$p.hoss , pars$tau.min, pars$tau.max)}            # recalculate and store the scaling parameters
  else if (pp ) {pars <- ptp::pp( tau, pars$tau, pars$tau1, pars$tau2, pars$s1       , pars$s2       , pars$p.loss , pars$p.hoss , pars$tau.min, pars$tau.max)}            #   ...
  else if (lh ) {pars <- ptp::lh( tau, pars$tau, pars$loss, pars$hoss, pars$p.loss   , pars$p.hoss   , pars$tau.min, pars$tau.max)}                                        #   ...
  else if (pm ) {pars <- ptp::pm( tau, pars$tau, pars$s.mn, pars$s0  , pars$tau0     , pars$p.loss   , pars$p.hoss)}                                                       #   ...
  else if (ps ) {pars <- ptp::ps( tau, pars$tau, pars$s.sd, pars$tau0, pars$s0       , pars$p.loss   , pars$p.hoss)}                                                       #   ...
  else if (ms ) {pars <- ptp::ms( tau, pars$tau, pars$s.mn, pars$s.sd, pars$n.sd.loss, pars$n.sd.hoss)}                                                                    #   ...
  else if (arc) {pars <- ptp::arc(tau, pars$tau, pars$K   , pars$tau0, pars$s0       , pars$s.sem    )}                                                                    #   ...
  y$params <- pars                                                                                                                                                         # and store them in the container for the twin scale
  y$estimates$u <- ptp::tau2u(tau, pars)                                                                                                                                   # recalculate and store unprocessed scaled scores
  y$estimates$s <- ptp::u2s(y$estimates$u, pars)                                                                                                                           # recalculate and store reportable scaled scores
  if      (ctt) {y$lookup <- ptp::lookup_ctt(y$observeds$x,                sets$ni, pars, quiet = quiet)}                                                                  # create a score lookup table appropriate to the model
  else if (one) {y$lookup <- ptp::lookup_1pl(y$observeds$x, y$estimates$t, sets$ni, pars, quiet = quiet)}                                                                  #   ...
  else if (etx) {y$lookup <- ptp::lookup_etx(y$observeds$x, y$estimates$e, sets$ni, pars, quiet = quiet)}                                                                  #   ...
  else          {y$lookup <- NULL}                                                                                                                                         #   ...
  y$map <- ptp::score_map(y$observeds$x, y$estimates$s)                                                                                                                    # create and store the score mapping table
  base::list(knowns = y$knowns, observeds = y$observeds, estimates = y$estimates, lookup = ptp::fork(two, NULL, y$lookup), map = y$map, settings = y$settings, params = y$params)

}

#' @describeIn sim_scaling Simulates an original scale and a twin scale differing only in item difficulty by:
#' \enumerate{
#'   \item Simulating an original score scale by calling `sim_scale`,
#'   \item Simulating a twin scale by calling `sim_twin_scale` with the result of step 1, and
#'   \item Storing them in a list with elements `$original`, `$twin`, and `$delta = list(d.mb, d.sb)`.
#' }
#' @export
sim_twin_scales <- function(model, method, mt = 0, st = 0, gt = 0, rab = 0.7, mb = 0, sb = 0, gb = 0, ma = 0, sa = 0.2, d.mb = 0.05, d.sb = 0.05, D = 1.702, quiet = F, plot = T, dir = getwd(), sub.dir = "Scaling", border = "black", cex = 1, w = 6.5, h = 6.5, dev = "png", dpi = 300, ...) {
  D        <- ptp:::D_value(D)                                                                                           # validate arg
  model    <- ptp:::update_model(model)                                                                                  # finalize the psychometric model
  method   <- ptp:::update_method(method)                                                                                # finalize the scaling method
  original <- ptp::sim_scale(model, method, D = D, quiet = quiet, plot = F, mt = mt, st = st,                            # simulate a score scale
                             gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, ...)                       #   ...
  twin     <- ptp::sim_twin_scale(original, d.mb, d.sb, quiet = quiet)                                                   # simulate a twin scale
  delta    <- base::list(d.mb = d.mb, d.sb = d.sb)                                                                       # store delta args for documentation
  scales   <- base::list(original = original, twin = twin, delta = delta)                                                # store the original scale, the twin scale, and the delta specs
  if (plot) {                                                                                                            # IF plots are requested
    ni   <- scales$original$settings$ni                                                                                  # : get the number of items
    sim  <- ptp::fork(model == "CTT", "1PL", ptp::fork(model == "ETX", "2PL", model))                                    # : the simulation generating model
    test <- ptp::p0("MC Test with ", ni, " items (simulated via ", sim, ")")                                             # : build the test name
    abb  <- ptp::p0("MC test with ", ni, " items (sim via "      , sim, ")")                                             # : built the plot file name prefix
    ptp::plot_twin_scales(test, abb, scales, quiet = quiet, dir = dir, sub.dir = sub.dir,                                # : create the plots
                          border = border, cex = cex, h = h, w = w, dev = dev, dpi = dpi)                                # :   ...
  }                                                                                                                      # END IF
  scales
}

#' @describeIn sim_scaling Simulates multiple scales (all valid combinations of `models` and `methods`).
#' @export
sim_scales <- function(models = sim_models(), methods = scaling_methods(), np = 50000, ni = 100, mt = 0, st = 1, gt = 0, rab = 0.7, mb = 0, sb = 0.7, gb = 0, ma = 0, sa = 0.2, D = 1.702, d.mb = 0.05, d.sb = 0.05, quiet = F, dir = getwd(), sub.dir = "Scaling", border = "black", cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, ...) {
  D       <- ptp:::D_value(D)                                                                                            # validate arg
  dots    <- base::list(...)                                                                                             # get [...] arguments
  both    <- base::all(base::c("p.loss", "p.hoss") %in% base::names(dots))                                               # whether there is both a [...] arg named [p.loss] and one named [p.hoss]
  ideal   <- ptp::fork(!both, F, ptp::fork(dots$p.loss != 0 , F, dots$p.hoss == 0))                                      # whether this is for an idealized scale
  sep     <- base::.Platform$file.sep                                                                                    # for convenience
  rootDir <- ptp::p0(base::c(dir, sub.dir), collapse = sep)                                                              # path to a [results] folder in the specified directory
  dataDir <- ptp::p0(base::c(rootDir, "data"), collapse = sep)                                                           # path to a [data] folder inside the [results] folder
  plotDir <- ptp::p0(base::c(rootDir, "plots"), collapse = sep)                                                          # path to a [plots] folder inside the [results] folder
  if (!base::dir.exists(rootDir)) {base::dir.create(rootDir)}                                                            # if the specified folders don't exist, create them
  if (!base::dir.exists(dataDir)) {base::dir.create(dataDir)}                                                            #   ...
  if (!base::dir.exists(plotDir)) {base::dir.create(plotDir)}                                                            #   ...
  for (mod in models) {                                                                                                  # FOR each model
    mets <- ptp::fork(mod == "CTT", methods, methods[methods != "arcsin"])                                               # : remove the arcsin method if model is not CTT
    for (met in mets) {                                                                                                  # : FOR each method
      if (!quiet) {ptp::say("PSYCHOMETRIC MODEL = ", mod, ", SCALING METHOD = ", met, "\n")}                             # : : update user
      MET  <- base::sub("-", ".", met, fixed = T)                                                                        # : : replace underscore with period for labeling
      lab  <- ptp::p0(base::c("scale", mod, MET, ptp::fork(ideal, "ideal", NULL), "twins"), collapse = "_")              # : : create a label for an object name
      obj  <- ptp::sim_twin_scales(mod, met, np = np, ni = ni, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb,   # : : create an object to take that name (simulated twin scales)
                                   gb = gb, ma = ma, sa = sa, D = D, d.mb = d.mb, d.sb = d.sb, quiet = quiet, plot = F)  # : :   ...
      file <- ptp::p0(dataDir, sep, lab, ".Robj")                                                                        # : : create the file name for the data object
      base::assign(lab, obj)                                                                                             # : : create an object with the specified object name
      base::save(list = lab, file = file)                                                                                # : : save it in the [results/data] directory
      base::rm(list = lab)                                                                                               # : : remove the extra object
      base::gc()                                                                                                         # : : and do garbage collection
      scaleDir <- ptp::p0(mod, "_", MET)                                                                                 # : : create the full path to that sub-directory
      sim  <- ptp::fork(mod == "CTT", "1PL", ptp::fork(mod == "ETX", "2PL", mod))                                        # : : the model used for simulation
      ni   <- obj$original$settings$ni                                                                                   # : : get the number of items
      test <- ptp::p0("MC Test with ", ni, " items (simulated via ", sim, ")")                                           # : : build test name
      abb  <- ptp::p0("MC test with ", ni, " items (sim via "      , sim, ")")                                           # : : build plot file name prefix
      ptp::plot_twin_scales(test, abb, obj, dir = plotDir, sub.dir = scaleDir, border = border, cex = cex,               # : : create the plots
                            h = h, w = w, dev = dev, dpi = dpi)                                                          # : :   ...
      base::rm(obj)                                                                                                      # : : remove the object
      base::gc()                                                                                                         # : : and do garbage collection
    }}                                                                                                                     # END FOR : END FOR
}

#' @describeIn sim_scaling Simulates scales using default simulation settings and default scaling parameters for all combinations of psychometric model from `c('CTT', '1PL', '2PL', 'ETX')` and scaling method from `c('loss-hoss', 'piecewise', 'point-point', 'point-mean', 'point-sd', 'mean-sd', 'arcsin')` where the `'arcsin'` scaling method is only valid for the psychometric model `'CTT'`.
#' @export
sim_all_scales <- function(mt = 0, st = 1, gt = 0, rab = 0.7, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, D = 1.702, d.mb = 0.05, d.sb = 0.05, dir = getwd(), sub.dir = "Scaling", border = NA, cex = 1, h = 6.5, w = 6.5, dev = "png", dpi = 300, quiet = F, ...) {
  ptp::sim_scales(models = ptp::sim_models(), methods = ptp::scaling_methods(), mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb, gb = gb, ma = ma, sa = sa, D = D, d.mb = d.mb, d.sb = d.sb, quiet = quiet, dir = dir, sub.dir = sub.dir, border = border, cex = cex, dev = dev, dpi = dpi, ...)
}

#' @describeIn sim_scaling Simulate scales for all combinations of psychometric model and scaling method and create and save raw to scaled score mapping plots for each.
#' @export
sim_all_maps <- function(mt = 0, st = 1, gt = 0, rab = 0.7, mb = 0, sb = 1, gb = 0, ma = 0, sa = 0.2, D = 1.702, dir = getwd(), sub.dir = "Scaling", border = NA, cex = 1, h = 6.5, w = 12.33, dev = "png", dpi = 300, quiet = F, ...) {
  D     <- ptp::D_value(D)                                                                                               # validate arg
  sep   <- base::.Platform$file.sep                                                                                      # for convenience
  mets0 <- base::c("loss-hoss", "piecewise", "point-point", "point-mean", "point-sd", "mean-sd")                         # all scaling methods except for arcsin
  mods  <- base::c("CTT", "1PL", "2PL", "ETX")                                                                           # all data models
  root  <- ptp::p0(base::c(dir, sub.dir), collapse = sep)                                                                # path to a [results] folder in the specified directory
  data  <- ptp::p0(base::c(root, "data"), collapse = sep)                                                                # path to a [data] folder inside the [results] folder
  plot  <- ptp::p0(base::c(root, "plots"), collapse = sep)                                                               # path to a [plots] folder inside the [results] folder
  if (!base::dir.exists(root)) {base::dir.create(root)}                                                                  # if the specified folders don't exist, create them
  if (!base::dir.exists(data)) {base::dir.create(data)}                                                                  #   ...
  if (!base::dir.exists(plot)) {base::dir.create(plot)}                                                                  #   ...
  for (mod in mods) {                                                                                                    # FOR each model
    methods <- base::c(mets0, ptp::fork(mod == "CTT", "arcsin", NULL))                                                   # : method are existing methods (if not CTT model) vs. existing methods plus arcsin for CTT model
    for (met in methods) {                                                                                               # : FOR each method
      if (!quiet) {ptp::say("\nPSYCHOMETRIC MODEL = ", mod, ", SCALING METHOD = ", met, "\n")}                           # : : update user
      scale <- ptp::sim_scale(mod, met, mt = mt, st = st, gt = gt, rab = rab, mb = mb, sb = sb,                          # : : create an object to take that name (simulated twin scales)
                              gb = gb, ma = ma, sa = sa, D = D, quiet = quiet, plot = F, ...)                            # : :   ...
      ni    <- scale$settings$ni                                                                                         # : : number of test items
      test  <- ptp::p0("MC Test with ", ni, " Items")                                                                    # : : plot title
      abb   <- ptp::p0("MC test with ", ni, " items, model=", mod, ", method=", met)                                     # : : plot file name prefix
      sub   <- ptp::p0("model = ", mod, " and method = ", met)                                                           # : : create a partial path to a subdirectory for the combination of model and method
      save  <- ptp::p0(base::c(plot, sub), collapse = sep)                                                               # : : create the full path to that subdirectory
      if (!base::dir.exists(save)) {base::dir.create(save)}                                                              # : : IF it doesn't already exist: create it
      p <- ptp::plot_map(test, scale, quiet = quiet, border = border, cex = cex)                                         # : : build plot
      p <- base::list(`Score map` = p)                                                                                   # : : place it in a named scalar list for processing
      ptp::process_plots(p, quiet = quiet, abb = abb, dir = save, sub.dir = sub, h = h, w = w, dev = dev, dpi = dpi)     # : : process it
      ptp::release(p)                                                                                                    # : : and do garbage collection
    }                                                                                                                    # : END FOR
  }                                                                                                                      # END FOR
}
