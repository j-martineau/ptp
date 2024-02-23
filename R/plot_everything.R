#' @encoding UTF-8
#' @title Run Every Plot-Producing Function in This Package
#' @inheritParams plotting_args
#' @export
plot_everything <- function(dir = getwd()) {
  ptp::plot_regression_vs_equating_b()
  ptp::sim_ctt_mc_eqp_equate()
  ptp::sim_xpl_param_effects()
  ptp::sim_ctt_mc_problems()
  ptp::plot_sim_gpcm_all()
  ptp::plot_sim_pcm_all()
  ptp::plot_sim_xpl_all()
  ptp::sim_ctt_vs_2pl()
  ptp::sim_all_scales()
}
