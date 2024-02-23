#' @encoding UTF-8
#' @title Build Every Plot Produced by This Package
#' @export
plot_everything <- function() {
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
