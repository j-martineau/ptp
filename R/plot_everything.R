#' @encoding UTF-8
#' @title Run Every Plot-Producing Function in This Package with Simulated Data
#' @inheritParams plotting_args
#' @export
plot_everything <- function(dir = getwd()) {
  ptp::sim_ctt_mc_equipercentile_equate(dir = dir)
  ptp::sim_ctt_lin_equate_and_scale_all(dir = dir)
  ptp::sim_lin_reg_vs_equate_all(dir = dir)
  ptp::sim_xpl_param_effects(dir = dir)
  ptp::sim_ctt_mc_problems(dir = dir)
  ptp::plot_sim_gpcm_all(dir = dir)
  ptp::plot_sim_pcm_all(dir = dir)
  ptp::plot_sim_xpl_all(dir = dir)
  ptp::sim_ctt_vs_2pl(dir = dir)
  ptp::sim_all_scales(dir = dir)
}
