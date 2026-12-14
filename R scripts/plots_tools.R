# Plots tools -------------------------------------------------------------

plot_tradeoff <- function(data, depth) {
  ggplot(
    data %>%
      filter(
        xgb_max_depth == depth,
        n_interactions %in% c(1, 2)
      ),
    aes(
      x = mean_complexity_n_basis_functions,
      y = mean_fidelity_rmse,
      color = mars_method
    )
  ) +
    
    geom_errorbar(
      aes(
        ymin = fidelity_lower,
        ymax = fidelity_upper
      ),
      width = 0.08,
      linewidth = 1.1
    ) +
    
    geom_point(size = 2) +
    
    facet_grid(
      n_interactions ~ rho,
      labeller = label_both
    ) +
    
    labs(
      title = paste("Fidelity–Complexity Trade-off: max_depth =", depth),
      x = "Mean number of basis functions",
      y = "Mean fidelity RMSE",
      color = "Surrogate"
    ) +
    
    theme_bw() +
    
    theme(
      legend.position = "bottom",
      strip.background = element_rect(fill = "grey90"),
      plot.title = element_text(hjust = 0.5)
    )
}
