# install.packages(c(
#   "patchwork",
#   "scales",
#   "ggdist",
#   "ggrepel"
# ))
library(ggplot2)

source("R scripts/global_variables.R")
source("R scripts/plots_tools.R")

# Analisys of results -----------------------------------------------------

results_list <- readRDS("results/my_results_list.rds")

results <- bind_rows(results_list)

results_long <- results %>%
  filter(status == "success") %>%
  pivot_longer(
    cols = all_of(metric_names),
    names_to = "metric",
    values_to = "value"
  )


mc_summary <- results_long %>%
  group_by(scenario_id, metric) %>%
  summarise(
    n_success = n(),

    mean = mean(value),
    sd = sd(value),

    mcse = sd / sqrt(n_success),

    .groups = "drop"
  )

mc_summary <- mc_summary %>%
  mutate(
    mc_lower = mean - qt(0.975, df = n_success - 1) * mcse,
    mc_upper = mean + qt(0.975, df = n_success - 1) * mcse
  )


failure_summary <- results %>%
  group_by(scenario_id) %>%
  summarise(
    n_attempted = n(),
    n_success = sum(status == "success"),
    n_failed = sum(status == "error"),
    failure_rate = n_failed / n_attempted,
    .groups = "drop"
  )


paired_results <- results %>%
  left_join(
    scenarios,
    by = "scenario_id"
  ) %>%
  filter(status == "success") %>%
  select(
    simulation,
    n_interactions,
    rho,
    xgb_max_depth,
    mars_degree,
    fidelity_rmse
  ) %>%
  pivot_wider(
    names_from = mars_degree,
    values_from = fidelity_rmse,
    names_prefix = "degree_"
  ) %>%
  filter(
    !is.na(degree_1),
    !is.na(degree_2)
  ) %>%
  mutate(
    difference = degree_2 - degree_1
  )

paired_summary <- paired_results %>%
  group_by(
    n_interactions,
    rho,
    xgb_max_depth
  ) %>%
  summarise(
    n_pairs = n(),

    mean_difference = mean(difference),

    sd_difference = sd(difference),

    mcse_difference = sd_difference / sqrt(n_pairs),

    .groups = "drop"
  )


# Charts ------------------------------------------------------------------

plot_data <- mc_summary %>%
  filter(
    metric %in%
      c(
        "fidelity_rmse",
        "complexity_n_basis_functions"
      )
  ) %>%
  select(scenario_id, metric, mean, mcse, n_success) %>%
  pivot_wider(
    names_from = metric,
    values_from = c(mean, mcse, n_success)
  ) %>%
  left_join(
    scenarios %>%
      distinct(
        scenario_id,
        xgb_max_depth,
        n_interactions,
        rho,
        mars_degree
      ),
    by = "scenario_id"
  ) %>%
  mutate(
    mars_method = factor(
      mars_degree,
      levels = c(1, 2),
      labels = c("MARS-A", "MARS-I")
    ),
    fidelity_lower = mean_fidelity_rmse -
      qt(0.975, df = n_success_fidelity_rmse - 1) *
        mcse_fidelity_rmse,
    fidelity_upper = mean_fidelity_rmse +
      qt(0.975, df = n_success_fidelity_rmse - 1) *
        mcse_fidelity_rmse
  )


p_depth_1 <- plot_tradeoff(plot_data, 1)
p_depth_2 <- plot_tradeoff(plot_data, 2)
p_depth_4 <- plot_tradeoff(plot_data, 4)

p_depth_1
p_depth_2
p_depth_4

# По одному графику
ggsave(
  "results/figures/2026.12.14/plot_fidelity_complexity_tradeoff_depth_1.png",
  plot = p_depth_1,
  width = 12,
  height = 8,
  dpi = 300
)
ggsave(
  "results/figures/2026.12.14/plot_fidelity_complexity_tradeoff_depth_2.png",
  plot = p_depth_2,
  width = 12,
  height = 8,
  dpi = 300
)
ggsave(
  "results/figures/2026.12.14/plot_depth_fidelity_complexity_tradeoff_4.png",
  plot = p_depth_4,
  width = 12,
  height = 8,
  dpi = 300
)
