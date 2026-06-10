library(tidyverse)
library(ggplot2)
library(patchwork)
library(scales)

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

pest_data <- tribble(
  ~pest_id, ~pest_name, ~common_name, ~crop, ~damage_coeff,
  ~efficacy_chemical, ~efficacy_biological, ~efficacy_preventive,
  ~cost_chemical, ~cost_biological, ~cost_preventive,
  ~crop_value_base,
  
  "P001", "Botrytis cinerea", "Grey mould", "Tomato", 0.38,
  0.88, 0.72, 0.50,
  175, 285, 115,
  8500,
  
  "P002", "Trialeurodes vaporariorum", "Whitefly", "Cucumber", 0.28,
  0.85, 0.78, 0.45,
  160, 310, 100,
  6200,
  
  "P003", "Tetranychus urticae", "Spider mite", "Pepper", 0.32,
  0.82, 0.68, 0.40,
  145, 260, 95,
  7100
)



write_csv(pest_data, "data/raw/pest_parameters.csv")

View(pest_data)



thresholds <- pest_data %>%
  mutate(
    ET_chemical =
      cost_chemical /
      (crop_value_base *
         damage_coeff *
         efficacy_chemical),
    
    ET_biological =
      cost_biological /
      (crop_value_base *
         damage_coeff *
         efficacy_biological),
    
    ET_preventive =
      cost_preventive /
      (crop_value_base *
         damage_coeff *
         efficacy_preventive)
  )

View(thresholds)



thresholds <- thresholds %>%
  mutate(
    ET_chemical_pct = ET_chemical * 100,
    ET_biological_pct = ET_biological * 100,
    ET_preventive_pct = ET_preventive * 100
  )

View(thresholds)


write_csv(thresholds, "data/processed/threshold_results.csv")

threshold_long <- thresholds %>%
  select(
    common_name,
    crop,
    ET_chemical_pct,
    ET_biological_pct,
    ET_preventive_pct
  ) %>%
  pivot_longer(
    cols = starts_with("ET_"),
    names_to = "strategy",
    values_to = "threshold"
  ) %>%
  mutate(
    strategy = case_when(
      strategy == "ET_chemical_pct" ~ "Chemical",
      strategy == "ET_biological_pct" ~ "Biological",
      strategy == "ET_preventive_pct" ~ "Preventive"
    ),
    pest_crop = paste(common_name, crop, sep = " - ")
  )

View(threshold_long)




fig1 <- ggplot(
  threshold_long,
  aes(
    x = pest_crop,
    y = threshold,
    fill = strategy
  )
) +
  geom_col(position = "dodge") +
  labs(
    title = "Economic Threshold Comparison",
    x = "Pest-Crop Combination",
    y = "Economic Threshold (%)",
    fill = "Strategy"
  ) +
  theme_minimal()

fig1



ggsave(
  "outputs/figures/fig1_threshold_comparison.png",
  fig1,
  width = 9,
  height = 5
)






sensitivity_crop_value <- pest_data %>%
  crossing(price_change = seq(0.7, 1.3, by = 0.1)) %>%
  mutate(
    crop_value_scenario = crop_value_base * price_change,
    
    ET_chemical_pct =
      cost_chemical /
      (crop_value_scenario * damage_coeff * efficacy_chemical) * 100,
    
    ET_biological_pct =
      cost_biological /
      (crop_value_scenario * damage_coeff * efficacy_biological) * 100,
    
    ET_preventive_pct =
      cost_preventive /
      (crop_value_scenario * damage_coeff * efficacy_preventive) * 100
  )

View(sensitivity_crop_value)





sensitivity_long <- sensitivity_crop_value %>%
  select(
    common_name,
    crop,
    price_change,
    ET_chemical_pct,
    ET_biological_pct,
    ET_preventive_pct
  ) %>%
  pivot_longer(
    cols = starts_with("ET_"),
    names_to = "strategy",
    values_to = "threshold"
  ) %>%
  mutate(
    strategy = case_when(
      strategy == "ET_chemical_pct" ~ "Chemical",
      strategy == "ET_biological_pct" ~ "Biological",
      strategy == "ET_preventive_pct" ~ "Preventive"
    ),
    pest_crop = paste(common_name, crop, sep = " - ")
  )

View(sensitivity_long)




fig2 <- ggplot(
  sensitivity_long,
  aes(
    x = price_change,
    y = threshold,
    color = strategy
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~ pest_crop) +
  labs(
    title = "Sensitivity of Economic Threshold to Crop Value",
    x = "Crop value scenario",
    y = "Economic Threshold (%)",
    color = "Strategy"
  ) +
  theme_minimal()

fig2



ggsave(
  "outputs/figures/fig2_sensitivity_crop_value.png",
  fig2,
  width = 10,
  height = 6
)



write_csv(
  sensitivity_long,
  "outputs/tables/sensitivity_crop_value.csv"
)






sensitivity_cost <- pest_data %>%
  crossing(cost_change = seq(0.7, 1.3, by = 0.1)) %>%
  mutate(
    cost_chemical_scenario = cost_chemical * cost_change,
    cost_biological_scenario = cost_biological * cost_change,
    cost_preventive_scenario = cost_preventive * cost_change,
    
    ET_chemical_pct =
      cost_chemical_scenario /
      (crop_value_base * damage_coeff * efficacy_chemical) * 100,
    
    ET_biological_pct =
      cost_biological_scenario /
      (crop_value_base * damage_coeff * efficacy_biological) * 100,
    
    ET_preventive_pct =
      cost_preventive_scenario /
      (crop_value_base * damage_coeff * efficacy_preventive) * 100
  )

View(sensitivity_cost)




sensitivity_cost_long <- sensitivity_cost %>%
  select(
    common_name,
    crop,
    cost_change,
    ET_chemical_pct,
    ET_biological_pct,
    ET_preventive_pct
  ) %>%
  pivot_longer(
    cols = starts_with("ET_"),
    names_to = "strategy",
    values_to = "threshold"
  ) %>%
  mutate(
    strategy = case_when(
      strategy == "ET_chemical_pct" ~ "Chemical",
      strategy == "ET_biological_pct" ~ "Biological",
      strategy == "ET_preventive_pct" ~ "Preventive"
    ),
    pest_crop = paste(common_name, crop, sep = " - ")
  )

View(sensitivity_cost_long)





fig3 <- ggplot(
  sensitivity_cost_long,
  aes(
    x = cost_change,
    y = threshold,
    color = strategy
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~ pest_crop) +
  labs(
    title = "Sensitivity of Economic Threshold to Intervention Cost",
    x = "Intervention cost scenario",
    y = "Economic Threshold (%)",
    color = "Strategy"
  ) +
  theme_minimal()

fig3



ggsave(
  "outputs/figures/fig3_sensitivity_intervention_cost.png",
  fig3,
  width = 10,
  height = 6
)


write_csv(
  sensitivity_cost_long,
  "outputs/tables/sensitivity_intervention_cost.csv"
)





crop_value_effect <- sensitivity_long %>%
  group_by(pest_crop, strategy) %>%
  summarise(
    min_threshold = min(threshold),
    max_threshold = max(threshold),
    threshold_range = max_threshold - min_threshold,
    .groups = "drop"
  ) %>%
  mutate(
    sensitivity_factor = "Crop value"
  )

View(crop_value_effect)





cost_effect <- sensitivity_cost_long %>%
  group_by(pest_crop, strategy) %>%
  summarise(
    min_threshold = min(threshold),
    max_threshold = max(threshold),
    threshold_range = max_threshold - min_threshold,
    .groups = "drop"
  ) %>%
  mutate(
    sensitivity_factor = "Intervention cost"
  )

View(cost_effect)





sensitivity_summary <- bind_rows(
  crop_value_effect,
  cost_effect
)

View(sensitivity_summary)



write_csv(
  sensitivity_summary,
  "outputs/tables/sensitivity_summary.csv"
)




fig4 <- ggplot(
  sensitivity_summary,
  aes(
    x = strategy,
    y = threshold_range,
    fill = sensitivity_factor
  )
) +
  geom_col(position = "dodge") +
  facet_wrap(~ pest_crop) +
  labs(
    title = "Comparison of Sensitivity Drivers",
    x = "Strategy",
    y = "Threshold range (%)",
    fill = "Sensitivity factor"
  ) +
  theme_minimal()

fig4


ggsave(
  "outputs/figures/fig4_sensitivity_driver_comparison.png",
  fig4,
  width = 10,
  height = 6
)




farmer_scenarios <- threshold_long %>%
  crossing(
    farmer_type = c(
      "Conservative",
      "Standard",
      "Risk-taking"
    )
  ) %>%
  mutate(
    decision_threshold =
      case_when(
        farmer_type == "Conservative" ~ threshold * 0.8,
        farmer_type == "Standard" ~ threshold,
        farmer_type == "Risk-taking" ~ threshold * 1.2
      )
  )

View(farmer_scenarios)



write_csv(
  farmer_scenarios,
  "outputs/tables/farmer_decision_scenarios.csv"
)



fig5 <- ggplot(
  farmer_scenarios,
  aes(
    x = farmer_type,
    y = decision_threshold,
    fill = farmer_type
  )
) +
  geom_col() +
  facet_grid(
    pest_crop ~ strategy
  ) +
  labs(
    title = "Farmer Decision Scenarios",
    x = "Farmer type",
    y = "Decision Threshold (%)"
  ) +
  theme_minimal()

fig5


ggsave(
  "outputs/figures/fig5_farmer_decision_scenarios.png",
  fig5,
  width = 12,
  height = 8
)



strategy_ranking <- threshold_long %>%
  group_by(pest_crop) %>%
  arrange(threshold, .by_group = TRUE) %>%
  mutate(
    rank = row_number()
  ) %>%
  ungroup()

View(strategy_ranking)


best_strategy <- strategy_ranking %>%
  filter(rank == 1)

View(best_strategy)




write_csv(
  strategy_ranking,
  "outputs/tables/strategy_ranking.csv"
)

write_csv(
  best_strategy,
  "outputs/tables/best_strategy.csv"
)



fig6 <- ggplot(
  strategy_ranking,
  aes(
    x = reorder(strategy, threshold),
    y = threshold,
    fill = factor(rank)
  )
) +
  geom_col() +
  facet_wrap(~ pest_crop) +
  labs(
    title = "Strategy Ranking by Economic Threshold",
    subtitle = "Lower threshold means the strategy becomes economically justified earlier",
    x = "Strategy",
    y = "Economic Threshold (%)",
    fill = "Rank"
  ) +
  theme_minimal()

fig6




ggsave(
  "outputs/figures/fig6_strategy_ranking.png",
  fig6,
  width = 10,
  height = 6
)




strategy_summary_text <- best_strategy %>%
  select(pest_crop, best_strategy = strategy, threshold) %>%
  mutate(
    threshold = round(threshold, 2)
  )

View(strategy_summary_text)




set.seed(123)

monte_carlo <- pest_data %>%
  crossing(simulation = 1:1000) %>%
  mutate(
    crop_value_sim = rnorm(
      n(),
      mean = crop_value_base,
      sd = crop_value_base * 0.15
    ),
    
    damage_coeff_sim = rnorm(
      n(),
      mean = damage_coeff,
      sd = damage_coeff * 0.10
    ),
    
    efficacy_chemical_sim = rnorm(
      n(),
      mean = efficacy_chemical,
      sd = efficacy_chemical * 0.05
    ),
    
    efficacy_biological_sim = rnorm(
      n(),
      mean = efficacy_biological,
      sd = efficacy_biological * 0.08
    ),
    
    efficacy_preventive_sim = rnorm(
      n(),
      mean = efficacy_preventive,
      sd = efficacy_preventive * 0.08
    ),
    
    cost_chemical_sim = rnorm(
      n(),
      mean = cost_chemical,
      sd = cost_chemical * 0.15
    ),
    
    cost_biological_sim = rnorm(
      n(),
      mean = cost_biological,
      sd = cost_biological * 0.15
    ),
    
    cost_preventive_sim = rnorm(
      n(),
      mean = cost_preventive,
      sd = cost_preventive * 0.15
    )
  ) %>%
  mutate(
    ET_chemical_pct =
      cost_chemical_sim /
      (crop_value_sim * damage_coeff_sim * efficacy_chemical_sim) * 100,
    
    ET_biological_pct =
      cost_biological_sim /
      (crop_value_sim * damage_coeff_sim * efficacy_biological_sim) * 100,
    
    ET_preventive_pct =
      cost_preventive_sim /
      (crop_value_sim * damage_coeff_sim * efficacy_preventive_sim) * 100
  )

View(monte_carlo)




monte_carlo_long <- monte_carlo %>%
  select(
    common_name,
    crop,
    simulation,
    ET_chemical_pct,
    ET_biological_pct,
    ET_preventive_pct
  ) %>%
  pivot_longer(
    cols = starts_with("ET_"),
    names_to = "strategy",
    values_to = "threshold"
  ) %>%
  mutate(
    strategy = case_when(
      strategy == "ET_chemical_pct" ~ "Chemical",
      strategy == "ET_biological_pct" ~ "Biological",
      strategy == "ET_preventive_pct" ~ "Preventive"
    ),
    pest_crop = paste(common_name, crop, sep = " - ")
  )

View(monte_carlo_long)





monte_carlo_summary <- monte_carlo_long %>%
  group_by(pest_crop, strategy) %>%
  summarise(
    mean_threshold = mean(threshold),
    sd_threshold = sd(threshold),
    lower_95 = quantile(threshold, 0.025),
    upper_95 = quantile(threshold, 0.975),
    .groups = "drop"
  )

View(monte_carlo_summary)





write_csv(
  monte_carlo_long,
  "outputs/tables/monte_carlo_results.csv"
)

write_csv(
  monte_carlo_summary,
  "outputs/tables/monte_carlo_summary.csv"
)



fig7 <- ggplot(
  monte_carlo_long,
  aes(
    x = threshold,
    fill = strategy
  )
) +
  geom_density(alpha = 0.4) +
  facet_wrap(~ pest_crop, scales = "free") +
  labs(
    title = "Monte Carlo Simulation of Economic Thresholds",
    subtitle = "Distribution of thresholds under uncertainty in cost, crop value, damage, and efficacy",
    x = "Economic Threshold (%)",
    y = "Density",
    fill = "Strategy"
  ) +
  theme_minimal()

fig7





ggsave(
  "outputs/figures/fig7_monte_carlo_threshold_distribution.png",
  fig7,
  width = 12,
  height = 7
)




climate_scenarios <- pest_data %>%
  crossing(
    climate_scenario = c(
      "Current conditions",
      "Moderate pest pressure",
      "High pest pressure"
    )
  ) %>%
  mutate(
    damage_multiplier = case_when(
      climate_scenario == "Current conditions" ~ 1.0,
      climate_scenario == "Moderate pest pressure" ~ 1.25,
      climate_scenario == "High pest pressure" ~ 1.50
    ),
    
    damage_coeff_scenario = damage_coeff * damage_multiplier,
    
    ET_chemical_pct =
      cost_chemical /
      (crop_value_base * damage_coeff_scenario * efficacy_chemical) * 100,
    
    ET_biological_pct =
      cost_biological /
      (crop_value_base * damage_coeff_scenario * efficacy_biological) * 100,
    
    ET_preventive_pct =
      cost_preventive /
      (crop_value_base * damage_coeff_scenario * efficacy_preventive) * 100
  )

View(climate_scenarios)





climate_scenarios_long <- climate_scenarios %>%
  select(
    common_name,
    crop,
    climate_scenario,
    ET_chemical_pct,
    ET_biological_pct,
    ET_preventive_pct
  ) %>%
  pivot_longer(
    cols = starts_with("ET_"),
    names_to = "strategy",
    values_to = "threshold"
  ) %>%
  mutate(
    strategy = case_when(
      strategy == "ET_chemical_pct" ~ "Chemical",
      strategy == "ET_biological_pct" ~ "Biological",
      strategy == "ET_preventive_pct" ~ "Preventive"
    ),
    pest_crop = paste(common_name, crop, sep = " - "),
    climate_scenario = factor(
      climate_scenario,
      levels = c(
        "Current conditions",
        "Moderate pest pressure",
        "High pest pressure"
      )
    )
  )

View(climate_scenarios_long)







fig8 <- ggplot(
  climate_scenarios_long,
  aes(
    x = climate_scenario,
    y = threshold,
    color = strategy,
    group = strategy
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~ pest_crop) +
  labs(
    title = "Effect of Increased Pest Pressure on Economic Thresholds",
    subtitle = "Higher pest pressure reduces the threshold for intervention",
    x = "Pest pressure scenario",
    y = "Economic Threshold (%)",
    color = "Strategy"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1)
  )

fig8





ggsave(
  "outputs/figures/fig8_climate_pest_pressure_scenarios.png",
  fig8,
  width = 12,
  height = 7
)


write_csv(
  climate_scenarios_long,
  "outputs/tables/climate_pest_pressure_scenarios.csv"
)



decision_matrix <- strategy_ranking %>%
  left_join(
    monte_carlo_summary,
    by = c("pest_crop", "strategy")
  ) %>%
  mutate(
    uncertainty =
      upper_95 - lower_95,
    
    risk_level = case_when(
      uncertainty < 5 ~ "Low",
      uncertainty < 10 ~ "Medium",
      TRUE ~ "High"
    )
  )

View(decision_matrix)




executive_matrix <- decision_matrix %>%
  select(
    pest_crop,
    strategy,
    rank,
    threshold,
    mean_threshold,
    risk_level
  ) %>%
  arrange(
    pest_crop,
    rank
  )

View(executive_matrix)





write_csv(
  executive_matrix,
  "outputs/tables/executive_decision_matrix.csv"
)





fig9 <- ggplot(
  executive_matrix,
  aes(
    x = strategy,
    y = pest_crop,
    fill = threshold
  )
) +
  geom_tile() +
  geom_text(
    aes(
      label = round(threshold,1)
    ),
    color = "white",
    size = 4
  ) +
  labs(
    title = "Decision Matrix for Pest Management",
    subtitle = "Economic Threshold (%)",
    x = "Strategy",
    y = "Pest-Crop Combination"
  ) +
  theme_minimal()

fig9





ggsave(
  "outputs/figures/fig9_decision_matrix.png",
  fig9,
  width = 10,
  height = 6
)




recommendations <- executive_matrix %>%
  group_by(pest_crop) %>%
  slice_min(rank) %>%
  ungroup()

View(recommendations)



write_csv(
  recommendations,
  "outputs/tables/recommendations.csv"
)