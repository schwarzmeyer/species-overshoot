source("code/00_packages.R")

# Extended Data Table 1
# load data
risk_data <- readRDS(here("results/risk/risk_thresholds_models.rds"))
gwl_thresholds <- readRDS(here(
  "processed_data/climate_data/global_averages/gwl_thresholds.rds"
))

group_richness <- list.files(
  here("processed_data/species_data/range_maps_grid_cells/"),
  full.names = TRUE
) |>
  map_dfr(readRDS) |>
  group_by(group) |>
  mutate(richness = n_distinct(species)) |>
  ungroup() |>
  select(group, richness) |>
  distinct()

group_richness <- group_richness |>
  add_row(group = "All species", richness = sum(group_richness$richness))


risk_summary <- risk_data |>
  bind_rows(risk_data |> mutate(group = "All species")) |>
  group_by(model, group, threshold) |>
  summarise(
    p_20 = sum(range_exposed >= 0.2),
    p_50 = sum(range_exposed >= 0.5),
    p_80 = sum(range_exposed >= 0.8),
    .groups = "drop"
  ) |>
  arrange(model, group, threshold) |>
  left_join(
    gwl_thresholds |> select(model, threshold, gwl),
    by = c("model", "threshold")
  ) |>
  group_by(model, group) |>
  mutate(
    rate_20 = p_20 - lag(p_20),
    rate_50 = p_50 - lag(p_50),
    rate_80 = p_80 - lag(p_80),
    gwl_diff = abs(gwl - lag(gwl))
  ) |>
  ungroup() |>
  mutate(
    rate_20_std = rate_20 * (0.1 / gwl_diff),
    rate_50_std = rate_50 * (0.1 / gwl_diff),
    rate_80_std = rate_80 * (0.1 / gwl_diff)
  ) |>
  left_join(group_richness, by = "group") |>
  # select(model, threshold, gwl, rate_20_std, rate_50_std, rate_80_std) |>
  mutate(
    perc_20_std = rate_20_std / richness,
    perc_50_std = rate_50_std / richness,
    perc_80_std = rate_80_std / richness
  )


risk_rate <- risk_summary |>
  mutate(
    phase = case_when(
      str_detect(threshold, "w") ~ "Warming",
      str_detect(threshold, "p") ~ "Warming",
      str_detect(threshold, "c") ~ "Cooling"
    )
  ) |>
  pivot_longer(
    cols = c(perc_20_std, perc_50_std, perc_80_std),
    names_to = "range_exposed",
    values_to = "rate"
  ) |>
  select(model, group, threshold, range_exposed, rate, phase) |>
  filter(!is.infinite(rate), !is.na(rate))


risk_rate_combined <- bind_rows(
  risk_rate |>
    mutate(dataset = "1.5°C overshoot"),

  risk_rate |>
    filter(
      str_detect(threshold, "2") | str_detect(threshold, "peak"),
      !str_detect(threshold, "^2w$")
    ) |>
    mutate(dataset = "2°C overshoot")
)



ed_table_01 <- risk_rate_combined |>
  group_by(dataset, model, group, range_exposed, phase) |>
  summarise(mean_rate = mean(rate), .groups = "drop") |>
  mutate(
    range_exposed = case_when(
      range_exposed == "perc_20_std" ~ "≥20%",
      range_exposed == "perc_50_std" ~ "≥50%",
      range_exposed == "perc_80_std" ~ "≥80%"
    ),
    phase = factor(phase, levels = c("Warming", "Cooling"))
  ) |>
  pivot_wider(names_from = phase, values_from = mean_rate) |>
  mutate(
    ratio = round(-Warming / Cooling, 1),
    Warming = round(Warming * 100, 2),
    Cooling = round(Cooling * 100, 2)
  ) |>
  rename(
    Data = dataset,
    Group = group,
    Model = model,
    `Range exposure` = range_exposed,
    `Change per 0.1°C warming` = Warming,
    `Change per 0.1°C cooling` = Cooling,
    Asymmetry = ratio
  )

write_xlsx(ed_table_01, here("tables/ED_Table_01.xlsx"))


# Extended Data Table 2

risk_data_ce10 <- readRDS(here("results_sensitivity/risk/consecutive_10/risk_thresholds_models.rds")) |>
  mutate(consecutive_years = 10)

risk_data_ce20 <- readRDS(here("results_sensitivity/risk/consecutive_20/risk_thresholds_models.rds")) |>
  mutate(consecutive_years = 20)

risk_data_s2 <- bind_rows(risk_data_ce10, risk_data_ce20)


risk_summary_s2 <- risk_data_s2 |>
  bind_rows(risk_data_s2 |> mutate(group = "All species")) |>
  group_by(consecutive_years, model, group, threshold) |>
  summarise(
    p_80 = sum(range_exposed >= 0.8),
    .groups = "drop"
  ) |>
  arrange(consecutive_years, model, group, threshold) |>
  left_join(
    gwl_thresholds |> select(model, threshold, gwl),
    by = c("model", "threshold")
  ) |>
  group_by(consecutive_years, model, group) |>
  mutate(
    rate_80 = p_80 - lag(p_80),
    gwl_diff = abs(gwl - lag(gwl))
  ) |>
  ungroup() |>
  mutate(
    rate_80_std = rate_80 * (0.1 / gwl_diff)
  ) |>
  left_join(group_richness, by = "group") |>
  mutate(
    perc_80_std = rate_80_std / richness
  )


risk_rate_s2 <- risk_summary_s2 |>
  mutate(
    phase = case_when(
      str_detect(threshold, "w") ~ "Warming",
      str_detect(threshold, "p") ~ "Warming",
      str_detect(threshold, "c") ~ "Cooling"
    ),
    range_exposed = "≥80%"
  ) |>
  rename(rate = perc_80_std) |>
  select(consecutive_years, model, group, threshold, range_exposed, rate, phase) |>
  filter(!is.infinite(rate), !is.na(rate))


risk_rate_combined_s2 <- bind_rows(
  risk_rate_s2 |>
    mutate(dataset = "1.5°C overshoot"),

  risk_rate_s2 |>
    filter(
      str_detect(threshold, "2") | str_detect(threshold, "peak"),
      !str_detect(threshold, "^2w$")
    ) |>
    mutate(dataset = "2°C overshoot")
)


ed_table_02 <- risk_rate_combined_s2 |>
  group_by(consecutive_years, dataset, model, group, range_exposed, phase) |>
  summarise(mean_rate = mean(rate), .groups = "drop") |>
  mutate(
    phase = factor(phase, levels = c("Warming", "Cooling"))
  ) |>
  pivot_wider(names_from = phase, values_from = mean_rate) |>
  mutate(
    ratio = round(-Warming / Cooling, 1),
    Warming = round(Warming * 100, 2),
    Cooling = round(Cooling * 100, 2)
  ) |>
  rename(
    `Consecutive years` = consecutive_years,
    Data = dataset,
    Group = group,
    Model = model,
    `Range exposure` = range_exposed,
    `Change per 0.1°C warming` = Warming,
    `Change per 0.1°C cooling` = Cooling,
    Asymmetry = ratio
  )

write_xlsx(ed_table_02, here("tables/ED_Table_02.xlsx"))
