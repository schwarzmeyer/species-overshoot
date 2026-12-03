source("code/00_packages.R")

# Extended Data Tables 4 and 5: median and range across climate models of the rates in
# Extended Data Tables 1 and 2, as quoted in the Results. Rates are computed from the risk
# results as in ED_Tables_01_02.R.
# The asymmetry is the value of the median model, chosen with the inverse ratio
# (-cooling / warming): a model whose percentage of species at risk increases during cooling
# has a negative asymmetry and would otherwise sort below every model with de-exposure.

risk_data <- bind_rows(
  readRDS(here("results/risk/risk_thresholds_models.rds")) |>
    mutate(consecutive_years = 5),
  readRDS(here("results_sensitivity/risk/consecutive_10/risk_thresholds_models.rds")) |>
    mutate(consecutive_years = 10),
  readRDS(here("results_sensitivity/risk/consecutive_20/risk_thresholds_models.rds")) |>
    mutate(consecutive_years = 20)
)

gwl_thresholds <- readRDS(here(
  "processed_data/climate_data/global_averages/gwl_thresholds.rds"
))

group_richness <- list.files(
  here("processed_data/species_data/range_maps_grid_cells/"),
  full.names = TRUE
) |>
  map_dfr(readRDS) |>
  group_by(group) |>
  summarise(richness = n_distinct(species), .groups = "drop")

group_richness <- group_richness |>
  add_row(group = "All species", richness = sum(group_richness$richness))

group_richness


species_exposed <- risk_data |>
  bind_rows(risk_data |> mutate(group = "All species")) |>
  group_by(consecutive_years, model, group, threshold) |>
  summarise(
    p_20 = sum(range_exposed >= 0.2),
    p_50 = sum(range_exposed >= 0.5),
    p_80 = sum(range_exposed >= 0.8),
    .groups = "drop"
  ) |>
  pivot_longer(
    cols = c(p_20, p_50, p_80),
    names_to = "range_exposure",
    values_to = "n_species"
  ) |>
  mutate(
    range_exposure = case_when(
      range_exposure == "p_20" ~ "≥20%",
      range_exposure == "p_50" ~ "≥50%",
      range_exposure == "p_80" ~ "≥80%"
    )
  ) |>
  left_join(
    gwl_thresholds |> select(model, threshold, gwl),
    by = c("model", "threshold")
  ) |>
  arrange(consecutive_years, model, group, range_exposure, threshold)

species_exposed


rate_per_step <- species_exposed |>
  group_by(consecutive_years, model, group, range_exposure) |>
  mutate(
    n_species_change = n_species - lag(n_species),
    gwl_diff = abs(gwl - lag(gwl))
  ) |>
  ungroup() |>
  left_join(group_richness, by = "group") |>
  mutate(
    rate = n_species_change * (0.1 / gwl_diff) / richness * 100,
    phase = case_when(
      str_detect(threshold, "w") ~ "warming",
      str_detect(threshold, "p") ~ "warming",
      str_detect(threshold, "c") ~ "cooling"
    )
  ) |>
  filter(!is.infinite(rate), !is.na(rate))

rate_per_step


rate_per_step_by_period <- bind_rows(
  rate_per_step |>
    mutate(period = "1.5°C overshoot"),
  rate_per_step |>
    filter(
      str_detect(threshold, "2") | str_detect(threshold, "peak"),
      !str_detect(threshold, "^2w$")
    ) |>
    mutate(period = "2°C overshoot")
)


rate_per_model <- rate_per_step_by_period |>
  group_by(consecutive_years, period, model, group, range_exposure, richness, phase) |>
  summarise(rate = mean(rate), .groups = "drop") |>
  pivot_wider(names_from = phase, values_from = rate) |>
  mutate(
    asymmetry = -warming / cooling,
    inverse_asymmetry = -cooling / warming
  )

rate_per_model |>
  filter(consecutive_years == 5, period == "2°C overshoot", group == "All species", range_exposure == "≥80%") |>
  arrange(desc(inverse_asymmetry))


rate_summary <- rate_per_model |>
  group_by(consecutive_years, period, group, range_exposure, richness) |>
  summarise(
    warming_median = median(warming),
    warming_min = min(warming),
    warming_max = max(warming),
    cooling_median = median(cooling),
    cooling_min = min(cooling),
    cooling_max = max(cooling),
    models_with_increase_during_cooling = sum(cooling > 0),
    asymmetry = 1 / median(inverse_asymmetry),
    .groups = "drop"
  ) |>
  mutate(
    species_warming_median = warming_median / 100 * richness,
    species_warming_min = warming_min / 100 * richness,
    species_warming_max = warming_max / 100 * richness,
    species_cooling_median = cooling_median / 100 * richness,
    species_cooling_min = cooling_min / 100 * richness,
    species_cooling_max = cooling_max / 100 * richness
  )

rate_summary |>
  filter(consecutive_years == 5, range_exposure == "≥80%") |>
  as.data.frame()


summary_table <- rate_summary |>
  mutate(
    `Change per 0.1°C warming (%)` = glue("{sprintf('%.2f', warming_median)} ({sprintf('%.2f', warming_min)} to {sprintf('%.2f', warming_max)})"),
    `Change per 0.1°C cooling (%)` = glue("{sprintf('%.3f', cooling_median)} ({sprintf('%.3f', cooling_min)} to {sprintf('%.3f', cooling_max)})"),
    `Species per 0.1°C warming` = glue("{round(species_warming_median)} ({round(species_warming_min)} to {round(species_warming_max)})"),
    `Species per 0.1°C cooling` = glue("{round(species_cooling_median)} ({round(species_cooling_min)} to {round(species_cooling_max)})"),
    `Asymmetry (median model)` = round(asymmetry, 1),
    `Models with an increase during cooling` = models_with_increase_during_cooling
  ) |>
  select(
    `Consecutive years` = consecutive_years,
    Data = period,
    Group = group,
    `Range exposure` = range_exposure,
    `Change per 0.1°C warming (%)`,
    `Change per 0.1°C cooling (%)`,
    `Species per 0.1°C warming`,
    `Species per 0.1°C cooling`,
    `Asymmetry (median model)`,
    `Models with an increase during cooling`
  )

ed_table_04 <- summary_table |>
  filter(`Consecutive years` == 5) |>
  select(-`Consecutive years`)

ed_table_05 <- summary_table |>
  filter(`Range exposure` == "≥80%")

ed_table_04 |>
  as.data.frame()

ed_table_05 |>
  as.data.frame()

write_xlsx(ed_table_04, here("tables/ED_Table_04.xlsx"))
write_xlsx(ed_table_05, here("tables/ED_Table_05.xlsx"))
