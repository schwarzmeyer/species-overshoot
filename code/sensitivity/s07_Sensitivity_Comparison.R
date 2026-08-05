source("code/00_Packages.R")

# =============================================================================
# Sensitivity analysis: robustness of the main results to `consecutive_elements`
#
# The main analysis defines exposure/de-exposure using a minimum run of 5
# consecutive years (consecutive_elements = 5). Here we re-create the paper's
# own figure panels for consecutive_elements = 2, 5, 10 and 20, so each panel is
# directly comparable to the published figure:
#
#   Fig 1b  -> figures/sensitivity/Fig1b_sensitivity.jpg  (exposure vs de-exposure rate)
#   Fig 2a  -> figures/sensitivity/Fig2a_sensitivity.jpg  (% at risk at 2C start/peak/end)
#   Fig 3a  -> figures/sensitivity/Fig3a_sensitivity.jpg  (cooling-requirement categories)
#   Fig 3b  -> figures/sensitivity/Fig3b_sensitivity.jpg  (GWL difference distribution)
#
# Each figure keeps the original panel's geometry, palette and scales; the only
# addition is a facet row per consecutive_elements value. Scales are shared
# across rows so the rows can be compared against each other.
#
# Tables:
#   tables/table_sensitivity_asymmetry.xlsx      (full per-model detail)
#   tables/table_sensitivity_reversibility.xlsx  (2 sheets: net_increase, cooling_required)
#
# NOTE: baseline (ce = 5) is read from results/; alternatives from results_sensitivity/.
#       results/risk/risk_thresholds_models.rds is identical to the *_v2 file used by
#       the paper's figures, so the ce = 5 row reproduces the published numbers exactly.
# =============================================================================

ce_levels <- c(2, 5, 10, 20)
group_order <- c(
  "All species",
  "Amphibians",
  "Reptiles",
  "Mammals",
  "Birds",
  "Fishes"
)
model_order <- c(
  "MRI-ESM2-0",
  "GISS-E2-1-G",
  "ACCESS-ESM1-5",
  "IPSL-CM6A-LR",
  "CNRM-ESM2-1"
)

dir.create(here("figures/sensitivity"), recursive = TRUE, showWarnings = FALSE)

# ---- shared inputs (independent of consecutive_elements) --------------------

gwl_thresholds <- readRDS(here(
  "processed_data/climate_data/global_averages/gwl_thresholds.rds"
))
os <- readRDS(here(
  "processed_data/climate_data/overshoot_times/overshoot_times.rds"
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

# ---- file paths per consecutive_elements value ------------------------------

risk_path <- function(ce) {
  if (ce == 5) {
    here("results/risk/risk_thresholds_models.rds")
  } else {
    here(glue(
      "results_sensitivity/risk/consecutive_{ce}/risk_thresholds_models.rds"
    ))
  }
}

exposure_files <- function(ce) {
  dir <- if (ce == 5) {
    here("results/species_exposure_times")
  } else {
    here(glue("results_sensitivity/species_exposure_times/consecutive_{ce}"))
  }
  list.files(dir, pattern = ".rds", full.names = TRUE)
}

# =============================================================================
# Fig 1b - exposure vs de-exposure rate  (reuse Figure_01.R:90-159)
# =============================================================================

compute_rate_combined <- function(risk_data) {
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

  bind_rows(
    risk_rate |>
      mutate(dataset = "Full overshoot"),
    risk_rate |>
      filter(
        str_detect(threshold, "2") | str_detect(threshold, "peak"),
        !str_detect(threshold, "^2w$")
      ) |>
      mutate(dataset = "2°C overshoot")
  )
}

recode_range <- function(x) {
  case_when(
    x == "perc_20_std" ~ "≥20%",
    x == "perc_50_std" ~ "≥50%",
    x == "perc_80_std" ~ "≥80%"
  )
}

# per-model asymmetry table (mirrors Tables.R table_s1)
asym_table_from <- function(rrc) {
  rrc |>
    group_by(dataset, model, group, range_exposed, phase) |>
    summarise(mean_rate = mean(rate), .groups = "drop") |>
    mutate(
      range_exposed = recode_range(range_exposed),
      phase = factor(phase, levels = c("Warming", "Cooling"))
    ) |>
    pivot_wider(names_from = phase, values_from = mean_rate) |>
    mutate(
      ratio = round(-Warming / Cooling, 1),
      Warming = round(Warming * 100, 2),
      Cooling = round(Cooling * 100, 2)
    )
}

# median (+ model range) rate data, exactly as Figure_01.R plot_b_data
asym_fig_from <- function(rrc) {
  rrc |>
    group_by(dataset, model, group, range_exposed, phase) |>
    summarise(avg = mean(rate), .groups = "drop") |>
    mutate(
      range_exposed = recode_range(range_exposed),
      phase = factor(phase, levels = c("Warming", "Cooling"))
    ) |>
    group_by(dataset, range_exposed, group, phase) |>
    summarise(
      median_avg = median(avg),
      min_avg = min(avg),
      max_avg = max(avg),
      .groups = "drop"
    )
}

# =============================================================================
# Fig 2a - % of species at risk at 2C start / peak / end  (reuse Figure_02.R:43-63)
# =============================================================================

fig2a_from <- function(risk_data) {
  risk_data |>
    bind_rows(risk_data |> mutate(group = "All species")) |>
    filter(threshold %in% c("2w", "peak", "2c"), range_exposed >= 0.8) |>
    mutate(threshold = as.character(threshold)) |>
    group_by(model, group, threshold) |>
    count(name = "exposed") |>
    group_by(group, threshold) |>
    summarise(
      exposed_median = median(exposed),
      exposed_max = max(exposed),
      exposed_min = min(exposed),
      .groups = "drop"
    ) |>
    left_join(group_richness, by = "group") |>
    mutate(
      exposed_median = exposed_median / richness * 100,
      exposed_max = exposed_max / richness * 100,
      exposed_min = exposed_min / richness * 100
    ) |>
    select(-richness) |>
    mutate(
      group = factor(group, levels = group_order),
      threshold = factor(
        threshold,
        levels = c("2w", "peak", "2c"),
        labels = c(
          "When 2°C overshoot starts",
          "Peak temperature",
          "When 2°C overshoot ends"
        )
      )
    )
}

# per-model net change, for the table
netinc_from <- function(risk_data) {
  risk_data |>
    bind_rows(risk_data |> mutate(group = "All species")) |>
    filter(threshold %in% c("2w", "peak", "2c"), range_exposed >= 0.8) |>
    mutate(threshold = as.character(threshold)) |>
    group_by(model, group, threshold) |>
    summarise(exposed = n(), .groups = "drop") |>
    complete(
      model,
      group,
      threshold = c("2w", "peak", "2c"),
      fill = list(exposed = 0)
    ) |>
    left_join(group_richness, by = "group") |>
    mutate(perc = exposed / richness) |>
    select(model, group, threshold, perc) |>
    pivot_wider(names_from = threshold, values_from = perc) |>
    mutate(net_change = `2c` - `2w`)
}

# =============================================================================
# Fig 3a / 3b - additional cooling required  (reuse Figure_03.R:11-41, 84-94)
# =============================================================================

diff_threshold <- 0.05

cooling_from <- function(files) {
  data <- map_dfr(files, readRDS) |>
    select(
      model,
      group,
      species,
      world_id,
      exposure,
      exposure_gwl,
      deexposure_gwl
    ) |>
    left_join(os |> select(model, begin_os, end_os), by = "model") |>
    filter(exposure >= begin_os & exposure <= end_os) |>
    select(-c(exposure, begin_os, end_os)) |>
    mutate(
      gwl_diff = exposure_gwl - deexposure_gwl,
      code = case_when(
        gwl_diff <= diff_threshold ~ "Additional cooling not required",
        gwl_diff > diff_threshold ~ "De-exposure required additional cooling"
      ),
      code = ifelse(is.na(deexposure_gwl), "No de-exposure", code)
    )

  data |>
    bind_rows(data |> mutate(group = "All species"))
}

# Fig 3a panel data, exactly as Figure_03.R plot_data_a
fig3a_from <- function(data) {
  data |>
    group_by(model, group) |>
    count(code) |>
    mutate(n_perc = n / sum(n)) |>
    group_by(group, code) |>
    summarise(
      min = min(n_perc),
      median = median(n_perc),
      max = max(n_perc),
      .groups = "drop"
    ) |>
    mutate(
      code = factor(
        code,
        levels = c(
          "No de-exposure",
          "Additional cooling not required",
          "De-exposure required additional cooling"
        )
      ),
      group = factor(group, levels = group_order)
    )
}

# Fig 3b boxplot overlay stats, exactly as Figure_03.R boxplot_stats
fig3b_box_from <- function(data) {
  data |>
    filter(group == "All species") |>
    mutate(model = factor(model, levels = model_order)) |>
    drop_na(gwl_diff) |>
    group_by(model) |>
    summarise(
      lower = quantile(gwl_diff * -1, 0.25),
      upper = quantile(gwl_diff * -1, 0.75),
      middle = median(gwl_diff * -1),
      xmin = quantile(gwl_diff * -1, 0.05),
      xmax = quantile(gwl_diff * -1, 0.95),
      .groups = "drop"
    )
}

# per-model cooling summary, for the table
cooling_summary_from <- function(data) {
  breakdown <- data |>
    group_by(model, group) |>
    count(code) |>
    mutate(n_perc = n / sum(n)) |>
    ungroup() |>
    select(model, group, code, n_perc) |>
    pivot_wider(names_from = code, values_from = n_perc, values_fill = 0)

  cooling <- data |>
    group_by(model, group) |>
    summarise(
      median_gwl_diff = median(gwl_diff, na.rm = TRUE),
      p95_gwl_diff = quantile(gwl_diff, 0.95, na.rm = TRUE),
      .groups = "drop"
    )

  left_join(breakdown, cooling, by = c("model", "group"))
}

# =============================================================================
# Run over consecutive_elements values
# =============================================================================

asym_tables <- list()
fig1b_data <- list()
fig2a_data <- list()
netinc_all <- list()
fig3a_data <- list()
fig3b_raw <- list()
fig3b_box <- list()
cooling_all <- list()

for (ce in ce_levels) {
  tic(glue("consecutive_elements = {ce}"))
  key <- as.character(ce)

  # --- risk-threshold based panels (Fig 1b, Fig 2a) ---
  risk_data <- readRDS(risk_path(ce))
  rrc <- compute_rate_combined(risk_data)

  asym_tables[[key]] <- asym_table_from(rrc) |> mutate(ce = ce, .before = 1)
  fig1b_data[[key]] <- asym_fig_from(rrc) |> mutate(ce = ce, .before = 1)
  fig2a_data[[key]] <- fig2a_from(risk_data) |> mutate(ce = ce, .before = 1)
  netinc_all[[key]] <- netinc_from(risk_data) |> mutate(ce = ce, .before = 1)

  rm(risk_data, rrc)
  gc()

  # --- exposure-time based panels (Fig 3a, Fig 3b) ---
  cool <- cooling_from(exposure_files(ce))

  fig3a_data[[key]] <- fig3a_from(cool) |> mutate(ce = ce, .before = 1)
  fig3b_box[[key]] <- fig3b_box_from(cool) |> mutate(ce = ce, .before = 1)
  cooling_all[[key]] <- cooling_summary_from(cool) |>
    mutate(ce = ce, .before = 1)

  # raw values needed for the Fig 3b density (keep only what the panel plots)
  fig3b_raw[[key]] <- cool |>
    filter(group == "All species") |>
    select(model, gwl_diff) |>
    drop_na(gwl_diff) |>
    mutate(ce = ce)

  rm(cool)
  gc()

  toc()
}

asym_table_all <- bind_rows(asym_tables)
netinc_table <- bind_rows(netinc_all)
cooling_table <- bind_rows(cooling_all)

ce_facet <- function(x) {
  factor(x, levels = ce_levels, labels = glue("{ce_levels} consecutive years"))
}

# =============================================================================
# Extended Data tables
# =============================================================================

asym_table_out <- asym_table_all |>
  rename(
    `Consecutive years` = ce,
    Data = dataset,
    Model = model,
    Group = group,
    `Range exposure` = range_exposed,
    `Change per 0.1°C warming` = Warming,
    `Change per 0.1°C cooling` = Cooling,
    Asymmetry = ratio
  )

write_xlsx(asym_table_out, here("tables/table_sensitivity_asymmetry.xlsx"))

netinc_out <- netinc_table |>
  mutate(across(c(`2w`, peak, `2c`, net_change), ~ round(.x * 100, 2))) |>
  rename(
    `Consecutive years` = ce,
    Model = model,
    Group = group,
    `% at risk at 2°C (warming)` = `2w`,
    `% at risk at peak` = peak,
    `% at risk at 2°C (cooling)` = `2c`,
    `Net change (%)` = net_change
  )

cooling_out <- cooling_table |>
  mutate(
    across(c(median_gwl_diff, p95_gwl_diff), ~ round(.x, 3)),
    across(
      c(
        `No de-exposure`,
        `Additional cooling not required`,
        `De-exposure required additional cooling`
      ),
      ~ round(.x * 100, 1)
    )
  ) |>
  rename(
    `Consecutive years` = ce,
    Model = model,
    Group = group,
    `Median GWL difference (°C)` = median_gwl_diff,
    `95th pct GWL difference (°C)` = p95_gwl_diff
  )

write_xlsx(
  list(net_increase = netinc_out, cooling_required = cooling_out),
  here("tables/table_sensitivity_reversibility.xlsx")
)


cat("\nDONE: s07_Sensitivity_Comparison.R\n")
