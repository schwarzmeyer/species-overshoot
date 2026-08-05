source("code/00_Packages.R")

# =============================================================================
# s08 - Is exposure/de-exposure driven by the warming/cooling TREND (signal),
#       or by interannual variability (noise)?
#
# Rationale: a de-exposure event that occurs while the planet is still warming
# cannot have been caused by the cooling trend - by construction it is a
# variability artefact. The prevalence of such events, as a function of the
# minimum-run criterion (consecutive_elements), is therefore a direct,
# outcome-independent diagnostic of how noise-contaminated a given criterion is.
#
# NOTE ON CODING. The published Fig 3 uses a 3-way split in which
#   gwl_diff <= 0.05  ->  "Additional cooling not required"
# This merges two very different situations:
#   (a) de-exposure at effectively the SAME warming level (|gwl_diff| <= 0.05)
#   (b) de-exposure at a HIGHER warming level (gwl_diff < -0.05), i.e. while
#       still warming -> a pure variability signature.
# Here we keep both the published 3-way coding (code3) and a 4-way split (code4)
# that separates (a) from (b), because that distinction is exactly what the
# noise argument turns on.
#
# NOTE ON DURATION. Events that never de-expose are encoded deexposure = 2221,
# so their `duration` is a censored (2221 - exposure) value, not a real duration.
# Comparing raw durations across criteria is misleading, because censoring is
# rare at ce = 2 and dominant at ce = 20. Durations are therefore reported for
# de-exposed events only, alongside the censoring rate.
# =============================================================================

ce_levels <- c(2, 5, 10, 20)
diff_threshold <- 0.05

os <- readRDS(here(
  "processed_data/climate_data/overshoot_times/overshoot_times.rds"
))

exposure_dir <- function(ce) {
  if (ce == 5) {
    here("results/species_exposure_times")
  } else {
    here(glue("results_sensitivity/species_exposure_times/consecutive_{ce}"))
  }
}

# ---- load one criterion, restricted to exposure events during the overshoot --
load_ce <- function(ce) {
  list.files(exposure_dir(ce), pattern = ".rds", full.names = TRUE) |>
    map_dfr(readRDS) |>
    left_join(os |> select(model, begin_os, end_os), by = "model") |>
    filter(exposure >= begin_os & exposure <= end_os) |>
    mutate(
      # an event only counts as de-exposed if it has a real de-exposure year
      deexposed = !is.na(deexposure_gwl),
      exposure_phase = ifelse(exposure <= peak_year, "warming", "cooling"),
      # phase is meaningless for censored (deexposure = 2221) events
      deexposure_phase = ifelse(
        deexposed,
        ifelse(deexposure <= peak_year, "warming", "cooling"),
        NA_character_
      ),
      same_phase = ifelse(
        exposure_phase == deexposure_phase,
        "same",
        "different"
      ),
      gwl_diff = exposure_gwl - deexposure_gwl,
      # published 3-way coding (Figure_03.R)
      code3 = case_when(
        !deexposed ~ "No de-exposure",
        gwl_diff <= diff_threshold ~ "Additional cooling not required",
        gwl_diff > diff_threshold ~ "De-exposure required additional cooling"
      ),
      # 4-way split separating "same level" from "de-exposed at a higher level"
      code4 = case_when(
        !deexposed ~ "No de-exposure",
        gwl_diff < -diff_threshold ~ "De-exposed at a HIGHER warming level",
        abs(gwl_diff) <=
          diff_threshold ~ "De-exposed at the same warming level (±0.05°C)",
        gwl_diff > diff_threshold ~ "De-exposure required additional cooling"
      ),
      ce = ce
    ) |>
    select(
      ce,
      model,
      group,
      species,
      world_id,
      exposure,
      deexposure,
      duration,
      exposure_gwl,
      deexposure_gwl,
      gwl_diff,
      exposure_phase,
      deexposure_phase,
      same_phase,
      deexposed,
      code3,
      code4
    )
}

# ---- diagnostics for one criterion ------------------------------------------
diagnose_ce <- function(d) {
  dx <- d |> filter(deexposed) # genuine de-exposure events only

  tibble(
    ce = d$ce[1],
    n_exposure_events = nrow(d),
    # flickering: how many exposure events does a single species-cell accumulate?
    events_per_cell = nrow(d) /
      n_distinct(paste(d$model, d$species, d$world_id)),
    pct_censored = 100 * mean(!d$deexposed),
    # --- the key diagnostic: de-exposure while still warming ---
    pct_deexp_warming = 100 * mean(dx$deexposure_phase == "warming"),
    # of those, how many both exposed AND de-exposed within the warming phase
    pct_both_warming = 100 *
      mean(
        dx$exposure_phase == "warming" &
          dx$deexposure_phase == "warming"
      ),
    # --- where de-exposure sits relative to exposure on the GWL axis ---
    pct_higher_gwl = 100 * mean(dx$gwl_diff < -diff_threshold),
    pct_same_gwl = 100 * mean(abs(dx$gwl_diff) <= diff_threshold),
    pct_needs_cooling = 100 * mean(dx$gwl_diff > diff_threshold),
    # --- durations, de-exposed events only (censored ones are not real durations) ---
    median_duration = median(dx$duration),
    q75_duration = quantile(dx$duration, 0.75),
    pct_duration_le_5 = 100 * mean(dx$duration <= 5)
  )
}

# ---- run over criteria ------------------------------------------------------

diag_list <- list()
code4_list <- list()
dur_list <- list()

for (ce in ce_levels) {
  tic(glue("ce = {ce}"))
  d <- load_ce(ce)

  diag_list[[as.character(ce)]] <- diagnose_ce(d)

  # 4-category composition, summarised across models as in Figure_03.R plot_a
  code4_list[[as.character(ce)]] <- d |>
    group_by(model) |>
    count(code4) |>
    mutate(n_perc = n / sum(n)) |>
    group_by(code4) |>
    summarise(
      min = min(n_perc),
      median = median(n_perc),
      max = max(n_perc),
      .groups = "drop"
    ) |>
    mutate(ce = ce)

  # durations of de-exposed events, for the distribution plot
  dur_list[[as.character(ce)]] <- d |>
    filter(deexposed) |>
    select(ce, duration)

  rm(d)
  gc()
  toc()
}

diag_table <- bind_rows(diag_list)
code4_all <- bind_rows(code4_list)
dur_all <- bind_rows(dur_list)

ce_f <- function(x) {
  factor(x, levels = ce_levels, labels = glue("{ce_levels} consecutive years"))
}

# =============================================================================
# Results
# =============================================================================

cat("\n==== Noise diagnostics by minimum-run criterion ====\n")
diag_table |>
  mutate(across(where(is.numeric), ~ round(.x, 2))) |>
  as.data.frame() |>
  print()

cat("\n==== 4-way de-exposure coding (median across models, %) ====\n")
code4_all |>
  mutate(median = round(median * 100, 1)) |>
  select(ce, code4, median) |>
  pivot_wider(names_from = ce, values_from = median, names_prefix = "ce_") |>
  as.data.frame() |>
  print()

# =============================================================================
# Figures
# =============================================================================

dir.create(here("figures/sensitivity"), recursive = TRUE, showWarnings = FALSE)

code_levels <- c(
  "No de-exposure",
  "De-exposed at a HIGHER warming level",
  "De-exposed at the same warming level (±0.05°C)",
  "De-exposure required additional cooling"
)

p_code4 <- code4_all |>
  mutate(code4 = factor(code4, levels = code_levels), ce_f = ce_f(ce)) |>
  ggplot(aes(x = ce_f, y = median, fill = code4)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_errorbar(
    aes(ymin = min, ymax = max),
    width = 0,
    position = position_dodge(width = 0.7),
    colour = "black",
    linewidth = 0.4
  ) +
  scale_fill_manual(
    values = c("gray70", "#d1495b", "#e9942f", "#42b2e6"),
    name = ""
  ) +
  scale_y_continuous(
    expand = c(0, 0),
    limits = c(0, 1.05),
    labels = percent_format(),
    breaks = seq(0, 1, 0.2)
  ) +
  labs(y = "% of exposure events", x = "") +
  theme_tidybayes() +
  theme(
    legend.position = "bottom",
    axis.line.y = element_blank(),
    panel.grid.major.y = element_line(linewidth = 0.2)
  ) +
  guides(fill = guide_legend(ncol = 2))

ggsave(
  here("figures/sensitivity/s08_code4_composition.jpg"),
  p_code4,
  width = 18,
  height = 12,
  units = "cm",
  dpi = 600
)

p_dur <- dur_all |>
  mutate(ce_f = ce_f(ce)) |>
  ggplot(aes(x = ce_f, y = duration, fill = ce_f)) +
  geom_boxplot(alpha = 0.8, outlier.shape = NA, linewidth = 0.3) +
  # coord_cartesian, not scale limits: the latter would drop rows before the
  # box statistics are computed and silently distort the boxes
  coord_cartesian(ylim = c(0, 130)) +
  scale_fill_viridis_d(option = "D", begin = 0.2, end = 0.85, guide = "none") +
  labs(x = "", y = "Duration of exposure (years)\n(de-exposed events only)") +
  theme_tidybayes() +
  theme(panel.grid.major.y = element_line(linewidth = 0.2))

ggsave(
  here("figures/sensitivity/s08_duration.jpg"),
  p_dur,
  width = 14,
  height = 10,
  units = "cm",
  dpi = 600
)

write_xlsx(
  list(diagnostics = diag_table, code4 = code4_all),
  here("tables/table_sensitivity_diagnostics.xlsx")
)

cat("\nDONE: s08_Investigate_CEs.R\n")
