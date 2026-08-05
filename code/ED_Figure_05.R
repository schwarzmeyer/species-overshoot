# ED FIGURE 5 - robustness of the main findings to consecutive_elements (5, 10, 20 years)
source("code/00_Packages.R")

# =============================================================================
# Extended Data robustness figure: sensitivity of the three main findings to the
# exposure/de-exposure criterion (consecutive_elements).
#
# Panels a-c: the three main findings at criteria 5, 10 and 20 years, for
#             All species and each vertebrate group (median across 5 models,
#             error bars = model range).
#   a  warming vs cooling rate  (Fig 1b) - the asymmetry
#   b  net change in % at risk over a 2C overshoot (Fig 2a) - irreversibility
#   c  % of events requiring additional cooling (Fig 3a)
#   d  difference in global warming level at exposure and de-exposure (Fig 3b),
#      per climate model, at criteria 5, 10 and 20 years.
#
# Panels a-c are read from tables/table_sensitivity_asymmetry.xlsx and
# tables/table_sensitivity_reversibility.xlsx, written by
# code/sensitivity/s07_Sensitivity_Comparison.R (which itself needs
# code/sensitivity/s05_Species_Exposure_Times.R and s06_Calculate_Risk.R to
# have been run first). Panel d is built directly from the raw exposure-times
# (baseline results/ + results_sensitivity/), as in Figure_03.R.
# =============================================================================

group_levels <- c(
  "All species",
  "Amphibians",
  "Reptiles",
  "Mammals",
  "Birds",
  "Fishes"
)
pct1 <- label_percent(scale = 1, accuracy = 1) # value already in percent points

os <- readRDS(here(
  "processed_data/climate_data/overshoot_times/overshoot_times.rds"
))

# ---- panel a: asymmetry (warming vs cooling rate, >=80%, Full overshoot) -----
asym <- read_xlsx(here("tables/table_sensitivity_asymmetry.xlsx")) |>
  filter(
    Data == "Full overshoot",
    `Range exposure` == "≥80%",
    `Consecutive years` %in% c(5, 10, 20)
  ) |>
  pivot_longer(
    c(`Change per 0.1°C warming`, `Change per 0.1°C cooling`),
    names_to = "phase",
    values_to = "rate"
  ) |>
  mutate(phase = ifelse(str_detect(phase, "warming"), "Warming", "Cooling")) |>
  group_by(Group, ce = `Consecutive years`, phase) |>
  summarise(
    med = median(rate),
    lo = min(rate),
    hi = max(rate),
    .groups = "drop"
  ) |>
  mutate(
    Group = factor(Group, levels = group_levels),
    phase = factor(phase, levels = c("Warming", "Cooling")),
    ce = factor(ce, levels = c(5, 10, 20))
  )

# ---- panel b: % at risk at 2C start / peak / end (Fig 2a bars) ---------------
netinc <- read_xlsx(
  here("tables/table_sensitivity_reversibility.xlsx"),
  sheet = "net_increase"
) |>
  filter(`Consecutive years` %in% c(5, 10, 20)) |>
  pivot_longer(
    c(
      `% at risk at 2°C (warming)`,
      `% at risk at peak`,
      `% at risk at 2°C (cooling)`
    ),
    names_to = "threshold",
    values_to = "pct"
  ) |>
  mutate(
    threshold = recode(
      threshold,
      `% at risk at 2°C (warming)` = "When 2°C overshoot starts",
      `% at risk at peak` = "Peak temperature",
      `% at risk at 2°C (cooling)` = "When 2°C overshoot ends"
    ),
    threshold = factor(
      threshold,
      levels = c(
        "When 2°C overshoot starts",
        "Peak temperature",
        "When 2°C overshoot ends"
      )
    )
  ) |>
  group_by(Group, ce = `Consecutive years`, threshold) |>
  summarise(
    med = median(pct),
    lo = min(pct),
    hi = max(pct),
    .groups = "drop"
  ) |>
  mutate(
    Group = factor(Group, levels = group_levels),
    ce = factor(ce, levels = c(5, 10, 20))
  )

# ---- panel c: de-exposure cooling categories (Fig 3a bars) ------------------
cool_cats <- c(
  "No de-exposure",
  "Additional cooling not required",
  "De-exposure required additional cooling"
)
cooling <- read_xlsx(
  here("tables/table_sensitivity_reversibility.xlsx"),
  sheet = "cooling_required"
) |>
  filter(`Consecutive years` %in% c(5, 10, 20)) |>
  pivot_longer(all_of(cool_cats), names_to = "code", values_to = "pct") |>
  mutate(code = factor(code, levels = cool_cats)) |>
  group_by(Group, ce = `Consecutive years`, code) |>
  summarise(
    med = median(pct),
    lo = min(pct),
    hi = max(pct),
    .groups = "drop"
  ) |>
  mutate(
    Group = factor(Group, levels = group_levels),
    ce = factor(ce, levels = c(5, 10, 20))
  )

# ---- panel d: difference in GWL at exposure and de-exposure (Fig 3b) ---------
# reproduces Fig 3b (per climate model) for each criterion. Built from raw
# exposure-times: all events during the 2C overshoot that de-exposed.
model_order <- c(
  "MRI-ESM2-0",
  "GISS-E2-1-G",
  "ACCESS-ESM1-5",
  "IPSL-CM6A-LR",
  "CNRM-ESM2-1"
)

load_gwl_diff <- function(.ce) {
  dir <- if (.ce == 5) {
    here("results/species_exposure_times")
  } else {
    here(glue("results_sensitivity/species_exposure_times/consecutive_{.ce}"))
  }
  list.files(dir, pattern = ".rds", full.names = TRUE) |>
    map_dfr(
      ~ readRDS(.x) |> select(model, exposure, exposure_gwl, deexposure_gwl)
    ) |>
    mutate(model = as.character(model)) |>
    left_join(os |> select(model, begin_os, end_os), by = "model") |>
    filter(exposure >= begin_os & exposure <= end_os, !is.na(deexposure_gwl)) |>
    mutate(ce = .ce, gwl_diff = -(exposure_gwl - deexposure_gwl)) # negative = additional cooling required
}

gwl <- map_dfr(c(5, 10, 20), load_gwl_diff) |>
  mutate(
    model = factor(model, levels = model_order),
    ce = factor(ce, levels = c(5, 10, 20))
  ) # consecutive years, on the y axis

# boxplot statistics per model x criterion (median, quartiles, 5th-95th), as in Fig 3b
gwl_box <- gwl |>
  group_by(model, ce) |>
  summarise(
    xmin = quantile(gwl_diff, 0.05),
    lower = quantile(gwl_diff, 0.25),
    middle = median(gwl_diff),
    upper = quantile(gwl_diff, 0.75),
    xmax = quantile(gwl_diff, 0.95),
    .groups = "drop"
  )

# ---- theme ------------------------------------------------------------------
th <- theme_tidybayes() +
  theme(
    axis.line.y = element_blank(),
    panel.grid.major.y = element_line(linewidth = 0.2),
    axis.title = element_text(size = 8),
    axis.text = element_text(size = 7),
    legend.position = "bottom",
    legend.title = element_text(size = 7.5),
    legend.text = element_text(size = 7),
    legend.key.size = unit(10, "pt"), # smaller colour key (text size unchanged)
    strip.text = element_text(size = 7, face = "bold", colour = "white"),
    strip.background = element_rect(fill = "gray62"),
    plot.tag = element_text(size = 10, face = "bold")
  )

pa <- asym |>
  ggplot(aes(ce, med, fill = phase)) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_errorbar(
    aes(ymin = lo, ymax = hi),
    width = 0,
    position = position_dodge(0.8),
    linewidth = 0.3,
    colour = "grey10"
  ) +
  geom_hline(
    yintercept = 0,
    colour = "grey55",
    linetype = "dashed",
    linewidth = 0.3
  ) +
  facet_wrap(~Group, nrow = 1) +
  scale_fill_manual(
    values = c("#c54673", "#4298c1"),
    name = "Change per",
    labels = c("0.1°C warming", "0.1°C cooling")
  ) +
  scale_y_continuous(labels = pct1) +
  labs(x = NULL, y = "Change in % of\nspecies exposed") +
  th +
  guides(fill = guide_legend(nrow = 1))

pb <- netinc |>
  ggplot(aes(ce, med, fill = threshold)) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_errorbar(
    aes(ymin = lo, ymax = hi),
    width = 0,
    position = position_dodge(0.8),
    linewidth = 0.3,
    colour = "grey10"
  ) +
  facet_wrap(~Group, nrow = 1) +
  scale_fill_manual(values = c("#c54673", "#715C80", "#4298c1"), name = "") +
  scale_y_continuous(labels = pct1) +
  labs(x = NULL, y = "Species at risk of\nsevere exposure") +
  th +
  guides(fill = guide_legend(nrow = 1))

pc <- cooling |>
  ggplot(aes(ce, med, fill = code)) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_errorbar(
    aes(ymin = lo, ymax = hi),
    width = 0,
    position = position_dodge(0.8),
    linewidth = 0.3,
    colour = "grey10"
  ) +
  facet_wrap(~Group, nrow = 1) +
  scale_fill_manual(values = c("grey", "#e9942f", "#42b2e6"), name = "") +
  scale_y_continuous(labels = pct1, limits = c(0, 105)) +
  labs(x = "Consecutive years", y = "% of exposure events") +
  th +
  guides(fill = guide_legend(nrow = 1))

pd <- gwl |>
  ggplot(aes(x = gwl_diff, y = ce)) +
  stat_halfeye(
    aes(fill = after_stat(x)),
    fill_type = "gradient",
    adjust = 3,
    .width = 0,
    justification = -0.2,
    point_colour = NA,
    show.legend = FALSE
  ) +
  geom_boxplot(
    data = gwl_box,
    aes(
      xmin = xmin,
      xlower = lower,
      xmiddle = middle,
      xupper = upper,
      xmax = xmax,
      y = ce
    ),
    stat = "identity",
    inherit.aes = FALSE,
    width = 0.25,
    show.legend = FALSE,
    alpha = 0.4,
    linewidth = 0.3
  ) +
  geom_vline(xintercept = 0, linetype = 2, alpha = 0.5) +
  facet_wrap(~model, nrow = 1, scales = "free_x") +
  scale_fill_gradientn(
    colors = c(
      "#3a2666",
      "#4295fc",
      "#19d5cb",
      "#F7F7F7",
      "#e9962f",
      "#ee5c13",
      "#981105"
    ),
    values = scales::rescale(c(-2, -0.6, -0.3, 0, 0.15, 0.3, 0.6)),
    limits = c(-2, 0.6)
  ) +
  coord_cartesian(clip = "off") +
  scale_x_reverse(
    expand = c(0, 0),
    labels = label_number(drop0trailing = TRUE)
  ) +
  labs(
    x = "Difference in global warming levels\nat exposure and de-exposure (°C)",
    y = "Consecutive years"
  ) +
  theme_tidybayes() +
  theme(
    panel.grid.major.x = element_line(linewidth = 0.1),
    axis.title = element_text(size = 8),
    axis.text = element_text(size = 7),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    strip.text = element_text(size = 7, face = "bold", colour = "white"),
    strip.background = element_rect(fill = "gray62"),
    plot.tag = element_text(size = 10, face = "bold")
  )

p <- (pa / pb / pc / pd) +
  plot_layout(heights = c(1, 1, 1, 1)) +
  plot_annotation(tag_levels = "a")


ggsave(
  here("figures/ED_FIgure_05.jpg"),
  p,
  width = 18,
  height = 23,
  units = "cm",
  dpi = 600
)

cat(
  "\n== panel d: median difference in GWL at exposure vs de-exposure, by ce x model ==\n"
)
gwl_box |>
  select(ce, model, middle) |>
  pivot_wider(names_from = ce, values_from = middle) |>
  as.data.frame() |>
  print(digits = 2)
cat(
  "\nDONE: ED_Figure_05.R -> figures/ED_consecutive_robustness.jpg\n"
)
