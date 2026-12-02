source("code/00_packages.R")

files <- list.files(
  here("results/species_exposure_times"),
  pattern = ".rds",
  full.names = TRUE
)
models <- c(
  "ACCESS-ESM1-5",
  "CNRM-ESM2-1",
  "GISS-E2-1-G",
  "IPSL-CM6A-LR",
  "MRI-ESM2-0"
)
os <- readRDS(here(
  "processed_data/climate_data/overshoot_times/overshoot_times.rds"
))

diff_threshold <- 0.05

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
  mutate(gwl_diff = exposure_gwl - deexposure_gwl) |>
  mutate(
    code = case_when(
      gwl_diff <= diff_threshold ~ "Additional cooling not required",
      gwl_diff > diff_threshold ~ "De-exposure required additional cooling"
    )
  ) |>
  mutate(code = ifelse(is.na(deexposure_gwl), "No de-exposure", code))


data <- data |>
  bind_rows(
    data |>
      mutate(group = factor("All species"))
  ) |>
  bind_rows(
    data |>
      filter(group != "Fishes") |>
      mutate(group = factor("Terrestrial species"))
  )

plot_data_a <- data |>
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
    group = factor(
      group,
      levels = c(
        "All species",
        "Amphibians",
        "Reptiles",
        "Mammals",
        "Birds",
        "Fishes",
        "Terrestrial species"
      )
    )
  )

plot_a <- plot_data_a |>
  filter(group != "Terrestrial species") |>
  ggplot(aes(y = median, x = group, fill = code)) +
  geom_col(position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("grey", "#e9942f", "#42b2e6"), name = "") +
  geom_errorbar(
    aes(ymin = min, ymax = max),
    width = 0,
    position = position_dodge(width = 0.7),
    colour = "black",
    linewidth = 0.4
  ) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(
    expand = c(0, 0),
    limits = c(0, 1.05),
    labels = percent_format(),
    breaks = seq(0, 1, 0.2)
  ) +
  labs(y = "% of exposure events", x = "") +
  theme_tidybayes() +
  theme(
    axis.line.y = element_blank(),
    axis.title.y = element_text(size = 8, vjust = 0.6),
    axis.text.x = element_text(size = 7, angle = 30, vjust = 0.5),
    axis.text.y = element_text(size = 7.5),
    panel.grid.major.y = element_line(linewidth = 0.2),
    legend.position = "inside",
    legend.position.inside = c(0.35, -0.26),
    legend.key.spacing.y = unit(2, "pt"),
    legend.key.height = unit(8, "pt"),
    legend.key.width = unit(6, "pt"),
    legend.text = element_text(size = 7.7),
    legend.background = element_blank(),
    plot.margin = margin(r = 25, t = 0, b = 0, unit = "pt")
  ) +
  guides(fill = guide_legend(ncol = 1, reverse = TRUE))


phylo_x <- -1.19
phylo_color <- "#2c1f47"

phylopics <- data.frame(
  x = -1.2,
  y = 5:1 + 0.5,
  group = factor(c("Amphibians", "Reptiles", "Mammals", "Birds", "Fishes")),
  uuid = c(
    "bd80bc51-460c-4dd9-8341-e5b460372efb", # amphibians
    "264fa655-afd7-451c-8f27-e0a9557376e6", # reptiles
    "1e606dbc-f881-4bd7-aaa5-01130f1fc6cc", # mammals
    "157d3109-7124-413c-8362-3abcc6889a3f", # birds
    "c90aa49b-d9c5-44a4-a709-4f8d9a33b559"
  )
) # fish


boxplot_stats <- data |>
  filter(group == "All species") |>
  mutate(
    model = factor(
      model,
      levels = c(
        "MRI-ESM2-0",
        "GISS-E2-1-G",
        "ACCESS-ESM1-5",
        "IPSL-CM6A-LR",
        "CNRM-ESM2-1"
      )
    )
  ) |>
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


plot_b <- data |>
  filter(group %in% c("All species")) |>
  mutate(
    model = factor(
      model,
      levels = c(
        "MRI-ESM2-0",
        "GISS-E2-1-G",
        "ACCESS-ESM1-5",
        "IPSL-CM6A-LR",
        "CNRM-ESM2-1"
      )
    )
  ) |>
  drop_na(gwl_diff) |>
  ggplot(aes(x = gwl_diff * -1, y = model)) +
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
    data = boxplot_stats,
    aes(
      xmin = xmin,
      xlower = lower,
      xmiddle = middle,
      xupper = upper,
      xmax = xmax,
      y = model
    ),
    stat = "identity",
    inherit.aes = FALSE,
    width = 0.25,
    show.legend = FALSE,
    alpha = 0.4,
    linewidth = 0.3
  ) +
  geom_vline(xintercept = 0, linetype = 2, alpha = 0.5) +
  annotate(
    "text",
    x = 0.44,
    y = 5.9,
    label = "Less cooling required",
    size = 6 / .pt,
    fontface = "italic"
  ) +
  annotate(
    "text",
    x = -0.5,
    y = 5.9,
    label = "More cooling required",
    size = 6 / .pt,
    fontface = "italic"
  ) +
  labs(
    y = "",
    x = "Difference in global warming levels\nat exposure and de-exposure (°C)"
  ) +
  scale_fill_gradientn(
    colors = c(
      "#3a2666",
      "#3a2666",
      "#4295fc",
      "#19d5cb",
      "#F7F7F7",
      "#e9962f",
      "#ee5c13",
      "#981105"
    ),
    values = scales::rescale(c(
      -2,
      -1.2,
      -0.6,
      -0.5,
      -0.2,
      0,
      0.1,
      0.2,
      0.4,
      0.6
    )),
    limits = c(-2, 0.6)
  ) +
  coord_cartesian(clip = "off") +
  scale_x_reverse(expand = c(0, 0), limits = c(0.7, -1.5)) +
  theme_tidybayes() +
  theme(
    panel.grid.major.x = element_line(linewidth = 0.1),
    panel.grid.minor.x = element_line(linewidth = 0.1),
    axis.text.y = element_text(size = 7.5),
    axis.title.x = element_text(size = 8, vjust = 9),
    axis.text.x = element_text(size = 7),
    axis.title.y = element_blank(),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.margin = margin(r = 0.4, t = 0, b = 1, unit = "line"),
    panel.background = element_blank(),
    plot.background = element_blank(),
    strip.background = element_blank()
  )


p <- plot_a +
  plot_b +
  plot_layout(ncol = 2, widths = c(1, 1.2)) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(size = 10, face = "bold"))


ggsave(
  here("figures/Figure_03.jpg"),
  p,
  width = 18,
  height = 9,
  units = "cm",
  dpi = 700
)


# Stats

plot_data_a |>
  mutate(across(where(is.numeric), ~ percent(.x, accuracy = 1)))
data |>
  group_by(group, model) |>
  summarise(
    median = median(gwl_diff, na.rm = TRUE),
    p_95 = quantile(gwl_diff, 0.95, na.rm = TRUE),
    .groups = "drop"
  ) |>
  group_by(group) |>
  summarise(
    med = median(median, na.rm = TRUE),
    min = min(median, na.rm = TRUE),
    max = max(median, na.rm = TRUE),
    p_95_med = median(p_95, na.rm = TRUE),
    p_95_min = min(p_95, na.rm = TRUE),
    p_95_max = max(p_95, na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(group %in% c("Fishes", "Terrestrial species", "All species"))


boxplot_stats |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))


bind_rows(
  values(r_land_med) |> as_tibble(),
  values(r_ocean_med) |> as_tibble()
) |>
  na.omit() |>
  filter(median > 0)


bind_rows(
  values(r_land_95) |> as_tibble(),
  values(r_ocean_95) |> as_tibble()
) |>
  na.omit() |>
  filter(median > 0)
