source("code/00_Packages.R")

models <- c(
  "ACCESS-ESM1-5",
  "CNRM-ESM2-1",
  "IPSL-CM6A-LR",
  "GISS-E2-1-G",
  "MRI-ESM2-0"
)

overshoot <- readRDS(here(
  "processed_data/climate_data/overshoot_times/overshoot_times.rds"
))

ks <- c(0, 0.5, 1, 2)
diff_threshold <- 0.05

classify_k <- function(.k) {
  list.files(
    here(glue("results/variability_experiment/species_exposure_times/k_{.k}")),
    pattern = ".rds",
    full.names = TRUE
  ) |>
    map_dfr(
      ~ readRDS(.x) |>
        select(
          model,
          group,
          species,
          world_id,
          exposure,
          exposure_gwl,
          deexposure_gwl
        )
    ) |>
    left_join(overshoot |> select(model, begin_os, end_os), by = "model") |>
    filter(exposure >= begin_os & exposure <= end_os) |>
    mutate(
      gwl_diff = exposure_gwl - deexposure_gwl,
      code = case_when(
        gwl_diff <= diff_threshold ~ "Additional cooling not required",
        gwl_diff > diff_threshold ~ "De-exposure required additional cooling"
      ),
      code = ifelse(is.na(deexposure_gwl), "No de-exposure", code),
      k = .k
    )
}

mech_dat <- map_dfr(ks, classify_k)

cats <- c(
  "No de-exposure",
  "Additional cooling not required",
  "De-exposure required additional cooling"
)

mech_by_model <- mech_dat |>
  group_by(model, k) |>
  count(code) |>
  mutate(n_perc = n / sum(n)) |>
  ungroup() |>
  mutate(
    model = factor(model, levels = models),
    code = factor(code, levels = cats),
    k_f = factor(k, levels = ks, labels = c("0", "0.5", "1\n(observed)", "2"))
  )

exposure_files <- list.files(
  here("results/species_exposure_times"),
  pattern = ".rds",
  full.names = TRUE
)

exposure <- map_dfr(exposure_files, readRDS) |>
  select(
    model,
    group,
    species,
    world_id,
    exposure,
    exposure_gwl,
    deexposure_gwl
  ) |>
  mutate(model = as.character(model)) |>
  left_join(overshoot |> select(model, begin_os, end_os), by = "model") |>
  filter(exposure >= begin_os, exposure < end_os, !is.na(deexposure_gwl)) |>
  mutate(
    additional_cooling = deexposure_gwl - exposure_gwl,
    realm = if_else(group == "Fishes", "tos", "tas")
  )


local_gap_per_model <- list()

for (.model in models) {
  os_row <- overshoot |> filter(model == .model)

  for (.realm in c("tas", "tos")) {
    rolling <- readRDS(here(glue(
      "processed_data/climate_data/temperature_matrices_rolling_avg_20yr/{.realm}_temp_mat_{.model}.rds"
    )))

    at_overshoot_edges <- rolling |>
      filter(year %in% c(os_row$begin_os, os_row$end_os)) |>
      mutate(
        temp = temp / 1000,
        moment = if_else(
          year == os_row$begin_os,
          "overshoot_start",
          "overshoot_end"
        )
      ) |>
      select(world_id, moment, temp) |>
      pivot_wider(names_from = moment, values_from = temp)

    local_gap_per_model[[paste(.model, .realm)]] <- at_overshoot_edges |>
      mutate(
        model = .model,
        realm = .realm,
        local_temp_gap = overshoot_end - overshoot_start
      )
  }
}

local_gap <- bind_rows(local_gap_per_model) |>
  select(model, realm, world_id, local_temp_gap)

exposed_cells <- exposure |>
  left_join(local_gap, by = c("model", "realm", "world_id")) |>
  mutate(model = factor(model, levels = models))


p_bar <- map(models, \(.model) {
  if (.model == "MRI-ESM2-0") {
    xlab <- "Interannual variability (relative to observed)"
  } else {
    xlab <- NULL
  }

  if (.model == "GISS-E2-1-G") {
    ylab <- "% of exposure events"
  } else {
    ylab <- NULL
  }

  mech_by_model |>
    filter(model == .model) |>
    ggplot(aes(x = k_f, y = n_perc, fill = code)) +
    geom_col(position = "dodge", width = 0.7) +
    scale_fill_manual(
      values = c("grey", "#e9942f", "#42b2e6"),
      name = "",
      labels = c(
        "No de-exposure",
        "Additional cooling not required",
        "De-exposure required\nadditional cooling"
      )
    ) +
    scale_y_continuous(
      expand = c(0, 0),
      labels = percent_format(),
      breaks = seq(0, 1, 0.25),
      limits = c(0, 1)
    ) +
    coord_cartesian(xlim = c(1, 4)) +
    labs(y = ylab, x = xlab, title = .model) +
    theme_tidybayes(base_size = 9) +
    theme(
      plot.margin = margin(t = 4, r = 8, b = 6, l = 9),
      axis.title = element_text(size = 10),
      plot.title = element_text(size = 9, face = "bold")
    )
})


w_bar <- wrap_plots(p_bar) +
  plot_layout(ncol = 1, guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 6.5),
    legend.spacing.x = unit(0.15, "cm")
  ) &
  guides(fill = guide_legend(nrow = 2))


p_dens <- map(models, \(.model) {
  if (.model == "MRI-ESM2-0") {
    xlab <- "Difference in local warming level (°C)\nat start and end of the 2°C overshoot"
  } else {
    xlab <- NULL
  }

  if (.model == "GISS-E2-1-G") {
    ylab <- "Additional cooling required for de-exposure (°C)"
  } else {
    ylab <- NULL
  }

  if (.model == "ACCESS-ESM1-5") {
    xlim <- c(-1.23, 1.6)
    ylim <- c(-1.25, 0.6)
  } else {
    xlim <- c(-1.23, 1.6)
    ylim <- c(-1.6, 0.7)
  }

  exposed_cells |>
    filter(model == .model) |>
    ggplot(aes(x = local_temp_gap, y = additional_cooling)) +
    geom_hdr(
      aes(fill = after_stat(probs)),
      # probs = c(0.99, 0.9, 0.75, 0.5),
      alpha = 1,
      n = 50,
      method = method_kde(adjust = 4)
    ) +
    scale_fill_viridis_d(name = "% of exposure\nevents") +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
    xlim(xlim) +
    ylim(ylim) +
    labs(
      x = xlab,
      y = ylab,
      title = ""
    ) +
    theme_tidybayes(base_size = 9) +
    theme(
      axis.title = element_text(size = 10),
      plot.title = element_text(size = 9, face = "bold"),
      plot.margin = margin(t = 4, r = 8, b = 6, l = 9)
    )
})

w_dens <- wrap_plots(p_dens) +
  plot_layout(ncol = 1, guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 6.5),
    legend.spacing.x = unit(0.15, "cm")
  ) &
  guides(fill = guide_legend(nrow = 2))


p <- plot_grid(w_bar, w_dens) |>
  ggdraw() +
  draw_text(
    text = glue(
      "Add. cooling not required
                         Local cooling faster"
    ),
    x = 0.68,
    y = 0.97,
    size = 7
  ) +
  draw_text(
    text = glue(
      "Add. cooling not required
                           Local cooling slower"
    ),
    x = 0.88,
    y = 0.97,
    size = 7
  ) +
  draw_text(
    text = glue(
      "Add. cooling required
                           Local cooling faster"
    ),
    x = 0.68,
    y = 0.865,
    size = 7
  ) +
  draw_text(
    text = glue(
      "Add. cooling required
                           Local cooling slower"
    ),
    x = 0.88,
    y = 0.865,
    size = 7
  )

ggsave(
  here("figures/ED_Figure_05.jpg"),
  p,
  width = 17,
  height = 22,
  units = "cm",
  dpi = 700
)
