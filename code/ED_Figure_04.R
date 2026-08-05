# ED FIGURE 4 - additional cooling required for de-exposure, per model
source("code/00_Packages.R")
source("code/functions/tibble_to_raster.R")

models <- c("ACCESS-ESM1-5", "CNRM-ESM2-1", "GISS-E2-1-G", "IPSL-CM6A-LR", "MRI-ESM2-0")

overshoot <- readRDS(here("processed_data/climate_data/overshoot_times/overshoot_times.rds"))


# =============================================================================
# 1. Additional cooling required for de-exposure, per exposed grid cell.
#    Main analysis. Paper sign: negative value = de-exposure needed extra cooling.
# =============================================================================

exposure_files <- list.files(here("results/species_exposure_times"), pattern = ".rds", full.names = TRUE)

exposure <- map_dfr(exposure_files, readRDS) |>
  select(model, group, species, world_id, exposure, exposure_gwl, deexposure_gwl) |>
  mutate(model = as.character(model)) |>
  left_join(overshoot |> select(model, begin_os, end_os), by = "model") |>   # keep only events starting inside the 2 C overshoot that de-expose
  filter(exposure >= begin_os, exposure < end_os, !is.na(deexposure_gwl)) |>
  mutate(additional_cooling = deexposure_gwl - exposure_gwl,
         realm = if_else(group == "Fishes", "tos", "tas"))


# =============================================================================
# 2. Additional cooling per grid cell, per model. This is what Fig 3c shows as a
#    median across the five models. Here we keep the models separate to show how
#    different they are. Only well-sampled cells (>= 5 species), as in Fig 3.
# =============================================================================

cooling_per_cell <- exposure |>
  group_by(model, realm, world_id) |>
  summarise(additional_cooling = median(additional_cooling),
            n_species          = n_distinct(species),
            .groups = "drop") |>
  filter(n_species >= 5)

# world_id -> latitude, so the same cells can be binned by latitude band
r_template <- rast()
values(r_template) <- 1:ncell(r_template)
names(r_template) <- "world_id"

template_df <- as.data.frame(r_template, xy = TRUE) |>
  as_tibble() |>
  rename(lon = x, lat = y)

# latitude profile: median additional cooling in 2° latitude bands, per model and
# realm. Same idea as Fig 3e, but one profile per model instead of the median.
cooling_by_lat <- cooling_per_cell |>
  left_join(template_df, by = "world_id") |>
  mutate(realm   = if_else(realm == "tos", "Ocean", "Land"),
         lat_bin = round(lat / 2) * 2) |>
  group_by(model, realm, lat_bin) |>
  summarise(additional_cooling = median(additional_cooling),
            n_cells            = n(),
            .groups = "drop") |>
  mutate(realm = factor(realm, levels = c("Land", "Ocean")))


# =============================================================================
# 3. One row per model: the map of additional cooling, with its latitude profile
#    next to it (as in Fig 3c + Fig 3e of the main paper).
# =============================================================================

world   <- st_transform(ne_countries(returnclass = "sf"), "+proj=robin")
bbox    <- readRDS(here("raw_data/random/bbox.rds"))
breaks  <- c(-1.4, -0.8, -0.4, -0.2, -0.1, -0.05, 0, 0.05, 0.1, 0.2, 0.4, 0.8)
palette <- c(viridis(6, option = "H", end = 0.28), viridis(5, option = "H", begin = 0.66))

model_rows <- list()

for (.model in models) {

  # --- map of additional cooling for this model ---
  # land and ocean are rasterised separately (some coastal cells exist in both
  # grids); ocean is drawn first, land on top, exactly as Fig 3c does.
  raster_land <- cooling_per_cell |>
    filter(model == .model, realm == "tas") |>
    tibble_to_raster("additional_cooling", robin = TRUE)

  raster_ocean <- cooling_per_cell |>
    filter(model == .model, realm == "tos") |>
    tibble_to_raster("additional_cooling", robin = TRUE)

  map <- ggplot() +
    geom_sf(data = bbox, fill = alpha("grey", 0.2), colour = NA) +
    geom_sf(data = world, fill = "white", colour = NA) +
    geom_spatraster(data = raster_ocean) +
    geom_spatraster(data = raster_land) +
    geom_sf(data = world, fill = NA, colour = "black", linewidth = 0.05) +
    scale_fill_stepsn(colours = palette, breaks = breaks, values = scales::rescale(breaks),
                      limits = range(breaks), na.value = NA,
                      labels = label_number(drop0trailing = TRUE)) +
    labs(title = .model) +
    theme_minimal() +
    theme(legend.position = "none",
          axis.text  = element_blank(),
          axis.ticks = element_blank(),
          panel.grid = element_blank(),
          plot.title = element_text(face = "bold", size = 9))

  # --- latitude profile for this model, same style as Fig 3e ---
  lat <- cooling_by_lat |>
    filter(model == .model) |>
    ggplot(aes(x = additional_cooling, y = lat_bin, colour = realm)) +
    geom_point(aes(size = n_cells), alpha = 0.15, show.legend = FALSE) +
    geom_smooth(aes(weight = n_cells), method = "loess", se = FALSE,
                orientation = "y", span = 2, linewidth = 0.7) +
    geom_vline(xintercept = 0, linetype = 2, alpha = 0.5, linewidth = 0.3) +
    scale_y_continuous(breaks = seq(-80, 80, 40), limits = c(-80, 80)) +
    scale_x_reverse(limits = c(0.3, -1.2), labels = label_number(drop0trailing = TRUE)) +
    scale_colour_manual(values = c("Land" = "#FF6347", "Ocean" = "turquoise4"), name = "") +
    coord_cartesian(expand = FALSE) +
    labs(x = "Additional cooling (°C)", y = "Latitude (°)") +
    theme_tidybayes() +
    theme(axis.title = element_text(size = 7.5),
          axis.text  = element_text(size = 6.5))

  # show the Land/Ocean key once, on the first model only
  if (.model == models[1]) {
    lat <- lat +
      theme(legend.position = "inside",
            legend.position.inside = c(0.78, 0.16),
            legend.text = element_text(size = 6.5),
            legend.key.size = unit(7, "pt"),
            legend.background = element_blank()) +
      guides(colour = guide_legend(override.aes = list(fill = NA)))
  } else {
    lat <- lat + theme(legend.position = "none")
  }

  model_rows[[.model]] <- plot_grid(map, lat, nrow = 1, rel_widths = c(1, 0.42))
}

# shared colour bar for the maps, built once and placed at the bottom
legend_source <- ggplot() +
  geom_spatraster(data = tibble_to_raster(filter(cooling_per_cell, model == models[1]),
                                          "additional_cooling", robin = TRUE)) +
  scale_fill_stepsn(colours = palette, breaks = breaks, values = scales::rescale(breaks),
                    limits = range(breaks), na.value = NA,
                    labels = label_number(drop0trailing = TRUE),
                    name = "Additional cooling required for de-exposure (°C)   ·   blue = cooling required") +
  guides(fill = guide_colorsteps(title.position = "top", title.hjust = 0.5, even.steps = TRUE,
                                 barwidth = unit(14, "lines"), barheight = unit(0.4, "lines"))) +
  theme_minimal() +
  theme(legend.position = "bottom",
        legend.title = element_text(size = 8),
        legend.text  = element_text(size = 6.5))

cooling_legend <- get_legend(legend_source)

figure_maps <- plot_grid(plot_grid(plotlist = model_rows, ncol = 1),
                         cooling_legend,
                         ncol = 1, rel_heights = c(1, 0.07))

ggsave(here("figures/ED_Figure_04.jpg"),
       figure_maps, width = 18, height = 26, units = "cm", dpi = 600, bg = "white")
