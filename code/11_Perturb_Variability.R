source("code/00_Packages.R")

# variability experiment, step 1
# build trend/residual decomposition and variability-perturbed temperature
# matrices. all outputs are written under a dedicated variability_experiment
# folder so the main analysis is untouched.

print("Running: 11_Perturb_Variability.R")

#############################################################

# the warming/cooling asymmetry is hypothesised to arise from interannual
# variability acting on a slow post-peak cooling trend. each grid cell's
# projected annual temperature (2015-2220) is split into a smooth trend and a
# residual, then rebuilt with the residual scaled by a factor k.
# k = 0 removes variability, k = 1 is the observed series, k > 1 amplifies it.

models <- c("ACCESS-ESM1-5","CNRM-ESM2-1","GISS-E2-1-G","IPSL-CM6A-LR","MRI-ESM2-0")
variables <- c("tas","tos")

ks <- c(0, 0.5, 1, 2)     # residual scaling factors
span <- 0.3               # loess span for the forced trend
proj_years <- 2015:2220
n_cores <- 13

temp_matrices <- list.files(here("processed_data/climate_data/temperature_matrices"), full.names = TRUE)

decomp_dir <- here("processed_data/climate_data/variability_experiment/decomposition")
dir.create(decomp_dir, showWarnings = FALSE, recursive = TRUE)

# decompose one grid cell's time series into trend + residual.
# Input `cell$temp` is temperature in °C x 1000 (integer); outputs are in °C.
# Every cell has a complete 206-year projection series (verified: no NAs, no
# short series across all models and both variables), so no missing-data or
# small-sample handling is needed.
decompose_cell <- function(cell, span){

  # loess fitted values = smooth forced trend, in the SAME °C x1000 units as the
  # input. Compute the residual against these x1000 values, then convert to °C.
  # the residual must be taken against `trend_scaled` (x1000), not against a
  # trend already divided by 1000.
  trend_scaled <- as.numeric(fitted(loess(temp ~ year, data = cell, span = span)))

  tibble(world_id = cell$world_id,
    year = cell$year,
    trend = trend_scaled / 1000,
    resid = (cell$temp - trend_scaled) / 1000 )
}

plan(multisession, workers = n_cores)

for(.model in models){
  for(.var in variables){

    tic(glue("-- Decomposing: {.model} {.var}"))

    temp_tbl <- temp_matrices |>
      grepv(pattern = .var) |>
      grepv(pattern = .model) |>
      readRDS()

    hist_tbl <- temp_tbl |>
      filter(year < min(proj_years))

    proj_tbl <- temp_tbl |>
      filter(year %in% proj_years)

    decomp <- proj_tbl |>
      group_split(world_id) |>
      future_map_dfr(decompose_cell, span = span)

    saveRDS(decomp,
      file.path(decomp_dir, glue("{.var}_decomp_{.model}.rds")))

    # build one perturbed temperature matrix per scaling factor k
    for(.k in ks){

      proj_k <- decomp |>
        mutate(temp = as.integer(round((trend + .k * resid) * 1000))) |>
        select(world_id, year, temp)

      perturbed <- bind_rows(hist_tbl, proj_k) |>
        arrange(world_id, year)

      out_dir <- here(glue("processed_data/climate_data/variability_experiment/temperature_matrices/k_{.k}"))
      dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

      saveRDS(perturbed,
        file.path(out_dir, glue("{.var}_temp_mat_{.model}.rds")))
    }

    toc()
  }
}

plan(sequential)

print("DONE: 11_Perturb_Variability.R")
