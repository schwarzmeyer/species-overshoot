source("code/00_Packages.R")

# variability experiment, step 3
# perturbed version of 05_Species_Exposure_Times.R. loops over k, reads the
# perturbed raw results from step 2, computes exposure and de-exposure times, and
# joins the (unchanged) global warming levels. outputs go to a dedicated folder.
#
# the exposure logic is identical to script 05. the difference is mechanical:
# each species is reduced to a compact integer matrix of its exposed cells before
# any forking, and rows are looped over that matrix instead of with apply(). this
# avoids the whole-tibble character coercion and the doubled list copy that were
# crashing memory.

print("Running: 13_Exposure_Times_Perturbed.R")

#############################################################

ks <- c(0, 0.5, 1, 2)

models <- c("ACCESS-ESM1-5", "CNRM-ESM2-1", "GISS-E2-1-G", "IPSL-CM6A-LR", "MRI-ESM2-0")
groups <- c("Amphibians","Birds","Mammals","Reptiles","Fishes")

n_cores <- 10   # the compaction below keeps memory low, so this can be raised

# global warming levels per year (unchanged by the perturbation)
global_temp_avg <- readRDS(here("processed_data/climate_data/global_averages/global_averages.rds"))

gwl_df <- global_temp_avg |>
  group_by(model) |>
  mutate(pre_industrial_avg = mean(temperature[year <= 1900])) |>
  mutate(gwl = temperature_rolling - pre_industrial_avg) |>
  select(model, year, gwl) |>
  filter(year >= 2015,
    year <= 2220) |>
  ungroup()

# core exposure/de-exposure logic for a single cell time series (integer 0/1).
# returns NULL when there is no qualifying exposure, otherwise vectors of events.
# identical in behaviour to get_exposure_times in script 05.
exposure_one_core <- function(n, consecutive_elements = 5L){

  rle_result <- rle(n)

  start_positions <- cumsum(c(1L, rle_result$lengths))[seq_along(rle_result$lengths)]
  start_years <- 2015L + start_positions - 1L

  keep <- rle_result$lengths >= consecutive_elements
  filtered_values <- rle_result$values[keep]
  filtered_starts <- start_years[keep]

  if(length(filtered_values) == 0) return(NULL)

  merged_rle <- rle(filtered_values)
  grp <- rep(seq_along(merged_rle$lengths), merged_rle$lengths)
  merged_starts <- sapply(split(filtered_starts, grp), min)
  merged_values <- merged_rle$values

  ones_idx <- which(merged_values == 1)
  zeros_idx <- which(merged_values == 0)

  if(length(ones_idx) == 0) return(NULL)

  next_zero <- sapply(ones_idx, function(i){
    candidates <- zeros_idx[zeros_idx > i]
    if(length(candidates) == 0) NA_integer_ else candidates[1] })

  exposure <- merged_starts[ones_idx]
  deexposure <- ifelse(is.na(next_zero), 2221L, merged_starts[next_zero])

  deexposure_null <- vapply(exposure, function(e){
    n_null <- n[1:length(2015:e)]
    n_null <- c(rep(0, 5), n_null)
    rle_null <- rle(n_null)
    z <- which(rle_null$values == 0 & rle_null$lengths >= 5)
    if(length(z) == 0) return(NA_real_)
    last_zero <- z[length(z)]
    last_zero_position <- sum(rle_null$lengths[1:last_zero])
    2010 + last_zero_position - 1 }, numeric(1))

  list(exposure = as.integer(exposure),
    deexposure = as.integer(deexposure),
    duration = as.integer(deexposure - exposure),
    deexposure_null = deexposure_null )
}

# reduce one raw-results tibble to a compact list: species name, the world_ids of
# its exposed cells, and an integer matrix of those cells (years in columns).
compact_species <- function(x){

  if(!is.data.frame(x) || nrow(x) == 0) return(NULL)

  year_cols <- grep("^2", names(x))
  m <- as.matrix(x[, year_cols])
  storage.mode(m) <- "integer"

  keep <- rowSums(m) >= 5
  if(!any(keep)) return(NULL)

  list(species = as.character(x$species)[1],
    world_id = x$world_id[keep],
    mat = m[keep, , drop = FALSE] )
}

# compute all exposure events for one compact species
process_species <- function(z){

  if(is.null(z)) return(NULL)

  nr <- nrow(z$mat)
  ex <- de <- du <- dn <- wi <- vector("list", nr)
  hit <- FALSE

  for(i in seq_len(nr)){
    r <- exposure_one_core(z$mat[i, ])
    if(is.null(r)) next
    hit <- TRUE
    ex[[i]] <- r$exposure
    de[[i]] <- r$deexposure
    du[[i]] <- r$duration
    dn[[i]] <- r$deexposure_null
    wi[[i]] <- rep.int(z$world_id[i], length(r$exposure))
  }

  if(!hit) return(NULL)

  tibble(species = z$species,
    world_id = unlist(wi, use.names = FALSE),
    exposure = unlist(ex, use.names = FALSE),
    deexposure = unlist(de, use.names = FALSE),
    duration = unlist(du, use.names = FALSE),
    deexposure_null = unlist(dn, use.names = FALSE) )
}

for(.k in ks){

  files <- list.files(here(glue("results/variability_experiment/raw_results/k_{.k}")), rec = FALSE, full.names = TRUE, pattern = ".rds")

  out_dir <- here(glue("results/variability_experiment/species_exposure_times/k_{.k}"))
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  for(.model in models){
    for(.group in groups){

      gwl_subset <- gwl_df |>
        filter(model == .model) |>
        select(-model)

      peak_info <- gwl_subset |>
        filter(gwl == max(gwl)) |>
        slice(1)

      gwl_subset <- gwl_subset |>
        mutate(phase = case_when(year < peak_info$year ~ "warming",
          year == peak_info$year ~ "peak",
          year > peak_info$year ~ "cooling"),
          phase = factor(phase))

      raw_results <- files |>
        grepv(pattern = .model) |>
        grepv(pattern = .group) |>
        readRDS()

      tic(glue("-- k {.k}: {.group} and {.model}"))

      # compact in place: keep only exposed cells, drop the bulky tibbles as we go.
      # use single-bracket assignment so a NULL result keeps the slot. assigning
      # NULL with [[ ]] would delete the element and shift the remaining indices.
      for(i in seq_along(raw_results)){
        raw_results[i] <- list(compact_species(raw_results[[i]]))
      }
      raw_results <- raw_results[!vapply(raw_results, is.null, logical(1))]
      gc()

      result <- mclapply(raw_results,
        FUN = process_species,
        mc.cores = n_cores) |>
        bind_rows() |>
        na.omit() |>
        mutate(group = factor(.group),
          species = factor(species),
          model = factor(.model),
          world_id = as.integer(world_id),
          exposure = as.integer(exposure),
          deexposure = as.integer(deexposure),
          duration = as.integer(duration)) |>
        relocate(group)

      rm(raw_results)
      gc()

      toc()

      result_with_gwl <- result |>
        left_join(gwl_subset, by = c("exposure" = "year")) |>
        rename(exposure_gwl = gwl,
          exposure_phase = phase) |>
        left_join(gwl_subset, by = c("deexposure" = "year")) |>
        rename(deexposure_gwl = gwl,
          deexposure_phase = phase) |>
        left_join(gwl_subset, by = c("deexposure_null" = "year")) |>
        rename(deexposure_null_gwl = gwl,
          deexposure_null_phase = phase) |>
        mutate(peak_year = peak_info$year,
          peak_gwl = peak_info$gwl)

      gc()

      saveRDS(result_with_gwl,
        file.path(out_dir, glue("{.group}_{.model}.rds")))
    }
  }
}

print("DONE: 13_Exposure_Times_Perturbed.R")
