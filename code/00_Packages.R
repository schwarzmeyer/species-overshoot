if (!requireNamespace("pacman", quietly = TRUE)) {
       install.packages("pacman")
}

library(pacman)


p_load(
       here,
       scales,
       tictoc,
       glue,
       zoo,
       rnaturalearth,
       exactextractr,
       pbmcapply,
       rphylopic,
       readxl,
       viridis,
       colorspace,
       ggdist,
       cowplot,
       patchwork,
       tidyterra,
       terra,
       sf,
       tidyverse,
       rstatix,
       furrr,
       ggtext,
       ggh4x,
       writexl,
       ggdensity
)

gc()
