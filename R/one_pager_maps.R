# one_pager_maps.R
#
# Draws the locator map for each one-page district profile and saves it to
# template_one_pager/maps/<house>__<district>.png. Run from the school_profiles
# project root, after lege_profiles has rebuilt data/electeds_with_sf_2024.rda.
#
# The map is a simple locator: Assembly district outlines as the backdrop,
# Milwaukee city limits in orange, the district filled in dark green. The
# frame uses the same margin rule as template_report.qmd (half the district's
# approximate width).
#
# Usage:
#   source("R/one_pager_maps.R")            # all districts
#   make_map(1)                              # one row of leges_sf

library(tidyverse)
library(sf)

leges_sf <- read_rds("data/electeds_with_sf_2024.rda")

backdrop <- leges_sf |> filter(house == "Assembly") |> st_geometry()
mke_city <- leges_sf |> filter(house == "City of Milwaukee") |> st_geometry()

out_dir <- "template_one_pager/maps"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

map_file <- function(house, district) {
  file.path(out_dir, paste0(house, "__", district, ".png"))
}

make_map <- function(i, w = 4, h = 3) {
  this <- leges_sf[i, ]
  dist <- st_geometry(this)

  bb <- st_bbox(st_buffer(dist, sqrt(as.numeric(st_area(dist))) * .5))

  # widen the frame to the image's aspect ratio so nothing is stretched
  bw <- bb["xmax"] - bb["xmin"]; bh <- bb["ymax"] - bb["ymin"]
  if (bw / bh < w / h) {
    add <- (bh * w / h - bw) / 2
    bb["xmin"] <- bb["xmin"] - add; bb["xmax"] <- bb["xmax"] + add
  } else {
    add <- (bw * h / w - bh) / 2
    bb["ymin"] <- bb["ymin"] - add; bb["ymax"] <- bb["ymax"] + add
  }

  png(map_file(this$house, this$district), width = w, height = h,
      units = "in", res = 300, bg = "#eeedeb")
  par(mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i")
  plot(backdrop, col = "#ffffff", border = "#c9c9c4", lwd = .6,
       xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")])
  plot(dist, col = adjustcolor("#395549", .85), border = "#395549",
       lwd = 2, add = TRUE)
  plot(mke_city, col = NA, border = "#ed902d", lwd = 2, add = TRUE)
  invisible(dev.off())
}

if (!exists("one_pager_maps_skip_all")) {
  walk(1:nrow(leges_sf), make_map)
}
