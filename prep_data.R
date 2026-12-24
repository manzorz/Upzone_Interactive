# ==============================================================================
# prep_data.R - Offline Data Prep for Posit Connect Cloud Deployment
# Run this locally on your pipeline output; do NOT source inside app.R.
# ==============================================================================
library(sf)
library(data.table)
library(rmapshaper)

input_rds  <- "C:/Users/gmann/Downloads/WA_GIS/Parcels_Fully_Masked.rds"
output_rds <- "data/wa_capacity_app.rds"

dir.create("data", showWarnings = FALSE, recursive = TRUE)

message("Loading masked parcel dataset...")
sf_obj <- readRDS(input_rds)

# Keep only columns used by filters, popups, and KPIs
keep_cols <- intersect(
  c(
    "COUNTY_READABLE", "hb1110_tier", "landuse_desc", "story_bin",
    "is_excluded_hazard", "near_tod_buffer", "near_transit_050",
    "calc_acres", "net_1337_add", "net_tod_add", "net_1110_add",
    "max_policy_net_add", "geometry"
  ),
  names(sf_obj)
)
sf_obj <- sf_obj[, keep_cols]

# Optional: drop zero-capacity excluded parcels if the app focuses on buildable headroom
# sf_obj <- sf_obj[sf_obj$max_policy_net_add > 0, ]

# Transform to WGS84 for Leaflet
if (st_crs(sf_obj) != st_crs(4326)) {
  sf_obj <- st_transform(sf_obj, 4326)
}

# Simplify geometry to cut bundle size & browser payload
message("Simplifying geometries...")
sf_obj <- st_make_valid(sf_obj)
sf_simp <- rmapshaper::ms_simplify(
  sf_obj,
  keep = 0.08,          # Tune between 0.05 (fast/coarse) and 0.20 (detailed)
  keep_shapes = TRUE
)

# Pre-compute county summary table for fast non-spatial overview
dt <- as.data.table(st_drop_geometry(sf_simp))
county_summary <- dt[, .(
  parcels            = .N,
  excluded_parcels   = sum(is_excluded_hazard %chin% TRUE | isTRUE(is_excluded_hazard), na.rm = TRUE),
  tod_parcels        = sum(near_tod_buffer %chin% TRUE | isTRUE(near_tod_buffer), na.rm = TRUE),
  net_tod_add        = sum(as.numeric(net_tod_add), na.rm = TRUE),
  net_1110_add       = sum(as.numeric(net_1110_add), na.rm = TRUE),
  net_1337_add       = sum(as.numeric(net_1337_add), na.rm = TRUE),
  max_policy_net_add = sum(as.numeric(max_policy_net_add), na.rm = TRUE)
), by = COUNTY_READABLE][order(-max_policy_net_add)]

# Normalize missing text fields for clean UI controls
sf_simp$COUNTY_READABLE <- as.character(sf_simp$COUNTY_READABLE)
sf_simp$COUNTY_READABLE[is.na(sf_simp$COUNTY_READABLE) | sf_simp$COUNTY_READABLE == ""] <- "Unknown"

sf_simp$story_bin <- as.character(sf_simp$story_bin)
sf_simp$story_bin[is.na(sf_simp$story_bin) | sf_simp$story_bin == ""] <- "0 Stories (No Net Add)"

bundle <- list(
  parcels        = sf_simp,
  county_summary = county_summary,
  updated_at     = Sys.Date()
)

saveRDS(bundle, output_rds, compress = "xz")
message(sprintf("Wrote %s (%.1f MB)", output_rds, file.info(output_rds)$size / 1e6))