# ==============================================================================
# prep_data.R - Offline Data Prep for Posit Connect Cloud Deployment
# Run this locally on your pipeline output; do NOT source inside app.R.
# ==============================================================================
library(sf)
library(data.table)
library(rmapshaper)

setwd("C:/Users/gmann/Repos/Upzone_Interactive")

rsconnect::writeManifest(
  appDir         = ".",
  appPrimaryDoc  = "app.R",
  appFiles       = c("app.R", "data/wa_capacity_app.rds")
)

input_rds  <- "C:/Users/gmann/Downloads/WA_GIS/Parcels_Fully_Masked.rds"
output_rds <- "data/wa_capacity_app.rds"

dir.create("data", showWarnings = FALSE, recursive = TRUE)

message("Loading masked parcel dataset...")
sf_obj <- readRDS(input_rds)
str(sf_obj, max.level = 1)
print(class(sf_obj))
if (inherits(sf_obj, "sf")) {
  print(table(st_geometry_type(sf_obj), useNA = "ifany"))
  print(sum(st_is_empty(sf_obj)))
}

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

# If the RDS saved a data.table / data.frame instead of sf, coerce it
if (!inherits(sf_obj, "sf")) {
  geom_col <- intersect(c("geometry", "geom", "Shape", "SHAPE"), names(sf_obj))
  stopifnot("RDS is not an sf object and has no recognized geometry column." = length(geom_col) > 0)
  sf_obj <- st_as_sf(sf_obj, sf_column_name = geom_col[1])
}

# Drop empty geometries first
sf_obj <- sf_obj[!st_is_empty(sf_obj), ]

# Fix invalid geometries
sf_obj <- suppressWarnings(st_make_valid(sf_obj))
sf_obj <- sf_obj[!st_is_empty(sf_obj), ]

# Extract polygon parts only if collections exist
gtypes <- as.character(st_geometry_type(sf_obj))
if (any(gtypes %in% c("GEOMETRYCOLLECTION", "GEOMETRY"))) {
  idx_gc <- which(gtypes %in% c("GEOMETRYCOLLECTION", "GEOMETRY"))
  extracted <- suppressWarnings(st_collection_extract(sf_obj[idx_gc, ], "POLYGON"))
  # Keep only rows that actually yielded polygons
  extracted <- extracted[!st_is_empty(extracted), ]
  sf_obj <- rbind(sf_obj[-idx_gc, ], extracted)
}

# Normalize to MULTIPOLYGON without dropping valid polygons
sf_obj <- sf_obj[as.character(st_geometry_type(sf_obj)) %in% c("POLYGON", "MULTIPOLYGON"), ]
sf_obj <- suppressWarnings(st_cast(sf_obj, "MULTIPOLYGON", warn = FALSE))
sf_obj <- sf_obj[!st_is_empty(sf_obj), ]

stopifnot("No valid polygons remaining after geometry cleanup." = nrow(sf_obj) > 0)

# Simplify in US-feet CRS before WGS84
if (st_crs(sf_obj) != st_crs(2927)) {
  sf_obj <- st_transform(sf_obj, 2927)
}
sf_simp <- suppressWarnings(st_simplify(sf_obj, preserveTopology = TRUE, dTolerance = 15))
sf_simp <- suppressWarnings(st_make_valid(sf_simp))
sf_simp <- st_transform(sf_simp, 4326)

# Pre-compute county summary table for fast non-spatial overview
dt <- as.data.table(st_drop_geometry(sf_simp))
county_summary <- dt[, .(
  parcels            = .N,
  excluded_parcels   = sum(as.logical(is_excluded_hazard), na.rm = TRUE),
  tod_parcels        = sum(as.logical(near_tod_buffer), na.rm = TRUE),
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