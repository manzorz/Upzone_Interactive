# WA Housing Capacity & Hazard Mask Explorer

Interactive R Shiny application for exploring Washington State housing capacity estimates
(E2SSB 5466 / HB 1491 TOD buffers, HB 1110 middle housing, and HB 1337 ADU baselines)
after wetlands, parks, and FEMA flood-zone masking.

## Local Data Preparation (Not Deployed)
1. Generate `Parcels_Fully_Masked.rds` from your GIS pipeline.
2. Run `Rscript prep_data.R` to create a simplified `EPSG:4326` extract at `data/wa_capacity_app.rds`.

## Dependencies
- `shiny`, `bslib`, `leaflet`, `sf`, `data.table`, `DT`
- Local prep only: `rmapshaper`

## Deploying to Posit Connect Cloud
1. Push this repository to GitHub (public repo for free-tier Connect Cloud).
2. In RStudio, generate a reproducible manifest:
   ```r
   rsconnect::writeManifest(appDir = ".", appPrimaryDoc = "app.R")
   ```
3. Commit `manifest.json` (and `data/wa_capacity_app.rds` if under bundle limits).
4. Connect the GitHub repo in Posit Connect Cloud and publish `app.R`.