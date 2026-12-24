# ==============================================================================
# app.R - Interactive WA Housing Capacity & Hazard Mask Explorer
# ==============================================================================
library(shiny)
library(bslib)
library(leaflet)
library(sf)
library(data.table)
library(DT)

data_path <- file.path("data", "wa_capacity_app.rds")
stopifnot("Missing data/wa_capacity_app.rds. Run prep_data.R before deploying." = file.exists(data_path))

bundle         <- readRDS(data_path)
parcels_all    <- bundle$parcels
county_summary <- as.data.table(bundle$county_summary)
updated_at     <- bundle$updated_at

counties_vec <- sort(unique(parcels_all$COUNTY_READABLE))
tiers_vec    <- sort(unique(na.omit(as.character(parcels_all$hb1110_tier))))
story_levels <- c(
  "0 Stories (No Net Add)", "2 Stories", "3-4 Stories",
  "5-6 Stories", "6-9 Stories", "10-15 Stories", "20+ Stories"
)

ui <- page_sidebar(
  title = "WA Housing Capacity & Hazard Mask Explorer",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  sidebar = sidebar(
    width = 300,
    selectInput(
      "county",
      "County",
      choices  = c("All Counties" = "ALL", counties_vec),
      selected = if ("King" %in% counties_vec) "King" else "ALL"
    ),
    selectInput(
      "policy_metric",
      "Capacity Metric",
      choices = c(
        "Max Policy Net Add" = "max_policy_net_add",
        "TOD Net Add"        = "net_tod_add",
        "HB 1110 Net Add"    = "net_1110_add",
        "HB 1337 Net Add"    = "net_1337_add"
      ),
      selected = "max_policy_net_add"
    ),
    checkboxGroupInput(
      "hb1110_tier",
      "HB 1110 Tier",
      choices  = tiers_vec,
      selected = tiers_vec
    ),
    checkboxInput("only_nonzero", "Only parcels with net unit additions (> 0)", value = TRUE),
    checkboxInput("exclude_hazards", "Exclude hazard-masked parcels", value = TRUE),
    checkboxInput("tod_only", "TOD buffer parcels only", value = FALSE),
    hr(),
    downloadButton("download_csv", "Download Filtered CSV", class = "btn-primary w-100"),
    tags$small(
      class = "text-muted mt-2 d-block",
      paste("Data vintage:", format(updated_at, "%Y-%m-%d"))
    )
  ),
  layout_columns(
    fill = FALSE,
    value_box("Filtered Parcels", textOutput("kpi_parcels"), theme = "primary"),
    value_box("Selected Net Units", textOutput("kpi_units"), theme = "success"),
    value_box("TOD Share", textOutput("kpi_tod_pct"), theme = "info")
  ),
  navset_card_tab(
    full_screen = TRUE,
    nav_panel(
      "Interactive Map",
      leafletOutput("map", height = "620px")
    ),
    nav_panel(
      "County Summary",
      DTOutput("county_table")
    ),
    nav_panel(
      "Parcel Table (Top 500)",
      DTOutput("parcel_table")
    )
  )
)

server <- function(input, output, session) {
  filtered_sf <- reactive({
    df <- parcels_all
    
    if (!identical(input$county, "ALL")) {
      df <- df[df$COUNTY_READABLE == input$county, ]
    }
    if (length(input$hb1110_tier) > 0) {
      df <- df[df$hb1110_tier %in% input$hb1110_tier, ]
    }
    if (isTRUE(input$exclude_hazards) && "is_excluded_hazard" %in% names(df)) {
      excl <- suppressWarnings(as.logical(df$is_excluded_hazard))
      df <- df[is.na(excl) | !excl, ]
    }
    if (isTRUE(input$tod_only) && "near_tod_buffer" %in% names(df)) {
      df <- df[df$near_tod_buffer %in% TRUE, ]
    }
    
    metric_vals <- suppressWarnings(as.numeric(df[[input$policy_metric]]))
    metric_vals[is.na(metric_vals)] <- 0
    if (isTRUE(input$only_nonzero)) {
      df <- df[metric_vals > 0, ]
    }
    
    # Guard browser rendering if a user selects "All Counties" with dense polygons
    if (nrow(df) > 25000) {
      ord <- order(suppressWarnings(as.numeric(df[[input$policy_metric]])), decreasing = TRUE)
      df  <- df[ord[seq_len(25000)], ]
    }
    df
  })
  
  output$kpi_parcels <- renderText({
    format(nrow(filtered_sf()), big.mark = ",")
  })
  
  output$kpi_units <- renderText({
    df <- filtered_sf()
    vals <- suppressWarnings(as.numeric(df[[input$policy_metric]]))
    format(round(sum(vals, na.rm = TRUE)), big.mark = ",")
  })
  
  output$kpi_tod_pct <- renderText({
    df <- filtered_sf()
    if (nrow(df) == 0) return("0.0%")
    pct <- 100 * mean(df$near_tod_buffer %in% TRUE, na.rm = TRUE)
    sprintf("%.1f%%", pct)
  })
  
  output$map <- renderLeaflet({
    leaflet() |>
      addTiles(
        urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
        attribution = "&copy; <a href='https://www.openstreetmap.org/copyright'>OpenStreetMap</a> contributors"
      ) |>
      setView(lng = -122.3321, lat = 47.6062, zoom = 10)
  })
  
  observe({
    df <- filtered_sf()
    proxy <- leafletProxy("map", data = df) |> clearShapes() |> clearControls()
    
    if (nrow(df) == 0) return()
    
    vals <- suppressWarnings(as.numeric(df[[input$policy_metric]]))
    vals[is.na(vals)] <- 0
    
    pal <- colorNumeric(
      palette = "YlGnBu",
      domain  = range(vals, na.rm = TRUE),
      na.color = "#cccccc"
    )
    
    popup_txt <- sprintf(
      "<strong>County:</strong> %s<br/><strong>Tier:</strong> %s<br/><strong>Land Use:</strong> %s<br/><strong>Selected Net Units:</strong> %s<br/><strong>Story Bin:</strong> %s",
      df$COUNTY_READABLE,
      df$hb1110_tier,
      df$landuse_desc,
      format(round(vals), big.mark = ","),
      df$story_bin
    )
    
    proxy |>
      addPolygons(
        fillColor   = ~pal(vals),
        fillOpacity = 0.72,
        color       = "#333333",
        weight      = 0.3,
        popup       = popup_txt
      ) |>
      addLegend(
        pal      = pal,
        values   = vals,
        opacity  = 0.8,
        title    = "Net Units",
        position = "bottomright"
      )
    
    bb <- as.numeric(st_bbox(df))
    if (all(is.finite(bb))) {
      proxy |> fitBounds(bb[1], bb[2], bb[3], bb[4])
    }
  })
  
  output$county_table <- renderDT({
    tab <- if (identical(input$county, "ALL")) {
      county_summary
    } else {
      county_summary[COUNTY_READABLE == input$county]
    }
    datatable(tab, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE))
  })
  
  output$parcel_table <- renderDT({
    df <- filtered_sf()
    dt <- as.data.table(st_drop_geometry(df))
    if (nrow(dt) > 500) dt <- dt[seq_len(500)]
    datatable(dt, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE))
  })
  
  output$download_csv <- downloadHandler(
    filename = function() {
      sprintf("wa_housing_capacity_%s_%s.csv", input$county, Sys.Date())
    },
    content = function(file) {
      dt <- as.data.table(st_drop_geometry(filtered_sf()))
      fwrite(dt, file)
    }
  )
}

shinyApp(ui, server)