# Ocean Accounts Maine - pilot web application

suppressPackageStartupMessages({
  library(oame)
  library(shiny)
  library(bslib)
  library(leaflet)
  library(dplyr)
  library(plotly)
  library(shinyWidgets)
  library(bsicons)
  library(scales)
})

OCEAN_ECON = oame::read_ocean_economy() 
DMR = oame::read_dmr_landings("modern") |>
  oame::prep_dmr_landings_county()
LABS = oame::read_labs()
LAUNCHES = oame::read_boat_launches()

filter_choices <- sort(unique(LABS$category))
source("moa_design.R")  # design colours (moa_colors) and theme (moa_theme)

# Map marker colours: the design's series colours, in order, one per category
pal <- colorFactor(moa_colors$series[seq_along(filter_choices)], domain = filter_choices)

# Key infrastructure layer list, used by the Map and Dashboard screens:
# one checkbox per research type, each with a dot in its map marker colour,
# so the list doubles as the map's colour key.
map_filter_input <- function(label = "Key infrastructure") {
  checkboxGroupInput(
    inputId = "map_filter",
    label = label,
    choiceNames = lapply(filter_choices, function(x) tagList(
      span(class = "moa-layer-name", x),
      span(class = "moa-dot", `aria-hidden` = "true",
           style = paste0("background-color:", pal(x)))
    )),
    choiceValues = filter_choices,
    selected = filter_choices,
    width = "100%"
  )
}

# Map legend overlay (bottom-right of the Map and Split maps): one row per
# research type with its marker colour. Static HTML, no server code needed.
map_legend <- function() {
  tags$aside(class = "moa-map-legend", `aria-label` = "Map legend",
             div(class = "moa-legend-title", "Legend"),
             lapply(filter_choices, function(x) div(class = "moa-legend-row",
                                                    span(class = "moa-dot", `aria-hidden` = "true",
                                                         style = paste0("background-color:", pal(x))),
                                                    x)))
}



ui <- page_fillable(
  theme = moa_theme,
  #includeCSS("www/additionalStyles.css"),
  tags$header(class = "moa-topbar d-flex justify-content-between align-items-center gap-4",
              # Logo links back to the landing page
              tags$a(class = "moa-logo", href = "https://noep.bigelow.org",
                     tags$img(src = "logo.svg", alt = "Maine Ocean Account home",
                              height = 36)),
              #div(
              #  class = "btn-group",
              #  role = "group",
              #  actionButton("left", "Map"),
              #  actionButton("middle", "Split"),
              #  actionButton("right", "Dashboard")
              #),
              radioGroupButtons(inputId="ui_select", label=NULL, choices=c("Map", "Split", "Dashboard"))
  ),
  padding = "1rem",
  gap = "1rem",
  uiOutput("ui_layout"),
  tags$footer(class = "moa-footer", "Maine Technology Institute")
)

server <- function(input, output, session) {
  
  output$ui_layout = renderUI({
    switch(input$ui_select,
           "Map" = {
             # Full-screen map with a floating layer panel (map wireframe)
             div(class = "moa-map-stage",
                 leafletOutput("research_map", height = "100%"),
                 tags$section(class = "moa-map-panel", `aria-label` = "Data layers",
                              h2(class = "moa-panel-title", "Data layers"),
                              map_filter_input("Key infrastructure")),
                 map_legend())
           },
           "Split" = {
             # Full-screen map with a floating data panel (split wireframe).
             # Every input and output keeps its original ID, so the server
             # code is unchanged.
             div(class = "moa-map-stage",
                 leafletOutput("research_map", height = "100%"),
                 tags$section(class = "moa-map-panel moa-data-panel", `aria-label` = "Data panel",
                              h2(class = "moa-panel-title", "Blue economy"),
                              navset_underline(
                                selected = "Chart",
                                nav_panel("Layers", map_filter_input("Key infrastructure")),
                                nav_panel("Chart",
                                          # Picks which chart shows; handled in the browser only
                                          selectInput("split_chart", "Chart contents", width = "100%",
                                                      choices = c("Blue economy", "Activity & leases")),
                                          conditionalPanel(
                                            "input.split_chart == 'Blue economy'",
                                            div(class = "moa-filters",
                                                selectInput("oe_var", "Measure", width = "180px",
                                                            choices = c("GDP" = "gdp",
                                                                        "Real GDP" = "rgdp",
                                                                        "Establishments" = "establishments",
                                                                        "Emplyment" = "employment",
                                                                        "Wages" = "wages"),
                                                            selected = "gdp"),
                                                selectInput("oe_area", "Area", width = "180px",
                                                            choices = unique(OCEAN_ECON$county),
                                                            selected = "Maine State")),
                                            plotlyOutput("ocean_econ_plot", height = "320px")
                                          ),
                                          conditionalPanel(
                                            "input.split_chart == 'Activity & leases'",
                                            div(class = "moa-filters",
                                                selectInput("dmrMapSpecies", "Species", width = "180px",
                                                            choices = unique(DMR$species),
                                                            selected = "Lobster American"),
                                                selectInput("dmrMapVariable", "Metric", width = "180px",
                                                            choices = c("Weight" = "weight", "Value" = "value",
                                                                        "Trips" = "trip_n", "Harvesters" = "harv_n"),
                                                            selected = "value")),
                                            plotlyOutput("dmr_timeseries", height = "320px")
                                          )
                                )
                              )
                 ),
                 map_legend())
           },
           "Dashboard" = {
             # Layout follows the dashboard wireframe:
             #   row 1: four headline numbers
             #   row 2: left (9/12) = two chart cards, benchmark, two bottom cards
             #          right (3/12) = Key infrastructure map, full height
             layout_column_wrap(
               width = 1, heights_equal = "row", fill = FALSE, gap = "1rem",
               
               # Row 1: headline numbers
               layout_columns(
                 fill = FALSE, gap = "1rem",
                 value_box(title = "Ocean economy GDP",     value = textOutput("gdp_val")),
                 value_box(title = "Total establishments",  value = textOutput("estab_val")),
                 value_box(title = "Total jobs",            value = textOutput("job_val")),
                 value_box(title = "Total wages",           value = textOutput("wage_val"))
               ),
               
               # Row 2: main area and map
               layout_columns(
                 col_widths = c(9, 3), gap = "1rem",
                 
                 # Left: stacked sections
                 layout_column_wrap(
                   width = 1, heights_equal = "row", fill = FALSE, gap = "1rem",
                   
                   # Two chart cards side by side
                   layout_columns(
                     col_widths = c(8, 4), fill = FALSE, gap = "1rem",
                     card(id = "blue_economy_card",
                          full_screen = TRUE,
                          card_header("Blue economy"),
                          card_body(
                            layout_columns(
                              col_widths = c(6, 6), fill = FALSE, gap = "0.75rem",
                              selectInput("oe_var", "Measure", width = "100%",
                                          choices = c("GDP" = "gdp",
                                                      "Real GDP" = "rgdp",
                                                      "Establishments" = "establishments",
                                                      "Emplyment" = "employment",
                                                      "Wages" = "wages"),
                                          selected = "gdp"),
                              selectInput("oe_area", "Area", width = "100%",
                                          choices = unique(OCEAN_ECON$county),
                                          selected = "Maine State")
                            ),
                            plotlyOutput("ocean_econ_plot")
                          )),
                     card(id = "activity_lease_card",
                          full_screen = TRUE,
                          card_header("Activity & leases"),
                          card_body(
                            layout_columns(
                              col_widths = c(6, 6), fill = FALSE, gap = "0.75rem",
                              selectInput("dmrMapSpecies", "Species", width = "100%",
                                          choices = unique(DMR$species),
                                          selected = "Lobster American"),
                              selectInput("dmrMapVariable", "Metric", width = "100%",
                                          choices = c("Weight" = "weight", "Value" = "value",
                                                      "Trips" = "trip_n", "Harvesters" = "harv_n"),
                                          selected = "value")
                            ),
                            plotlyOutput("dmr_timeseries")
                          ))
                   ),
                   
                   # Placeholder: benchmark table (needs new outputs; see list)
                   card(card_header("Benchmark")),
                   
                   # Two bottom cards
                   layout_columns(
                     col_widths = c(6, 6), fill = FALSE, gap = "1rem",
                     card(full_screen = TRUE,
                          card_header("Ecosystem Funding")),
                     # Placeholder: infrastructure summary (needs new outputs; see list)
                     card(card_header("Infrastructure"))
                   )
                 ),
                 
                 # Right: map, stretches to the height of the left column
                 card(full_screen = TRUE,
                      card_header("Key infrastructure"),
                      card_body(
                        map_filter_input("Research type"),
                        leafletOutput("research_map")
                      ))
               )
             )
           })
  })
  
  # Blue Economy Card
  ocean_econ_data = reactive({
    if (input$oe_area == "Maine State") {
      dplyr::filter(OCEAN_ECON, 
                    county %in% input$oe_area,
                    industry == "Total")
      #sector %in% input$oe_sector, 
      #!sector == "Ocean Economy")
    } else {
      dplyr::filter(OCEAN_ECON, 
                    county %in% input$oe_area)
    }
  })
  
  gdp = reactive({
    d = dplyr::filter(ocean_econ_data(), sector == "Ocean Economy", year == max(.data$year))
    max(d$gdp)
  })
  
  output$gdp_val = renderText(label_currency()(gdp()))
  
  total_establishments = reactive({
    d = dplyr::filter(ocean_econ_data(), sector == "Ocean Economy", year == max(year))
    max(d$establishments)
  })
  
  output$estab_val = renderText(label_comma()(total_establishments()))
  
  total_jobs = reactive({
    d = dplyr::filter(ocean_econ_data(), sector == "Ocean Economy", year == max(year))
    max(d$employment)
  })
  
  output$job_val = renderText(label_comma()(total_jobs()))
  
  total_wages = reactive({
    d = dplyr::filter(ocean_econ_data(), sector == "Ocean Economy", year == max(year))
    max(d$wages)
  })
  
  output$wage_val = renderText(label_currency()(total_wages()))
  
  output$ocean_econ_plot = renderPlotly({
    input$ui_select  # redraw on screen switch so the chart fits its new space
    moa_style_plotly(  # design colours, axes and legend (see moa_design.R)
      suppressWarnings(oame::plot_ocean_economy_i(ocean_econ_data(), y_var = input$oe_var))
    )
  })
  
  ## DMR Card
  
  landings_data = reactive({
    dplyr::filter(DMR, .data$species %in% input$dmrMapSpecies) |>
      oame::aggregate_dmr_landings_county()
    
  })
  
  output$dmr_timeseries = renderPlotly({
    input$ui_select  # redraw on screen switch so the chart fits its new space
    moa_style_plotly(  # design colours, axes and legend (see moa_design.R)
      oame::plot_landings_i(plot_data = landings_data(), varname = input$dmrMapVariable)
    )
  })
  
  ## Map
  
  mapdata = reactive({
    dplyr::filter(LABS, category %in% input$map_filter)
  })
  
  output$research_map = renderLeaflet({
    d <- mapdata()
    m <- oame::map_labs(d) |>
      clearMarkers() |>   # drop map_labs' default blue pins (keeps its OpenStreetMap tiles)
      # Zoom buttons top-right, clear of the layer panel. (No legend: the
      # coloured dots in the layer list are the colour key.)
      htmlwidgets::onRender("function(el, x) { this.zoomControl.setPosition('topright'); }")
    if (nrow(d) == 0) return(m)
    
    entry <- sprintf(
      '<b><a href="%s" target="_blank">%s</a></b><br>%s',
      d$website, htmltools::htmlEscape(d$name),
      htmltools::htmlEscape(d$address)
    )
    groups <- split(seq_len(nrow(d)), paste(d$lat, d$long))
    pts <- data.frame(
      lat   = sapply(groups, function(i) d$lat[i[1]]),
      long  = sapply(groups, function(i) d$long[i[1]]),
      type  = sapply(groups, function(i) d$category[i[1]]),
      popup = sapply(groups, function(i) paste(entry[i], collapse = "<hr>"))
    )
    
    m |>
      addCircleMarkers(
        lng = pts$long, lat = pts$lat, popup = pts$popup,
        radius = 7, weight = 1.5, color = "white", opacity = 1,
        fillColor = pal(pts$type), fillOpacity = 1
      )
  })
}

shinyApp(ui, server)