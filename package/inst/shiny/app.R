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
  library(DT)
  library(scales)
})

OCEAN_ECON = oame::read_ocean_economy() 
DMR = oame::read_dmr_landings("modern") |>
  oame::prep_dmr_landings_county()
ANCHORS = oame::read_anchors()
LAUNCHES = oame::read_boat_launches()
AQUA = oame::read_aquaculture()   # DMR aquaculture leases, lease applications and LPA sites

# Popup text for one aquaculture site, skipping any missing details
aqua_popup <- function(category, site_id, species, waterbody, town, type, acres, url) {
  esc <- function(x) ifelse(is.na(x) | x == "", NA, htmltools::htmlEscape(x))
  place <- ifelse(is.na(esc(waterbody)), esc(town),
                  ifelse(is.na(esc(town)), esc(waterbody), paste0(esc(waterbody), ", ", esc(town))))
  size <- ifelse(is.na(acres), NA, paste(format(round(acres, 1), nsmall = 1), "acres"))
  link_text <- ifelse(category == "Lease application", "Application details", "Lease decision")
  link <- ifelse(is.na(url) | url == "", NA,
                 sprintf('<a href="%s" target="_blank">%s</a>', url, link_text))
  lines <- cbind(paste0("<b>", esc(category), " ", esc(site_id), "</b>"),
                 esc(species), place, paste(na.omit(c(esc(type), size)), collapse = " · "), link)
  apply(lines, 1, function(r) paste(r[!is.na(r) & r != ""], collapse = "<br>"))
}

# What each chart shows and where its data comes from: used by the Split
# screen's Details tab and the source line under each chart. Years are read
# from the data, so they stay correct when the data is updated.
year_span <- function(y) {
  y <- suppressWarnings(as.numeric(y))
  if (all(is.na(y))) return(NA_character_)
  paste0(min(y, na.rm = TRUE), "\u2013", max(y, na.rm = TRUE))
}
CHART_DETAILS <- list(
  "Blue economy" = list(
    what   = "GDP, real GDP, establishments, employment and wages for Maine's ocean economy sectors, statewide and by county.",
    source = "U.S. Bureau of Economic Analysis (BEA) and U.S. Bureau of Labor Statistics (BLS)",
    years  = year_span(OCEAN_ECON$year)),
  "Activity & leases" = list(
    what   = "Commercial landings by species and county: weight, value, number of trips and number of harvesters.",
    source = "Maine Department of Marine Resources (DMR)",
    years  = year_span(DMR$year))
)

# Display names for the chart filters' values, used in the summary line
OE_MEASURES <- c("GDP" = "gdp", "Real GDP" = "rgdp", "Establishments" = "establishments",
                 "Employment" = "employment", "Wages" = "wages")
DMR_METRICS <- c("Weight" = "weight", "Value" = "value", "Trips" = "trip_n",
                 "Harvesters" = "harv_n")
label_of <- function(value, lookup) {
  hit <- names(lookup)[match(value, lookup)]
  if (length(hit) == 0 || is.na(hit)) value else hit
}

# One chart's details, as a short labelled list
chart_details <- function(name) {
  d <- CHART_DETAILS[[name]]
  tags$dl(class = "moa-details",
          tags$dt("Shows"),   tags$dd(d$what),
          tags$dt("Source"),  tags$dd(d$source),
          if (!is.na(d$years)) tagList(tags$dt("Years"), tags$dd(d$years)))
}

# One-line source note under a chart
chart_source <- function(name) {
  p(class = "moa-source", paste0("Source: ", CHART_DETAILS[[name]]$source, "."))
}

# Pick the first of several possible column names (any capitalisation), so
# small naming differences in ANCHORS (e.g. "Town" vs "town") don't matter.
pick_col <- function(x, candidates) {
  hit <- match(tolower(candidates), tolower(names(x)))
  hit <- hit[!is.na(hit)]
  if (length(hit) == 0) return(rep(NA_character_, nrow(x)))
  x[[hit[1]]]
}

# Ecosystem Anchors in a standard shape for the map and the table.
# V1: one layer, no sub-categories. Investment organizations are left out
# (investment data has its own pillar), in case the list still has any.
anchor_type <- pick_col(ANCHORS, c("Type (internal, not shown)", "category", "type", "sector"))
ANCHOR_SITES <- dplyr::tibble(
  category = "Ecosystem Anchors",
  name     = pick_col(ANCHORS, c("Name", "organization", "org_name")),
  town     = pick_col(ANCHORS, c("Town", "City", "Municipality")),
  county   = pick_col(ANCHORS, c("County")),
  website  = pick_col(ANCHORS, c("Website", "URL", "web")),
  lat      = as.numeric(pick_col(ANCHORS, c("lat", "latitude", "y"))),
  long     = as.numeric(pick_col(ANCHORS, c("long", "lon", "lng", "longitude", "x")))
) |>
  dplyr::filter(is.na(anchor_type) | !grepl("investment", anchor_type, ignore.case = TRUE),
                !is.na(lat), !is.na(long))

# Popup for one anchor: Name (bold), Town and County, and a Website link.
# No descriptions in V1; each organization's website describes it.
anchor_popup <- function(name, town, county, website) {
  esc <- function(x) ifelse(is.na(x) | x == "", NA, htmltools::htmlEscape(x))
  county <- ifelse(is.na(county) | grepl("county$", county, ignore.case = TRUE),
                   county, paste(county, "County"))
  place <- ifelse(is.na(esc(town)), esc(county),
                  ifelse(is.na(esc(county)), esc(town), paste0(esc(town), ", ", esc(county))))
  link <- ifelse(is.na(website) | website == "", NA,
                 sprintf('<a href="%s" target="_blank" rel="noopener">Website</a>',
                         htmltools::htmlEscape(website, attribute = TRUE)))
  lines <- cbind(paste0("<b>", esc(name), "</b>"), place, link)
  apply(lines, 1, function(r) paste(r[!is.na(r) & r != ""], collapse = "<br>"))
}

# Every site shown on the maps, in one table: Ecosystem Anchors plus DMR
# aquaculture leases, lease applications and LPA sites. Each row carries
# its own popup text.
MAP_SITES <- dplyr::bind_rows(
  ANCHOR_SITES |>
    dplyr::mutate(popup = anchor_popup(name, town, county, website)) |>
    dplyr::select(category, name, lat, long, popup),
  AQUA |>
    dplyr::rowwise() |>
    dplyr::mutate(popup = aqua_popup(category, site_id, species, waterbody,
                                     town, type, acres, url)) |>
    dplyr::ungroup() |>
    dplyr::transmute(category, name = site_id, lat, long, popup)
)

# Map categories: Ecosystem Anchors first, then aquaculture
filter_choices <- c("Ecosystem Anchors", unique(AQUA$category))
source("moa_design.R")  # design colours (moa_colors) and theme (moa_theme)

# Map marker colours: Ecosystem Anchors use the design's map marker colour
# (#446C7C); aquaculture layers take the next series colours in order
pal <- colorFactor(c(moa_colors$map_marker,
                     moa_colors$series[seq_along(filter_choices)[-1]]),
                   domain = filter_choices, ordered = TRUE)

# Map layer groups, in the order they appear in the layer list. Each group
# becomes its own checkbox list with its own input ID.
map_groups <- list(
  list(id = "map_filter_infra", title = "Key infrastructure",
       choices = "Ecosystem Anchors"),
  list(id = "map_filter_aqua", title = "Aquaculture",
       choices = unique(AQUA$category))
)

# Text for the (i) tooltip next to each map layer
layer_info <- c(
  "Ecosystem Anchors" = "Organizations that anchor Maine's blue economy through research, industry, government, and business support.",
  "Aquaculture lease" = "Active standard and experimental aquaculture leases, and leases with a renewal pending (Maine DMR). Each dot marks a point inside the lease.",
  "Lease application" = "New aquaculture lease applications that Maine DMR is reviewing. Each dot marks a point inside the proposed lease.",
  "LPA site"          = "Active Limited Purpose Aquaculture (LPA) licenses from Maine DMR: small sites mapped at their center point."
)

# One layer's label: name, colour dot (its map marker colour) and an (i)
# tooltip. Clicking the (i) shows the tooltip without ticking the box.
layer_label <- function(x) {
  info <- layer_info[x]
  tagList(
    span(class = "moa-layer-name", x),
    span(class = "moa-dot", `aria-hidden` = "true",
         style = paste0("background-color:", pal(x))),
    if (!is.na(info)) tooltip(
      span(class = "moa-info", onclick = "event.preventDefault();",
           bs_icon("info-circle", a11y = "sem", title = paste("About", x))),
      info, placement = "right")
  )
}

# The map layer list, used by the Map, Split and Dashboard screens: one
# collapsible section per group, each a checkbox list. The colour dots double
# as the map's colour key.
map_filter_input <- function(selected = filter_choices) {
  tagList(lapply(map_groups, function(g) {
    tags$details(class = "moa-layer-group", open = NA,
                 tags$summary(g$title),
                 checkboxGroupInput(
                   inputId = g$id,
                   label = span(class = "visually-hidden", g$title),  # for screen readers
                   choiceNames = lapply(g$choices, layer_label),
                   choiceValues = g$choices,
                   selected = intersect(g$choices, selected),
                   width = "100%"
                 ))
  }))
}

# Header for the floating panel on the Map and Split screens: the title
# (with an optional count of the ticked layers),
# an expand button that opens the Dashboard, and a hide button. Hiding the
# panel shows a small "Show panel" button in its place; keyboard focus moves
# between the two so it is never lost.
panel_header <- function(title, count = FALSE) {
  div(class = "moa-panel-head",
      h2(class = "moa-panel-title", title,
         # optional badge counting the ticked layers (Map screen)
         if (count) span(class = "moa-count",
                         textOutput("layer_count", inline = TRUE),
                         span(class = "visually-hidden", "layers shown"))),
      tags$button(type = "button", class = "moa-icon-btn",
                  `aria-label` = "Open in Dashboard", title = "Open in Dashboard",
                  onclick = "moaOpenDashboard()",
                  bs_icon("arrows-angle-expand", a11y = "deco")),
      tags$button(type = "button", class = "moa-icon-btn moa-panel-hide",
                  `aria-label` = "Hide panel", title = "Hide panel",
                  onclick = "moaTogglePanel(this, false)",
                  bs_icon("x-lg", a11y = "deco")))
}

# "Show panel" button, shown only while the panel is hidden
panel_show_button <- function() {
  tags$button(type = "button", class = "moa-panel-show", hidden = NA,
              onclick = "moaTogglePanel(this, true)",
              bs_icon("layout-sidebar", a11y = "deco"), "Show panel")
}

# Map tools: two small floating groups down the right side of the Map and
# Split maps. Zoom and Table work; the others are shown as "coming soon"
# (greyed out and announced as unavailable) until they are built.
map_tools <- function() {
  tool <- function(icon, label, onclick = NULL, soon = FALSE, ...) {
    tags$button(type = "button", class = "moa-tool",
                class = if (soon) "moa-tool-soon",
                `aria-label` = if (soon) paste(label, "(coming soon)") else label,
                title = if (soon) paste(label, "(coming soon)") else label,
                `aria-disabled` = if (soon) "true",
                onclick = onclick, ...,
                bs_icon(icon, a11y = "deco"))
  }
  div(class = "moa-tools",
      div(class = "moa-tool-group", role = "group", `aria-label` = "Zoom",
          tool("plus-lg", "Zoom in",  onclick = "moaZoom(1)"),
          tool("dash-lg", "Zoom out", onclick = "moaZoom(-1)")),
      div(class = "moa-tool-group", role = "group", `aria-label` = "Map tools",
          tool("rulers",      "Measure",        soon = TRUE),
          tool("printer",     "Print",          soon = TRUE),
          tool("table",       "Table",          onclick = "moaToggleTable()",
               class = "moa-table-tool", `aria-expanded` = "false",
               `aria-controls` = "moa_table_panel"),
          tool("plus-circle", "Add layer",      soon = TRUE),
          tool("download",    "Download data",  soon = TRUE)))
}

# Header for a Dashboard tile: the title and one button.
#   action = "expand": expands the tile in place (full width and taller,
#                      pushing the other tiles down); click again to restore
#   action = "map":    opens the Map screen (Key infrastructure tile)
tile_header <- function(title, action = c("expand", "map")) {
  action <- match.arg(action)
  btn <- if (action == "expand") {
    tags$button(type = "button", class = "moa-icon-btn moa-tile-toggle",
                `aria-expanded` = "false", `aria-label` = paste("Expand", title),
                title = "Expand", `data-title` = title,
                onclick = "moaToggleTile(this)",
                span(class = "moa-when-collapsed", bs_icon("arrows-angle-expand", a11y = "deco")),
                span(class = "moa-when-expanded", bs_icon("arrows-angle-contract", a11y = "deco")))
  } else {
    tags$button(type = "button", class = "moa-icon-btn",
                `aria-label` = "Open in Map", title = "Open in Map",
                onclick = "moaOpenScreen('Map')",
                bs_icon("arrows-angle-expand", a11y = "deco"))
  }
  card_header(class = "moa-tile-head", span(class = "moa-tile-title", title), btn)
}

# Map legend overlay (bottom-right of the Map and Split maps): one row per
# layer with its marker colour. Static HTML, no server code needed.
map_legend <- function() {
  tags$aside(class = "moa-map-legend", `aria-label` = "Map legend",
             div(class = "moa-legend-title", "Legend"),
             lapply(filter_choices, function(x) div(class = "moa-legend-row",
                                                    span(class = "moa-dot", `aria-hidden` = "true",
                                                         style = paste0("background-color:", pal(x))),
                                                    x)))
}

# Attribute table that slides up over the bottom of the map (Map and Split
# screens). Hidden until the "Table" button is pressed. The tabs pick which
# group of sites to list; only layers ticked in the layer list are shown.
site_table_dock <- function() {
  div(class = "moa-table-dock",
      tags$button(
        type = "button", class = "moa-table-toggle",
        id = "moa_table_toggle",
        `aria-expanded` = "false", `aria-controls` = "moa_table_panel",
        # Show or hide the table (moaToggleTable, defined with the other
        # page scripts; the map tools' Table button uses it too)
        onclick = "moaToggleTable()",
        bs_icon("table", a11y = "deco"), "Table",
        span(class = "moa-chevron", `aria-hidden` = "true")),
      tags$section(
        id = "moa_table_panel", class = "moa-table-panel", hidden = NA,
        `aria-label` = "Attribute table",
        navset_underline(
          id = "table_tab",
          nav_panel("Aquaculture", value = "aqua"),
          nav_panel("Ecosystem Anchors", value = "infra")),
        DTOutput("site_table")))
}



# The screens, the views and the share-link format. A link such as
#   ?screen=Split&view=blue-economy&layers=Ecosystem%20Anchors,LPA%20site
# reopens that screen and view with those map layers ticked.
SCREENS <- c("Map", "Split", "Dashboard")
VIEWS <- c("Blue economy" = "blue-economy")   # add more views here

# Read a share link's settings, falling back to the defaults
read_share_query <- function(query_string) {
  q <- parseQueryString(query_string %||% "")
  layers <- if (is.null(q$layers)) filter_choices
  else intersect(strsplit(q$layers, ",", fixed = TRUE)[[1]], filter_choices)
  list(screen = if (isTRUE(q$screen %in% SCREENS)) q$screen else "Map",
       view   = if (isTRUE(q$view %in% VIEWS)) q$view else unname(VIEWS[1]),
       layers = layers)
}

# Share button: copies the page address (kept up to date by the server, see
# "Share link" below) and says "Link copied". If the browser blocks the
# clipboard, it shows the link to copy by hand instead.
share_js <- tags$script(HTML("
  // Floating panel: hide it (show = false) or bring it back (show = true)
  function moaTogglePanel(btn, show) {
    var stage = btn.closest('.moa-map-stage');
    var panel = stage.querySelector('.moa-map-panel');
    var opener = stage.querySelector('.moa-panel-show');
    panel.hidden = !show;
    opener.hidden = show;
    // keep keyboard focus on a visible control
    (show ? panel.querySelector('.moa-panel-hide') : opener).focus();
    window.dispatchEvent(new Event('resize'));   // let the table resize to the new space
  }

  // Map tools: zoom the map on this screen in (+1) or out (-1)
  function moaZoom(step) {
    var w = HTMLWidgets.find('#research_map');
    if (w && w.getMap()) step > 0 ? w.getMap().zoomIn() : w.getMap().zoomOut();
  }

  // Show or hide the attribute table. Both Table buttons (the pill under the
  // map and the map tool) stay in step. The 'shown'/'hidden' event tells
  // Shiny to start (or pause) drawing the table; the resize event lets the
  // table size its columns to fit.
  function moaToggleTable() {
    var p = document.getElementById('moa_table_panel');
    if (!p) return;
    var opening = p.hidden;
    p.hidden = !opening;
    document.querySelectorAll('#moa_table_toggle, .moa-table-tool').forEach(function(b) {
      b.setAttribute('aria-expanded', opening);
    });
    $(p).trigger(opening ? 'shown' : 'hidden');
    window.dispatchEvent(new Event('resize'));
  }

  // Switch the top bar to another screen ('Map', 'Split' or 'Dashboard')
  function moaOpenScreen(name) {
    var input = document.querySelector('.moa-topbar input[value=\"' + name + '\"]');
    if (input) input.click();
  }
  // Floating panel's expand button
  function moaOpenDashboard() { moaOpenScreen('Dashboard'); }

  // Dashboard tile: expand it in place (full width, taller, other tiles
  // move down) or put it back. The resize event lets the chart redraw at
  // its new size; the tile is then scrolled into view.
  function moaToggleTile(btn) {
    var card = btn.closest('.card');
    var expanded = card.classList.toggle('moa-tile-expanded');
    var title = btn.getAttribute('data-title');
    btn.setAttribute('aria-expanded', expanded);
    btn.setAttribute('aria-label', (expanded ? 'Collapse ' : 'Expand ') + title);
    btn.title = expanded ? 'Collapse' : 'Expand';
    window.dispatchEvent(new Event('resize'));
    if (expanded) card.scrollIntoView({behavior: 'smooth', block: 'nearest'});
  }

  function moaShare(btn) {
    var url = window.location.href;
    var note = document.getElementById('moa_share_note');
    var done = function() {
      note.textContent = 'Link copied';
      note.classList.add('show');
      clearTimeout(note._t);
      note._t = setTimeout(function() { note.classList.remove('show'); note.textContent = ''; }, 2500);
    };
    if (navigator.clipboard && window.isSecureContext) {
      navigator.clipboard.writeText(url).then(done, function() { window.prompt('Copy this link:', url); });
    } else {
      window.prompt('Copy this link:', url);
    }
  }"))

ui <- function(request) {
  start <- read_share_query(request$QUERY_STRING)
  page_fillable(
    theme = moa_theme,
    tags$head(share_js),
    tags$header(class = "moa-topbar d-flex justify-content-between align-items-center gap-4",
                # Logo links back to the landing page
                tags$a(class = "moa-logo", href = "https://noep.bigelow.org",
                       tags$img(src = "logo.svg", alt = "Maine Ocean Account home", height = 36)),
                div(class = "moa-topbar-right d-flex align-items-center gap-3",
                    # Views: which set of data the screens show (Blue economy only for now)
                    div(class = "moa-select-2line moa-views",
                        selectInput("view", "Views", choices = VIEWS, selected = start$view,
                                    width = "232px")),
                    # Screen switch
                    div(role = "group", `aria-label` = "Screen",
                        radioGroupButtons(inputId = "ui_select", label = NULL,
                                          choices = SCREENS, selected = start$screen)),
                    # Share: the one primary button on every screen
                    tags$button(type = "button", class = "btn btn-primary moa-share",
                                onclick = "moaShare(this)",
                                bs_icon("share", a11y = "deco"), "Share"),
                    span(id = "moa_share_note", class = "moa-share-note", role = "status",
                         `aria-live` = "polite")
                )
    ),
    padding = "1rem",
    gap = "1rem",
    uiOutput("ui_layout"),
    tags$footer(class = "moa-footer", "Maine Technology Institute")
  )
}

server <- function(input, output, session) {
  
  ## Map layers and share link
  
  # Ticked map layers, kept across screen switches. Starts from the share
  # link's layers (all layers if none), then follows the checkboxes.
  start <- read_share_query(isolate(session$clientData$url_search))
  layer_state <- reactiveVal(start$layers)
  lapply(map_groups, function(g) {
    observeEvent(input[[g$id]], ignoreNULL = FALSE, ignoreInit = TRUE, {
      # replace this group's layers with what is ticked now
      layer_state(c(setdiff(layer_state(), g$choices), input[[g$id]]))
    })
  })
  
  # Count badge (Map panel title, Split screen's Layers tab): how many layers are ticked
  output$layer_count <- renderText(length(intersect(filter_choices, layer_state())))
  
  # Share link: keep the address bar in step with the screen, view and
  # layers, so Share (and a reload) brings back the same view
  observe({
    req(input$ui_select, input$view)
    layers <- intersect(filter_choices, layer_state())
    query <- paste0("?screen=", utils::URLencode(input$ui_select, reserved = TRUE),
                    "&view=", utils::URLencode(input$view, reserved = TRUE),
                    "&layers=", utils::URLencode(paste(layers, collapse = ","), reserved = TRUE))
    updateQueryString(query, mode = "replace")
  })
  
  output$ui_layout = renderUI({
    switch(input$ui_select,
           "Map" = {
             # Full-screen map with a floating layer panel (map wireframe)
             div(class = "moa-map-stage",
                 leafletOutput("research_map", height = "100%"),
                 panel_show_button(),
                 tags$section(class = "moa-map-panel", `aria-label` = "Data layers",
                              panel_header("Data layers", count = TRUE),
                              map_filter_input(isolate(layer_state()))),
                 map_tools(),
                 map_legend(),
                 site_table_dock())
           },
           "Split" = {
             # Full-screen map with a floating data panel (split wireframe).
             # Every input and output keeps its original ID, so the server
             # code is unchanged.
             div(class = "moa-map-stage",
                 leafletOutput("research_map", height = "100%"),
                 panel_show_button(),
                 tags$section(class = "moa-map-panel moa-data-panel", `aria-label` = "Data panel",
                              panel_header("Blue economy"),
                              navset_underline(
                                selected = "Chart",
                                nav_panel(
                                  # tab name plus a badge counting the ticked layers
                                  title = tagList("Layers",
                                                  span(class = "moa-count",
                                                       textOutput("layer_count", inline = TRUE),
                                                       span(class = "visually-hidden", "layers shown"))),
                                  value = "Layers",
                                  map_filter_input(isolate(layer_state()))),
                                nav_panel("Chart",
                                          # Picks which chart shows; handled in the browser only
                                          div(class = "moa-select-2line",
                                              selectInput("split_chart", "Chart contents", width = "100%",
                                                          choices = c("Blue economy", "Activity & leases"))),
                                          conditionalPanel(
                                            "input.split_chart == 'Blue economy'",
                                            # one-line summary of what the chart shows right now
                                            p(class = "moa-summary", uiOutput("summary_oe", inline = TRUE)),
                                            div(class = "moa-filters",
                                                selectInput("oe_var", "Measure",
                                                            choices = c("GDP" = "gdp",
                                                                        "Real GDP" = "rgdp",
                                                                        "Establishments" = "establishments",
                                                                        "Employment" = "employment",
                                                                        "Wages" = "wages"),
                                                            selected = "gdp"),
                                                selectInput("oe_area", "Area",
                                                            choices = unique(OCEAN_ECON$county),
                                                            selected = "Maine State")),
                                            plotlyOutput("ocean_econ_plot", height = "320px"),
                                            chart_source("Blue economy")
                                          ),
                                          conditionalPanel(
                                            "input.split_chart == 'Activity & leases'",
                                            p(class = "moa-summary", uiOutput("summary_dmr", inline = TRUE)),
                                            div(class = "moa-filters",
                                                selectInput("dmrMapSpecies", "Species",
                                                            choices = unique(DMR$species),
                                                            selected = "Lobster American"),
                                                selectInput("dmrMapVariable", "Metric",
                                                            choices = c("Weight" = "weight", "Value" = "value",
                                                                        "Trips" = "trip_n", "Harvesters" = "harv_n"),
                                                            selected = "value")),
                                            plotlyOutput("dmr_timeseries", height = "320px"),
                                            chart_source("Activity & leases")
                                          )
                                ),
                                # Details: what the chosen chart shows and where its data comes from
                                nav_panel("Details",
                                          conditionalPanel("input.split_chart == 'Blue economy'",
                                                           h3(class = "moa-details-title", "Blue economy"),
                                                           chart_details("Blue economy")),
                                          conditionalPanel("input.split_chart == 'Activity & leases'",
                                                           h3(class = "moa-details-title", "Activity & leases"),
                                                           chart_details("Activity & leases")))
                              )
                 ),
                 map_tools(),
                 map_legend(),
                 site_table_dock())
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
                          tile_header("Blue economy", "expand"),
                          card_body(
                            layout_columns(
                              col_widths = c(6, 6), fill = FALSE, gap = "0.75rem",
                              selectInput("oe_var", "Measure", width = "100%",
                                          choices = c("GDP" = "gdp",
                                                      "Real GDP" = "rgdp",
                                                      "Establishments" = "establishments",
                                                      "Employment" = "employment",
                                                      "Wages" = "wages"),
                                          selected = "gdp"),
                              selectInput("oe_area", "Area", width = "100%",
                                          choices = unique(OCEAN_ECON$county),
                                          selected = "Maine State")
                            ),
                            plotlyOutput("ocean_econ_plot"),
                            chart_source("Blue economy")
                          )),
                     card(id = "activity_lease_card",
                          tile_header("Activity & leases", "expand"),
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
                            plotlyOutput("dmr_timeseries"),
                            chart_source("Activity & leases")
                          ))
                   ),
                   
                   # Placeholder: benchmark table (needs new outputs; see list)
                   card(card_header("Benchmark")),
                   
                   # Two bottom cards
                   layout_columns(
                     col_widths = c(6, 6), fill = FALSE, gap = "1rem",
                     card(card_header("Ecosystem Funding")),
                     # Placeholder: infrastructure summary (needs new outputs; see list)
                     card(card_header("Infrastructure"))
                   )
                 ),
                 
                 # Right: map, stretches to the height of the left column
                 card(tile_header("Key infrastructure", "map"),
                      card_body(
                        map_filter_input(isolate(layer_state())),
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
  
  # Summary line under the Split screen's chart picker, e.g.
  # "GDP by sector, statewide, 2005–2021."
  # (renderUI rather than renderText, so the en dash shows correctly on any
  # computer's R setup)
  output$summary_oe <- renderUI({
    req(input$oe_var, input$oe_area)
    place <- if (input$oe_area == "Maine State") ", statewide" else paste0(" in ", input$oe_area)
    years <- year_span(ocean_econ_data()$year)
    span(paste0(label_of(input$oe_var, OE_MEASURES), " by sector", place,
                if (!is.na(years)) paste0(", ", years), "."))
  })
  
  ## DMR Card
  
  landings_data = reactive({
    dplyr::filter(DMR, .data$species %in% input$dmrMapSpecies) |>
      oame::aggregate_dmr_landings_county()
    
  })
  
  # Summary line, e.g. "Lobster American landings by county: value, 2005–2024."
  output$summary_dmr <- renderUI({
    req(input$dmrMapSpecies, input$dmrMapVariable)
    years <- year_span(landings_data()$year)
    span(paste0(input$dmrMapSpecies, " landings by county: ",
                tolower(label_of(input$dmrMapVariable, DMR_METRICS)),
                if (!is.na(years)) paste0(", ", years), "."))
  })
  
  output$dmr_timeseries = renderPlotly({
    input$ui_select  # redraw on screen switch so the chart fits its new space
    moa_style_plotly(  # design colours, axes and legend (see moa_design.R)
      oame::plot_landings_i(plot_data = landings_data(), varname = input$dmrMapVariable)
    )
  })
  
  ## Map
  
  mapdata = reactive({
    # ticked layers from every group's checkbox list
    dplyr::filter(MAP_SITES, category %in% layer_state())
  })
  # Attribute table (Map and Split screens): the sites in the chosen tab
  # whose layers are ticked in the layer list. Contact details are never
  # loaded, so none can appear here.
  output$site_table = renderDT({
    shown <- layer_state()
    if (identical(input$table_tab, "infra")) {
      d <- ANCHOR_SITES |>
        dplyr::filter(category %in% shown) |>
        dplyr::transmute(Name = name, Town = town, County = county,
                         Website = ifelse(is.na(website) | website == "", "",
                                          sprintf('<a href="%s" target="_blank" rel="noopener">Website</a>',
                                                  htmltools::htmlEscape(website, attribute = TRUE))))
    } else {
      d <- AQUA |>
        dplyr::filter(category %in% shown) |>
        dplyr::transmute(Layer = category, `Site ID` = site_id, Species = species,
                         Type = type, Waterbody = waterbody, Town = town,
                         Acres = round(acres, 1))
    }
    datatable(
      d,
      rownames = FALSE,
      escape = setdiff(names(d), "Website"),   # only the link column is HTML
      selection = "single",
      class = "compact hover",
      options = list(
        dom = '<"moa-dt-top"f>t<"moa-dt-foot"i>',
        paging = FALSE, scrollY = "28vh", scrollX = TRUE, scrollCollapse = TRUE,
        language = list(search = "", searchPlaceholder = "Search table",
                        info = "Total: _TOTAL_", infoEmpty = "Total: 0",
                        infoFiltered = "(of _MAX_)")
      )
    )
  })
  
  
  output$research_map = renderLeaflet({
    d <- mapdata()
    m <- oame::map_labs(d)
    m$x$setView <- NULL   # replace map_labs' fixed starting view with the fit below
    m$x$options$zoomSnap <- 0.5   # allow half-steps so the coast fills more of the map
    
    # Start zoomed to the whole Maine coast, Kittery to Lubec/Eastport.
    # The browser then refits it to the map's actual size, leaving room for
    # the floating panel on the Map and Split screens. That has to happen in
    # the browser: when switching screens the map can briefly be drawn in the
    # old screen's space, and padding sized for another screen can be wider
    # than the map itself, which makes Leaflet fail and stops the screen
    # from changing.
    m <- m |>
      fitBounds(lng1 = -70.85, lat1 = 42.95, lng2 = -66.85, lat2 = 45.0) |>
      clearMarkers() |>   # drop map_labs' default blue pins (keeps its OpenStreetMap tiles)
      htmlwidgets::onRender("
        function(el, x) {
          // On the Map and Split screens the map tools' zoom buttons replace
          // Leaflet's own; elsewhere (Dashboard) keep Leaflet's, top-right
          if (el.closest('.moa-map-stage')) this.zoomControl.remove();
          else this.zoomControl.setPosition('topright');
          // leave room for the floating panel, if this map has one and is
          // wide enough for it; otherwise use a small even margin
          var stage = el.closest('.moa-map-stage');
          var panel = stage ? stage.querySelector('.moa-map-panel') : null;
          var left = panel ? panel.offsetWidth + 32 : 16;
          if (el.offsetWidth - left < 240) left = 16;
          if (el.offsetWidth > 0 && el.offsetHeight > 0) {
            this.fitBounds([[42.95, -70.85], [45.0, -66.85]],
                           {paddingTopLeft: [left, 16], paddingBottomRight: [16, 16]});
          }
        }")
    if (nrow(d) == 0) return(m)
    
    # One marker per layer and location; sites sharing a spot share a popup
    groups <- split(seq_len(nrow(d)), paste(d$category, d$lat, d$long))
    pts <- data.frame(
      lat   = sapply(groups, function(i) d$lat[i[1]]),
      long  = sapply(groups, function(i) d$long[i[1]]),
      type  = sapply(groups, function(i) d$category[i[1]]),
      popup = sapply(groups, function(i) paste(d$popup[i], collapse = "<hr>"))
    )
    # Every layer drawn as individual points: Ecosystem Anchors in the map
    # marker colour (#446C7C), aquaculture layers in their own colours
    m |>
      addCircleMarkers(
        lng = pts$long, lat = pts$lat, popup = pts$popup,
        radius = 7, weight = 1.5, color = "white", opacity = 1,
        fillColor = pal(pts$type), fillOpacity = 1)
  })
}

shinyApp(ui, server)