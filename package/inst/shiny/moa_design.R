# Maine Ocean Account - design colours and bslib theme
# ------------------------------------------------------------------------------
# Styling only. To undo the restyle, remove source("moa_design.R"), set the
# page theme back, and delete www/moa.css.
#
# 1. moa_colors: the one list of design colours. Use it in R code (plotly,
#    leaflet) as moa_colors$text_primary etc. The theme below also publishes
#    every entry as a CSS variable, e.g. moa_colors$border_subtle becomes
#    var(--moa-border-subtle) in www/moa.css, so a colour is changed in one
#    place only.
# 2. moa_theme: the bslib theme (replaces bigelowshinytheme::bigelow_theme()).
#    It also pulls in www/moa.css, so the stylesheet needs no <link> tag.
# ------------------------------------------------------------------------------

moa_colors <- list(
  # Backgrounds
  bg_canvas      = "#FAF8F4",  # page
  bg_surface     = "#FFFDF9",  # cards, panels, tiles
  bg_raised      = "#FFFFFF",
  bg_sunken      = "#F3F0E9",  # sunken, hover
  bg_pressed     = "#E1DDD5",
  bg_selected    = "#EEF4F6",
  bg_highlight   = "#FCF6E3",
  
  # Text and icons
  text_primary   = "#243820",
  text_secondary = "#56544E",
  text_tertiary  = "#63615B",
  text_disabled  = "#C9C6BF",
  text_inverse   = "#FFFDF9",  # on dark backgrounds
  link           = "#385A68",
  link_hover     = "#223B45",
  
  # Borders
  border_subtle  = "#E1DDD5",
  border_default = "#C9C6BF",
  border_strong  = "#8A8882",
  focus          = "#446C7C",  # focus ring and selected border
  border_highlight = "#E2B426",
  
  # Buttons and selection
  action_primary       = "#243820",
  action_primary_hover = "#2B4326",
  action_primary_text  = "#FFFDF9",
  selected             = "#446C7C",
  selected_text        = "#FFFFFF",
  
  # Status (background / text / border)
  success_bg = "#EFF5EC", success_text = "#4B7640", success_border = "#7CA96D",
  error_bg   = "#FCEDE9", error_text   = "#A93820", error_border   = "#E3593C",
  warning_bg = "#FCF6E3", warning_text = "#6E3F1C", warning_border = "#E2B426",
  info_bg    = "#EEF4F6", info_text    = "#2F4A56", info_border    = "#8FB3C0",
  
  # Charts
  series = c("#446C7C", "#AD8917", "#E36937", "#7F8DB2", "#6A995A",
             "#A15E2E", "#4497B3", "#616195", "#9E8C3A", "#CE7833"),
  series_other     = "#8E8D8A",
  chart_grid       = "#E1DDD5",
  chart_axis       = "#8A8882",
  chart_axis_label = "#63615B",
  chart_trend      = "#243820",
  chart_band       = "#FCF6E3",
  chart_highlight  = "#EE6101",
  chart_raw        = "#6794A4",
  
  # Maps
  map_water           = "#DCE8EC",
  map_land            = "#F3F0E9",
  map_border          = "#C9C6BF",
  map_marker          = "#446C7C",
  map_marker_selected = "#E2B426",
  ramp_magnitude = c("#EEF4F6", "#DCE8EC", "#B9D1D9", "#8FB3C0",
                     "#6A96A6", "#446C7C", "#2F4A56", "#1A2E37"),
  ramp_activity  = c("#FEF9E1", "#FDEBB9", "#FBCF89", "#F8A654",
                     "#ED630C", "#B6390C", "#7F1E0A")
)

# Turn single colours into CSS variables (--moa-bg-canvas, ...) and colour
# ramps into numbered ones (--moa-series-1 ... --moa-series-10).
moa_css_variables <- function(colors = moa_colors) {
  decls <- unlist(lapply(names(colors), function(nm) {
    v <- colors[[nm]]
    css_nm <- paste0("--moa-", gsub("_", "-", nm))
    if (length(v) == 1) sprintf("%s: %s;", css_nm, v)
    else sprintf("%s-%d: %s;", css_nm, seq_along(v), v)
  }))
  paste0(":root {\n  ", paste(decls, collapse = "\n  "), "\n}")
}

moa_theme <- bslib::bs_theme(
  version = 5,
  
  # Core colours
  bg        = moa_colors$bg_canvas,
  fg        = moa_colors$text_primary,
  primary   = moa_colors$action_primary,
  secondary = moa_colors$text_secondary,
  success   = moa_colors$success_text,
  danger    = moa_colors$error_text,
  warning   = moa_colors$warning_border,
  info      = moa_colors$info_text,
  
  # Fonts (loaded from Google Fonts by the browser)
  base_font    = bslib::font_google("DM Sans", wght = c(400, 500, 600), local = FALSE),
  heading_font = bslib::font_google("Libre Baskerville", wght = 400, local = FALSE),
  
  # Text
  "headings-font-weight"  = 400,
  "body-secondary-color"  = moa_colors$text_secondary,
  "body-tertiary-color"   = moa_colors$text_tertiary,
  "body-tertiary-bg"      = moa_colors$bg_sunken,
  "link-color"            = moa_colors$link,
  "link-hover-color"      = moa_colors$link_hover,
  "link-decoration"       = "none",
  "link-hover-decoration" = "underline",
  
  # Borders and corners
  "border-color"     = moa_colors$border_subtle,
  "border-radius-sm" = "4px",
  "border-radius"    = "9px",
  "border-radius-lg" = "12px",
  
  # Cards (fully styled in step 4)
  "card-bg"            = moa_colors$bg_surface,
  "card-cap-bg"        = moa_colors$bg_surface,
  "card-border-color"  = moa_colors$border_subtle,
  "card-border-radius" = "12px",
  
  # Inputs
  "input-bg"                 = moa_colors$bg_raised,
  "input-border-color"       = moa_colors$border_default,
  "input-focus-border-color" = moa_colors$focus,
  
  # Keyboard focus ring
  "focus-ring-color" = moa_colors$focus,
  "focus-ring-width" = "2px",
  
  # Status messages (alerts, badges)
  "success-bg-subtle"     = moa_colors$success_bg,
  "success-text-emphasis" = moa_colors$success_text,
  "success-border-subtle" = moa_colors$success_border,
  "danger-bg-subtle"      = moa_colors$error_bg,
  "danger-text-emphasis"  = moa_colors$error_text,
  "danger-border-subtle"  = moa_colors$error_border,
  "warning-bg-subtle"     = moa_colors$warning_bg,
  "warning-text-emphasis" = moa_colors$warning_text,
  "warning-border-subtle" = moa_colors$warning_border,
  "info-bg-subtle"        = moa_colors$info_bg,
  "info-text-emphasis"    = moa_colors$info_text,
  "info-border-subtle"    = moa_colors$info_border
) |>
  bslib::bs_add_rules(moa_css_variables()) |>
  # The app stylesheet is compiled into the theme, so it always loads after
  # Bootstrap and can't be skipped by a missing www/ path or a cached copy.
  bslib::bs_add_rules(paste(readLines("www/moa.css", warn = FALSE), collapse = "\n"))


# ------------------------------------------------------------------------------
# 3. moa_style_plotly(): restyle a finished plotly chart to the design.
#    Wrap any chart in renderPlotly(), e.g.
#      renderPlotly(moa_style_plotly(oame::plot_landings_i(...)))
#    It only changes how the chart looks: series colours (in design order),
#    fonts, gridlines, axes, the legend (moved below the chart) and the
#    hover box. The data and the chart type are untouched.
# ------------------------------------------------------------------------------
moa_style_plotly <- function(p, colors = moa_colors) {
  p <- plotly::plotly_build(p)
  
  # --- Series colours: one colour per legend entry, in the design's order.
  # Traces that belong together (e.g. a line and its points) share a
  # legendgroup, so they get the same colour. "Other" gets the grey.
  keys <- vapply(p$x$data, function(tr) {
    k <- tr$legendgroup %||% tr$name %||% ""
    as.character(k)[1]
  }, character(1))
  series_keys <- unique(keys[keys != "" & !grepl("^other$", keys, ignore.case = TRUE)])
  pal <- rep_len(colors$series, max(1, length(series_keys)))
  names(pal) <- series_keys[seq_along(pal)]
  
  for (i in seq_along(p$x$data)) {
    tr <- p$x$data[[i]]
    k <- keys[i]
    col <- if (grepl("^other$", k, ignore.case = TRUE)) colors$series_other
    else if (k %in% names(pal)) pal[[k]]
    else NULL
    if (is.null(col)) next
    type <- tr$type %||% "scatter"
    if (type %in% c("scatter", "scattergl")) {
      tr$line$color   <- col
      tr$marker$color <- col
      if (!is.null(tr$marker$line)) tr$marker$line$color <- col
      if (!is.null(tr$fillcolor))   tr$fillcolor <- grDevices::adjustcolor(col, alpha.f = 0.25)
    } else if (type %in% c("bar", "histogram", "box", "violin")) {
      tr$marker$color <- col
      if (!is.null(tr$marker$line)) tr$marker$line$color <- col
      if (!is.null(tr$line)) tr$line$color <- col
    }
    p$x$data[[i]] <- tr
  }
  
  # --- Axes: subtle gridlines, grey axis lines, tertiary-grey labels.
  # exponentformat = "B" means big numbers read 3.5B / 200M, never 3.5e+09.
  axis_style <- list(
    gridcolor = colors$chart_grid,
    linecolor = colors$chart_axis,
    tickcolor = colors$chart_axis,
    zerolinecolor = colors$chart_grid,
    tickfont  = list(color = colors$text_secondary, size = 12),   # 12px secondary text (task sheet)
    exponentformat = "B"
  )
  for (ax in grep("^[xy]axis[0-9]*$", names(p$x$layout), value = TRUE)) {
    p$x$layout[[ax]] <- utils::modifyList(p$x$layout[[ax]], axis_style)
    # Thousands commas on the value (y) axes only. The x axes are years,
    # which must read 2005, not 2,005.
    if (startsWith(ax, "y")) p$x$layout[[ax]]$separatethousands <- TRUE
    if (!is.null(p$x$layout[[ax]]$title)) {
      if (is.character(p$x$layout[[ax]]$title)) {
        p$x$layout[[ax]]$title <- list(text = p$x$layout[[ax]]$title)
      }
      p$x$layout[[ax]]$title$font <- list(color = colors$text_secondary, size = 12)
    }
  }
  
  # --- Whole chart: transparent background, DM Sans, legend below.
  p$x$layout <- utils::modifyList(p$x$layout, list(
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor  = "rgba(0,0,0,0)",
    font = list(family = "DM Sans, system-ui, sans-serif",
                color = colors$text_secondary, size = 12),
    colorway = as.list(colors$series),
    separators = ".,",
    # Legend under the chart, pinned to the bottom edge of the whole chart
    # area (yref = "container") so plotly shrinks the plot to make room and
    # the legend never overlaps the year labels, however many rows it needs.
    legend = list(orientation = "h", x = 0, xanchor = "left",
                  y = 0, yanchor = "bottom", yref = "container",
                  bgcolor = "rgba(0,0,0,0)",
                  font = list(color = colors$text_secondary, size = 12)),
    hoverlabel = list(bgcolor = colors$bg_raised,
                      bordercolor = colors$border_subtle,
                      font = list(family = "DM Sans, system-ui, sans-serif",
                                  color = colors$text_primary, size = 12))
  ))
  if (!is.null(p$x$layout$legend$title)) {
    p$x$layout$legend$title$font <- list(color = colors$text_secondary, size = 12)
  }
  p
}

`%||%` <- function(a, b) if (is.null(a)) b else a