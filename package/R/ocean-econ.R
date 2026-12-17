#' Plots ocean economy sectors over time for different variables - interactive
#' 
#' @export
#' @param plot_data tibble of filtered data for a specific region of Maine, or the whole state
#' @param y_var character string variable for y axis
#' @returns an interactive plotly object
plot_ocean_economy_i = function(plot_data, y_var = "gdp") {
  ylabel <- dplyr::case_when(
    y_var == "gdp" ~ "GDP ($)",
    y_var == "rgdp" ~ "Real GDP ($)",
    y_var == "wages" ~ "Wages ($)",
    y_var == "employment" ~ "Employment",
    y_var == "establishments" ~ "Establishments"
  )
  
  plotly::plot_ly(plot_data, x = ~year, y=~get(y_var), 
                  type = "scatter", 
                  mode="lines+markers",
                  color=~sector, connectgaps=TRUE) |>
    plotly::layout(hovermode = "x unified",
                   #hoversort = "value ascending",
                   hoverlabel = list(namelength=-1),
                   xaxis = list(title = ""),
                   yaxis = list(title = ylabel))
  
}
