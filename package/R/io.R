#' Read a fixed-width format monthly file ala AMO and NAO
#' 
#' '
#' @description
#' `read_monthly_fwf` reads a fixed width text file with unlabeled
#' columns year, Jan, Feb, ..., Nov, Dec.  `read_amo` and `read_nao`
#' are wrappers around `read_monthly_fwf` that preferentially return the 
#' long format of data.
#' 
#' @export
#' @param filename chr path specification for the file
#' @param na chr, one or more flags indicating no data
#' @param form chr, either "wide" (default) or "long"
#' @return tibble
read_monthly_fwf = function(filename = oame_path("AMO", "amo.csv"),
                            na = c("", "NA", "NaN","-99.990"),
                            form = c("wide", "long")[1]){
  x = readr::read_fwf(filename,
                      col_types = rep("n", 13) |> paste(collapse = ""),
                      skip = 0,
                      na = na) |>
    rlang::set_names(c("year", month.abb))
  
  if (tolower(form[1]) == "long"){
    x = x |>
      tidyr::pivot_longer(dplyr::all_of(month.abb),
                          names_to = "month",
                          values_to = "value") |>
      dplyr::mutate(date = paste(.data$year, .data$month, "1") |>
                      as.Date(format = "%Y %b %d"),
                    .before = 1)
  }
  return(x)
}

#' Read NAO data
#' 
#' @rdname read_monthly_fwf
#' @export
#' @param filename chr the path specification for the file
read_nao = function(filename = oame_path("NAO", "nao.csv"),
                    form = c("wide", "long")[2]){
  
  read_monthly_fwf(filename, form = form)
}




#' Read AMO data
#' 
#' @rdname read_monthly_fwf
#' @export
#' @param filename chr the path specification for the file
read_amo = function(filename = oame_path("AMO", "amo.csv"),
                    form = c("wide", "long")[2]){
  
  read_monthly_fwf(filename, form = form)
}


#' Read ME DMR landings data
#' 
#' @description
#' [Maine's DMR landings data portal](https://mainedmr.shinyapps.io/Landings_Portal/) allows
#' for the download of "historic" (state wide annual totals per species) and "modern"
#' (per port per species annual totals) landings data.  Use this function to 
#' read historic, modern or merged data.
#'  
#' @export
#' @param when chr, one of "modern" (default), "historic" or "merged"
#' @return data frame
read_dmr_landings = function(when = c("modern", "historic", "merged")[3]){
  
  when = tolower(when[1])
  
  if (when[1] == "merged") {
    x = read_dmr_landings("modern")
    y = read_dmr_landings("historic") |>
      dplyr::mutate(port = "ME",
                    county = "ME",
                    lob_zone = "ME",
                    weight_type = NA_character_)
    r = dplyr::bind_rows(x,y)
  } else {
    pat = switch(when[1],
                 "modern" = "^.*_Modern_.*\\.csv$",
                 "historic" = "^.*_Historic_.*\\.csv$",
                 stop("when not known", when[1]))
    filename = list.files(oame_path("DMR", "landings"),
                          pattern = pat,
                          full.names = TRUE)
    r = readr::read_csv(filename, show_col_types = FALSE)
  }
  r
}


#' Read Maine county boundary files
#' 
#' @export
#' @param filename path specification for the file
#' @param simplify logical, if TRUE simplify to just "county" from the complete
#'   table (not the case change from "COUNTY")
#' @param crs NULL or a crs to transform the geometry
#' @return sf MULTIPLOYGON table
read_me_counties = function(filename = oame_path("ME", "Maine_County_Boundary_Polygons_Dissolved_Feature.rds"),
                            simplify = TRUE,
                            crs = NULL){
  x = readRDS(filename)
  if (simplify){
    x = x |>
      dplyr::select(dplyr::all_of("COUNTY")) |>
      dplyr::rename(county = dplyr::all_of("COUNTY")) 
  }
  if (!is.null(crs)) x = sf::st_transform(x, crs)
  x
}

#' @rdname read_me_counties
#' @export
read_regions = function(filename = oame_path("ME", "gulf_of_maine_regions.rds"),
                        crs = NULL){
  x = readRDS(filename)
  if (!is.null(crs)) x = sf::st_transform(x, crs)
  x
}

#' Read Maine coastal county FIPS codes (geoid)
#' 
#' @export
#' @param filename path specification for the file
#' @return tibble
read_me_coastal_counties = function(filename = oame_path("ME", "me_coastal_county_geoid.csv.gz")){
  x = readr::read_csv(filename)
  x
}

#' Read Maine census data
#' 
#' @export
#' @param which string choice of geometry level for census data
#' @returns tibble
read_census = function(which = c("county", "county_subdivision")[1]) {
  switch(which,
         "county" = {
           filename = oame_path("CENSUS", "acs5_county_2009_2024.csv.gz")
           x = readr::read_csv(filename)
         },
         "county_subdivision" = {
           filename = oame_path("CENSUS", "acs5_county_subdivision_2009_2024.csv.gz")
           x = readr::read_csv(filename)
         })
  x
}

#' Read hurricane data
#' 
#' @export
#' @param filename chr, the path specification for the file
#' @return SF LINESTRING data by storm
read_hurdat = function(filename = oame_path("NOAA/hurdat2/gom_storms.rds")) {
  readRDS(filename)
}


#' Read coastline geometry
#' 
#' @export
#' @param filename chr, the path specification for the file
#' @return sfc geometry for the coast
read_coast = function(filename = oame_path("NaturalEarth/gom_coast.rds")) {
  readRDS(filename) |>
    sf::st_geometry()
}

#' Reads HAB index
#' 
#' @export
#' @param filename chr, the path specification for the file
#' @return tibble
read_hab_index = function(filename = oame_path("hab", "hab-index-2026-08-11.csv.gz")) {
  readr::read_csv(filename)
}

#' Reads ocean economy data
#' 
#' @export
#' @param filename chr, the path specification for the file
#' @param coastal_states locical, if TRUE includes total for all coastal states
#' @return tibble
read_ocean_economy = function(filename = oame_path("NOEP", "me_ocean_economy.csv.gz"),
                              coastal_states = FALSE) {
  oe = readr::read_csv(filename)
  
  if (coastal_states == FALSE) oe = dplyr::filter(oe, !county == "Coastal States")
}

#' Reads research location data
#' 
#' @export
#' @param filename chr, the path specification for the file
#' @return tibble
read_anchors = function(filename = oame_path("Anchors", "ecosystem_anchors.csv.gz")) {
  readr::read_csv(filename) |>
    dplyr::filter(!dplyr::if_any(c(lat, long), is.na))
}

#' Reads coastal boat launch data
#' 
#' @export
#' @param filename chr, the path specification for the file
#' @return tibble
read_boat_launches = function(filename = oame_path("BoatLaunches", "me_coastal_boat_launches.rds")) {
  readRDS(filename)
}

#' Read Maine DMR aquaculture leases, lease applications and LPA sites
#'
#' Reads the saved table from [fetch_aquaculture()], downloading it first if
#' it isn't there yet, if it was saved by an older version of this package
#' (for example before lease applications were added), or if `refresh = TRUE`.
#'
#' @export
#' @param filename chr, the saved table (an .rds file)
#' @param refresh logical, download a fresh copy first?
#' @param ... passed to [fetch_aquaculture()] when downloading
#' @return tibble with one row per site: category ("Aquaculture lease",
#'   "Lease application" or "LPA site"), site_id, species, type (lease type,
#'   application type or LPA purpose), status, waterbody, town, acres
#'   (leases and applications), url (lease decision or application link),
#'   long and lat (WGS84; for polygons, a point inside the boundary)
read_aquaculture = function(filename = oame_path("Aquaculture", "dmr_aquaculture_sites.rds"),
                            refresh = FALSE,
                            ...) {
  if (refresh || !file.exists(filename)) {
    return(fetch_aquaculture(filename = filename, ...))
  }
  x = readRDS(filename)
  # A copy saved by an older version of fetch_aquaculture() (e.g. before lease
  # applications were added) is downloaded again
  saved_version = attr(x, "format_version")
  if (is.null(saved_version) || saved_version < AQUACULTURE_FORMAT_VERSION) {
    message("Saved aquaculture data is out of date; downloading a fresh copy.")
    return(fetch_aquaculture(filename = filename, ...))
  }
  x
}