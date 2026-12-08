


#read_boat_launches = function() {
#  sf::st
#}
#
#
#
#
#library(oame)
#library(sf)
#library(dplyr)
#library(readr)
#
#
#path = oame_path("BoatLaunches", "Maine_Boat_Launches_GeoLibrary.csv")
#
#coast_counties = read_me_coastal_counties()
#
#geoid_lut = coast_counties$geoId
#names(geoid_lut) = coast_counties$county
#
#counties = read_me_counties() |>
#  filter(county %in% coast_counties$county)
#


#coastal_boat_launches = read_csv(path) |> 
#  st_as_sf(coords = c("Longitude", "Latitude"), crs = 4326) |>
#  st_filter(counties) |>
#  mutate(geoid = geoid_lut[`COUNTY`], .before=geometry)
#
#st_write(coastal_boat_launches, file.path(oame_path("BoatLaunches", "me_coastal_boat_launches.gpkg")))
#
#write_rds(coastal_boat_launches, file.path(oame_path("BoatLaunches", "me_coastal_boat_launches.rds")))
