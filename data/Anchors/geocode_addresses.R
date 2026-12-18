# Geocode addresses of ecosystem anchors

library(readr)
library(tidygeocoder)

foo = read_csv("MOA_Data Layer - Ecosystem Anchors (V1) - Anchors.csv")

x <- foo |>
  geocode(Address, method = 'osm', lat = latitude , long = longitude)

x <- foo |>
  geocode(Address, method = 'census', lat = latitude , long = longitude)


cascade_results1 <- foo |>
  geocode_combine(
    queries = list(
      list(method = 'census'),
      list(method = 'osm')
    ),
    global_params = list(address = 'Address')
  )




# separate geocoding for only new ones
x

write_csv(cascade_results1, "ecosystem_anchors.csv.gz")
