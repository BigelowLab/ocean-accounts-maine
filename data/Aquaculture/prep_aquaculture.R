

library(oame)
library(sf)
library(dplyr)
library(readr)


path = oame_path("Aquaculture", "DMR_Maine_Aquaculture_Leases_2688098175696354401.gpkg")

z = st_read(path, layer="Maine_DMR_Aquaculture_Leases_") |>
  tibble()

write_rds(z, file.path(oame_path("Aquaculture", "DMR_Maine_Aquaculture_Leases.rds")))
