# download spatial data
## no external dependencies. gets data from {geobr}, {sidrar}, and {h3jsr} via {spatialops}
## everything should be standardized to sirgas 2000 (epsg = 4674) or utm 23 S (31983).



# setup -----------------------------------------------------------------------------------------------------------

## tidy things/other
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)

## geocomputation
library(sf)
library(geobr)
library(h3jsr)
library(units)
library(spatialops)

crs <- 31983



# country-level ---------------------------------------------------------------------------------------------------

## states and municipalities, basically for dataviz.

ano <- c(1940, 1960, 1980, 2010)

ano |> 
  map(
    \(ano) read_state(year = ano) |> 
      st_transform(crs = crs) |> 
      bind_cols(year = ano)
  ) |> 
  bind_rows() |> 
  mutate(litigio = case_when(str_sub(name_state, 1, 7) == "Litígio" ~ 1, .default = 0)) |> 
  saveRDS("data/shp/shp_br-uf.RDS")

ano |> 
  map(
    \(ano) read_municipal_seat(year = ano) |> 
      st_transform(crs = crs)
  ) |> 
  bind_rows() |> 
  mutate(year = as.numeric(year)) |> 
  saveRDS("data/shp/shp_br-cities.RDS")



# metropolitan region ---------------------------------------------------------------------------------------------

## administrative boundaries for dataviz

shp_rm <- read_metro_area(simplified = F) |> 
  filter(name_metro == "RM São Paulo") |> 
  st_transform(crs = crs)

shp_rm |> 
  saveRDS(here("data/shp/shp_rm.RDS"))


## cities list for RAIS filtering - consider changing this! we'll add later a selection variable.
shp_rm |> 
  st_drop_geometry() |> 
  mutate(
    ibge_7 = code_muni,
    ibge_6 = str_sub(code_muni, start = 1L, end = 6L) |> as.double(),
    name_muni = janitor::make_clean_names(name_muni) |> stringi::stri_trans_general("latin-ascii"),
    .keep = "none"
  ) |> 
  arrow::write_parquet("data/aux/muni_list.parquet")



# urban area ------------------------------------------------------------------------------------------------------

## for dataviz only 
read_urban_area(simplified = F) |> 
  filter(code_muni %in% pull(shp_rm, code_muni)) |> 
  st_transform(crs = crs) |> 
  saveRDS("data/shp/shp_urban.RDS")