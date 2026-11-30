# aux file - recover addresses

## fits between 222_geocode-addr and 231_set-catchment-canon.

library(dplyr)
library(arrow)
library(sf)

addr_folder <- paste0(Sys.getenv("thesis_repo"), "data-raw/addr/")

addr <- readRDS(paste0(addr_folder, "addr_recovered.RDS"))

crs <- 31983

addr <- addr |> 
  distinct(municipio, address_tidy, geometry)

addr <- addr |>
  group_by(municipio, address_tidy) |>
  st_as_sf(crs = 4326) |>
  st_transform(crs = crs) |>
  st_set_precision(units::as_units(5, "m")) |> 
  distinct(municipio, address_tidy, geometry)

muni <- geobr::read_metro_area(simplified = F) |> 
  filter(name_metro == "RM São Paulo") |> 
  filter(code_muni %in% (read_parquet("data/aux/muni_list.parquet") |> 
           filter(treated_in_period == 1) |> pull(ibge_7))) |> 
  st_transform(crs = crs) |> 
  select(code_muni)

addr <- addr |> 
  st_join(muni, st_covered_by, left = F) |> 
  filter(stringr::str_sub(code_muni, 1, 6) == municipio) |> 
  group_by(municipio, address_tidy) |> 
  summarise(geometry = st_union(geometry) |> st_centroid())
  
addr <- addr |> 
  st_transform(crs = 4326) |> 
  st_coordinates() |>
  bind_cols(addr) |>
  rename(long = X, lat = Y) |>
  select(-geometry) |>
  relocate(c(long, lat), .after = everything())
  
addr |> 
  write_parquet(paste0(addr_folder, "addr_recovered.parquet"))



# sanity check dataviz ------------------------------------------------------------------------

library(ggplot2)

addr |> 
  st_as_sf(coords = c("long", "lat"), crs = crs) |>
  ggplot() +
  geom_sf(stroke = 0, size = 0.075) +
  labs(title = "firmas geolocalizadas na rais e grupo de tratamento",
       subtitle = "são 611 mil endereços e 925 mil firmas, entre 2003 e 2018") +
  theme_void(base_family = "Barlow") +
  theme(
    plot.margin = margin(5,5,5,5)
  )

