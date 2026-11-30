# fix hex's treatment assignment


# setup ---------------------------------------------------------------------------------------

library(dplyr)
library(geoarrow)
library(purrr)
library(sf)

## load data
panel <- arrow::open_dataset("data/rais/panel_est-ub.parquet")
panel_hex <- arrow::open_dataset("data/rais/panel_hex-ub.parquet")
isochrones <- readRDS("data/shp/shp_isochrones.RDS")

## filter stations in our time frame and analyzed lines
isochrones <- isochrones |> 
  filter(between(lubridate::year(inaugura), 2003, 2016) & stringr::str_detect(id, "02|04|09|12"))



# spatial join --------------------------------------------------------------------------------

## identify unique cells
cells <- panel |> 
  distinct(id_hex, h3_address) |> 
  collect() |> 
  mutate(geometry = h3o::h3_from_strings(h3_address) |> st_as_sfc()) |> 
  st_as_sf()

## join 1 - centroid (better match)
centroids_sf <- st_centroid(cells) |> 
  st_transform(crs = st_crs(isochrones))

assigned_centroids <- st_join(centroids_sf, isochrones)
unassigned_centroids <- filter(assigned_centroids, is.na(id)) |> 
  pull(h3_address)
assigned_centroids <- filter(assigned_centroids, !is.na(id))

## we use polys (worse, more matches) in border cases

assigned_polys <- filter(cells, h3_address %in% unassigned_centroids) |> 
  st_transform(crs = st_crs(isochrones)) |> 
  st_join(isochrones)


# assignment criteria -------------------------------------------------------------------------

##' sometimes, a cell is a "candidate" of multiple isochrones. here we'll use three criteria:
##' (1) the closest station has the strongest effect;
##' (2) the earliest treatment dominates;
##' (3) if there are still ties, the cell is equidistant to stations that opened in the same day;
##'     therefore, we can use a simple `distinct()`.
unique_hex <- bind_rows(assigned_centroids, assigned_polys) |> 
  st_drop_geometry() |> 
  slice_min(isochrone, by = h3_address) |>  
  slice_min(inaugura, by = h3_address) |>
  mutate(treat_year = ifelse(lubridate::month(inaugura) < 7, 
                             lubridate::year(inaugura), lubridate::year(inaugura) + 1)) |> 
  distinct(h3_address, .keep_all = T) |>
  right_join(cells)


# tests ---------------------------------------------------------------------------------------

left_out <- filter(unique_hex, is.na(isochrone)) |> nrow()
if(left_out > 0) {
  stop(left_out, " cells did not match with any isochrone.")
}  

duplicated_cells <- unique_hex |> 
  add_count(h3_address) |> 
  filter(n > 1) |> 
  nrow()

if(duplicated_cells > 0) {
  stop(duplicated_cells, " cells are duplicate.")
} 


# format and save -----------------------------------------------------------------------------

unique_hex <- unique_hex |> 
  mutate(station = stringr::str_extract(id, "^.+?(?=\\s\\()"), 
         line = stringr::str_extract(id, "(Linha \\d+)"), open_date = inaugura, .keep = "unused") |> 
  mutate(line = stringr::str_replace(line, "Linha", "Line")) |> 
  st_as_sf() |>
  relocate(id_hex, h3_address, treat_year, isochrone, line, station, open_date)

unique_hex |> 
  arrow::write_parquet("data/shp/unique_hex.parquet")

# quick dataviz -------------------------------------------------------------------------------

library(ggplot2)
library(mapview)
mapviewOptions(platform = "leafgl")

ggplot(unique_hex) +
  geom_sf(aes(fill = isochrone), color = NA) +
  scale_fill_viridis_b(direction = -1) +
  theme_void()

mapview(unique_hex, zcol = "isochrone", alpha.regions = .8)


# sample size ---------------------------------------------------------------------------------

panel |>
  distinct(id_firm, treat_year, isochrone) |>
  count(treat_year, isochrone) |>
  arrange(isochrone, treat_year) |> 
  collect()

panel_hex |>
  distinct(id_hex, treat_year, isochrone) |>
  count(treat_year, isochrone) |>
  arrange(isochrone, treat_year) |> 
  collect()




# iso map -------------------------------------------------------------------------------------

# iso <- readRDS("data/shp/shp_isochrones.RDS")

library(ggplot2)

ggplot(isochrones) +
  geom_sf(aes(fill = factor(isochrone)), color = NA) +
  scale_fill_viridis_d(direction = -1, option = "inferno") +
  theme_void()

ouc <- sf::st_read("data/shp/geoportal_operacao_urbana.gpkg")

unique_hex |> 
  filter(line %in% c("Line 02", "Line 04", "Line 09")) |> 
  mutate(iso_band = case_when(isochrone < 16 ~ 15, isochrone < 31 ~ 30, isochrone < 46 ~ 45,
                              TRUE ~ 60) |> factor()) |> 
  ggplot() +
  geom_sf(data = ouc, fill = "blue", color = NA) +
  geom_sf(aes(fill = iso_band), color = NA, alpha = 0.5) +
  scale_fill_viridis_d(direction = -1) +
  theme_void()
