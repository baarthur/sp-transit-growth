# get and filter street network

## this downloads the street network of the ENTIRE state. the last step filters it, which we
## use for dataviz purposes. next step: calculating isochrones


# setup ---------------------------------------------------------------------------------------

## geocomputation
library(sf)
library(r5r)
library(osmextract)

## management
library(here)

## tidy stuff
library(dplyr)
library(purrr)
library(lubridate)

## allocate RAM memory to Java
options(java.parameters = "-Xm8G")



# load stations -------------------------------------------------------------------------------

## greater buffer to be safe
network <- readRDS("data/shp/shp_network.RDS") |> 
  st_transform(crs = 4326) |> 
  filter(!is.na(nome_est) & year(inaugura) > 2002) |> 
  st_buffer(dist = units::as_units(5000, "m"))



# elevation data ------------------------------------------------------------------------------

raster_elev <- geodata::elevation_3s(lon = -46.6364, lat = -23.5490, path = here("data/r5r/"))


## dataviz

### if we wanna crop the metro area (these rasters are big!)
# raster_elev <- raster::crop(raster_elev, st_union(shp_rm))

# ggplot() +
#   tidyterra::geom_spatraster(data = raster_elev) +
#   tidyterra::scale_fill_terrain_c() +
#   geom_sf(data = shp_rm, fill = NA, color = "white") +
#   theme_void()



# get osm data --------------------------------------------------------------------------------

oe_download(
  provider = 'openstreetmap_fr',
  file_url = osmextract::oe_match("Sao Paulo")[[1]],
  force_download = T
)



# street network ------------------------------------------------------------------------------

r5r_core <- setup_r5(here("data-raw/r5r"))

roads <- street_network_to_sf(r5r_core)

## crop it!
tictoc::tic()
roads <- shp_roads |> 
  map(
    \(x) x |> st_crop(
      network |> st_union()
    ) 
  )
tictoc::toc()

roads |> 
  saveRDS(here("data-raw/r5r/shp_roads.RDS"))
