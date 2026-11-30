# station isochrones

## this script calculates 5-30min isochrones per each station. they'll later be intersected
## to define each station's catchment area and treatment status. 



# setup ---------------------------------------------------------------------------------------

## allocate RAM memory to Java
options(java.parameters = "-Xmx9G")

## geocomputation
library(sf)
library(r5r)

## management
library(here)

## tidy stuff
library(dplyr)
library(purrr)

## r5 setup
r5r_core <- setup_r5(here("data-raw/r5r"))

crs <- 31983



# load shapefiles -----------------------------------------------------------------------------

stations <- readRDS("data/shp/shp_network.RDS") |> 
  st_transform(crs = 4326) |> 
  arrange(nome_est, nome_linha) |> 
  filter(type == "station") |> 
  mutate(id = paste0(nome_est, " (Linha ", numero_linha, ")"))



# automation ----------------------------------------------------------------------------------

iso_sp <- function(x) {
  isochrone(
    r5r_core,
    origins = x,
    mode = "WALK",
    cutoffs = seq(5, 60, 5),
    sample_size = 1,
    departure_datetime = Sys.time(),
    max_walk_time = 60,
    max_trip_duration = 60,
    walk_speed = 4.5,
    time_window = 20,
    progress = FALSE
  )
}

iso_safe <- safely(iso_sp)



# isochrone it! -------------------------------------------------------------------------------

tictoc::tic()
iso <- stations |>
  iso_safe() |> 
  pluck("result")
tictoc::toc() # 484.096 sec elapsed

iso <- iso |> 
  st_transform(crs = crs) |>
  left_join(stations |> st_drop_geometry() |> select(id, inaugura)) |>
  st_as_sf()

iso |> saveRDS("data/shp/shp_isochrones.RDS")
# iso <- readRDS("data/shp/shp_isochrones.RDS")

## time shenanigans
# {df <- tibble(
#   n = c(1,2,5,40,50,100,35,318),
#   t = c(147.207,208.526,220.272,267.07,222.128,305.645,245.91,313.87),
#   c = c(7,7,7,6,6,6,6,6),
#   c6 = c(0,0,0,1,1,1,1,1)
# )
# 
# lm(data = df, log(t) ~ n) |> summary()
# 
# 
# df |> ggplot(aes(x = n, y = t)) + geom_point()}


# map it! -------------------------------------------------------------------------------------

# ggplot() +
#   geom_sf(
#     data = iso |> filter(id %in% c("116")),
#     aes(fill = factor(isochrone), color = factor(isochrone)), 
#     alpha = 0.75
#   ) +
#   scale_fill_viridis_d(option = "D") +
#   scale_color_viridis_d(option = "D") +
#   geom_sf(data = shp_buffer[[116]]$edges, linewidth = 0.125) +
#   # geom_sf(data = shp_buffer[[28]]$edges, linewidth = 0.125) +
#   # geom_sf(data = shp_network |> filter(is.na(nome_est)), color = "blue", linewidth = 0.25) +
#   geom_sf(data = stations[116,], color = "red", size = 1) +
#   # geom_sf(data = stations[8,] |> st_buffer(1500), color = "red", fill = NA) +
#   labs(
#     title = "Onde dá para chegar a pé de Metrô e CPTM?",
#     subtitle = "Partida: estação Paraisópolis",
#     fill = "Tempo\n(minutos)",
#     color = "Tempo\n(minutos)",
#     caption = "Feito por @baarthur0 usando {r5r}, {osmextract} e Geosampa"
#   ) +
#   theme_void(base_family = "Atkinson Hyperlegible") %+replace%
#   theme(
#     plot.margin = margin(5,5,5,5)
#   )
# 
# ggsave(here("output/iso_gru.png"), bg = "white", height = 7)
