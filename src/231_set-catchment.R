# set catchment - rings method

## this script determines a station's catchment area as a 30-min walking distance isochrone.
## treatment group follows the "rings" approach, where the outer area is used as treatment group.
## we set them as any firm up to 60 minutes from the station. each address' isochrone is appended
## to it to allow further analysis, e.g. removing 30 < d < 45 as sutva robusness check. 


# setup ---------------------------------------------------------------------------------------

## geocomputation
library(sf)
library(spatialops)

## management
library(arrow)

## tidying
library(dplyr)
library(purrr)
library(lubridate)

## parallelizing
set.seed(1)
library(furrr)
options(future.globals.maxSize = 3000*1024^2)
plan(multisession, workers = 6)

## base folders
rais_root <- paste0(Sys.getenv("rais_path"),"temp/")
addr_folder <- paste0(Sys.getenv("thesis_repo"), "data-raw/addr/")

crs <- 31983


# load files ----------------------------------------------------------------------------------

## isochrones
iso <- readRDS("data/shp/shp_isochrones.RDS")


## stations
study_lines <- c("02", "04", "09", "12")

stations <- readRDS("data/shp/shp_network.RDS") |> 
  filter(year(inaugura) > 2003 & year(inaugura) <= 2014) |> 
  mutate(id = paste0(nome_est, " (Linha ", numero_linha, ")"))


## addresses
### default option (if geocoding again from scratch)
# addr <- read_parquet(paste0(addr_folder, "addr_geocoded-unique.parquet")) |> 
#   st_as_sf(coords = c("long", "lat"), crs = 4326) |> 
#   st_transform(crs = crs)

### using recovered file
addr <- read_parquet(paste0(addr_folder, "addr_recovered.parquet")) |>
  rename(addr_tidy = address_tidy) |>
  st_as_sf(coords = c("long", "lat"), crs = 4326) |>
  st_transform(crs = crs)

### sanity check: should be 0 rows 
addr |> 
  st_drop_geometry() |> 
  group_by(addr_tidy) |> 
  reframe(n = n(), muni = n_distinct(municipio)) |> 
  filter(n != muni)



# create rings --------------------------------------------------------------------------------

## line by line
stations <- study_lines |> 
  map(
    \(x) stations |> filter(type == "station" & numero_linha == x)
  ) |> 
  set_names(study_lines)

rings <- stations |> 
  imap(
    \(x, idx) iso |> 
      filter(isochrone %in% c(15, 30, 45, 60)) |>
      right_join(st_drop_geometry(x)) |> 
      st_as_sf() |> 
      st_make_valid() |> 
      arrange(isochrone, inaugura) |> # to-do: change `summarise_sets()` "philosophy" to auto order cat1?
      ring_sets(isochrone, inaugura) |> 
      mutate(
        treated = case_when(isochrone <= 30 ~ 1, .default = 0),
        treat_year = case_when(isochrone > 30 ~ 0, month(inaugura) > 6 ~ year(inaugura) + 1, 
                               .default = year(inaugura)),
        group = paste("Linha", idx)
      ) |> 
      relocate(geometry, .after = everything()) |> 
      st_difference() 
  )


rings |> 
  saveRDS("data/shp/shp_rings.RDS")

# rings <- readRDS("data/shp/shp_rings.RDS")


grid <- bind_rows(rings) |> 
  st_union() |> 
  st_buffer(200) |> 
  h3jsr::polygon_to_cells(res = 9) |> 
  h3jsr::cell_to_polygon(simple = F) |> 
  st_transform(crs = crs) |> 
  tibble::rowid_to_column("id_hex")

grid |> 
  saveRDS("data/shp/shp_rm-grid.RDS")


# classify addresses by treatment status ------------------------------------------------------

addr <- rings |> 
  future_map(
    \(x) addr |> 
      st_join(x, st_covered_by, left = F)
  )

## sanity check: no double counting? should be TRUE.
addr |> 
  map(
    \(x) x |> group_by(municipio, addr_tidy) |> 
      reframe(n = n()) |> 
      filter(n > 1) |> 
      nrow() == 0
  ) |> 
  bind_rows()

# remove overlaps -----------------------------------------------------------------------------

## since there's a slight overlap between catchment areas of lines 2 and 4, we need to remove from
## line 2's control area some units that are treated by line 4.

overlap <- st_drop_geometry(addr[["02"]]) |> 
  inner_join(st_drop_geometry(addr[["04"]]), by = c("municipio", "addr_tidy"), 
             suffix = c("_l2", "_l4")) |> 
  filter(
    (treated_l2 == 1 & treated_l4 == 1) | # there's no one here, but better safe than sorry!
      (treated_l2 == 0 & treated_l4 == 1)
  ) |> # total: 1426 addresses
  pull(addr_tidy)


addr[["02"]] <- addr[["02"]] |> 
       filter(!(addr_tidy %in% overlap))



# join with hex -------------------------------------------------------------------------------

addr <- addr |> 
  map(
    \(x) st_join(x, grid, .predicate = st_covered_by)
  )


## sanity checks: should all be TRUE!

## everyone covered?
addr |> 
  map(
    \(x) filter(x, is.na(id_hex)) |> 
      nrow() == 0
  ) |> 
  bind_rows()

addr |> 
  map(
    \(x) group_by(x, municipio, addr_tidy) |> 
      st_drop_geometry() |> 
      summarise(n = n_distinct(id_hex)) |> 
      filter(n > 1) |> 
      nrow() == 0
  ) |> 
  bind_rows()
  


# save ----------------------------------------------------------------------------------------

addr |> 
  saveRDS(paste0(addr_folder, "addr_rings.RDS"))



# dataviz -------------------------------------------------------------------------------------


## MOVE ME TO ANOTHER FILE! I DO NOT BELONG HERE!
library(ggplot2)

lines <- readRDS("data/shp/shp_network.RDS") |> 
  filter(type == "line")

titles <- list(
  c("Linha 2 - Verde: expansões de 2006 a 2010"),
  c("Linha 4 - Amarela: inaugurações de 2010 a 2014"),
  c("Linha 9 - Esmeralda: expansões de 2007 a 2008"),
  c("Linha 12 - Safira: expansões de 2008")
) |> 
  set_names(study_lines)

study_maps <- study_lines |> 
  map(
    \(x) pluck(rings, x) |> 
      ggplot() +
      geom_sf(aes(fill = factor(treated)), color = NA, alpha = 0.75) +
      geom_sf(data = pluck(addr, x), size = 0.25, stroke = 0, color = "gray30") +
      geom_sf(data = lines |> filter(year(inaugura) <= 2002), color = "gray50") +
      geom_sf(data = pluck(stations, x), color = "gray15") +
      geom_sf(
        data = lines |> filter(numero_linha == x & year(inaugura) > 2002 & year(inaugura) <= 2014), 
        color = "gray15"
      ) +
      geom_bbox(pluck(rings, x)) +
      scale_fill_brewer(palette = "YlGnBu", labels = c("Controle", "Tratamento"), direction = -1) +
      labs(
        title = pluck(titles, x),
        subtitle = "Cada ponto no mapa representa um estabelecimento",
        fill = "Área de impacto",
        caption = "Elaborado por @baarthur0 a partir da Rais/MTE"
      ) +
      theme_void(base_family = "Atkinson Hyperlegible") %+replace%
      theme(
        plot.margin = margin(5,10,5,10),
        legend.position = "bottom"
      )
  ) |> 
  set_names(study_lines) 

study_maps |>
  imap(
    \(x, idx) ggsave(paste0("output/study-rings-L",idx,".png"), plot = x, bg = "white")
  )


## Study areas, 2006-2014
bind_rows(rings[-3]) |> 
  st_make_valid() |> 
  group_by(isochrone) |> 
  st_difference() |> 
  ggplot() +
  geom_sf(aes(fill = factor(isochrone)), color = NA, alpha = 0.75) +
  geom_sf(data = lines |> filter(year(inaugura) < 2006), color = "gray50", linewidth = 0.25) +
  geom_sf(data = bind_rows(addr[-3]), size = 0.0625, stroke = 0, color = "gray30") +
  geom_sf(
    data = bind_rows(stations[-3]) |> filter(year(inaugura) <= 2014), 
    color = "gray15"
  ) +
  geom_bbox(bind_rows(rings[-3])) +
  scale_fill_brewer(palette = "YlGnBu", labels = c("Tratamento", "Controle")) +
  labs(
    title = "Metrô e CPTM: expansões de 2006 a 2014",
    subtitle = "Cada ponto no mapa representa um estabelecimento, linhas em cinza já existiam",
    fill = "Área de impacto",
    caption = "Elaborado por @baarthur0 a partir da Rais/MTE"
  ) +
  theme_void(base_family = "Atkinson Hyperlegible") %+replace%
  theme(
    plot.margin = margin(5,10,5,10),
    legend.position = "bottom"
  )

ggsave(here("output/study-rings-all.png"), bg = "white")



