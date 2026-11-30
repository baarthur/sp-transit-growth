# metro_simcity.R
## generate a simcity-like plot showing transit interventions overlaid on land-use data

library(dplyr)
library(ggplot2)
library(sf)


# read data -----------------------------------------------------------------------------------

## municipality borders and urban footprint
sao_muni <- geobr::read_metro_area(2024)

sao_muni <- sao_muni |>
  filter(stringr::str_detect(name_metro, "São Paulo"))

sao_footprint <- readRDS("data/shp/shp_sao-urban.RDS")

cbd <- spatialops::shp_extract_read("data-raw/metro/SIRGAS_SHP_restricaoveiculomian.zip",
                                    crs = 31983)


## rail
metro <- readRDS("data/shp/shp_network.RDS")

metro_pre <- metro |>
  filter(lubridate::year(inaugura) < 2004)

metro_post <- metro |>
  filter(between(lubridate::year(inaugura), 2004, 2017)) |>
  mutate(inaugura_yr = factor(lubridate::year(inaugura)))

## transit lines palette
metro_pal <- readRDS("data/plots/palette_metro.RDS")


# land-use ------------------------------------------------------------------------------------

landuse <- arrow::read_parquet("data/shp/landuse_2017.parquet") |>
  select(-c(P002, R001)) |>
  rename(h3_address = h3_res9)

landuse_simcity <- landuse |>
  filter(T001 + P001 > 0 & industry != "all") |>
  mutate(
   industry = case_match(
     industry, "utilities" ~ "Manufacture", "agri and extractive" ~ "Manufacture",
     "goods producing" ~ "Manufacture",
     .default = "Commercial"
   )
  ) |>
  group_by(h3_address, Residential = P001, industry) |>
  summarise(T001 = sum(T001)) |>
  tidyr::pivot_wider(names_from = industry, values_from = T001) |>
  tidyr::pivot_longer(c(Residential, Commercial, Manufacture)) |>
  group_by(h3_address) |>
  filter(name == name[which.max(value)])

landuse_simcity$geometry <- h3o::h3_from_strings(landuse_simcity$h3_address) |>
  st_as_sfc()
landuse_simcity <- st_as_sf(landuse_simcity)


# summary stats – basic counts ----------------------------------------------------------------

bind_rows(metro_pre, metro_post) |>
  mutate(post = ifelse(lubridate::year(inaugura) < 2004, 0, 1)) |>
  filter(is.na(nome_est)) |>
  group_by(empresa, post) |>
  summarise(n_lines = n_distinct(numero_linha), geometry = st_union(geometry)) |>
  transmute(empresa = empresa, post = post, n_lines = n_lines, len = st_length(geometry)) |>
  sf::st_drop_geometry()

bind_rows(metro_pre, metro_post) |>
  sf::st_drop_geometry() |>
  mutate(post = ifelse(lubridate::year(inaugura) < 2004, 0, 1)) |>
  filter(!is.na(nome_est)) |>
  group_by(empresa, post) |>
  count()


# interventions plot --------------------------------------------------------------------------

## aesthetics shenanigans
names(metro_pal) <- paste("Line", names(metro_pal))

pal <- c(
  metro_pal,
  "Bef. 2003" = "gray50",
  "Other" = "black"
)

### we'll crop the network to zoom over relevant areas
metro_bbox <- metro_pre |>
  filter(
    !stringr::str_detect(numero_linha, "07|08|11") |
      nome_est %in% c("Itapevi", "Suzano", "Caieiras")
    )

### show local centralities on the map
df_cbd <- tibble::tribble(
  ~id,  ~name_bd,                       ~lon,        ~lat,
     1, "Old CBD (Sé)",          -46.6366663, -23.5441063,
     2, "New CBD (Faria Lima)",  -46.6820234, -23.5863828,
     3, "BD/industry (Barueri)", -46.8374912, -23.5052255,
     4, "Industrial hub (ABC)",  -46.5124505, -23.6580825
) |>
  mutate(name_bd = forcats::fct_reorder(name_bd, id)) |>
  st_as_sf(coords = c("lon", "lat"), crs = st_crs(4674))


## base map - city limits and stuff
base_map <- ggplot() +
  geom_sf(data = sao_footprint, color = NA, fill = "gray95") +
  geom_sf(
    data = sao_muni,
    aes(linetype = "Municipal\nborders"),
    color = "gray35",
    fill = NA,
    linewidth = 0.375
  ) +
  geom_sf(
    data = filter(landuse_simcity, name != "Residential" | value > 125),
    aes(fill = name), color = NA, alpha = 0.25
    ) +
  geom_sf(
    data = cbd,
    aes(linetype = "Expanded\nDowntown"),
    color = "red",
    fill = NA,
    linewidth = 0.5
  ) +
  scale_linetype_manual(
    values = c("Municipal\nborders" = "dotted",
               "Expanded\nDowntown" = "dashed")
    )


## interventions
transit_map <- base_map +
  geom_sf(
    data = metro_pre,
    aes(color = "Bef. 2003"),
    stroke = 0, linewidth = 0.375, size = 1,
    key_glyph = draw_key_point
    ) +
  geom_sf(
    data = filter(metro_post, !stringr::str_detect(numero_linha, "02|04|09|12")),
    aes(color = "Other"),
    stroke = 0,
    linewidth = 0.75,
    size = 1.25,
    key_glyph = draw_key_point
  ) +
  geom_sf(
    data = filter(metro_post, stringr::str_detect(numero_linha, "02|04|09|12") & is.na(nome_est)),
    aes(color = paste("Line", numero_linha)),
    stroke = 0,
    linewidth = 0.75,
    key_glyph = draw_key_point
  ) +
  geom_sf(
    data = filter(metro_post, stringr::str_detect(numero_linha, "02|04|09|12") & !is.na(nome_est)),
    aes(color = paste("Line", numero_linha)),
    stroke = 0,
    size = 2,
    key_glyph = draw_key_point
  ) +
  geom_sf(
    data = filter(metro_post, stringr::str_detect(numero_linha, "02|04|09|12") & !is.na(nome_est)),
    color = "white",
    stroke = 0,
    size = 1.5,
    key_glyph = draw_key_point
  )


## final map
final_map <- transit_map +
  geom_sf(data = df_cbd[1,], aes(shape = name_bd), color = "red") +
  geom_sf(data = df_cbd[2,], aes(shape = name_bd), color = "blue") +
  geom_sf(data = df_cbd[3,], aes(shape = name_bd), fill = "#14a3c7", color = "#14a3c7") +
  geom_sf(data = df_cbd[4,], aes(shape = name_bd), fill = "#964b00", color = "#964b00") +
  labs(color = "Intervention", linetype = element_blank(), fill = "Land use",
       shape = element_blank()) +
  spatialops::geom_bbox(metro_bbox) +
  scale_shape_manual(values = c(
    "Old CBD (Sé)"          = 17,
    "New CBD (Faria Lima)"  = 15,
    "BD/industry (Barueri)" = 23,
    "Industrial hub (ABC)"  = 25
    )) +
  scale_color_manual(values = rev(pal)) +
  scale_fill_manual(values = c("Commercial" = "darkblue",
                               "Residential" = "#4ad44a",
                               "Manufacture" = "#ff4f00")) +
  guides(
    color = guide_legend(
      order = 1, nrow = 3,
      override.aes = list(size = 3, stroke = 0, linewidth = 0)),
    fill = guide_legend(order = 2, nrow = 3),
    linetype = guide_legend(order = 3, nrow = 2),
    shape = guide_legend(order = 4, nrow = 4)
  ) +
  spatialops::theme_abnq_map(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.title.position = "top",
    legend.box = "horizontal"
  )

# final_map


## saving
ggsave("output/map_transit_simcity.png", plot = final_map, dpi = 300, width = 16,
       height = 13.5, un = "cm", bg = "white")
