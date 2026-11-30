# tidy and unify transit data
## this file takes pre-processed files from maphub (see file 121) and unify them.
## outputs: transit network and lines palette. 
## remarks: treatment status assigned to stations in the studied timeframe. 


# setup ---------------------------------------------------------------------------------------

## tidy stuff
library(purrr)
library(dplyr)
library(lubridate)

## geocomputation
library(sf)
library(spatialops)




# back from maphub: define groups ---------------------------------------------------------------------------------

study_begin <- 2003
study_end <- 2018

study_lines <- c("AMARELA", "ESMERALDA", "JADE", "LARANJA", "LILAS", "VERDE", "OURO", 
                 "PRATA", "VIOLETA", "ROSA", "RUBI", "SAFIRA")

## map lines
lines <- list.files(
  path = "data-raw/metro/tidysao",
  pattern = "shp_linha_\\d+.geojson",
  full.names = T
)

lines <- lines |> 
  map(
    \(lines)
    st_read(lines) |> 
      maphub_to_sf() |> 
      # maphub_tidy_lines() # temporarily off til we fix the date thingy
      select(-title) |> 
      relocate(stroke:geometry, .after = everything()) |> 
      relocate(empresa:numero_linha, .before = everything()) |> 
      rename(color = stroke) |> 
      mutate(
        inaugura = ifelse(
          stringr::str_detect(inaugura, "-"), inaugura,
          paste(inaugura, "01", "01", sep = "-")
        )
      ) |> 
      mutate(numero_linha = as.numeric(numero_linha), inaugura = ymd(inaugura)) |> 
      arrange(inaugura)
  ) |> 
  bind_rows() |> 
  arrange(numero_linha, inaugura) |> 
  select(-ativo)


## control and treatment groups! edit dates to the final form.
lines <- lines |>
  mutate(
    status = case_when(
      year(inaugura) < study_begin ~ 1,
      year(inaugura) <= study_end ~ 2,
      # selecting which lines should enter the control group
      nome_linha %in% study_lines ~ 3,
      # everything else is no. 4, which will be removed
      .default = 4
    )
  ) |> 
  filter(status != 4) |> 
  mutate(
    status = factor(
      status, 
      levels = c(1,2,3),
      labels = c("Always treated", "Treated", "Never treated")
    )
  ) |> 
  relocate(status, .before = geometry) |> 
  mutate(
    empresa = case_match(numero_linha, 5 ~ "VIAMOBILIDADE", 17 ~ "VIAMOBILIDADE", 
                         .default = empresa)
  )


## map stations
stations <- list.files(
  path = "data-raw/metro/tidysao",
  pattern = "shp_est_linha_\\d+.geojson",
  full.names = T
)

stations <- stations |> 
  map(
    \(stations)
    st_read(stations) |> 
      maphub_to_sf() |> 
      #maphub_tidy_stations() # temporarily off til we fix the date thingy
      select(-title) |> 
      relocate(marker.color:geometry, .after = everything()) |> 
      relocate(empresa:numero_linha, .before = everything()) |> 
      rename(color = marker.color) |> 
      mutate(
        inaugura = ifelse(
          stringr::str_detect(inaugura, "-"), inaugura,
          paste(inaugura, "01", "01", sep = "-")
        )
      ) |> 
      mutate(numero_linha = as.numeric(numero_linha), inaugura = ymd(inaugura)) |> 
      arrange(inaugura)
  ) |> 
  bind_rows() |> 
  arrange(numero_linha, nome_est, inaugura)


## double check: correct some wrong statuses
stations <- stations |>
  mutate(
    status = case_when(
      year(inaugura) < study_begin ~ 1,
      year(inaugura) <= study_end ~ 2,
      # selecting which lines should enter the control group
      nome_linha %in% study_lines ~ 3,
      # everything else is no. 4, which will be removed
      .default = 4
    )
  ) |> 
  filter(status != 4) |> 
  mutate(
    status = factor(
      status, 
      levels = c(1,2,3),
      labels = c("Always treated", "Treated", "Never treated")
    )
  ) |> 
  relocate(status, .before = geometry) |> 
  ## weird duplicate
  distinct() |> 
  mutate(
    empresa = case_match(numero_linha, 5 ~ "VIAMOBILIDADE", 17 ~ "VIAMOBILIDADE", 
                         .default = empresa)
  )



# unifying lines and stations -------------------------------------------------------------------------------------

shp_network <- lines |> 
  mutate(nome_est = NA, type = "line") |>  
  relocate(nome_est, type, .after = numero_linha) |> 
  bind_rows(stations |> mutate(type = "station")) |> 
  mutate(inaugura = case_when(year(inaugura) == 9999 ~ ymd("2040-01-01"), .default = inaugura)) |> 
  mutate(numero_linha = stringr::str_pad(numero_linha, 2, pad = "0", "left")) |> 
  mutate(across(
    c(empresa, nome_linha, nome_est),
    \(x) stringr::str_to_title(x, locale = "pt_BR")
  )) |> 
  mutate(nome_est = stringr::str_replace(nome_est, "\\bD[aeo]s?\\b", tolower))



# color palette ---------------------------------------------------------------------------------------------------

metro_colors <- shp_network |> 
  select(nome_linha, numero_linha, color) |> 
  st_drop_geometry() |> 
  distinct() |> 
  arrange(numero_linha)

metro_palette <- metro_colors |> 
  select(color) |> 
  as_vector()

names(metro_palette) <- pull(metro_colors, numero_linha)

metro_palette |> 
  saveRDS("data/plots/palette_metro.RDS")



# save network: tidyest file! -------------------------------------------------------------------------------------

shp_network |> 
  st_transform(crs = 31983) |> 
  saveRDS("data/shp/shp_network.RDS")
