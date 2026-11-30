# get RAIS addresses

# setup ---------------------------------------------------------------------------------------

## management
library(arrow)

## tidy stuff
library(dplyr)
library(tidyr)
library(readr)
library(purrr)

## geocomputation
library(sf)

## custom functions
library(rrais)

crs <- 31983


# raw rais - filepaths ------------------------------------------------------------------------

## setting a root 
rais_root <- paste0(Sys.getenv("rais_path"),"temp/")
addr_folder <- paste0(Sys.getenv("thesis_repo"), "data-raw/addr/")

## files list
files <- tibble(
  path = list.files(rais_root, pattern = "rais_est-\\d+.parquet", ignore.case = T, full.names = T),
  year = stringr::str_extract(path, "\\d+")
) |> 
  tibble::rowid_to_column("file") |> 
  group_by(file)



# municipality filter -------------------------------------------------------------------------

## here, we load isochrones and check which of the 39 munis in the metro area are in the 
## new stations' catchment areas, as either treatment (up to 30 min walking distance) or controls.
## although we don't know beforehand which addresses to geolocate and we empiricallly can't trust
## rais' postcode data (cep), this avoids some unnecessary geocoding.

## we'll be a bit generous in this filter, later on we tighten to a shorter time interval.
iso <- readRDS("data/shp/shp_isochrones.RDS") |> 
  filter(stringr::str_detect(id, "Linha 02|Linha 04|Linha 09|Linha 12")) |> 
  filter(isochrone %in% c(30,60)) |>
  filter(lubridate::year(inaugura) > 2002 & lubridate::year(inaugura) <= 2019)

## downloading from geobr again since we'll need `geometry` to calculate intersections
muni <- geobr::read_metro_area() |> 
  filter(name_metro == "RM São Paulo") |> 
  st_transform(crs = crs) |> 
  st_filter(iso, .predicate = st_intersects) |> 
  st_drop_geometry() |> 
  select(ibge_7 = code_muni) |> 
  mutate(treated_in_period = 1) |> 
  right_join(read_parquet("data/aux/muni_list.parquet")) |> 
  mutate(treated_in_period = replace_na(treated_in_period, 0))

## and update the existing list of municipalities, as we'll use it further down the pipeline
muni |> write_parquet("data/aux/muni_list.parquet")
# muni <- read_parquet("data/aux/muni_list.parquet")

muni <- muni |> 
  filter(treated_in_period == 1) |> 
  pull(ibge_6)



# read and tidy addresses ---------------------------------------------------------------------

## we separate pre-2011 and post-2011 since in that year rais splitted the address info into
## separate columns.

cols <- c("cnpj_cei", "cei_vinculado", "municipio", "endereco", "nome_logradouro", 
          "numero_logradouro")

library(tictoc)
tic()
addr_pre11 <- files |> 
  filter(year < 2011) |> 
  group_split() |> 
  map(
    \(x) read_rais(pull(x, path), pull(x, year), worker_dataset = F, remove_rais_negativa = F, 
                   columns = cols, muni_filter = muni) |> 
      street_sweeper(addr = endereco, split = F) |>
      mutate(year = pull(x, year))
  )
toc() # 327.596 sec elapsed

gc()

tic()
addr_post11 <- files |> 
  filter(year >= 2011) |> 
  group_split() |> 
  map(
    \(x) read_rais(pull(x, path), pull(x, year), worker_dataset = F, remove_rais_negativa = F,
                   columns = cols, muni_filter = muni) |> 
      street_sweeper(addr = paste0(nome_logradouro, ", ", numero_logradouro), split = F) |>
      mutate(year = pull(x, year))
  )
toc() # 1320.651 sec elapsed

gc()


## in the end, we have a giant list with a lot of repeated addresses. why do we save this full list?
## because it provides a better match! of course we'll filter unique addresses when geocoding, 
## but we'll get back to this file when it's time to join rais data with treatment status.
bind_rows(addr_post11, addr_pre11) |> 
  write_parquet(paste0(addr_folder, "rais_addr-full.parquet"))