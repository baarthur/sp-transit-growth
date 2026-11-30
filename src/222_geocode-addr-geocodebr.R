# geocode RAIS addresses
## v2 - this script uses mostly ipea's {geocodebr} instead of {tidygeocoder}. way faster and free, 
## but we use the latter for the addresses that we can't geocode with good precision.

# setup ---------------------------------------------------------------------------------------

## geocomputation
library(sf)
library(geocodebr)

## magagement
library(arrow)
library(tictoc)

## tidying
library(dplyr)
library(readr)
library(purrr)
library(stringr)

## custom functions
library(rrais)

## base folders
rais_root <- paste0(Sys.getenv("rais_path"),"temp/")
addr_folder <- paste0(Sys.getenv("thesis_repo"), "data-raw/addr/")



# load addresses ------------------------------------------------------------------------------

## muni lists - we'll use names to create a tidy address and the code to filter.
muni <- read_parquet("data/aux/muni_list.parquet") |> 
  filter(treated_in_period == 1) |> 
  select(ibge_6, ibge_7, name_muni) |> 
  mutate(ibge_6 = as.integer(ibge_6), name_muni = str_replace_all(name_muni, "_", " "))

## missing addresses
## if using "addr-missing", run this; otherwise, run the commented section.
addr_list <- read_parquet(paste0(addr_folder, "rais_addr-full.parquet"), as_data_frame = F) |> 
  distinct(municipio, nome_logradouro, numero_logradouro) |> 
  left_join(muni, by = c("municipio" = "ibge_6")) |> 
  arrange(nome_logradouro, numero_logradouro) |> 
  collect() |> 
  mutate(code_state = as.integer(str_sub(ibge_7, 1, 2)))




# geocodebr -----------------------------------------------------------------------------------

addr_fields <- definir_campos(estado = "code_state", municipio = "ibge_7", 
                              logradouro = "nome_logradouro", numero = "numero_logradouro")

tictoc::tic()
addr_geocoded <- addr_list |> 
  geocode(addr_fields, resolver_empates = T, resultado_sf = T, n_cores = 6)
tictoc::toc()


# pt 1: metro area ----------------------------------------------------------------------------

## this is very "artisanal"... you have to `slice` according to your pacience and bandwidth; e.g., 
## are you willing to let your R on for one week? use `tictoc` to experiment with time and find
## chunks that work well for you.

tic()
addr_list |>
  filter(municipio != 355030) |> 
  slice(1:10) |> #ceiling(n()/2)
  geocode_rais(save_path = paste0(addr_folder, "addr-rmsp_1.parquet"))
toc(log = T) # 36501.518 sec elapsed

tic()
addr_list |>
  filter(municipio != 355030) |> 
  slice(ceiling(n()/2)+1:100) |> 
  geocode_rais(save_path = paste0(addr_folder, "addr-rmsp_2.parquet"))
toc(log = T)



# pt 2: city proper ---------------------------------------------------------------------------



geocoded_addr <- list.files(paste0(repo, "data-raw/addr/"), pattern = "parquet$", full.names = T) |>
  map(read_parquet) |>
  bind_rows() |> 
  write_parquet(paste0(addr_folder, "addr_geocoded-unique.parquet"))
