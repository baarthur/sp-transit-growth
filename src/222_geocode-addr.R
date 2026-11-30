# geocode RAIS addresses
## this script pass tidy addresses into a geocoding API, remove duplicates, and consolidate them.
## it's a rather continuous process, because geocoding is burdensome. 

## CAUTION: "here" API can be VERY EXPENSIVE. for a free option, use "arcgis"



# setup ---------------------------------------------------------------------------------------

## geocomputation
library(sf)
library(tidygeocoder)

## magagement
library(arrow)
library(tictoc)

## tidying
library(dplyr)
library(readr)
library(purrr)
library(stringr)


## parallelizing
## USE IT WISELY. IT WAS A MISTAKE TO PARALLELIZE THE HERE MAPS API. YOU'VE BEEN WARNED.
# set.seed(1)
# library(future)
# library(furrr)
# workers <- 6 # change workers depending on your system! change here because we'll also use later.
# plan(multisession, workers = workers)
# furrr_options(seed = T)

## custom functions
library(rrais)


## base folders
rais_root <- paste0(Sys.getenv("rais_path"),"temp/")
addr_folder <- paste0(Sys.getenv("thesis_repo"), "data-raw/addr/")



# load addresses ------------------------------------------------------------------------------

## muni lists - we'll use names to create a tidy address and the code to filter.
muni <- read_parquet("data/aux/muni_list.parquet") |> 
  filter(treated_in_period == 1) |> 
  select(ibge_6, name_muni) |> 
  mutate(ibge_6 = as.integer(ibge_6), name_muni = str_replace_all(name_muni, "_", " "))

## missing addresses
## if using "addr-missing", run this; otherwise, run the commented section.
addr_list <- read_parquet(paste0(addr_folder, "rais_addr-full.parquet"), as_data_frame = F) |> 
  distinct(municipio, addr_tidy) |> 
  left_join(muni, by = c("municipio" = "ibge_6")) |> 
  arrange(addr_tidy) |> 
  collect()



# geocoding functions -------------------------------------------------------------------------

## a simple wrapper
geocode_rais <- function(x, method = "arcgis", save_path = NULL, as_sf = FALSE, crs = 4326, ...) {
  
  if(!is.null(save_path)) {
    if(as_sf) {
      if(stringr::str_detect(save_path, "[RDS][rds]$")) {
        stop("When saving data as sf, please provide a `save_path` with the `.RDS` extension.")
      }
    } else {
      if(!stringr::str_detect(save_path, "parquet$")) {
        stop("Please provide a `save_path` with the `.parquet` extension")
      }
    } 
  }
  
  df <- x |>
    mutate(query = paste0(addr_tidy, " - ", name_muni)) |>
    geocode(address = query, method = method, ...) |> 
    filter(!(is.na(lat) | is.na(long)))
  
  if(as_sf) {
    df <- df |> 
      st_as_sf(coords = c("long",'lat'), crs = 4326)
    if(crs != 4326) {
      df <- df |>
        st_transform(crs = crs)
    }
  }
  
  if(is.null(save_path)) {
    return(df)
  } else {
    if(as_sf) {
      df |> saveRDS(save_path)
    } else
      df |> write_parquet(save_path)
  }
}


## using furrr to parallelize — i HIGLY discourage it now!
future_geocode <- function(x, limit = NULL, method = "arcgis", save_path = NULL, as_sf = FALSE, 
                           crs = 4326, ...) {
  
  if(!is.null(save_path)) {
    if(as_sf & !stringr::str_detect(save_path, "[RDS|rds]$")) {
      stop("When saving data as sf, please provide a `save_path` with the `.RDS` extension.")
    } else {
      if(!stringr::str_detect(save_path, "parquet$")) {
        stop("Please provide a `save_path` with the `.parquet` extension")
      }
    }
  }
  
  n_rows <- nrow(x)/workers
  
  df <- x |>
    mutate(query = paste0(addr_tidy, " - ", name_muni)) |>
    split(ceiling(seq_along(1:nrow(.))/n_rows)) |> 
    future_map(
      \(x) x |>
        geocode(address = query, method = method, ...)
    ) |>
    bind_rows() |>
    filter(!(is.na(lat) | is.na(long)))
  
  if(as_sf) {
    df <- df |> 
      st_as_sf(coords = c("long",'lat'), crs = 4326)
    if(crs != 4326) {
      df <- df |>
        st_transform(crs = crs)
    }
  }
  
  if(is.null(save_path)) {
    return(df)
  } else {
    if(as_sf) {
      df |> saveRDS(save_path)
    } else
      df |> write_parquet(save_path)
  }
}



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

## USE "here" AT YOUR OWN RISK. IT IS EXPENSIVE.

tic()
addr_list |>
  filter(municipio == 355030) |> 
  slice(1:ceiling(n()/4)) |>
  # future_geocode(method = "here") |>
  geocode_rais(save_path = paste0(addr_folder, "addr-sao_paulo-1.parquet"))
toc(log = T) # 5006.62 sec elapsed ~ 23.72858 addr/sec

tic()
addr_list |>
  filter(municipio == 355030) |> 
  slice(ceiling(n()/4 + 1):ceiling(n()/2)) |>
  # future_geocode(method = "here") |>
  geocode_rais(save_path = paste0(addr_folder, "addr-sao_paulo-2.parquet"))
toc(log = T) # 21346.961 sec elapsed ~ 

tic()
addr_list |>
  filter(municipio == 355030) |> 
  slice(ceiling(n()/2 + 1):ceiling(3*n()/4)) |>
  # future_geocode(method = "here") |>
  geocode_rais(save_path = paste0(addr_folder, "addr-sao_paulo-3.parquet"))
toc(log = T) # 31869.94 sec / 117758*5 ~ 18.47 queries/sec

tic()
addr_list |>
  filter(municipio == 355030) |> 
  slice(ceiling(3*n()/4 + 1):ceiling(n())) |> 
  # future_geocode(method = "here") |>
  geocode_rais(save_path = paste0(addr_folder, "addr-sao_paulo-4.parquet"))
toc(log = T) # 5412.099 sec / (19627 * 5 + 19626) ~ 21.75884 queries/sec



# final round: what's missing from the missing list? ------------------------------------------

## reiterate after end
geocoded_addr <- list.files(paste0(repo, "data-raw/addr/"), pattern = "parquet$", full.names = T) |>
  map(read_parquet) |>
  bind_rows()

missing_addr <- anti_join(addr_list, geocoded_addr)

tic()
missing_addr |>
  geocode_rais(save_path = paste0(addr_folder, "addr-sao_paulo-5.parquet"))
toc(log = T) # 2390.416 sec elapsed / 9690 ~ 4.053688 queries/sec

geocoded_addr <- list.files(paste0(repo, "data-raw/addr/"), pattern = "parquet$", full.names = T) |>
  map(read_parquet) |>
  bind_rows() |> 
  write_parquet(paste0(addr_folder, "addr_geocoded-unique.parquet"))
