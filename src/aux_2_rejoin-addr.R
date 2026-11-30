# aux file - rejoin addresses

## fits between 231_set-catchment-canon and 311_filter_est-canon

library(dplyr)
library(arrow)
library(sf)

addr_folder <- paste0(Sys.getenv("thesis_repo"), "data-raw/addr/")

addr_raw <- readRDS(paste0(addr_folder, "addr_recovered.RDS"))
addr <- read_parquet(paste0(addr_folder, "addr_recovered.parquet"))

## benchmark
benchmark <- read_parquet(paste0(addr_folder, "rais_addr-full.parquet"), as_data_frame = F) |> 
  distinct(year) |> 
  collect()


arrow::read_parquet('/Volumes/Extreme SSD/transit-econ/data-raw/rais-id/temp/vinc_raw/rais_vinc_sp-2003.parquet',
                    as_data_frame = F) |> 
  names()
