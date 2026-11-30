# filter addresses - rings method

## this script reads RAIS' establishments database and keep only matching addresses, while providing
## them with geocoded data ---treatment status, treatment date, and isochrone.



# setup ---------------------------------------------------------------------------------------

options(arrow.pull_as_vector = F) 

## magagement
library(arrow)
library(tictoc)

## tidy stuff
library(dplyr)
library(readr)
library(tidyr)
library(purrr)
library(stringr)

## tidying functions
library(rrais)

## settings
rais_root <- paste0(Sys.getenv("rais_path"),"temp/")
addr_folder <- paste0(Sys.getenv("thesis_repo"), "data-raw/addr/")

muni_list <- read_parquet("data/aux/muni_list.parquet") |>
  filter(treated_in_period == 1) |> 
  pull(ibge_6) |> 
  as.integer()



# raw rais - filepaths ------------------------------------------------------------------------

files <-  tibble(
  path = list.files(paste0(rais_root, "est_raw"), full.names = T),
  year = as.integer(str_extract(path, "\\d+"))
) |> 
  filter(year < 2019) |> 
  group_by(year) |> 
  group_split()



# join addresses ------------------------------------------------------------------------------

## raw
addr_raw <- read_parquet(paste0(addr_folder, "rais_addr-full.parquet"), as_data_frame = F) |> 
  filter(year < 2019) |> 
  mutate(across(c(municipio, year), as.integer))

## geocoded
addr_geocoded <- readRDS(paste0(addr_folder, "addr-rings.RDS")) |> 
  map(
    \(x) sf::st_drop_geometry(x) |> 
      mutate(municipio = as.integer(municipio)) |> 
      as_arrow_table()
  )

addr <- addr_geocoded |> 
  map(
    \(x) inner_join(addr_raw, x) |> 
      mutate(across(c(cnpj_cei, cei_vinculado), as.double))
  )

remove(addr_raw, addr_geocoded)



# read firms ----------------------------------------------------------------------------------

cnpj_list <- addr |> 
  map(\(x) select(x, cnpj_cei) |> collect()) |> 
  bind_rows() |> 
  distinct() |>
  pull()


cols <- c("cnpj_cei", "cei_vinculado", "municipio", "cnae_95", "qtd_vinculos_ativos",
          "ind_rais_negativa")


firms <- files |> 
  map(
    \(x) read_rais(pull(x, path), pull(x, year), worker_dataset = F, collect = T,
                   columns = cols, muni_filter = as.integer(muni_list), firm_filter = cnpj_list) |> 
      collect()
  ) |> 
  bind_rows() |> 
  as_arrow_table()



# split into line groups and join with addr ---------------------------------------------------

firms <- addr |> 
  imap(
    \(x, idx) left_join(x, firms) |> 
      mutate(group = paste("Linha", idx)) |> 
      collect()
  ) |> 
  bind_rows()

remove(addr)



# industry tidying ----------------------------------------------------------------------------

## create new var with the 2-level code (division)
industries <- readxl::read_xlsx("data/aux/cnae.xlsx") |> 
  filter(version == "cnae_1") |> 
  select(div, industry)

firms <- firms |> 
  mutate(div = stringr::str_sub(as.character(cnae_95), 1, 2)) |> 
  left_join(industries)


## remove sketchy industries and firms over 100k workers ---typo or outlier? 
## either way, no way they're all at a single location
firms <- firms |> 
  anti_join(tibble(div = c("45", "75", "80", "85", "90", "91", "99"))) |> 
  anti_join(tibble(cnae_95 = c(70106))) |> 
  filter(qtd_vinculos_ativos < 1e5)


## make industry dummies---we'll calculate their proportion on hex
firms <- firms |> 
  mutate(
    ind_b2c = ifelse(industry == "trade and consumer services", 1, 0), 
    ind_b2b = ifelse(industry %in% c("producer services, offices, and innovation",
                                     "construction"), 1, 0),
    ind_edu = ifelse(industry == "institutions, health, and education", 1, 0),
    ind_con = ifelse(industry == "construction", 1, 0),
    ind_man = ifelse(industry == "manufacture and utilities", 1, 0),
    ind_agr = ifelse(industry == "agri and extractives", 1, 0),
  )



# treatment dummies ---------------------------------------------------------------------------

## isochrone dummies ---for treatment decayment analyses/robustness checks
## treated times post ---was used in twfe, left for backwards compatibility
## time remaining till treatment ---was used in es-twfe, left for backwards compatibility
firms <- firms |> 
  mutate(iso15 = ifelse(isochrone <= 15, 1, 0), iso30 = ifelse(isochrone == 30, 1, 0),
         iso45 = ifelse(isochrone == 45, 1, 0), iso60 = ifelse(isochrone == 60, 1, 0),
         post = case_when(treat_year == 0 ~ 0, year < treat_year ~ 0, .default = 1)) |> 
  mutate(treated_post = treated*post, 
         time_to_treatment = ifelse(treated == 0, 0, year - treat_year))



# and save :) ---------------------------------------------------------------------------------

firms |> 
  write_parquet(paste0(rais_root, "rais_est-filtered.parquet"))
