# filter work relationships - rings method

## after filtering establishments, we use their identifiers to filter workers.



# setup ---------------------------------------------------------------------------------------

options(arrow.pull_as_vector = F)

## management
library(arrow)
library(tictoc)

## tidying
library(dplyr)
library(readr)
library(tidyr)
library(purrr)
library(stringr)

## tidying functions
library(rrais)

## settings
rais_root <- paste0(Sys.getenv("rais_path"),"temp/")



# filepaths -----------------------------------------------------------------------------------

files <-  tibble(
  path = list.files(paste0(rais_root, "vinc_raw"), full.names = T),
  year = str_extract(path, "\\d+") |> as.integer()
) |> 
  filter(year < 2019)

years <- distinct(files, year) |> 
  arrange() |> 
  pull()

files <- files |> 
  split(1:nrow(files))



# read firms ----------------------------------------------------------------------------------

firms <- read_parquet(paste0(rais_root, "rais_est-filtered.parquet"), 
                      col_select = c("municipio", "cnpj_cei", "cei_vinculado", "year", "div"), 
                      as_data_frame = F) |> 
  mutate(year = as.integer(year)) |>  # it was stored wrong in 211_rais-to-parquet
  filter(year < 2019) |> 
  distinct()

cnpj_list <- firms |> 
  distinct(cnpj_cei) |> 
  collect() |> 
  pull()



# read workers --------------------------------------------------------------------------------

cols <- c("cpf", "cnpj_cei", "cei_vinculado", "genero",  "rem_med", "horas_contratadas",
          "escolaridade", "escolaridade_2005", "vinculo_ativo_31_12")

tic()
files |> 
  map(
    \(x) read_rais(
      pull(x, path), pull(x, year), columns = cols, 
      firm_filter = cnpj_list
    ) |>
      inner_join(firms) |> 
      write_parquet(paste0(rais_root, "vinc_filtered/", "rais_vinc-filtered-", pull(x, path) |>
      str_extract("\\d+-?\\d+?.parquet")))
  )
toc() # 151.528 sec elapsed
