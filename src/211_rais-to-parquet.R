# pre-filter rais

## temporary files just to make our life easier, by getting over with the hard part
## (converting rais from txt to parquet). we'll delete all files inside "temp" after our work
## is done.

# setup ---------------------------------------------------------------------------------------

# management
library(arrow)
library(tictoc)

# tidy stuff
library(dplyr)
library(purrr)
library(stringr)

# custom functions
library(rrais)



# aux data - filtering cols, paths, files list ------------------------------------------------

col_firms = c("cnpj_cei", "cei_vinculado", "municipio", "cnae_95", "qtd_vinculos_ativos",
              "ind_rais_negativa", "endereco", "nome_logradouro", "numero_logradouro")

# dic <- rrais::dic_workers
col_vinc <- c("cpf", "cnpj_cei", "cei_vinculado", "escolaridade", "escolaridade_2005", 
              "genero", "rem_med", "horas_contratadas", "vinculo_ativo_31_12")

muni_list <- read_parquet("data/aux/muni_list.parquet")

rais_root <- Sys.getenv("rais_path")



# rename files --------------------------------------------------------------------------------

## firms
tibble(
  path = list.files(rais_root, full.names = T),
  year = str_extract(path, "\\d+")
) |> 
  tibble::rowid_to_column("file") |> 
  group_by(file) |> 
  group_split() |> 
  map(
    \(x) file.rename(pull(x, path), paste0(rais_root, "rais_est-", pull(x, year), ".txt"))
  )


## workers: too messy, did it by hand!



# firms in parquet ----------------------------------------------------------------------------

tic()
tibble(
  path = list.files(paste0(rais_root), pattern = "rais_est-\\d+.txt", full.names = T),
  year = str_extract(path, "\\d+")
) |> 
  tibble::rowid_to_column("file") |> 
  group_by(file) |> 
  group_split() |> 
  map(
    \(x) rais_to_parquet(
      pull(x, path), year = pull(x, year), worker_dataset = F, columns = col_firms,
      filename = paste0(rais_root, "temp/est_raw/rais_est-", pull(x, year), ".parquet")
    )
  )
toc() # 970.78 sec elapsed

gc()



# workers in parquet --------------------------------------------------------------------------

tic()
tibble(
  path = list.files(paste0(rais_root), pattern = "rais_vinc_sp-\\d+-?\\d?.txt", full.names = T),
  year = str_extract(path, "\\d+"),
  order = ifelse(str_detect(path, "-2.txt$"), 2, 1)
) |> 
  tibble::rowid_to_column("file") |> 
  group_by(file) |> 
  group_split() |> 
  map(
    \(x) rais_to_parquet(
      pull(x, path), year = pull(x, year), columns = col_vinc,
      filename = ifelse(pull(x, order) == 1, 
                        paste0(rais_root, "temp/vinc_raw/rais_vinc_sp-", pull(x, year), ".parquet"),
                        paste0(rais_root, "temp/vinc_raw/rais_vinc_sp-", pull(x, year), "-2.parquet"))
    )
  )
toc() # 14724.766 sec elapsed (roughly 4 hours), 24 files

gc()