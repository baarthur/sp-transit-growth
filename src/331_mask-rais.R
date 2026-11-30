# mask sensitive data - rings method

## we're getting rid of any sensitive information that we haven't already removed and replacing them
## by new IDs that we can use to make panel data



# setup ---------------------------------------------------------------------------------------

library(sf)
library(arrow)
library(dplyr)

rais_root <- paste0(Sys.getenv("rais_path"),"temp/")



# firms ---------------------------------------------------------------------------------------

firms <- read_parquet(paste0(rais_root, "rais_est-filtered.parquet"), as_data_frame = F)

## a little primer on business identifiers:
### cnpj: business register used by legal entities. cei: a similar register for individuals so that
### they can pursue business ventures in a simpler way. both can be stored in a single variable,
### `cnpj_cei`, if they're the main identifier.
### a `cnpj` can also have multiple `cei`s attached to them, and this is registered in 
### `cei_vinculado` (which is otherwise 0). cei was phased out beggining in 2021, and consisted
### mostly of construction site registers. all in all, we treat both as a single firm identifier
### because a same `cnpj` can have multiple attached `cei`s in different locations.
firm_mask <- firms |> 
  distinct(cnpj_cei, cei_vinculado) |> 
  collect() |> 
  tibble::rowid_to_column("id_firm")


## now that we have a single identifier, we can delete all sensitive information. 
firms <- firms |> 
  left_join(firm_mask) |>
  select(-c(cnpj_cei, cei_vinculado, 
            #h3_address, we'll leave h3_addr for map making
            nome_logradouro, numero_logradouro,
            addr_tidy, endereco)) |>
  relocate(year, id_hex, id_firm, .before = everything())

firms |> write_parquet("data/rais/rais-est-masked.parquet")

remove(firms)

gc()



# workers -------------------------------------------------------------------------------------

workers <- open_dataset(paste0(rais_root, "/vinc_filtered"), unify_schemas = TRUE)

worker_mask <- workers |> 
  distinct(cpf) |> 
  collect() |> 
  tibble::rowid_to_column("id_worker")

workers <- workers |> 
  inner_join(worker_mask) |> 
  inner_join(firm_mask) |> 
  select(-c(cpf, cnpj_cei, cei_vinculado)) |> 
  relocate(year, id_firm, id_worker, .before = everything())

workers |> write_parquet("data/rais/rais-vinc-masked.parquet")
