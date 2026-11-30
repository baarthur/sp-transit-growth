# tidy and unify transit data
## this file takes raw "geosampa" files (downloaded externally) and a manually retrieved list 
## of opening dates to perform initial tidying. we then save them as geojson, send them to 
## maphub for more detailed tidying, and unify everything in the next file (122)



# setup ---------------------------------------------------------------------------------------

## tidy stuff
library(purrr)
library(dplyr)

## geocomputation
library(sf)
library(spatialops)



# load raw lines from geosampa ----------------------------------------------------------------

## metro - current
shp_linhas <- shp_extract_read("data-raw/metro/SIRGAS_SHP_linhametro.zip", crs = 31983) |> 
  transmute(
    empresa = lmt_empres,
    numero_linha = lmt_linha,
    nome_linha = lmt_nome,
    ativo = 1,
    geometry = geometry
  )


## cptm - current
shp_linhas <- shp_extract_read("data-raw/metro/SIRGAS_SHP_linhatrem.zip", crs = 31983) |> 
  transmute(
    empresa = ltr_empres,
    numero_linha = ltr_numero,
    nome_linha = ltr_nome,
    ativo = 1,
    geometry = geometry
  ) |> 
  bind_rows(shp_linhas)


## metro - future
shp_linhas <- shp_extract_read("data-raw/metro/SIRGAS_SHP_linhametroprojeto.zip", crs = 31983) |> 
  transmute(
    empresa = lmtp_empre,
    numero_linha = lmtp_linha,
    nome_linha = lmtp_nome,
    geometry = geometry,
    ativo = 0
  ) |> 
  bind_rows(shp_linhas)


## cptm - future
shp_linhas <- shp_extract_read("data-raw/metro/SIRGAS_SHP_linhatremprojeto.zip", crs = 31983) |> 
  transmute(
    empresa = ltp_empres,
    numero_linha = ltp_linha,
    nome_linha = ltp_nome,
    geometry = geometry,
    ativo = 0
  ) |> 
  bind_rows(shp_linhas)



# load raw stations from geosampa -------------------------------------------------------------

## metro - current
shp_est <- shp_extract_read("data-raw/metro/SIRGAS_SHP_estacaometro.zip", crs = 31983) |> 
  transmute(
    empresa = emt_empres,
    nome_linha = emt_linha,
    nome_est = emt_nome,
    ativo = 1,
    geometry = geometry
  )


## cptm - current
shp_est <- shp_extract_read("data-raw/metro/SIRGAS_SHP_estacaotrem.zip", crs = 31983) |> 
  transmute(
    empresa = etr_empres,
    nome_linha = etr_linha,
    nome_est = etr_nome,
    ativo = 1,
    geometry = geometry
  ) |> 
  bind_rows(shp_est) |> 
  distinct()


## join opening dates (manually retrieved from official sources)
shp_est <- readxl::read_excel("data-raw/metro/est_datas.xlsx") |> 
  select(-situac) |> 
  right_join(shp_est) |> 
  st_as_sf()


## metro - future
shp_est <- shp_extract_read("data-raw/metro/SIRGAS_SHP_estacaometroprojeto.zip", crs = 31983) |> 
  transmute(
    empresa = emtp_empre,
    nome_linha = emtp_linha,
    numero_linha = case_match(
      nome_linha,
      "VERDE" ~ 2,
      "AMARELA" ~ 4,
      "LILAS" ~ 5,
      "LARANJA" ~ 6,
      "PRATA" ~ 15,
      "VIOLETA" ~ 16,
      "OURO" ~ 17,
      "BRONZE" ~ 18,
      "CELESTE" ~ 19,
      "ROSA" ~ 20,
      "MARROM" ~ 22
    ),
    nome_est = emtp_nome,
    inaugura = NA,
    reconst = NA,
    reforma = NA,
    ativo = 0,
    geometry = geometry
  ) |> 
  bind_rows(shp_est)


## cptm - future
shp_est <- shp_extract_read("data-raw/metro/SIRGAS_SHP_estacaotremprojeto.zip", crs = 31983) |> 
  transmute(
    empresa = etp_empres,
    nome_linha = etp_linha,
    numero_linha = case_match(
      nome_linha,
      "RUBI" ~ 7,
      "ESMERALDA" ~ 9,
      "TURQUESA" ~ 10,
      "CORAL" ~ 11,
      "SAFIRA" ~ 12,
      "JADE" ~ 13,
      "ONIX" ~ 14,
    ),
    nome_est = etp_nome,
    inaugura = NA,
    reconst = NA,
    reforma = NA,
    ativo = 0,
    geometry = geometry
  ) |> 
  rbind(shp_est)



# save basic tidy files -------------------------------------------------------------------------------------------

shp_linhas |> saveRDS("data-raw/metro/shp_sao_linhas.RDS")
shp_est |> saveRDS("data-raw/metro/shp_sao_est.RDS")



# manual tidying: sending to maphub -------------------------------------------------------------------------------

## map selected lines
linhas <- shp_est |> 
  select(numero_linha) |> 
  st_drop_geometry() |> 
  distinct() |> 
  arrange(numero_linha) |> 
  as_vector()


## save lines
linhas |> 
  map(
    \(linhas)
    shp_linhas |> 
      filter(numero_linha == linhas) |> 
      st_write(., dsn = paste0("data/shp/sao-raw/tidysao/i/shp_linha_",linhas, ".geojson"), append = F)
  )


## save stations
linhas |> 
  map(
    \(linhas)
    shp_est |> 
      filter(numero_linha == linhas) |> 
      st_write(., dsn = paste0("data/shp/sao-raw/tidysao/i/shp_est_linha_",linhas, ".geojson"), append = F)
  )