# panel setup - rings method

# setup ---------------------------------------------------------------------------------------

## management
library(arrow)

## tidy stuff
library(dplyr)
library(tidyr)
library(purrr)

## geocomp
library(sf)

source("src/f_panelize_rings.R")
options(arrow.pull_as_vector = FALSE)



# firms - load and tidy -----------------------------------------------------------------------

est <- open_dataset("data/rais/rais-est-masked.parquet")

blacklist <- est |> 
  filter(if_any(starts_with("ind_"), ~is.na(.x))) |> # input errors in cnae, we can't save it :(
  distinct(id_firm)
  
est <- est |> 
  anti_join(blacklist) |> # ensure we remove all years of the faulty firms 
  filter(year < 2018) |> 
  mutate(group = str_replace(group, "Linha", "Line")) |> # for easier plots in english
  mutate(system = ifelse(group %in% c("Line 09", "Line 12"), "Regional Metro", "Metro"))

## remove treatment dummies---we better create them inside the panelize() function
est <- est |> 
  select(-c(iso15, iso30, iso45, iso60, post, treated_post, time_to_treatment))

rm(blacklist)


# workers - load and tidy ---------------------------------------------------------------------

# open_dataset("data/rais/rais-vinc-masked.parquet") |>
#   names()

vinc <- open_dataset("data/rais/rais-vinc-masked.parquet")

## remove if worker hasn't worked and if we don't know education level
## obs.: grad school (escolaridade >= 10) is truncated inside escolaridade = 9 if year <= 2005; 
## however, this is less than 1% of data.
vinc <- vinc |> 
  mutate(escolaridade = ifelse(is.na(escolaridade), escolaridade_2005, escolaridade)) |> 
  filter(horas_contratadas > 0 & rem_med > 0 & year < 2018 & escolaridade > 0) |> 
  mutate(
    rem_hr = rem_med/horas_contratadas, #educ_analf = ifelse(escolaridade == 1, 1, 0),
    # educ_fu1i = ifelse(escolaridade == 2, 1, 0), educ_fu1c = ifelse(escolaridade == 3, 1, 0),
    # educ_fu2i = ifelse(escolaridade == 4, 1, 0), educ_fu2c = ifelse(escolaridade == 5, 1, 0),
    # educ_medi = ifelse(escolaridade == 6, 1, 0), educ_medc = ifelse(escolaridade == 7, 1, 0),
    # educ_supi = ifelse(escolaridade == 8, 1, 0), educ_supc = ifelse(escolaridade == 9, 1, 0),
    # educ_mest = ifelse(escolaridade == 10, 1, ifelse(escolaridade == 9 & year < 2006, NA, 0)), 
    # educ_dout = ifelse(escolaridade == 11, 1, ifelse(escolaridade == 9 & year < 2006, NA, 0)),
    educ_fu2c = ifelse(escolaridade <= 4, 1, 0),
    educ_medc = ifelse(escolaridade %in% c(5, 6), 1, 0),
    educ_supi = ifelse(escolaridade %in% c(7,8), 1, 0),
    educ_supc = ifelse(escolaridade >= 9, 1, 0)
  )



# firm level ----------------------------------------------------------------------------------

## unbalanced

panelize_rings(est, id_firm, vinc, id_spatial = id_hex, balanced = F, save = T, 
               path = "data/rais", filename = "panel_est-ub.parquet")

panelize_rings(est, id_firm, vinc, spatial = T, id_spatial = id_hex, balanced = F, save = T, 
               path = "data/rais", filename = "panel_hex-ub.parquet")