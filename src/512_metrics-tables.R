# tables dataviz

## load packages and did files
library(tinytable)
library(modelsummary)

library(purrr)
library(dplyr)
library(did)

source("src/f_summary_aggte.R")

did_main_hex <- readRDS("data/metrics/did_main_hex.RDS")
did_main_firm <- readRDS("data/metrics/did_main_firm.RDS")

did_rings_hex <- readRDS("data/metrics/did_rings_hex.RDS")
did_rings_firm <- readRDS("data/metrics/did_rings_firm.RDS")



# main results --------------------------------------------------------------------------------

## hex
aggte_main_hex <- did_main_hex |>
  mutate(
    agg = map(model, \(x) aggte(x, type = "group"))
  )

tables_main_hex <- aggte_main_hex |>
  distinct(outcome) |>
  pull(outcome) |>
  rlang::set_names() |>
  map(
    \(y) aggte_main_hex |>
      filter(outcome == y) |>
      summary_aggte(
        names_from = group,
        cluster_var = "id_hex",
        cluster_label = "hexagon"
      )
  )

iwalk(
  tables_main_hex,
  \(x, outcome) {tinytable::save_tt(x, paste0("output/tables/", outcome, "_hex.docx"))}
)


## firm
aggte_main_firm <- did_main_firm |>
  mutate(
    agg = map(model, \(x) aggte(x, type = "group"))
  )

tables_main_firm <- aggte_main_firm |>
  distinct(outcome) |>
  pull(outcome) |>
  rlang::set_names() |>
  map(
    \(y) aggte_main_firm |>
      filter(outcome == y) |>
      summary_aggte(
        names_from = group,
        cluster_var = "id_firm",
        cluster_label = "firm"
      )
  )

iwalk(
  tables_main_firm,
  \(x, outcome) {tinytable::save_tt(x, paste0("output/tables/", outcome, "_firm.docx"))}
)



# ring robustness -----------------------------------------------------------------------------

## hex
aggte_rings_hex <- did_rings_hex |>
  mutate(
    agg = map(model, \(x) aggte(x, type = "group"))
  )

table_rings_hex <- summary_aggte_rings(
  aggte_rings_hex,
  outcome_labels = c(
    Firms = "mass_firms_log",
    `Wage mass` = "mass_rem_log",
    Workers = "mass_vinc_log"
  )
)

tinytable::save_tt(
  table_rings_hex,
  "output/tables/rings_hex.docx"
)

## firm
aggte_rings_firm <- did_rings_firm |>
  mutate(
    agg = map(model, \(x) aggte(x, type = "group"))
  )

table_rings_firm <- summary_aggte_rings(
  aggte_rings_firm,
  outcome_labels = c(
    `Average wage` = "avg_rem_hr_log",
    Workers = "mass_vinc_log"
  )
)

tinytable::save_tt(
  table_rings_firm,
  "output/tables/rings_firm.docx"
)