# econometric analysis - callaway and sant'anna (2021) staggered treatment

# setup ---------------------------------------------------------------------------------------

library(dplyr)
library(purrr)
library(geoarrow)
library(did)



# load panels ---------------------------------------------------------------------------------
panel_firm <- arrow::open_dataset("data/rais/panel_est-ub.parquet")

panel_hex <- arrow::open_dataset("data/rais/panel_hex-ub.parquet")

## fix hexagons & add in census data
unique_hex <- arrow::open_dataset("data/shp/unique_hex.parquet") |>
  sf::st_as_sf() |>
  sf::st_drop_geometry()

census <- arrow::open_dataset("data/shp/census_2000_hex.parquet") |>
  sf::st_as_sf() |>
  select(-var03) |> 
  sf::st_drop_geometry()

unique_hex <- left_join(unique_hex, census)

panel_firm <- panel_firm |>
  select(-c(isochrone, treat_year, group)) |>
  left_join(unique_hex)

panel_hex <- panel_hex |>
  select(-c(isochrone, treat_year, group)) |>
  left_join(unique_hex)



# define equations ----------------------------------------------------------------------------

equations_hex <- list(
  mass_vinc_log = list(outcome = "mass_vinc_log", level = "hex",
                       fml = as.formula(~pop_2000_log + income_head_2000_log + prop_ind_b2b)),
  mass_rem_log = list(outcome = "mass_rem_log", level = "hex",
                      fml = as.formula(~pop_2000_log + income_head_2000_log + prop_ind_b2b)),
  mass_firms_log = list(outcome = "mass_firms_log", level = "hex",
                       fml = as.formula(~pop_2000_log + income_head_2000_log + prop_ind_b2b))
)

equations_firm <- list(
  mass_vinc_log = list(outcome = "mass_vinc_log", level = "firm",
                       fml = as.formula(~pop_2000_log + income_head_2000_log + ind_b2b)),
  avg_rem_hr_log = list(outcome = "avg_rem_hr_log", level = "firm",
                          fml = as.formula(~pop_2000_log + income_head_2000_log + ind_b2b))
)



# automation helpers --------------------------------------------------------------------------

## definitions
groups <- c("All", "Line 02", "Line 04", "Line 09", "Line 12")

anticipation <- c(0, 1, 2, 3)

rings <- list(
  "T (0,15], C (45-60]" = list(sample = c(0:15, 46:60), control_min = 45),
  "T (15,30], C (45-60]" = list(sample = c(16:30, 46:60), control_min = 45),
  "T (30,45], C (45-60]" = list(sample = c(31:45, 46:60), control_min = 45),
  "T (0,30], C (45-60]" = list(sample = c(0:30, 46:60), control_min = 45),
  "T (0,45], C (45-60]" = list(sample = c(0:45, 46:60), control_min = 45),
  "T (0,30], C (30-60]" = list(sample = c(0:30, 31:60), control_min = 30)
)

## functions
make_att <- function(yname, idname, data, formula, anticip = 0, base_period = "varying", 
                     balanced = F) {
  att_gt(yname = yname, tname = "year", idname = idname, gname = "treat_year", data = data, 
         control_group = "notyettreated", xformla = formula, anticipation = anticip, bstrap = TRUE, 
         cband = TRUE, allow_unbalanced_panel = !balanced, base_period = base_period, 
         pl = TRUE, cores = 4)
}

subset_data <- function(data, lines, sample, control_min) {
  if(lines != "All") {
    data <- filter(data, line %in% lines)
  }
  
  new_data <- data |>
    filter(isochrone %in% sample) |>
    mutate(treat_year = if_else(isochrone > control_min, 0, treat_year)) |> 
    compute()
  
  ## fix firms that ended up with more than one treatment status
  if("id_firm" %in% names(new_data)) {
    double_treat <- new_data |> 
      distinct(id_firm, treat_year) |> 
      count(id_firm, sort = T) |> 
      filter(n > 1) |> 
      pull(id_firm)
    
    new_data <- new_data |> 
      filter(!(id_firm %in% double_treat)) |> 
      compute()
  }
  
  return(new_data)
}

run_att_grid <- function(groups, equations, anticipation, rings, data) {
  equation_grid <- tidyr::crossing(group = groups, equation = equations, ant = anticipation) |>
    mutate(outcome = map_chr(equation, "outcome"), level = map_chr(equation, "level"),
           fml = map(equation, "fml")) |>
    select(-equation)
  
  ring_grid <- tibble::enframe(rings, name = "ring_name", value = "ring") |>
    mutate(sample = map(ring, "sample"), control_min = map_dbl(ring, "control_min")) |>
    select(-ring)
  
  grid <- tidyr::crossing(equation_grid, ring_grid) |>
    mutate(
      model = pmap(
        list(group, outcome, level, fml, ant, sample, control_min),
        function(group, outcome, level, fml, ant, sample, control_min) {
          data_sub <- subset_data(data, group, sample, control_min)

          make_att(yname = outcome, idname = paste0("id_", level), formula = fml, 
                   data = data_sub, anticip = ant)
        }
      )
    )
  
  return(grid)
}



# main results --------------------------------------------------------------------------------

## here we'll set isochrones T = (0, 30] and C = (45, 60]. Results vary by geography 
## (joint spec vs line-by-line)

## hex
did_main_hex <- run_att_grid(
  groups = groups,
  equations = equations_hex,
  anticipation = 0,
  ring = rings["T (0,30], C (45-60]"],
  data = panel_hex
)
did_main_hex |>
  saveRDS("data/metrics/did_main_hex.RDS")


## firm
did_main_firm <- run_att_grid(
  group = groups,
  equations = equations_firm,
  anticipation = 0,
  ring = rings["T (0,30], C (45-60]"],
  data = panel_firm
)
did_main_firm |>
  saveRDS("data/metrics/did_main_firm.RDS")



# robustness 1 - anticipation -----------------------------------------------------------------

## hex
did_ants_hex <- run_att_grid(
  groups = "All",
  equations = equations_hex,
  ring = rings["T (0,30], C (45-60]"],
  anticipation = anticipation,
  data = panel_hex
)
did_ants_hex |>
  saveRDS("data/metrics/did_ants_hex.RDS")


## firm
did_ants_firm <- run_att_grid(
  groups = "All",
  equations = equations_firm,
  ring = rings["T (0,30], C (45-60]"],
  anticipation = anticipation,
  data = panel_firm
)
did_ants_firm |>
  saveRDS("data/metrics/did_ants_firm.RDS")



# robustness 2 - rings ------------------------------------------------------------------------

## hex
did_rings_hex <- run_att_grid(
  groups = "All",
  equations = equations_hex,
  ring = rings,
  anticipation = 0,
  data = panel_hex
)
did_rings_hex |>
  saveRDS("data/metrics/did_rings_hex.RDS")


## firm
did_rings_firm <- run_att_grid(
  groups = "All",
  equations = equations_firm,
  ring = rings,
  anticipation = 0,
  data = panel_firm
)
did_rings_firm |>
  saveRDS("data/metrics/did_rings_firm.RDS")