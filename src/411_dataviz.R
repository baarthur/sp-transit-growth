# panel dataviz

## maps cannot be reproduced since they use hexagon identifier, which were omitted in the released
## dataset since they would allow firm identification, against Brazil's data protection law.


# setup ---------------------------------------------------------------------------------------

library(arrow)
library(dplyr)
library(lubridate)
library(sf)
library(ggplot2)


# load data -----------------------------------------------------------------------------------

## for spatial dataviz
panel_hex <- open_dataset("data/rais/panel_est-canon-hex-ub-agg.parquet")

panel_firms <- open_dataset("data/rais/panel_est-canon-ub-agg.parquet")

grid <- readRDS("data/shp/shp_sao-rm-grid.RDS")

network <- readRDS("data/shp/shp_sao-network.RDS")

## for firm-level analysis



# maps ----------------------------------------------------------------------------------------

data <- panel_hex |> 
  filter(year %in% c(2003, 2008, 2015, 2018)) |>
  select(id_hex, year, mass_vinc, mass_firms, treat_year) |> 
  collect() |> 
  inner_join(grid) |> 
  group_by(id_hex) |> 
  arrange(year) |> 
  mutate(across(starts_with("mass_"), ~.x - .x[which.min(year)]), treat_year = max(treat_year)) |> 
  filter(year != 2003) |> 
  st_as_sf()


## fx
gg_rais_change <- function(df, y, y_label, begin, end) {
  
  lim <- df |> 
    ungroup() |> 
    st_drop_geometry() |> 
    filter(year == end) |> 
    pull({{y}}) |> max() |> abs() %*% c(-1,1) |> as.vector()
  
  scale_args <- list(palette = "RdBu", direction = 1, n.breaks = 7, limits = lim, 
                     name = "Change")
  
  ggplot() +
    geom_sf(data = df |> filter(year == end), aes(fill = {{y}}, color = {{y}})) +
    geom_sf(data = df |> filter(treat_year != 0) |> st_union(), color = "red", fill = NA, 
            linewidth = 0.5) +
    geom_sf(data = network |> filter(type == "line" & year(inaugura) <= begin), 
            color = "gray50", linewidth = 0.25) + 
    geom_sf(data = network |> filter(numero_linha %in% c("02", "04", "09", "12") &
                                       year(inaugura) > begin & year(inaugura) <= end),
            stroke = 0) +
    do.call(scale_fill_fermenter, scale_args) +
    do.call(scale_color_fermenter, scale_args) +
    spatialops::geom_bbox(data) +
    labs(title = paste0(y_label, " change"), subtitle = paste0("Between 2003 and ", end)) +
    # gganimate::transition_time(year) +
    theme_void(base_family = "Barlow") +
    theme(plot.margin = margin(5,5,5,5))
}


## mass_vinc
gg_rais_change(data, mass_vinc, "Employment", 2003, 2008)


## mass_firms
gg_rais_change(data, mass_firms, "Firms", 2003, 2008)



# raw outcome graphs --------------------------------------------------------------------------

list(c("Linha 02", "Linha 04"), c("Linha 09", "Linha 12")) |> 
  purrr::map(
    \(set) 
    panel_firms |> 
      filter(group %in% set) |> 
      group_by(id_firm) |> 
      mutate(first = min(year)) |> 
      collect() |> 
      mutate(later = ifelse(first < year(inaugura), 0, 1)) |> 
      group_by(group, later, year) |> 
      reframe(hr_wage = mean(avg_rem_hr_log)) |> 
      ggplot() + 
      geom_line(aes(x = year, y = hr_wage, group = later, color = factor(later))) + 
      labs(title = "Evolução salarial: empresas mais antigas pagam melhor?",
           color = "Abriu depois do\ntratamento?", x = "Ano", y = "Salário/hora (log)") +
      facet_wrap(vars(group)) +
      theme_minimal(base_family = "Barlow")
  )


list(c("Linha 02", "Linha 04"), c("Linha 09", "Linha 12")) |> 
  purrr::map(
    \(set) 
    panel_firms |> 
      filter(group %in% set) |> 
      group_by(id_firm) |> 
      mutate(first = min(year)) |> 
      collect() |> 
      mutate(later = ifelse(first < year(inaugura), 0, 1)) |> 
      group_by(group, later, year) |> 
      reframe(n_firms = n_distinct(id_firm)) |> 
      ggplot() + 
      geom_line(aes(x = year, y = n_firms, group = later, color = factor(later))) + 
      scale_y_continuous(labels = scales::comma_format(big.mark = " ")) +
      labs(title = "Análise de sobrevivência das empresas",
           color = "Abriu depois do\ntratamento?", x = "Ano", y = "Nº de estabelecimentos") +
      facet_wrap(vars(group)) +
      theme_minimal(base_family = "Barlow")
  )



panel_hex |>
  filter(group == "Linha 04") |>
  arrange(treat_year, year) |>
  group_by(treat_year, year) |>
  summarise(across(c(mass_vinc_log, mass_firms_log), mean)) |>
  collect() |>
  tidyr::pivot_longer(c(mass_vinc_log, mass_firms_log), names_to = "outcome", values_to = "value") |>
  ggplot() +
  geom_line(aes(x = year, y = value, color = factor(treat_year), group = factor(treat_year))) +
  geom_vline(xintercept = 2011, color = "blue", linetype = "dashed") +
  facet_wrap(vars(outcome)) +
  theme_minimal()
  
