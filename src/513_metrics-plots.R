# did matrioshkas

library(ggplot2)
library(patchwork)
library(did)

source("src/f_plot_anticipation.R")

did_ant_hex <- readRDS("data/metrics/did_ants_hex.RDS")
did_ant_firm <- readRDS("data/metrics/did_ants_firm.RDS")



# hexagon level -------------------------------------------------------------------------------

ants_firms_hex <- plot_anticipation(
  did_ant_hex,
  outcome = "mass_firms_log",
  group = "All",
  outcome_label = "ATT: number of firms (log)",
)

ggsave(
  "output/outcomes/firms_hex_ants.png",
  ants_firms_hex,
  dpi = 600,
  bg = "white",
  width = 22,
  height = 14, 
  units = "cm"
)


ants_workers_hex <- plot_anticipation(
  did_ant_hex,
  outcome = "mass_vinc_log",
  group = "All",
  outcome_label = "ATT: total employment (log)"
)

ggsave(
  "output/outcomes/workers_hex_ants.png",
  ants_workers_hex,
  dpi = 600,
  bg = "white",
  width = 22,
  height = 14, 
  units = "cm"
)

ants_wage_hex <- plot_anticipation(
  did_ant_hex,
  outcome = "mass_rem_log",
  group = "All",
  outcome_label = "ATT: wage mass (log)"
)

ggsave(
  "output/outcomes/wage_hex_ants.png",
  ants_wage_hex,
  dpi = 600,
  bg = "white",
  width = 22,
  height = 14, 
  units = "cm"
)



# firm level ----------------------------------------------------------------------------------

ants_workers_firm <- plot_anticipation(
  did_ant_firm,
  outcome = "mass_vinc_log",
  group = "All",
  outcome_label = "ATT: avg. number of employees (log)"
)

ggsave(
  "output/outcomes/workers_firm_ants.png",
  ants_workers_firm,
  dpi = 600,
  bg = "white",
  width = 22,
  height = 14, 
  units = "cm"
)

ants_wage_firm <- plot_anticipation(
  did_ant_firm,
  outcome = "avg_rem_hr_log",
  group = "All",
  outcome_label = "ATT: average hourly wage (log)"
)

ggsave(
  "output/outcomes/wage_firm_ants.png",
  ants_wage_firm,
  dpi = 600,
  bg = "white",
  width = 22,
  height = 14, 
  units = "cm"
)

