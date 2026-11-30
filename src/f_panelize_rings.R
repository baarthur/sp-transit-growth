#' panel datasets - concentrinc rings method


panelize_rings <- function(firms, id_firm, workers, drop_individual_firms = FALSE, 
                           spatial = FALSE, id_spatial, balanced = FALSE, start_year = NULL,
                           end_year = NULL, save = FALSE, path = NULL, filename = NULL) {
  

  # dealbreakers --------------------------------------------------------------------------------
  
  if(missing(id_firm)) {
    stop("firm id not found")
  }
  
  if(!(deparse(substitute(id_firm)) %in% colnames(collect(est)))) {
    stop("firm id provided but not found in data")
  }
  
  if(spatial & missing(id_spatial)) {
    stop("spatial = TRUE but spatial id not found")
  }
  
  if(spatial & !(deparse(substitute(id_spatial)) %in% colnames(collect(est)))) {
    stop("spatial id provided but not found in data")
  }
  
  if(is.null(start_year) & !is.null(end_year)) {
    message("Warning: only start date supplied")
  }
  
  if(!is.null(start_year) & is.null(end_year)) {
    message("Warning: only end date supplied")
  }
  
  

  # pre-treatment -------------------------------------------------------------------------------
  
  df <- if(is.null(start_year)) {
    firms
  } else {
    firms |> 
      filter(year >= start_year & year <= end_year)
  }

  
  ## firms that overlap between catchment areas
  status_cols <- c("group", "system", "isochrone", "inaugura", "treated", "treat_year")

  overlap <- df |>
    select(-any_of(status_cols), -starts_with("iso")) |>
    group_by(across(everything())) |>
    summarise(n = n()) |> 
    filter(n > 1) |>
    ungroup() |>
    distinct({{id_firm}}) |>
    ## now get all relevant data agin
    inner_join(select(df, {{id_firm}}, any_of(status_cols), starts_with("iso"))) |>
    distinct() |>
    collect()

  ### the idea is to keep for each firm it's earliest catchment area and strongest treatment status
  overlap_keep <- overlap |>
    # mutate()
    slice_max(treated, by = "id_firm") |> # treated obs have priority....
    slice_min(inaugura, by = "id_firm") # ...and if both are treated, older ones come first.

  ### now we finally remove overlaps
  overlap <- overlap |>
    anti_join(overlap_keep, by = status_cols)

  df <- df |>
    anti_join(overlap)

  ## firms that change address
  movers <- df |>
    group_by({{id_firm}}) |>
    summarise(n_status = n_distinct(treat_year), n_hex = n_distinct({{id_spatial}})) |>
    filter(n_status > 1) |> # i.e. they can move unless the status doesn't change
    distinct({{id_firm}})

  df <- df |>
    anti_join(movers, by = "id_firm")

  rm(overlap, overlap_keep, movers)
  
  
  ## re-calculating treatment dummies
  ### isochrone dummies ---for treatment decayment analyses/robustness checks
  ### treated times post ---was used in twfe, left for backwards compatibility
  ### time remaining till treatment ---was used in es-twfe, left for backwards compatibility
  df <- df |> 
    mutate(iso15 = ifelse(isochrone <= 15, 1, 0), iso30 = ifelse(isochrone == 30, 1, 0),
           iso45 = ifelse(isochrone == 45, 1, 0), iso60 = ifelse(isochrone == 60, 1, 0),
           post = case_when(treat_year == 0 ~ 0, year < treat_year ~ 0, .default = 1)) |> 
    mutate(treated_post = treated*post, 
           time_to_treatment = ifelse(treated == 0, 0, year - treat_year))
  
  df <- compute(df)
  
  
  # balanced clause -----------------------------------------------------------------------------

  balance <- function(data) {
    balanced_units <- if(spatial) {
      data |>
        distinct({{id_spatial}}, year) |>
        count({{id_spatial}})
    } else {
      data |>
        distinct({{id_firm}}, year) |>
        count({{id_firm}})
    }

    balanced_units <- balanced_units |>
      collect() |>
      filter(n == max(n)) |>
      select(-n)

    data <- data |>
      inner_join(balanced_units)

    return(data)
  }

  if(balanced) {
    df <- balance(df)
  }
  
  
  
  # summarise worker data by firm ---------------------------------------------------------------

  message("Summarising worker data by firm...")
  ## note: we need na.rm = T for firms that are active but have no (official) worker.
  df <- df |>
    as_arrow_table() |> 
    select({{id_firm}}, year) |>
    full_join(workers) |>
    group_by({{id_firm}}, year) |>
    summarise(mass_vinc = n(), mass_rem = sum(rem_med, na.rm = T),
              across(starts_with("educ"), ~sum(.x, na.rm = T)),
              across(c(rem_hr, rem_med), ~mean(.x, na.rm = T), .names = "avg_{.col}")) |>
    ungroup() |>
  ## now we deal with firms with no workers by inputting `mass_vinc == 0` & fixing `NaN`s
    mutate(
      mass_vinc = ifelse(mass_rem == 0, 0, mass_vinc),
      across(starts_with("avg"), ~ifelse(mass_rem > 0, .x, 0)),
      across(starts_with("educ_"), ~ifelse(mass_rem > 0, .x/mass_vinc, 0), .names = "prop_{.col}")
    ) |>
    inner_join(df)

  if(drop_individual_firms) {
    df <- df |>
      filter(mass_vinc > 0)
    message("Removing firms with no workers")
  }
  
  
  
  # firm size -----------------------------------------------------------------------------------

  ## please see SEBRAE table
  df <- df |>
    mutate(
      size_micro = case_when(ind_man == 0 & mass_vinc < 10 ~ 1,
                             ind_man == 1 & mass_vinc < 20 ~ 1, .default = 0),
      size_small = case_when(ind_man == 0 & mass_vinc >= 10 & mass_vinc < 50 ~ 1,
                             ind_man == 1 & mass_vinc >= 20 & mass_vinc < 100 ~ 1, .default = 0),
      size_medium = case_when(ind_man == 0 & mass_vinc >= 50 & mass_vinc < 100 ~ 1,
                              ind_man == 1 & mass_vinc >= 100 & mass_vinc < 500 ~ 1, .default = 0),
      size_large = case_when(ind_man == 0 & mass_vinc >= 100 ~ 1,
                             ind_man == 1 & mass_vinc >= 500 ~ 1, .default = 0)
    )
  
  
  
  # spatial agg clause --------------------------------------------------------------------------

  if(spatial) {
    message("Summarising firm data by spatial unit...")

    df <- df |>
      collect() |>
      group_by({{id_spatial}}) |>
      mutate(treat_year = ifelse(treat_year == 0, 9999, treat_year)) |>
      mutate(treat_year = min(treat_year), group = group[which.min(treat_year)],
             system = system[which.min(treat_year)]) |>
      mutate(treat_year = ifelse(treat_year == 9999, 0, treat_year)) |>
      mutate(treated = ifelse(treat_year == 0, 0, 1)) |>
      group_by({{id_spatial}}, year, group, system) |>
      summarise(
        across(c(treated, treat_year, isochrone), min),
        # the order matters a lot! we can't use `mass_vinc` after we transform it.
        across(starts_with(c("avg_", "prop_")), ~weighted.mean(.x, mass_vinc, na.rm = T)),
        avg_vinc = mean(mass_vinc),
        across((starts_with("mass_")), sum),
        mass_firms = n_distinct(id_firm),
        across(starts_with(c("ind_", "size_")), ~sum(.x, na.rm = T)/mass_firms,
               .names = "prop_{.col}")
      ) |>
      mutate(across(starts_with(c("prop_educ", "avg_rem")), ~ifelse(mass_vinc > 0, .x, 0))) |>
      ungroup() |> 
      as_arrow_table()
  }

  if(spatial & balanced) {
    df <- df |>
      balance()
  }



  # log variables -------------------------------------------------------------------------------

  ## important: we imput log(x + 1) because of firms with no workers.
  df <- df |>
    mutate(across(starts_with(c("mass_", "avg_")), ~log(.x + 1), .names = "{col}_log"))



  # save ----------------------------------------------------------------------------------------

  if(save) {
    write_parquet(df, paste0(path, "/", ifelse(is.null(filename),"panel",filename)))
  } else {
    collect(df)
  }
  
}



# example -------------------------------------------------------------------------------------


# firms = est; workers = vinc; drop_individual_firms = FALSE
# spatial = F; balanced = F; start_year = NULL
# end_year = NULL; save = FALSE; path = NULL; filename = NULL
# id_firm <- quo(id_firm); id_spatial <- quo(id_hex)

# est <- est |> filter(group == "Line 02")
# vinc |> inner_join(distinct(est, id_firm))
# test <- panelize_rings(firms = est, id_firm = id_firm, workers = vinc, 
#                        balanced = F, spatial = F, id_spatial = id_hex, save = F)
# 
# test |> group_by(year) |> count(id_firm) |> filter(n > 1) #nrow should be 0!
# 
# wrongdoers <- test |> 
#   group_by(year) |> count(id_firm) |> filter(n > 1) |> 
#   ungroup() |> 
#   distinct(id_firm) |> 
#   select(id_firm, year, isochrone, inaugura, treated, treat_year, group, system)
# 

# firms <- firms |> 
#   inner_join(wrongdoers)