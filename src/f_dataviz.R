gg_rais_change <- function(df, y, y_label, begin, end) {
  
  lim <- c(pull(brk[[as.character(end)]], min_mass_vinc), 
           pull(brk[[as.character(end)]], max_mass_vinc))
  
  ggplot() +
    geom_sf(data = df |> filter(year == end), aes(fill = {{y}}, color = {{y}})) +
    geom_sf(data = df |> filter(treat_year != 0) |> st_union(), color = "red", fill = NA, 
            linewidth = 0.5) +
    geom_sf(data = network |> filter(type == "line" & year(inaugura) <= begin), 
            color = "gray50", linewidth = 0.25) + 
    geom_sf(data = network |> filter(numero_linha %in% c("02", "04", "09", "12") &
                       year(inaugura) > begin & year(inaugura) <= end),
            stroke = 0) +
    scale_fill_fermenter(palette = "RdBu", direction = 1, n.breaks = 7, limits = lim) +
    scale_color_fermenter(palette = "RdBu", direction = 1, n.breaks = 7, limits = lim) +
    spatialops::geom_bbox(data) +
    labs(title = paste0(y_label, " change"), subtitle = paste0("Between 2003 and ", end),
         fill = "Change", color = "Change") +
    # gganimate::transition_time(year) +
    theme_void(base_family = "Barlow") +
    theme(plot.margin = margin(5,5,5,5))
}

f(data, mass_vinc, "Employment", 2003, 2018)
