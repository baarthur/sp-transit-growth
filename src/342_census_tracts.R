library(dplyr)
library(geoarrow)


# load census tract data ----------------------------------------------------------------------

censo <- censobr::read_tracts(2000, "Basico")
# censobr::data_dictionary(year = 2000, dataset = "tracts")

munis <- c(3550308, 3523107, 3518800, 3548807)
tracts_sf <- geobr::read_census_tract(2000, munis, simplified = F)

##' VAR01: sum of household heads
##' VAR02: sum of hhcs' income
##' VAR03: VAR01/VAR02 (we better do this by hand)
##' VAR12: total tract population


# combine census data with tracts sf ----------------------------------------------------------

censo <- censo |> 
  select(code_muni, code_tract, VAR01, VAR02, VAR03, VAR12) |>
  filter(code_muni %in% munis) |> 
  collect() |> 
  janitor::clean_names()

censo_sf <- inner_join(censo, tracts_sf) |> 
  mutate(code_tract = as.character(code_tract)) |> 
  sf::st_as_sf()


# get grid ------------------------------------------------------------------------------------

hex <- sf::st_cast(censo_sf$geometry, "POLYGON") |> 
  h3o::sfc_to_cells(9) |> 
  h3o::flatten_h3()
hex_sf <- tibble::tibble(
  h3_address = as.character(hex),
  geometry = sf::st_as_sfc(hex)
) |> 
  distinct(h3_address, .keep_all = TRUE) |> 
  sf::st_as_sf() |> 
  sf::st_transform(crs = 31983)

censo_sf <- sf::st_transform(censo_sf, crs = 31983) |> 
  mutate(geometry = sf::st_make_valid(geometry))


# areal interpolation -------------------------------------------------------------------------

conn <- duckspatial::ddbs_create_conn()
duckspatial::ddbs_register_table(conn, censo_sf, "censo_sf")
duckspatial::ddbs_register_table(conn, hex_sf, "hex")

duckspatial::ddbs_interpolate_aw(
  conn = conn,
  target = "hex",
  source = "censo_sf",
  tid = "h3_address",
  sid = "code_tract",
  extensive = c("var01", "var02", "var03", "var12"),
  weight = "total",
  mode = "duckspatial",
  name = "hex_aw"
)


# final adjustments ---------------------------------------------------------------------------

hex_censo <- duckspatial::ddbs_read_table(conn, "hex_aw")

hex_censo <- hex_censo |>
  mutate(
    pop_2000 = var12,
    income_head_2000 = var02 / var01,
    pop_2000_log = log1p(pop_2000),
    income_head_2000_log = log(income_head_2000),
    .keep = "unused"
  )

arrow::write_parquet(hex_censo, "data/shp/census_2000_hex.parquet")


# dataviz -------------------------------------------------------------------------------------
# 
# p_censo <- list()
# p_hex <- list()
# 
# p_censo[[1]] <- ggplot(censo_sf) +
#   geom_sf(aes(fill = var01, color = var01)) +
#   scale_fill_viridis_c() +
#   scale_color_viridis_c() +
#   theme_void()
# 
# p_hex[[1]] <- ggplot(hex_censo) +
#   geom_sf(aes(fill = var01, color = var01)) +
#   scale_fill_viridis_c() +
#   scale_color_viridis_c() +
#   theme_void()
# 
# p_censo[[2]] <- ggplot(censo_sf) +
#   geom_sf(aes(fill = var02, color = var02)) +
#   scale_fill_viridis_c() +
#   scale_color_viridis_c() +
#   theme_void()
# 
# p_hex[[2]] <- ggplot(hex_censo) +
#   geom_sf(aes(fill = var02, color = var02)) +
#   scale_fill_viridis_c() +
#   scale_color_viridis_c() +
#   theme_void()
# 
# p_censo[[3]] <- ggplot(censo_sf) +
#   geom_sf(aes(fill = var12, color = var12)) +
#   scale_fill_viridis_c() +
#   scale_color_viridis_c() +
#   theme_void()
# 
# p_hex[[3]] <- ggplot(hex_censo) +
#   geom_sf(aes(fill = var12, color = var12)) +
#   scale_fill_viridis_c() +
#   scale_color_viridis_c() +
#   theme_void()
# 
# patchwork::wrap_plots(p_censo)
# patchwork::wrap_plots(p_hex)
# 
# summary(sf::st_drop_geometry(censo_sf) |> select(var01, var02, var12))
# summary(sf::st_drop_geometry(hex_censo) |> select(var01, var02, var12))
# 
# 
# summary(hex_censo$renda_resp)
# 
# ggplot(hex_censo) +
#   geom_sf(aes(fill = renda_resp, color = renda_resp)) +
#   scale_fill_viridis_c() +
#   scale_color_viridis_c() +
#   theme_void()
# 
# ggplot(hex_censo) +
#   geom_sf(aes(fill = var03, color = var03)) +
#   scale_fill_viridis_c() +
#   scale_color_viridis_c() +
#   theme_void()
