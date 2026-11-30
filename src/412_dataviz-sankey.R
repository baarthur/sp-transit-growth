# some more dataviz after the defense...


# setup -----------------------------------------------------------------------------------------------------------

library(dplyr)
library(tidyr)
library(ggplot2)
library(fst)



# read data -------------------------------------------------------------------------------------------------------

firms <- readRDS("data/db/panel_est-canon-ub-agg.RDS")

hex <- readRDS("data/db/panel_est-canon-hex-ub-agg.RDS")

vinc <- read_fst("data/db/rais-vinc-masked-canon.fst",
                 columns = c("id_worker", "id_firm", "ano", "rem_med", "horas_contr", "group", "treated", "inaugura"))



# worker migration - static ---------------------------------------------------------------------------------------

library(ggsankey)

sankey <- vinc %>% 
  distinct(id_worker, ano, .keep_all = T) %>% 
  filter(ano%in% c(2005, 2011) & group == "Linha 12") %>% 
  group_by(id_worker) %>% 
  arrange(ano) %>% 
  mutate(status = ifelse(treated == 0, "Controle", paste("Tratado em", lubridate::year(inaugura)))) %>% 
  # mutate(status = ifelse(treated == 1, "Treatment", "Control")) %>% 
  mutate(Post = status, Pre = lag(status, default = first(status)), .keep = "unused") %>%
  # mutate(Post = inaugura, Pre = lag(inaugura, default = first(inaugura)), .keep = "unused") %>%
  ungroup() %>% 
  tidyr::complete(id_worker, ano) %>%
  group_by(id_worker) %>% 
  mutate(
    Pre = case_when(
      is.na(lag(id_firm)) & ano == last(ano) ~ "Entrou depois",
      is.na(id_firm) ~ "Entrou depois",
      .default = Pre
    ),
    Post = case_when(
      is.na(lead(id_firm)) & ano == first(ano) ~ "Saiu da amostra",
      is.na(id_firm) ~ "Saiu da amostra",
      .default = Post
    )
  ) %>% 
  ungroup() %>% 
  make_long(Pre, Post)

ggplot(sankey, aes(x = x, next_x = next_x, node = node, next_node = next_node, fill = node, 
                   color = node)) +
  geom_sankey(flow.alpha = 0.5, show.legend = TRUE, size = 0.25) +
  # geom_sankey_label(aes(label = node)) +
  labs(title = "Mudança do endereço do trabalhador, 2003-2018", fill = "Status", color = "Status",
       subtitle = "Exemplo: se em 2003 ele se encontrava numa área tratada em 2006 e permanece lá, o status não muda",
       x = element_blank()) +
  scale_fill_brewer(palette = "Set3", direction = -1) +
  scale_color_brewer(palette = "Set3", direction = -1) +
  theme_sankey(base_family = "Barlow")




# worker migration - dynamic --------------------------------------------------------------------------------------

sankey <- vinc %>% 
  # filter(group == "Linha 02" & ano %in% c(2004:2013)) %>%
  distinct(id_worker, ano, .keep_all = T) %>% 
  select(id_worker, ano, treated, inaugura) %>% 
  mutate(status = ifelse(treated == 0, "Never treated", paste("Treated in", lubridate::year(inaugura)))) %>% 
  complete(id_worker, ano) %>% 
  group_by(id_worker) %>% 
  mutate(
    status = case_when(
      !is.na(status) ~ status,
      ano < min(ano[!is.na(status)], na.rm = T) ~ "Potential worker",
      ano > max(ano[!is.na(status)], na.rm = T) ~ "Left the sample",
      ano > min(ano[!is.na(status)], na.rm = T) ~ "Left the sample",
      # !is.na(lead(status)) & is.na(status) ~ "Trabalhador potencial",
      .default = status
    )
  ) %>% 
  ungroup() %>% 
  select(id_worker, ano, status) %>% 
  pivot_wider(id_cols = id_worker, names_from = ano, values_from = status) %>% 
  make_long(`2003`:`2018`)


sankey_firm <- vinc %>% 
  # filter(group == "Linha 02" & ano %in% c(2004:2013)) %>%
  distinct(id_firm, ano, .keep_all = T) %>% 
  select(id_firm, ano, treated, inaugura) %>% 
  mutate(status = ifelse(treated == 0, "Never treated", paste("Treated in", lubridate::year(inaugura)))) %>% 
  complete(id_firm, ano) %>% 
  group_by(id_firm) %>% 
  mutate(
    status = case_when(
      !is.na(status) ~ status,
      ano < min(ano[!is.na(status)], na.rm = T) ~ "Potential firm",
      ano > max(ano[!is.na(status)], na.rm = T) ~ "Left the sample",
      ano > min(ano[!is.na(status)], na.rm = T) ~ "Left the sample",
      # !is.na(lead(status)) & is.na(status) ~ "Trabalhador potencial",
      .default = status
    )
  ) %>% 
  ungroup() %>% 
  select(id_firm, ano, status) %>% 
  pivot_wider(id_cols = id_firm, names_from = ano, values_from = status) %>% 
  make_long(`2003`:`2018`)


ggplot(sankey, aes(x = x, next_x = next_x, node = node, next_node = next_node, fill = factor(node), 
                   color = factor(node))) +
  geom_sankey(flow.alpha = 0.9, show.legend = TRUE, size = 0.25) +
  # geom_sankey_label(aes(label = node)) +
  labs(fill = "Status", color = "Status",
       # title = "Mudança do endereço do trabalhador, 2003-2018", 
       # subtitle = "Exemplo: se em 2003 ele se encontrava numa área tratada em 2006 e permanece lá, o status não muda",
       x = element_blank()) +
  scale_fill_brewer(palette = "YlGnBu", direction = 1, na.value = "cyan") +
  scale_color_brewer(palette = "YlGnBu", direction = 1, na.value = "cyan") +
  theme_sankey(base_family = "LM Roman 10", base_size = 12) %+replace%
  theme(legend.position = "bottom")

ggsave("output/p-flow-workers.png", dpi = 300)


ggplot(sankey_firm, aes(x = x, next_x = next_x, node = node, next_node = next_node, fill = factor(node), 
                   color = factor(node))) +
  geom_sankey(flow.alpha = 0.9, show.legend = TRUE, size = 0.25) +
  # geom_sankey_label(aes(label = node)) +
  labs(fill = "Status", color = "Status",
       # title = "Mudança do endereço do trabalhador, 2003-2018", 
       # subtitle = "Exemplo: se em 2003 ele se encontrava numa área tratada em 2006 e permanece lá, o status não muda",
       x = element_blank()) +
  scale_fill_brewer(palette = "YlGnBu", direction = 1, na.value = "cyan") +
  scale_color_brewer(palette = "YlGnBu", direction = 1, na.value = "cyan") +
  theme_sankey(base_family = "LM Roman 10", base_size = 12) %+replace%
  theme(legend.position = "bottom")

ggsave("output/p-flow-firms.png", dpi = 300)


avoid <- c("Saiu da amostra", "Trabalhador potencial")

sankey %>% 
  filter(!(node %in% avoid | next_node %in% avoid)) %>% 
  ggplot(aes(x = x, next_x = next_x, node = node, next_node = next_node, fill = factor(node), 
             color = factor(node))) +
  geom_sankey(flow.alpha = 0.5, show.legend = TRUE, size = 0.25) +
  labs(title = "Mudança do endereço do trabalhador, 2003-2018", fill = "Status", color = "Status",
       subtitle = "Exemplo: se em 2003 ele se encontrava numa área tratada em 2006 e permanece lá, o status não muda",
       x = element_blank()) +
  scale_fill_brewer(palette = "Set3", direction = -1, na.value = "cyan") +
  scale_color_brewer(palette = "Set3", direction = -1, na.value = "cyan") +
  theme_sankey(base_family = "Barlow")




# summarize -------------------------------------------------------------------------------------------------------

dataviz <- firms %>% 
  select(ano, id_firm, mass_vinc, avg_rem_hr, treated, treat_year, group) %>% 
  mutate(post = ifelse(ano < treat_year, 0, 1)*treated) %>% 
  group_by(ano, group, treated, treat_year, post) %>% 
  summarise(across(mass_vinc:avg_rem_hr, mean)) %>% 
  mutate(group = stringr::str_replace(group, "Linha", "Line"))

inflation <- ipeadatar::ipeadata("PAN12_IPCAG12") %>% 
  filter(lubridate::month(date) == 12 & lubridate::year(date) %in% 2003:2018) %>% 
  mutate(ano = lubridate::year(date), inflation = ifelse(ano == 2003, 0, value/100), .keep = "none")

dataviz <- dataviz %>% 
  left_join(inflation) %>% 
  mutate(avg_rem_hr_real = avg_rem_hr*(1-inflation))

# WIP WIP WIP WIP - missing group data on hex panel!
# dataviz_hex <- hex %>% 
#   select(ano, id_hex, mass_firms_log, mass_vinc_log, avg_rem_hr_log, treated, treat_year, group) %>% 
#   mutate(post = ifelse(ano < treat_year, 0, 1)*treated) %>% 
#   group_by(ano, group, treated, treat_year, post) %>% 
#   summarise(across(mass_firms_log:avg_vinc_log, mean))


# and let them be graphs! -----------------------------------------------------------------------------------------


# avg worker per firm
dataviz %>% 
  ggplot(aes(x = ano, group = factor(treat_year), color = factor(treat_year), linetype = factor(treated))) +
  geom_line(aes(y = mass_vinc)) +
  geom_hline(yintercept = 0, linetype = "solid", color = "gray75") +
  scale_linetype_manual(values = c("dashed", "solid"), labels = c("Never treated", "Treated")) +
  labs(x = "Year", y = "Average firm employment", color = "Treatment year", linetype = element_blank()) +
  facet_wrap(vars(group)) +
  spatialops::theme_abnq(base_family = "LM Roman 10", base_size = 12)

ggsave("output/p-gross-employment.png", dpi = 300)

# avg hourly wage
dataviz %>% 
  ggplot(aes(x = ano, group = factor(treat_year), color = factor(treat_year), linetype = factor(-treated))) +
  geom_line(aes(y = avg_rem_hr_real)) +
  geom_hline(yintercept = 0, linetype = "solid", color = "gray75") +
  scale_linetype_manual(values = c("dashed", "solid"), labels = c("Never treated", "Treated")) +
  labs(x = "Year", y = "Inflation-adjusted average hourly wage", color = "Treatment year", linetype = element_blank()) +
  facet_wrap(vars(group)) +
  spatialops::theme_abnq(base_family = "LM Roman 10", base_size = 12)

ggsave("output/p-gross-realwage.png", dpi = 300)

