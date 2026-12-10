####################
#
# Get the overlap of species that are represented in more than 1 result
#
####################

library(dplyr)
library(tidyr)
library(stringr)

nestwatch <- read.csv("model_results/binomial_BINARY_hmid_glmER.csv") |>
  filter(term == "cicada_year_binary" | term == "cicada_year_binary:h_mid") |>
  mutate(term = case_when(term == "(Intercept)" ~ "Int",
                          term == "cicada_year_binary" ~ "cic",
                          term == "cicada_year_binary:h_mid" ~ "cic:h_mid",
                          TRUE ~ term),
         stars = case_when(p_value > 0.11 ~ "",
                           p_value < 0.001 ~ "***",
                           p_value < 0.01 ~ "**",
                           p_value < 0.05 ~ "*",
                           p_value < 0.11 ~ ".")
  )|>
  pivot_wider(
    id_cols = c(Species.Name, formula, n_noncicada, n_cicada), # Keep static columns as single rows
    names_from = term, # Values here become prefixes
    values_from = c(effect, estimate, std_error, signif, p_value, 
                    conf.low, conf.high, odds_ratio, or_conf_low, 
                    or_conf_high, pct_change_odds, baseline_prob, stars), # Varying columns
    names_sep = "_"
  ) |>
  arrange(desc(n_cicada))

productivity <- read.csv("model_results/maps_gaussian_results.csv") |>
  filter(term == "cicada_year_binary") |>
  mutate(df = "productivity") |>
  mutate(term = case_when(term == "(Intercept)"            ~ "Int",
                          term == "cicada_year_binary"     ~ "cic",
                          term == "brood_y_anomaly_temp"   ~ "temp",
                          term == "brood_y_anomaly_precip" ~ "precip",
                          TRUE ~ term),
         stars = case_when(abs(t_value) < 1.6 ~ "",
                           abs(t_value) > 3.29 ~ "***",
                           abs(t_value) > 2.57 ~ "**",
                           abs(t_value) >= 1.96 ~ "*",
                           abs(t_value) > 1.6 ~ ".")
  )|>
  pivot_wider(
    id_cols     = c(Species.Name, formula, n_noncicada, n_cicada),
    names_from  = term,
    values_from = c(effect, estimate, std_error, t_value, signif,
                    conf.low, conf.high, stars),
    names_sep   = "_"
  ) |>
  arrange(desc(n_cicada))

weight <- read.csv("model_results/maps_weight_results.csv") |>
  filter(term == "cicada_year_binary" | term == "cicada_year_binary:c_end") |>
  mutate(df = "weight") |>
  mutate(term = case_when(term == "(Intercept)" ~ "Int",
                          term == "cicada_year_binary" ~ "cic",
                          term == "cicada_year_binary:c_end" ~ "cic_end_interaction",
                          term == "c_end" ~ "c_end",
                          term == "y_anomaly_precip" ~ "precip",
                          term == "y_anomaly_temp" ~ "temp",
                          TRUE ~ term),
         Species.Name = case_when(str_detect(Species.Name, "hickadee") == TRUE ~ "Chickadees",
                                  TRUE ~ Species.Name)) |>
  mutate(stars = case_when(abs(t_value) < 1.6 ~ "",
                           abs(t_value) > 3.29 ~ "***",
                           abs(t_value) > 2.57 ~ "**",
                           abs(t_value) >= 1.96 ~ "*",
                           abs(t_value) > 1.6 ~ ".") 
  ) |>
  pivot_wider(
    id_cols = c(Species.Name, formula, n_noncicada, n_cicada), # Keep static columns as single rows
    names_from = term, # Values here become prefixes
    values_from = c(estimate, std_error, signif, t_value, 
                    conf.low, conf.high, stars), # Varying columns
    names_sep = "_"
  ) |>
  arrange(desc(n_cicada))

weight_prod_overlap <- weight |>
  filter(Species.Name %in% productivity$Species.Name)
#none w productivity
weight_nest_overlap <- weight |>
  filter(Species.Name %in% nestwatch$Species.Name)
#...none with nest watch either. bummer!!   

#yeah okay, and I'm going to need to save ttf, later.

table <- bind_rows(
  (nestwatch |> select(Species.Name)),
  (productivity |> select(Species.Name)),
  (weight |> select(Species.Name))
  ) |>
  distinct()

for(i in 1:nrow(table)) {
  
  sp = table$Species.Name[i]
  
  temp_nw <- nestwatch |> filter(Species.Name == sp)
  temp_p <- productivity |> filter(Species.Name == sp)
  temp_w <- weight |> filter(Species.Name == sp)
  
  table$nest_success[i] = ifelse(nrow(temp_nw > 0),
                                 paste0(
                                   signif(temp_nw$estimate_cic, 2), 
                                   " ± ", 
                                   signif(temp_nw$std_error_cic, 2),
                                   " ", 
                                   temp_nw$stars_cic
                                   ),
                                 "")
  table$nest_success_cic[i] = ifelse(nrow(temp_nw > 0),
                                     paste0(
                                       signif(temp_nw$`estimate_cic:h_mid`, 2), 
                                       " ± ", 
                                       signif(temp_nw$`std_error_cic:h_mid`, 2),
                                       " ", 
                                       temp_nw$`stars_cic:h_mid`
                                     ),
                                     "")
  table$ttf[i] = ""
  
  table$prod[i] =ifelse(nrow(temp_p > 0),
                        paste0(
                          signif(temp_p$estimate_cic, 2), 
                          " ± ", 
                          signif(temp_p$std_error_cic, 2),
                          " ", 
                          temp_p$stars_cic
                        ),
                        "")
  
  #okay, and this is the first point at which if a species doesn't have data in two columns we would flag for removal 
  table$remove[i] = ifelse(table$prod[i] == "" & table$nest_success[i] == "",
                      TRUE,
                      FALSE)
  
  table$weight[i] = ifelse(nrow(temp_w > 0),
                           paste0(
                             signif(temp_w$estimate_cic, 2), 
                             " ± ", 
                             signif(temp_w$std_error_cic, 2),
                             " ", 
                             temp_w$stars_cic
                           ),
                           "")
  
  table$weight_cic[i] = ifelse(nrow(temp_w > 0),
                           paste0(
                             signif(temp_w$estimate_cic_end_interaction, 2), 
                             " ± ", 
                             signif(temp_w$std_error_cic_end_interaction, 2),
                             " ", 
                             temp_w$stars_cic_end_interaction
                           ),
                           "")
  
  #and now remove the species that only show up in one column
  table$remove[i] = ifelse(table$prod[i] == "" & table$weight[i] == "" & !table$Species.Name[i] %in% c("Eastern Bluebird", "Tree Swallow"),
                           TRUE,
                           table$remove[i])
  
  
}

#and now remove the species that only show up in one column
table_filtered <- table |>
  filter(remove == FALSE) |>
  select(-remove)


write.csv(table_filtered, "model_results/overlap_table.csv", row.names = FALSE)
