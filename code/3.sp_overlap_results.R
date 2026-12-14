####################
#
# Get the overlap of species that are represented in more than 1 result
#
####################

library(dplyr)
library(tidyr)
library(stringr)
library(scales)
library(ggplot2)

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
                           p_value < 0.11 ~ "·")
  )|>
  pivot_wider(
    id_cols = c(Species.Name, formula, n_noncicada, n_cicada), # Keep static columns as single rows
    names_from = term, # Values here become prefixes
    values_from = c(effect, estimate, std_error, signif, p_value, 
                    conf.low, conf.high, odds_ratio, or_conf_low, 
                    or_conf_high, pct_change_odds, baseline_prob, stars), # Varying columns
    names_sep = "_"
  ) |>
  arrange(desc(n_cicada)) |>
  mutate(prop_gt0_cic = pmax(conf.high_cic - pmax(conf.low_cic, 0), 0) / (conf.high_cic - conf.low_cic),
         prop_gt0_cic_interaction = pmax(`conf.high_cic:h_mid` - pmax(`conf.low_cic:h_mid`, 0), 0) / (`conf.high_cic:h_mid` - `conf.low_cic:h_mid`)
         ) |>
  #round
  mutate(prop_gt0_cic = round(prop_gt0_cic, 2),
         prop_gt0_cic_interaction = round(prop_gt0_cic_interaction,2)) |>
  mutate(
    nw_stars_cic = stars_cic,
    nw_stars_cic_interaction = `stars_cic:h_mid`)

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
                           abs(t_value) > 1.6 ~ "·")
  )|>
  pivot_wider(
    id_cols     = c(Species.Name, formula, n_noncicada, n_cicada),
    names_from  = term,
    values_from = c(effect, estimate, std_error, t_value, signif,
                    conf.low, conf.high, stars),
    names_sep   = "_"
  ) |>
  arrange(desc(n_cicada))|>
  mutate(prop_gt0_cic = pmax(conf.high_cic - pmax(conf.low_cic, 0), 0) / (conf.high_cic - conf.low_cic)
  ) |>
  #round
  mutate(prop_gt0_cic = round(prop_gt0_cic, 2)) |>
  mutate(p_stars_cic = stars_cic)

weight <- read.csv("model_results/maps_weight_results.csv") |>
  filter(term == "cicada_year_binary" | term == "cicada_year_binary:c_end") |>
  mutate(df = "weight") |>
  mutate(term = case_when(term == "(Intercept)" ~ "Int",
                          term == "cicada_year_binary" ~ "cic",
                          term == "cicada_year_binary:c_end" ~ "cic_end_interaction",
                          term == "c_end" ~ "c_end",
                          term == "y_anomaly_precip" ~ "precip",
                          term == "y_anomaly_temp" ~ "temp",
                          TRUE ~ term)) |>
  mutate(stars = case_when(abs(t_value) < 1.6 ~ "",
                           abs(t_value) > 3.29 ~ "***",
                           abs(t_value) > 2.57 ~ "**",
                           abs(t_value) >= 1.96 ~ "*",
                           abs(t_value) > 1.6 ~ "·") 
  ) |>
  pivot_wider(
    id_cols = c(Species.Name, formula, n_noncicada, n_cicada), # Keep static columns as single rows
    names_from = term, # Values here become prefixes
    values_from = c(estimate, std_error, signif, t_value, 
                    conf.low, conf.high, stars), # Varying columns
    names_sep = "_"
  ) |>
  arrange(desc(n_cicada)) |>
  mutate(prop_gt0_cic = pmax(conf.high_cic - pmax(conf.low_cic, 0), 0) / (conf.high_cic - conf.low_cic),
         prop_gt0_cic_interaction = pmax(`conf.high_cic_end_interaction` - pmax(`conf.low_cic_end_interaction`, 0), 0) / (`conf.high_cic_end_interaction` - `conf.low_cic_end_interaction`)
  ) |>
  #round
  mutate(prop_gt0_cic = round(prop_gt0_cic, 2),
         prop_gt0_cic_interaction = round(prop_gt0_cic_interaction,2)) |>
  mutate(
    w_stars_cic = stars_cic,
    w_stars_cic_interaction = stars_cic_end_interaction)

ttf <- read.csv("model_results/time_to_fledge.csv") |>
  filter(term == "cicada_year_binary" | term == "cicada_year_binary:h_mid")|>
  mutate(term = case_when(
    term == "cicada_year_binary" ~ "cic",
    term == "cicada_year_binary:h_mid" ~ "cic_hmid_interaction"
  )) |>
  mutate(stars = case_when(abs(t_statistic) < 1.6 ~ "",
                           abs(t_statistic) > 3.29 ~ "***",
                           abs(t_statistic) > 2.57 ~ "**",
                           abs(t_statistic) >= 1.96 ~ "*",
                           abs(t_statistic) > 1.6 ~ "·") 
  ) |>
  pivot_wider(id_cols = c(Species.Name),
              names_from = term,
              values_from = c(estimate, std.error, t_statistic, p.value, conf.low, conf.high, effect, group, stars),
              names_sep = "_") |>
  mutate(prop_gt0_cic = 
           pmax(conf.high_cic - pmax(conf.low_cic, 0), 0) / (conf.high_cic - conf.low_cic),
         prop_gt0_cic_interaction = 
           pmax(`conf.high_cic_hmid_interaction` - pmax(`conf.low_cic_hmid_interaction`, 0), 0) / (`conf.high_cic_hmid_interaction` - `conf.low_cic_hmid_interaction`)
  ) |>
  #round
  mutate(prop_gt0_cic = round(prop_gt0_cic, 2),
         prop_gt0_cic_interaction = round(prop_gt0_cic_interaction,2)) |>
  mutate(ttf_stars_cic = stars_cic)
  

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
  temp_ttf <- ttf |> filter(Species.Name == sp)
  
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
  
  table$ttf[i] = ifelse(nrow(temp_ttf) > 0,
                        paste0(
                          signif(temp_ttf$estimate_cic, 2),
                          " ± ",
                          signif(temp_ttf$std.error_cic, 2),
                          " ",
                          temp_ttf$stars_cic
                        ),
                        "")
  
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
  
  #put proportions at the end of the table so they're all grouped together.
  table$nest_success_prop[i] = ifelse(nrow(temp_nw > 0),
                                      temp_nw$prop_gt0_cic,
                                      NA)
  table$nest_success_cic_prop[i] = ifelse(nrow(temp_nw > 0),
                                          temp_nw$prop_gt0_cic_interaction,
                                          NA)
  table$ttf_prop[i] = ifelse(nrow(temp_ttf > 0),
                             temp_ttf$prop_gt0_cic,
                             NA)
  table$prod_prop[i] = ifelse(nrow(temp_p > 0),
                              temp_p$prop_gt0_cic,
                              NA)
  table$weight_prop[i] = ifelse(nrow(temp_w > 0),
                                temp_w$prop_gt0_cic,
                                NA)
  table$weight_cic_prop[i] = ifelse(nrow(temp_w > 0),
                                temp_w$prop_gt0_cic_interaction,
                                NA)
  
  
  #and now remove the species that only show up in one column
  table$remove[i] = ifelse(table$prod[i] == "" & table$weight[i] == "" & !table$Species.Name[i] %in% c("Eastern Bluebird", "Tree Swallow"),
                           TRUE,
                           table$remove[i])
  
  
}


#table$Species.Name[table$Species.Name == "Black-capped and\n Carolina Chickadee"] = "Chickadee sp."
table$Species.Name[table$Species.Name == "Traill's Flycatcher"] = "Willow Flycatcher" #huh. guess its a MAPS holdover

#and now remove the species that only show up in one column
table_filtered <- table |>
  filter(remove == FALSE) |>
  select(-remove, -nest_success_prop:-weight_cic_prop)


write.csv(table_filtered, "model_results/overlap_table.csv", row.names = FALSE)


#HM. Okay, now take the whole table, and I want to make a matrix. In this matrix I wannnnt... every cell to be color-coded from green to purple based on the % of the confidence interval that agrees with my hypothesis. For nest success, that is positive values. For nest success cicada period that is negative values. For time to fledge that is negative values. For reproductive productivity that is positive values. For weight that is positive values. For weight cicada period that is negative values (make the slope less steep). 
table_matrix <- table |>
  #arrange by hypotheses..
  arrange(desc(nest_success_prop), desc(ttf_prop), desc(prod_prop), desc(weight_prop)) |>
  pivot_longer(
    cols = ends_with("_prop"),
    names_to = "variable",
    values_to = "proportion_gt_0",
    values_drop_na = TRUE
  ) |>
  dplyr::select(Species.Name, variable, proportion_gt_0) |>
  mutate(
    variable = sub("_prop$", "", variable)
  ) |>
  #okay, and now change prop to agreement
  mutate(hypothesis_agreement = case_when(
    variable == "nest_success" ~ proportion_gt_0,
    variable == "nest_success_cic" ~ 1-proportion_gt_0, #bc negatives agree w our hypothsis
    variable == "ttf" ~ 1-proportion_gt_0,
    variable == "prod" ~ proportion_gt_0,
    variable == "weight" ~ proportion_gt_0,
    variable == "weight_cic" ~ 1-proportion_gt_0
    
  )
  ) |>
  #set the order I want these to plot in.
  mutate(variable = factor(
    variable,
    levels = c("nest_success", "nest_success_cic", "ttf",
               "prod", "weight", "weight_cic")
  )) |>
  #add stars. um, this is a little messy I know. Probably overall this code would benefit from refactoring to join things together sooner.
  left_join(nestwatch |> select(Species.Name, nw_stars_cic, nw_stars_cic_interaction)) |>
  left_join(ttf |> select(Species.Name, ttf_stars_cic)) |>
  left_join(productivity |> select(Species.Name, p_stars_cic)) |>
  left_join(weight |> select(Species.Name, w_stars_cic, w_stars_cic_interaction)) |>
  mutate(
    stars = case_when(
      variable == "nest_success"     ~ as.character(nw_stars_cic),
      variable == "nest_success_cic" ~ as.character(nw_stars_cic_interaction),
      variable == "ttf"              ~ as.character(ttf_stars_cic),
      variable == "prod"             ~ as.character(p_stars_cic),
      variable == "weight"           ~ as.character(w_stars_cic),
      variable == "weight_cic"       ~ as.character(w_stars_cic_interaction),
      TRUE ~ ""
    )
  ) |>
  mutate(Species.Name = factor(Species.Name, levels = rev(unique(Species.Name))),
         variable = factor(
           variable,
           levels = c("nest_success", "nest_success_cic", "ttf",
                      "prod", "weight", "weight_cic")
         ))


ggplot(table_matrix, aes(x = variable, y = Species.Name, fill = hypothesis_agreement)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(
    low = "#7F7FFF",   # green at 0
    mid = "white",     # white at 0.5 #d4f6fc for light blue
    high = "orange",  # purple at 1
    midpoint = 0.5,
    limits = c(0, 1),
    labels = scales::label_percent(),
    name = "Proportion\nAgreement\nwith\nHypothesis"
  ) +
  labs(x = "Variable", y = "Species") +
  #theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    panel.background = element_rect(fill = "grey90"),
    #rescale text
    axis.text = element_text(size = 13, color = "black"),
    axis.title = element_text(size = 13)
  ) + 
  scale_x_discrete(labels = c(
    nest_success     = "Nest Success",
    nest_success_cic = "Nest Success ✕ Relative Timing",
    ttf              = "Time to Fledge",
    prod             = "Reproductive Productivity",
    weight           = "Weight",
    weight_cic       = "Weight ✕ Relative Timing"
  )) +
  geom_text(aes(label = stars),
            color = "black", 
            size = 3.5,
            nudge_y = -0.1,
            na.rm = TRUE) +
  geom_hline(yintercept = c(seq(0.5, 52.5, 1)),
             col = "black") +
  geom_vline(xintercept = c(seq(0.5, 6.5, 1)),
             col = "black")

#save at h = 900 w = 725