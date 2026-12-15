#########################################
#
#
# Cicadas may affect nesting birds in three ways: 
# (i) percent of nests that succeed or fail, 
# (ii) getting a little more specific to success or failure
#     a) keep all observations and code full failure as 0% fledge and then calculate % fledge for everything else. Always based on the number HATCHED not the number of eggs laid. 
#
# This script creates datasets and runs these models.
#
#
##########################################

library(dplyr)
library(lme4)
library(tidyverse)
library(assertthat)
library(statuser) # table2
library(stringr) # text selection
library(lubridate) # handling dates
library(ggplot2) # plotting
library(png) #for the cicada image
library(broom.mixed) #for pulling variables out of glmer models
#library(effects) # plotting logistic regression effects

source("code/2.functions.R")

#prevent scientific notation to make a trend table easier to read
options(scipen=999)

# Read in location.ID climate data
climate_data<- read.csv("data/filtered_climate_data.csv") |>
  #and just in case some climate locations have been duplicated because we've run that climate code a lot..
  distinct(Year, Location.ID, .keep_all = TRUE)
# Read in the cicada emergence data
cicada_bounds <- read.csv("data/cicada_bounds_latitude_by_j_date.csv")

# Dataframe with nest success info and cicada emergence info for nestboxes that are in counties with cicadas
analysis_df <- read.csv("data/nestboxes_w_county+cicada.csv",
                                    sep = ",",
                                    header = TRUE, 
                                    stringsAsFactors = FALSE,
                                    row.names = NULL) %>%
  mutate(em1_cicada_year = NA) %>%
  mutate(em2_cicada_year = NA) %>% #add new columns that we will fill in
  dplyr::relocate(Year, .before = emergence_three) %>%
  mutate(
    em1_cicada_year = case_when(
      Year == emergence_three ~ 0,
      FALSE ~ em1_cicada_year
    ),
    em2_cicada_year = case_when(
      Year == emergence_four ~ 0,
      FALSE ~ em2_cicada_year
    )
  ) %>%
  mutate(em1_cicada_year = ifelse(is.na(em1_cicada_year), Year - emergence_three, em1_cicada_year),
         em2_cicada_year = ifelse(is.na(em2_cicada_year), Year - emergence_four, em2_cicada_year)) %>%
  rowwise() %>%
  # Create CicadaYear Column 
  mutate(cicada_year = ifelse(
    abs(em1_cicada_year) <= abs(em2_cicada_year),  # Condition: Compare absolute values
    em1_cicada_year,                               # If TRUE, use em1_cicada_year
    em2_cicada_year                                # If FALSE, use em2_cicada_year
  )) %>%
  ungroup() %>%
  #add in the climate data
  left_join(climate_data, by = c("Location.ID","Year")) %>%
  #filter out data if it's one of the few cases we failed to collect climate data
  #before = 272,698 rows
  filter(!is.na(y_anomaly_temp)) |>
  #after = 229,891 rows
  #able to get climate data for 84.3% of nests. Pretty great recovery amount. Discussed this in previous years working on this project, not too worried about recovering the other data. Have every reason to assume this error is randomly distributed.
  #I do treat a few locations differently because 2025 is missing about 1k locations. If those nests weren't laid IN 2025, then they still get included here and their y_anomaly_temp is based off 45 years instead of 46 years of climate data.
  #and I should also filter out those nestbox entries that occurred in non-cicada counties. 
  #If it's a nest that never would have experienced a cicada emergence
  #then the survival of those birds are not relevant to this experiment
  filter(!is.na(cicada_year),
         MULT_BROOD <= 2 #filter out multiple broods over 2
         ) |>
  #after = 150,765 nests.
  #DEPRECIATED COMMMENT -----------
  #As well, previous analyses (Bella's work on this project) looked multiple years in the past + future of a cicada emergence. But, there are a lot of things that could vary between years. I want to try and control for the effect of cicada emergence as much as possible. Therefore, just going to look at the year before, year of, and year after a cicada emergence
  #DEPRECIATED COMMMENT -----------
  #we actually will NOT filter those out, and instead after consideration keep them. We can ask a more limited question about knock-on effects later down in the script, but as our main analyses, really interested in comparing cicada years to all the other years, and being able to look at the effects of birds exposed to cicadas vs birds not exposed to cicadas within the same year! that will give us a more comprehensive look at the effects of cicadas hashtag-yay
  #filter(cicada_year %in% c(-1, 0, 1)) |>
  #after = 30,805 observations 
  #HM. And actually for the two-brood records we don't want to remove these completely, it's just that we want to keep only one record. Let's use distinct() but for the most part I've already handled it. Either it was a year of a cicada emergence, a year earlier, or a year after. Most multiple broods are not overlapping in years as well. And for those multiple broods that do overlap in years in some counties, we're solid b/c they're just duplicates of each other anyway.
  group_by(Attempt.ID, Location.ID, Year, Hatch.Date) |>
  distinct(Attempt.ID, Location.ID, Year, Hatch.Date, .keep_all = TRUE) |>
  ungroup() |> 
  # after = 30,764 observations
  mutate(cicada_year_binary = case_when(
    cicada_year == 0 ~ 1, #binary 1 when cicadas have emerged, bc its the change. I know it doesn't match the layout of the -1/0/1 but that's okay..
    TRUE ~ 0
  ),
  pre_emergence = as.factor(case_when(
    cicada_year == -1 ~ 0, #year before the cicadas
    cicada_year == 0 ~ 1, #when cicadas have emerged, so 1 = effect of cicada
    cicada_year == 1 ~ NA,
    TRUE ~ NA
  )),
  post_emergence = as.factor(case_when(
    cicada_year == -1 ~ NA,
    cicada_year == 0 ~ 0, #when cicadas have emerged
    cicada_year == 1 ~ 1, # 1 = effect of post-cicada
    TRUE ~ NA
  ))) |>
  #make our other variables of interest: pct_fledged and time_to_fledge
  mutate(pct_fledged = ifelse(Young.Total == 0, NA, Young.Fledged / Young.Total),
         time_to_fledge = (lubridate::interval(ymd(Hatch.Date), ymd(Fledge.Date)))/days()
  ) |>
  # make a true/false nest success based on pct_fledged
  mutate(nest_success_tf = ifelse(pct_fledged > 0, 1, 0)) |> #if any young fledged = 1
  # and then account for cases when pct_fledged is not known, but because an Outcome has been recorded, we know if the nest was successful or not
  mutate(nest_success_tf = case_when(
    is.na(nest_success_tf) & Outcome %in% c("s1") ~ 1, 
    is.na(nest_success_tf) & Outcome %in% c("f", "f1", "f2", "f3", "f4", "f6", "f7") ~ 0, 
    #I went back and forth about f4 b/c only young of brood parasites fledged still == success in raising young (in the 10 relevant cases where it occurs) b/c SOME number of young were successfully raised. 1 HOSP, 2 CAWR, 7 EABL - BUT. there are likely nests categorized only as 'f' that are actually 'f4' - therefore since nestwatch considers f4 to be a nest failure state I will as well.
    #there's also 43 weird cases where b/c of ? entry error ? nestwatch error ? we have a !is.na(time_to_fledge) column, but a blank Outcome column + no information about the number of young. But, if any young FLEDGED, we know at least some made it, and should classify these as successful nests.
    is.na(nest_success_tf) & !is.na(time_to_fledge) ~ 1, #successful nest
    !is.na(nest_success_tf) ~ nest_success_tf
    ),
    #and, if we know the nest failed and otherwise don't have pct_survival, we know survival = 0
    pct_fledged = case_when(
      is.na(pct_fledged) & nest_success_tf == 0 ~ 0,
      TRUE ~ pct_fledged
    )
  ) |>
  # remove Outcome = f5, where there's human intervention to remove a nest for invasive sp management (cough cough House Sparrow)
  filter(!Outcome %in% "f5") |>
  # after = 30,029
  # move columns around for my convience and interpretation..
  dplyr::relocate(pct_fledged:nest_success_tf, .after = Outcome) |>
  # and we only need to keep records that have at least one of our outcome variables
  filter(!is.na(nest_success_tf) | !is.na(time_to_fledge)) |>
  # after = 29,761 records
  #and remove unexpected outcomes like negative fledge times, and pct_fledged that are not between 0 and 1 (time to fledge is probably still too high but we can deal with that later at that analysis.)
  filter(time_to_fledge > 0 & time_to_fledge < 50 | is.na(time_to_fledge),
         pct_fledged >= 0 & pct_fledged <= 1 | is.na(pct_fledged)) |>
  #after = 29,710 records
  #make chickadees the same species.name, ~80 Black-capped observations per cicada_year. -> NOPE. Not doing that anymore. Hold-over from -1,0,1 analysis and just, not needed. They can stand on their own.
  #mutate(Species.Name = case_when(
  #  str_detect(Species.Name, "Chickadee") ~ "Black-capped and\n Carolina Chickadee",
  #  TRUE ~ Species.Name
  #))  |>
  # select just the info we need, don't need all 46 variables.
  dplyr::select(Attempt.ID, Location.ID, Species.Name, First.Lay.Date:nest_success_tf, BROOD_NAME, MULT_BROOD, ST_CNTY_CODE, cycle, Year, emergence_three, emergence_four, cicada_year:post_emergence) |>
  # calculate nest asynchony with cicada emergence dates
  # first get back the Latitude column
  left_join(
    (read.csv("data/nestwatchV6/attempts_locs_20260120.csv") |>
       dplyr::select(Location.ID, Latitude) |>
       distinct()), 
    by = "Location.ID"
  ) |>
  #add in average time between lay/hatch/fledge per species
  #fyi this code gets a little complicated but I'm using an
  #anonymous function to left_join a summarized version of the analysis_df to this point
  (\(df) {
    df |>
      left_join(
        (#timing averages
          df |>
            mutate(time_lay_to_hatch = (lubridate::interval(ymd(First.Lay.Date), ymd(Hatch.Date)))/days(),
                   time_lay_to_fledge = (lubridate::interval(ymd(First.Lay.Date), ymd(Fledge.Date)))/days()
            ) |>
            group_by(Species.Name) |>
            summarize(time_hatch_to_fledge = round(mean(time_to_fledge, na.rm = TRUE)),
                      time_lay_to_hatch = round(mean(time_lay_to_hatch, na.rm = TRUE)),
                      time_lay_to_fledge = round(mean(time_lay_to_fledge, na.rm = TRUE))
            ) |>
            mutate(add = time_lay_to_hatch + time_hatch_to_fledge,
                   delta = add - time_lay_to_fledge) #awesome, those all add up. I don't care about a delta of a 1 b/c that's just rounding errors and that minor error is fine with me. I want these averages to be in whole-days so they're on the same level as nests where am not needing to add averages.
          ), 
        by = "Species.Name"
      ) #close left join
  })() |> #close and execute anonymous function B)
  #table2(analysis_df$Hatch.Date == "", analysis_df$Fledge.Date == "", analysis_df$nest_success_tf)
#so most cases with no information about hatch and fledge date had 0 success.
#but some also WERE successful, which means we need to estimate off species averages from hatch.date
  # calculate j_date for hatch date and fledge date. When one is unknown but nest is successful, calculate based on average for that species. When one is unknown and nest is UNSUCCESSFUL, also calculate based on average for that species. If the nest survived how much cicada WOULD it have experienced.
  mutate(
    jday_lay = lubridate::yday(as.Date(First.Lay.Date)),
    jday_hatch = lubridate::yday(as.Date(Hatch.Date)),
    jday_fledge = lubridate::yday(as.Date(Fledge.Date))
         ) |>
  #okay, if no hatch date, calculate off 1) fledge date 2) lay date
  mutate(jday_hatch = case_when(
    !is.na(jday_hatch) ~ jday_hatch, #no issues
    is.na(jday_hatch) & !is.na(jday_fledge) ~ (jday_fledge - time_hatch_to_fledge), #no hatch date but fledge available
    is.na(jday_hatch) & !is.na(jday_lay) ~ (jday_lay + time_lay_to_hatch)
  )) |> #ran table(is.na(analysis_df$jday_hatch)) and we have data for everything now :)
  #okay now if no fledge data, calculate off hatch date bc we have it for all birds
  mutate(jday_fledge = case_when(
    !is.na(jday_fledge) ~ jday_fledge, #no issues
    is.na(jday_fledge) & !is.na(jday_hatch) ~ (jday_hatch + time_hatch_to_fledge)
  )) |> #table(is.na(analysis_df$jday_hatch)) #yay, data for everything :) we don't care abt missing jday_lay because we won't use those in our analysis.
  #and using the time_to_fledge variable later is still a-okay, because we calculated that earlier before doing any of this imputation. Those values contain NAs and should continue to.
  #Okay! Now, let's impute the 95% cicada window jdays that each nest should experience based on latitude
  mutate(
    lat_cicada_start = 
      cicada_bounds$intercept[cicada_bounds$bound == "min"] + cicada_bounds$lat[cicada_bounds$bound == "min"] * Latitude,
    lat_cicada_end = 
      cicada_bounds$intercept[cicada_bounds$bound == "max"] + cicada_bounds$lat[cicada_bounds$bound == "max"] * Latitude,
    nest_hatch_to_fledge_days = jday_fledge - jday_hatch,
    f_end = jday_fledge - lat_cicada_end,
    f_start = jday_fledge - lat_cicada_start,
    h_end = jday_hatch - lat_cicada_end,
    h_start = jday_hatch - lat_cicada_start,
    # sort of a different aspect here, but let's also calculate difference between the hatch date and the midpoint of the cicada emergence
    lat_cicada_mid = cicada_bounds$intercept[cicada_bounds$bound == "mid"] + cicada_bounds$lat[cicada_bounds$bound == "mid"] * Latitude,
    h_mid = (jday_hatch - lat_cicada_mid)
    ) |>
  #ONE MORE STEP! Now we must calculate ASYCHRONY for each nest. This will be the proportion of days between hatching and fledging where the nest DOES NOT EXPERIENCE CICADAS (from 0 to 1)
  mutate(asynchrony = 
           case_when(
             # nest is later than cicadas, so all values are positive (and I double checked nothing is == 0)
             (f_end > 0 & f_start > 0 & h_end > 0 & h_start > 0) ~ 1,
             # nest is earlier than cicadas, so all values negative
             (f_end < 0 & f_start < 0 & h_end < 0 & h_start < 0) ~ 1,
             # nest is fully within cicada window. hatches after cicada start, fledges before cicada end.
             (f_end < 0 & f_start > 0 & h_end < 0 & h_start > 0) ~ 0, #fully synchronous
             # nest straddles the cicada emergence. Only f_start is positive
             (f_end < 0 & f_start > 0 & h_end < 0 & h_start < 0) ~ abs((h_start/nest_hatch_to_fledge_days)), #asynchrony is percent of days before cicada emergence
             # nest straddles the cicada die-off. Only h_date is negative.
             (f_end > 0 & f_start > 0 & h_end < 0 & h_start > 0) ~ abs((f_end/nest_hatch_to_fledge_days)) #asynchrony is percent of days after the cicada die-off
           )) |>
  #make a brood id so we can use it as a random effect...
  ungroup() |>
  group_by(BROOD_NAME) |>
  mutate(brood_ID = cur_group_id()) |>
  ungroup()
    
#save analysis_df
write.csv(analysis_df, "data/nestwatch_analysis_df.csv", row.names = FALSE)

statuser::table2(analysis_df$cicada_year[analysis_df$cicada_year %in% c(-1,0,1)],
                 analysis_df$Species.Name[analysis_df$cicada_year %in% c(-1,0,1)])
#well, we probably won't be very confident with prothonotary warbler conclusions but we can include, we've still got 30ish data points a category.
#The same widespread, ubiquitous, insectivores we filtered to the first time (Chickadees, Eastern Blueblue, House Wren, House Sparrow, and Tree Swallow) are the best represented now as well.
#Chickadees are lowest at ~350 obs per cicada_year (-1, 0, 1)
#Purple Martin, Carolina Wren, and American Robin which we did not keep before all are only about 100 nests in each cicada_year. So we would be much less confident in the effects on those birds. But, an experimental n of 100 isn't nothing! Better to include.

#and actually, now, it's more like
table2(analysis_df$cicada_year_binary,
       analysis_df$Species.Name) #haha. yup. awesome. 
sum(analysis_df$cicada_year_binary == 1)/nrow(analysis_df) #kay cool, about 7% of all observations are during a cicada year. It is different b/c before it was about 1/3rd for each species when just filtered to +-1 of a cicada emergence, but we'll see if thats okay. Hopefully doesn't cause issues


#function to make the n = labels for the figures
make_n_labels = function(df = summary_data, 
                         filter_species = "Eastern Bluebird", 
                         labs = "before/after" #options = before/after or cicada/non
                         ) {
  
  df <- df |>
    filter(Species.Name == filter_species)
  if(labs == "before/after") {
    lab = paste0("n = ",
                 df$n[df$cicada_year == -1], 
                 ", ",
                 df$n[df$cicada_year == -0], 
                 ", ",
                 df$n[df$cicada_year == 1]
    )
  } else if(labs == "cicada/non")
  lab = paste0("n = ",
               df$n[df$cicada_year_binary == 0], 
               ", ",
               df$n[df$cicada_year_binary == 1] #when cicadas have emerged
  )
}

# graph mean and standard deviation of pct fledged for each species over cicada year 
## group, calc mean & stdev
{
  summary_data <- analysis_df %>%
  group_by(Species.Name, cicada_year_binary) %>%
  summarise(
    #nest success 0/1
    mean_pct_nest_success = mean(nest_success_tf, na.rm = TRUE),
    se_pct_nest_success = sd(nest_success_tf, na.rm = TRUE) / sqrt(n()),
    #pct fledged (although I'll say, b/c of na.rm this has fewer data points than nest success t/f)
    mean_pct_survival = mean(pct_fledged, na.rm = TRUE),
    se_pct_survival = sd(pct_fledged, na.rm = TRUE) / sqrt(n()),
    n = n(),
    n_pct_survival = sum(!is.na(pct_fledged))
  ) |>
  ungroup() |>
  arrange(desc((n)))

summary_data <- summary_data |>
  group_by(Species.Name) |>
  mutate(lab = make_n_labels(filter_species = Species.Name, labs = "cicada/non")) |>
  ungroup()
}

# Get the original order of species
original_order <- unique(summary_data$Species.Name)
#okay have to do this a bit dif now because I want to sort them by n() cicada year samples
original_order <- c("Eastern Bluebird", "Tree Swallow", "Northern House Wren", "Carolina Chickadee", "Purple Martin", "Carolina Wren", "American Robin", "Black-capped Chickadee", "Prothonotary Warbler")


cicada_image = readPNG("figures/cicada_outline.png")

## ok now graph
png(filename = "figures/2026.10.30_pct_nest_success.png", 
    width = 630,
    height = 630,
    units = "px", 
    type = "windows")
{
ggplot(summary_data, aes(x = cicada_year_binary, y = mean_pct_nest_success, color = Species.Name)) +
  ylim(0, 1) + 
  geom_line(linewidth = 1.5) +
  geom_errorbar(aes(ymin = mean_pct_nest_success - se_pct_nest_success, ymax = mean_pct_nest_success + se_pct_nest_success), width = 0.2, linewidth = 1.5) +
  facet_wrap(~ reorder(Species.Name, n, decreasing = TRUE), ncol = 3) +  # Create separate plots for each species, 3 columns. Now, would like the colors to still go in typical ggplot order, but that's okay. Probably I will need to re-do this by hand to make that happen.
  labs(
    x = "Cicada Year",
    y = "Mean Nest Success"
  ) +
  scale_x_continuous(breaks = c(0, 1),  # Numeric breaks at -1, 0, and 1
                    labels = c("0", "X")) +  # Custom text labels) 
  #scale_x_continuous(breaks = c(-1, 0, 1),  # Numeric breaks at -1, 0, and 1
  #                  labels = c("-1", "X", "1")) +  # Custom text labels) 
  scale_color_discrete(limits = original_order) +  # Fix color order to original
  theme_minimal(base_size = 19) + # increase text size) +
  theme(
    legend.position = "none", # remove legend
    #panel.grid.major = element_blank(), # Remove major gridlines
    panel.grid.minor = element_blank()  # Remove minor gridlines
    ) + 
  geom_text(data = (summary_data |>
                      group_by(Species.Name) |>
                      slice(1) |>
                      arrange(desc(n)) |>
                      ungroup() |>
                      mutate(
                        x = .2,
                        y = 0.14
                      )),
            aes(x = x, y = y, label = lab),
            size = 3, 
            vjust = 1,
            inherit.aes = FALSE) 

  #annotation_raster(cicada_image, xmin = 0.2, xmax = 0.4, ymin = 0, ymax = 0.2) #hm, guess that didn't work. Will need to test or add it in post.
  #make all text bolder etc.
} 
dev.off()

#honestly, awesome, bc amazingly changing to using all the samples rather than just +-1 cicada emergence doesn't change the look of these graphs like, hardly at all. Certainly narrows their confidence intervals on the 0 year side, but that's it. As we saw from the other graphs, nest success tends to be pretty equitable across years.

#okay in the test for the effects, make a loop that goes through species names or smthing. Would love to do it in dplyr :D. But anyway! Run two models. Filter for postcicada=0 to run the %survival ~ pre-cicada + temp + etc. and filter for precicada=0 to run the %survival ~ post-cicada + temp + etc.

# We can start with postcicada, which is the less important result in some ways because this is testing for basically knock-on effects of the cicada emergence in the following year.
 postcicada_df <- analysis_df |>
   filter(!is.na(post_emergence))
 
# # test the glm process...
 test <- postcicada_df |>
   filter(Species.Name == "Eastern Bluebird")
 test_glm <- glm(nest_success_tf ~ post_emergence*h_mid + y_anomaly_temp + y_anomaly_precip, 
                 data = test, 
                 family = binomial(link = "logit")) #going to be so real. I think I've forgot what h_mid is. copied from above: difference between the hatch date and the midpoint of the cicada emergence. So, small values experience more cicadas and large values experience more cicadas. If asynchrony matters, the whole interaction is going to. 
 summary(test_glm)
 test_glm$formula
 
 ####!!!! mmm, okay, some of this is broken from adding the asynchrony. Need to fix on Monday.
 
# postcicada_results = make_trend_table(cols_list = c("Species.Name", "model", "model_desc", "intercept", "post_emergence", "pe_sd", "pe_p", "asynchrony", "async_sd", "async_p", "y_anomaly_temp", "yat_sd", "yat_p", "y_anomaly_precip", "yap_sd", "yap_p", "async_interction", "async_int_sd", "async_int_p", "n_noncicada", "n_cicada"
#                                                     #"prob_intercept","prob_post_e","prob_pe_sd","prob_yat","prob_yat_sd","prob_yap","prob_yap_sd", "log_odds_emergence", "log_odds_emergence_2.5", "log_odds_emergence_97.5"
#                                                     ),
#                                       rows_list = original_order) |>
#   mutate(model = as.character(model),
#          model_desc = as.character(model_desc),
#          mutate(across(where(is.logical), as.numeric)))
# 
# postcicada_models = list()
#                                       
# #make a loop, stringr select to get the chickadees filtered without issue with that /n character in there    
# #save in model_results/
# for(i in 1:length(original_order)) {
#   
#   sp <- original_order[i]
#   print(i); print(sp)
#   
#   tmp <- postcicada_df |>
#     filter(Species.Name == sp)
#   
#   tmp_glm <- glm(nest_success_tf ~ post_emergence*h_mid + y_anomaly_temp + y_anomaly_precip, 
#                  data = tmp, 
#                  family = binomial(link = "logit"))
#   
#   postcicada_models[[i]] = tmp_glm
#   
#   summary <- summary(tmp_glm)
 
#   #hey, for later:
# coefs <- summary(tmp_glmer)$coefficients      # Estimate, Std. Error, z value, Pr(>|z|)
# results_df <- data.frame(
#   term      = rownames(coefs),
#   estimate  = coefs[, "Estimate"],
#   std_error = coefs[, "Std. Error"],
#   z_value   = coefs[, "z value"],
#   p_value   = coefs[, "Pr(>|z|)"],
#   formula   = formula_str,
#   row.names = NULL
# ) %>%
#   mutate(
#     odds_ratio      = exp(estimate),
#     pct_change_odds = (odds_ratio - 1) * 100,
#     baseline_prob   = ifelse(term == "(Intercept)", plogis(estimate), NA_real_)
#   )
#   
#   tmp_results <- postcicada_results |>
#     filter(Species.Name == sp) |>
#     mutate(model = as.character(tmp_glm$formula)[3],
#            model_desc = "binomial",
#            intercept = summary$coefficients[1,1],
#            post_emergence = summary$coefficients[2,1],
#            pe_sd = summary$coefficients[2,2],
#            pe_p = summary$coefficients[2,4], 
#            asynchrony = summary$coefficients[3,1],
#            async_sd = summary$coefficients[3,2],
#            async_p = summary$coefficients[3,4],
#            y_anomaly_temp = summary$coefficients[4,1],
#            yat_sd = summary$coefficients[4,2],
#            yat_p = summary$coefficients[4,4],
#            y_anomaly_precip = summary$coefficients[5,1],
#            yap_sd = summary$coefficients[5,2],
#            yap_p = summary$coefficients[5,4],
#            async_interction = summary$coefficients[6,1], 
#            async_int_sd = summary$coefficients[6,2], 
#            async_int_p = summary$coefficients[6,4],
#            n_noncicada = sum(tmp$cicada_year_binary == 0),
#            n_cicada = sum(tmp$cicada_year_binary == 1)
#            
# #           prob_intercept = plogis(summary$coefficients[1,1]),
# #           prob_post_e = plogis(summary$coefficients[2,1]),
# #           prob_pe_sd = plogis(summary$coefficients[2,2]),
# #           prob_yat = plogis(summary$coefficients[3,1]),
# #           prob_yat_sd = plogis(summary$coefficients[3,2]),
# #           prob_yap = plogis(summary$coefficients[4,1]),
# #           prob_yap_sd = plogis(summary$coefficients[4,2]),
# #           log_odds_emergence = exp(summary$coefficients[2,1])
#              )
#   
#   #double-check nothing messed up in calculating the n() in each group.
#   assert_that(tmp_results$n_noncicada + tmp_results$n_cicada == nrow(tmp))
#   
#   postcicada_results[postcicada_results$Species.Name == sp,] <- tmp_results
#   #basically rows_update() without the issues caused by the postcicada_results originally all having logical() rows.
#     #postcicada_results |>
#     #rows_update(tmp_results, by = c("Species.Name"))
#    
# }
#   write.csv(postcicada_results, "model_results/binomial_POSTcicada_hmid_results.csv")
#   save(postcicada_models, file = "model_results/binomial_POSTcicada_hmid_glms.rds")
# #run both the binomial with tf nest success
# #and the other model with % nest success. I think this should just be a linear regression, yeah? The logistic/binomial one is the one above where I'd coded things as just success or failure.
# 
# #Okay! Yay, now do the same for precicada glms - test for an effect of cicada emergences compared to the year before the cicada emergences
#   #when preciada = 1 = year of the emergence/effect of the cicadas
# precicada_df <- analysis_df |>
#   filter(!is.na(pre_emergence))
# 
# precicada_results = make_trend_table(cols_list = c("Species.Name", "model", "model_desc", "intercept", "pre_emergence", "pe_sd", "pe_p", "asynchrony", "async_sd", "async_p", "y_anomaly_temp", "yat_sd", "yat_p", "y_anomaly_precip", "yap_sd", "yap_p", "async_interction", "async_int_sd", "async_int_p", "n_noncicada", "n_cicada" 
#                                                    #"prob_intercept","prob_pre_e","prob_pe_sd","prob_yat","prob_yat_sd","prob_yap","prob_yap_sd","log_odds_emergence","log_odds_emergence_2.5", "log_odds_emergence_97.5"
#                                                    ),
#                                       rows_list = original_order) |>
#   mutate(model = as.character(model),
#          model_desc = as.character(model_desc),
#          mutate(across(where(is.logical), as.numeric)))
# 
# precicada_models = list()
# 
# for(i in 1:length(original_order)) {
#   
#   sp <- original_order[i]
#   print(i); print(sp)
#   
#   tmp <- precicada_df |>
#     filter(Species.Name == sp)
#   
#   tmp_glm <- glm(nest_success_tf ~ pre_emergence*h_mid + y_anomaly_temp + y_anomaly_precip, 
#                  data = tmp, 
#                  family = binomial(link = "logit"))
#   summary <- summary(tmp_glm)
#   
#   precicada_models[[i]] = tmp_glm
#   
#   tmp_results <- precicada_results |>
#     filter(Species.Name == sp) |>
#     mutate(model = as.character(tmp_glm$formula)[3],
#            model_desc = "binomial",
#            intercept = summary$coefficients[1,1],
#            pre_emergence = summary$coefficients[2,1],
#            pe_sd = summary$coefficients[2,2],
#            pe_p = summary$coefficients[2,4], 
#            asynchrony = summary$coefficients[3,1],
#            async_sd = summary$coefficients[3,2],
#            async_p = summary$coefficients[3,4],
#            y_anomaly_temp = summary$coefficients[4,1],
#            yat_sd = summary$coefficients[4,2],
#            yat_p = summary$coefficients[4,4],
#            y_anomaly_precip = summary$coefficients[5,1],
#            yap_sd = summary$coefficients[5,2],
#            yap_p = summary$coefficients[5,4],
#            async_interction = summary$coefficients[6,1], 
#            async_int_sd = summary$coefficients[6,2], 
#            async_int_p = summary$coefficients[6,4],
#            n_noncicada = sum(tmp$cicada_year_binary == 0),
#            n_cicada = sum(tmp$cicada_year_binary == 1)
# #           prob_intercept = plogis(summary$coefficients[1,1]),
# #           prob_pre_e = plogis(summary$coefficients[2,1]),
# #           prob_pe_sd = plogis(summary$coefficients[2,2]),
# #           prob_yat = plogis(summary$coefficients[3,1]),
# #           prob_yat_sd = plogis(summary$coefficients[3,2]),
# #           prob_yap = plogis(summary$coefficients[4,1]),
# #           prob_yap_sd = plogis(summary$coefficients[4,2]),
# #           log_odds_emergence = exp(summary$coefficients[2,1])
# #           log_odds_emergence_2.5 = exp(confint(tmp_glm, parm = "pre_emergence"))[1],
#  #          log_odds_emergence_97.5 = exp(confint(tmp_glm, parm = "pre_emergence"))[2]
#     )
#   
#   #double-check nothing messed up in calculating the n() in each group.
#   assert_that(tmp_results$n_noncicada + tmp_results$n_cicada == nrow(tmp))
#   
#   precicada_results[precicada_results$Species.Name == sp,] <- tmp_results
#   #basically rows_update() without the issues caused by the postcicada_results originally all having logical() rows.
#   #postcicada_results |>
#   #rows_update(tmp_results, by = c("Species.Name"))
#   
# }
# write.csv(precicada_results, "model_results/binomial_PREcicada_hmid_results.csv")
# save(precicada_models, file = "model_results/binomial_PREcicada_mid_glms.rds")
# 
# #annnnd just to make sure everything worked perfectly and I didn't mess up any of the functions e.g. none of the rows in the two datasets match or something..
# assert_that(
#   all(is.na((left_join(postcicada_results, precicada_results, by = c("pe_sd")))$n_cicada.y))
#    )


#and! okay! since we see that /\ shape to the cicada graph, this IS something we can fit with a binary. There's no need to have a seperate pre and post cicada model. We can just do a binary 0/1 change, and only use the years surrounding a cicada emergence to control better for various climate factors etc. Let's run it this way now. -> Now we'll use all the years, to get a better sense of the effects of climate + latitude (by brood)
binary_df <- analysis_df

# binary_results = make_trend_table(cols_list = 
#                                     c("Species.Name",
#                                       "model", 
#                                       "model_desc", 
#                                       "intercept",
#                                       "emergence",
#                                       "e_sd", 
#                                       "e_p",
#                                       #"asynchrony", 
#                                       #"async_sd", 
#                                       #"async_p",
#                                       "y_anomaly_temp",
#                                       "yat_sd",
#                                       "yat_p", 
#                                       "y_anomaly_precip",
#                                       "yap_sd", 
#                                       "yap_p",
#                                       #"async_interction",
#                                       #"async_int_sd", 
#                                       #"async_int_p",
#                                       "n_noncicada", 
#                                       "n_cicada",
#                                       #"prob_intercept",
#                                       "prob_e",
#                                       #"prob_pe_sd","prob_yat","prob_yat_sd","prob_yap","prob_yap_sd", 
#                                       "log_odds_emergence"
#                                       #"log_odds_emergence_2.5","log_odds_emergence_97.5"
#                                     ),
#                                   rows_list = original_order) |>
#   mutate(model = as.character(model),
#          model_desc = as.character(model_desc),
#          mutate(across(where(is.logical), as.numeric)))

binary_models = list()
binary_glmer = list()
binary_results = as.data.frame(NULL)

for(i in 1:length(original_order)) {
  
  sp <- original_order[i]
  print(i); print(sp)
  
  tmp <- binary_df |>
    filter(Species.Name == sp)
  
  #gotta ignore the regular glm now, because the glm ignores those random effects that we're fitting.
  #tmp_glm <- glm(nest_success_tf ~ cicada_year_binary + y_anomaly_temp + y_anomaly_precip + (1|Year) + (1|brood_ID), 
  #                 data = tmp, 
  #                 family = binomial(link = "logit"))
  if(sp == "Carolina Wren") {
    #Gives warning is.singular() on model fit b/c year random effect variance and std.dev = 0
    tmp_glmer <- glmer(nest_success_tf ~ cicada_year_binary*h_mid + y_anomaly_temp + y_anomaly_precip  + (1|brood_ID), 
                       data = tmp, 
                       family = binomial(link = "logit"))
  } else {
    #all the other species have support for full models
    tmp_glmer <- glmer(nest_success_tf ~ cicada_year_binary*h_mid + y_anomaly_temp + y_anomaly_precip + (1|Year) + (1|brood_ID), 
                       data = tmp, 
                       family = binomial(link = "logit")) 
  }
  
  summary <- summary(tmp_glmer)
  
  #binary_models[[i]] = tmp_glm
  binary_glmer[[i]] = tmp_glmer
  
  tmp_results <- broom.mixed::tidy(
    tmp_glmer,
    effects      = "fixed",
    conf.int     = TRUE,
    exponentiate = FALSE   # keep log-odds so we can add our own transforms
  ) |>
    mutate(
      formula         = paste(deparse(formula(tmp_glmer)), collapse = " "),
      odds_ratio      = exp(estimate),
      or_conf_low     = exp(conf.low),
      or_conf_high    = exp(conf.high),
      pct_change_odds = (odds_ratio - 1) * 100,
      baseline_prob   = ifelse(term == "(Intercept)", plogis(estimate), NA_real_)
    ) |>
    rename(
      std_error = std.error,
      z_value   = statistic,
      p_value   = p.value
    ) |>
    #add in the random effects
    bind_rows(
      (broom.mixed::tidy(tmp_glmer, effects = "ran_pars", scales = "vcov") |>
         mutate(term = paste0(group, ", ", term)) |>
         select(-group))
              ) |>
    #add species and significance, and rearrange to my preferences
    mutate(Species.Name = sp,
           #mark as signif only if it's not the intercept term.
           signif = ifelse(p_value < 0.05 & term != "(Intercept)", TRUE, FALSE),
           n_noncicada = sum(tmp$cicada_year_binary == 0),
           n_cicada = sum(tmp$cicada_year_binary == 1)) |>
    relocate(Species.Name, .before = effect) |>
    relocate(signif, .before = p_value) |>
    select(-z_value)
  
  #hm, before I did have this at one row per species. I suppose I could pivot it but it's going to make a ton of columns. Which! Maybe I need! But let's leave it just for now.
  
  #glmer reports coefficients on the log-odds scale. That's the linear predictor: for a slope β, a 1-unit increase in x adds β to the log-odds.
 #To get the odds ratio, you exponentiate: OR = e^β. A 1-unit increase in x multiplies the odds by e^β.
  #So estimate = log-odds; odds_ratio = exp(estimate) = odds ratio. They encode the same information but on different scales.
  
  #double-check nothing messed up in calculating the n() in each group.
  assert_that(tmp_results$n_noncicada[1] + tmp_results$n_cicada[1] == nrow(tmp))
  
  #binary_results[binary_results$Species.Name == sp,] <- tmp_results
  binary_results <- bind_rows(binary_results, tmp_results)
  #basically rows_update() without the issues caused by the postcicada_results originally all having logical() rows.
  #postcicada_results |>
  #rows_update(tmp_results, by = c("Species.Name"))
  
}

#save(binary_models, file = "model_results/binomial_BINARY_glms.rds")
save(binary_glmer, file = "model_results/binomail_BINARY_hmid_glmER.rds")
write.csv(binary_results, file = "model_results/binomial_BINARY_hmid_glmER.csv", row.names = FALSE)

#Now, for interpretation. See model_results/ to find a helpful page from the University of Virginia on how to interpret binomial glm results :)
#The fixed effect coefficients are not on the probability scale but on the log-odds, or logit, scale. The logit transformation takes values ranging from 0 to 1 (probabilities) and transforms them to values ranging from -inf  to inf  . This allows us to create additive linear models without worrying about going above 1 or below 0. To get probabilities out of our model, we need to use the inverse logit. There is function for this in base R called plogis(). To apply plogis() across all our variables at once we can use predict()

#Next steps:
#fit the glm linear model also -- DONE, but also, this is the better model. Few nests that aren't either 0 or 100 on nest success. This works better as a binomial analysis than a normal distribution, given the data.
#fit with only cicada in the models -- DONE, but again, this is the better model. All worse fit with only cicada in the model. 
#PREDICT
#plot

#FROM BELLAS CODE
# Getting predicted values from your models and then reverse logit transforming. This gets the log odds. 



# E.g.
#eabl.climate.pred = predict(eablfledge.climate, nestboxes_county_cicada[nestboxes_county_cicada$Species.Name == "Eastern Bluebird", c('cicada', 'y_anomaly_temp', 'y_anomaly_precip')])

# Reverse logit transform to get predicted values of success in terms of a probability
#prob.predictions <- 1 / (1 + exp(-eabl.climate.pred))

# Visualing those in a histogram
#hist(prob.predictions)

#Follow the UVA guide to check how quality the models are.
#UVA guide also has information about suggested plotting methods

#time to fledge (from UNESTIMATED data only.)
ttf <- analysis_df |>
  filter(Hatch.Date.Estimated == 0,
         Fledge.Date.Estimated == 0) |>
# and in this analysis, it's not a pre/post comparison. It's just a cicada vs non-cicada comparison
  dplyr::select(-pre_emergence, -post_emergence)
table(ttf$Species.Name, ttf$time_to_fledge) #atch. this still contains some values that I would cut for just being like. an unreasonable amount of time to fledge on either end. which is fine... I can filter those... but it makes me have some caveats about interpretation bc it seems like in general, folks might be bad at reporting accurate values for this. Filtering based on when more than 3 species are represented at that time point.
#hah. However! While some of those bluebird numbers are unreasonable, it does take like purple martin and tree swallow longer to fledge than these other species. Let's filter first just based on removing species that we don't have enough data on anyway (Purple Martin, Carolina Wren, House Sparrow, Prothonotary) and then look again
table(ttf$Species.Name, ttf$cicada_year_binary)
#yup, we only have sufficient data for Eastern Bluebird and Tree Swallows.

ttf_filtered <- ttf |>
  filter(!Species.Name %in% c("Purple Martin", "House Sparrow", "Carolina Wren", "Prothonotary Warbler"))
table2(ttf_filtered$Species.Name, ttf_filtered$cicada_year_binary)
#m. Looking at it based on how many datapoints we have in each group, I wouldn't really want to draw conclusions about American Robin, Black-capped and Carolina Chickadees, or Nothern House Wren. They've all got less than 20 observations in the cicada_year_binary 0 category, and there's just too much variation in fledge dates between nests for me to want to attribute any of that elsewhere unless I wanted to run a model with partial pooling. But a single species model? no way.

ttf_filtered <- ttf_filtered |>
  filter(!Species.Name %in% c("American Robin", "Black-capped Chickadee", "Carolina Chickadee", "Northern House Wren"))
table2(ttf_filtered$Species.Name, ttf_filtered$time_to_fledge)

#alright and now remove the kinda impossible times. Basing it on where both species have at least one observation but also, that might be hurting the tree swallow tail since they do seem to take a few days longer than bluebirds. Tree Swallow observations up until day 29 and then there's a gap of obviously incorrect records (41 and 42 days to fledge) so let's cut it there. Bluebirds have enough data I think they'll be okay if there's a couple like, outlier/typo nests.

ttf_filtered <- ttf_filtered |>
  filter(time_to_fledge >= 13) |>
  filter(time_to_fledge <= 29) |>
  group_by(Species.Name) |>
  mutate(sp_average = mean(time_to_fledge),
         sp_sd = sd(time_to_fledge)) |>
  ungroup() |>
  mutate(abs_z = abs((time_to_fledge - sp_average)/sp_sd)) |>
  #remove ttf more than 3 standard deviations away from species average
  filter(abs_z < 3)
table(ttf_filtered$Species.Name, ttf_filtered$time_to_fledge)
table(ttf_filtered$Species.Name, ttf_filtered$cicada_year_binary)#

# ggplot(ttf_filtered, aes(x = time_to_fledge, #fill = as.factor(cicada_year_binary))) +
#       #geom_density(alpha = 0.5) +
#       geom_density(alpha = 0.4, adjust = 1.5) #+
#       facet_wrap(~ Species.Name, ncol = 1) +
#       scale_fill_manual(values = c("0" = #"blue", "1" = "red"),
#                      labels = c("No Cicada", #"Cicada")) +
#     labs(
#       #title = "Time to Fledge by Species and #Cicada Status",
#                       x = "Time to Fledge #(days)",
#                       y = "Density",
#                       fill = "Cicada") +
#      theme_minimal() +
#   annotate(geom = "text",
#            x = 22.5,
#            y = .6,
#            label = "a",
#            color = "red")
#Haha okay yeah, those basically all the way overlap, no reason to suspect that the presence of cicadas shifts how long it takes these species to fledge.
 
 #Hm, lets plot this as a  histogram instead.
#saved at w = 550 h = 500
annotation_data <- data.frame(
  Species.Name = c("Eastern Bluebird", "Tree Swallow"),
  label = c("n = 1530, 176", "n = 445, 32"),
  y_select = c(300, 75)
)
 ggplot(
   ttf_filtered,
   aes(
     x = time_to_fledge,
     fill = factor(cicada_year_binary)
   )
 ) +
   geom_histogram(
     binwidth = 1,
     boundary = 0.5,
     position = "identity",
     alpha = 1
   ) +
   facet_wrap(~ Species.Name, ncol = 1,
              scales = "free_y") +
   scale_fill_manual(
     values = c("0" = "#7F7FFF", "1" = "orange"),
     breaks = c("0", "1"),
     labels = c("No Cicada", "Cicada Year")
   ) +
   labs(
     x = "Time to fledge (days)",
     y = "Number of observations",
     fill = "Treatment"
   ) +
   scale_x_continuous(
     breaks = scales::breaks_width(2),
     # Keep a tick at each day, but label every other tick
     labels = scales::label_number()
   ) + 
   theme_minimal() +
   geom_text(
     data = annotation_data,
     aes(x = 24, y = y_select, label = label),
     inherit.aes = FALSE,
     vjust = 0,
     size = 3.5
   )
 
 glm_ttf_EABL <- lmer(time_to_fledge ~ cicada_year_binary*h_mid + y_anomaly_temp + y_anomaly_precip + Latitude + (1|Year) + (1|brood_ID),
                   data = ttf_filtered[ttf_filtered$Species.Name == "Eastern Bluebird",]
                   )
 summary(glm_ttf_EABL) #no effect of cicada, yes effect of h_mid with earlier nests fledging earlier, but that doesn't vary depending on cicada presence. No effect of temp and precipitation but nests at higher latitudes fledge later. 
 
 broom::tidy(glm_ttf_EABL,
             conf.int = TRUE)
 
 glm_ttf_TS <- glm(time_to_fledge ~ cicada_year_binary*h_mid + y_anomaly_temp + y_anomaly_precip + Latitude,
                   data = ttf_filtered[ttf_filtered$Species.Name == "Tree Swallow",])
 #drop (1|Year) and (1|brood) because the fit is singular
 summary(glm_ttf_TS) #439 non-cicada observations, 32 cicada observations. But! they are fledging earlier in cicada years :D Earlier nests are fledge earlier, and nests at higher Latitudes fledge earlier. No cicdada*h_mid interaction.
 
 broom::tidy(glm_ttf_TS, 
             conf.int = TRUE)
 
 plot(x = ttf_filtered$y_anomaly_temp[ttf_filtered$Species.Name == "Eastern Bluebird"],
      y = ttf_filtered$time_to_fledge[ttf_filtered$Species.Name == "Eastern Bluebird"]#,
     # pch = ttf_filtered$cicada_year_binary
     )
 
 #write results
 combo <- bind_rows( 
   broom::tidy(glm_ttf_TS, 
               conf.int = TRUE) |>
     mutate(Species.Name = "Tree Swallow"),
   
   broom::tidy(glm_ttf_EABL,
               conf.int = TRUE) |>
     mutate(Species.Name = "Eastern Bluebird")) |>
   relocate(Species.Name, .before = term) |>
   rename(t_statistic = statistic)

 write.csv(combo, "model_results/time_to_fledge.csv", row.names = FALSE)
 
 table(ttf_filtered$cicada_year_binary[ttf_filtered$Species.Name == "Eastern Bluebird"])
 table(ttf_filtered$cicada_year_binary[ttf_filtered$Species.Name == "Tree Swallow"])
 