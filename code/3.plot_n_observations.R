###########################
#
# Line graph showing the n() of observations by year
# for nestwatch and iNaturalist
#
#
###########################

#nymph cicada
nymphs <- read.csv("data/cicada/inaturalist/2.inat_NYMPH_magicicada.csv") |>
  dplyr::select(id, uuid)
#dead cicada
dead <- read.csv("data/cicada/inaturalist/2.inat_DEAD_magicicada.csv") |>
  dplyr::select(id, uuid)
#molts
molts <- read.csv("data/cicada/inaturalist/2.inat_MOLT_magicicada.csv") |>
  dplyr::select(id) |>
  #remove obs from molts that also had live cicadas in the observation
  anti_join(
    (
      read.csv("data/cicada/inaturalist/2.inat_ORGANISM_magicicada.csv") |>
        dplyr::select(id)
    )
    , by = "id") #mwahaha. inat doesn't support the without_term_value_id filter in exporting but I am unstoppable.

# read in inaturalist cicada observations
cicada_obs <- read.csv("data/cicada/inaturalist/1.inat_magicicada_observations.csv") |>
  #filter out nymph cicada (not yet available to birds b/c mostly in the ground), dead cicada, and molts where the living cicada is not also in the photo
  dplyr::filter(!id %in% nymphs$id) |>
  dplyr::filter(!id %in% dead$id) |> #91 observations that were tagged as both dead and nymph
  dplyr::filter(!id %in% molts$id) |>
  mutate(year = as.numeric(str_remove(str_extract(observed_on, "[0-9][0-9][0-9][0-9]-"), "-")),
         month = as.numeric(str_remove_all(str_extract(observed_on, "-[0-9][0-9]-"), "-")),
         day = as.numeric(str_remove(str_extract(observed_on, "-[0-9][0-9]$"), "-"))
  ) |>
  #get rid of columns we don't need
  dplyr::select(-user_name, -url) |>
  #filter captive observations
  filter(!captive_cultivated == "true") |>
  #filter unseasonable observations (which are probably molts)
  filter(month > 03 & month < 09) |>
  #filter out if we don't have a location
  filter(!is.na(latitude) & !is.na(longitude)) |>
  #summarize by year
  summarize(n = n(),
            .by = year,
            log_n = log10(n)) |>
  arrange(year)

#read in the nestwatch data
nestwatch <- read.csv("data/nestwatch_analysis_df.csv") |>
  summarize(n = n(), 
            .by = Year,
            log_n = log10(n)) |>
  mutate(year = Year) |>
  arrange(year)

#read in the maps productivity data
productivity <- read.csv("data/maps_productivity_df.csv") |>
  summarize(n = n(),
            .by = year,
            log_n = log10(n)) |>
  arrange(year)

#read in the maps weight data
weight <- read.csv("data/maps_weight_df.csv") |>
  summarize(n = n(),
            .by = year,
            log_n = log10(n)) |>
  arrange(year)

line_plot <- function(x, y, color) {
  
  lines(x = x, 
        y = y,
        lwd = 2,
        col = color)
  points(x = x,
         y = y,
         cex = 1,
         col = color,
         pch = 16)
}

png(filename = "figures/2026.30.11_SF3_n_records_per_year.png",
    width = 600,
    height = 400)
{
  cicada_color = "orange"
  nestwatch_color = "#1f78b4"
  productivity_color = "#33a02c"
  weight_color = "#6a3d9a"
  
text.size = 1.3
plot(x = cicada_obs$year,
     y = cicada_obs$log_n,
     xlab = "Year",
     ylab = "log10 Observations",
     pch = 16,
     col = cicada_color,
     xaxt = "n",
     xlim = c(1992, 2025))
line_plot(cicada_obs$year,
          cicada_obs$log_n,
          cicada_color)
axis(1, at = 1980:2026, labels = TRUE,
     las = 2)
line_plot(nestwatch$year, nestwatch$log_n, nestwatch_color)
line_plot(x = productivity$year,
      y = productivity$log_n,
      color = productivity_color)
line_plot(weight$year, weight$log_n,
          color = weight_color)
legend("bottomright",
       bty = "n",
       legend = c("N Nests (Nest Success)",
                  "N Adult Captures (Weight)",
                  "N Cicada-Brood Areas (Productivity)",
                  "N Cicada Observations"),
       fill = c(nestwatch_color,
                weight_color,
                productivity_color,
                cicada_color))
}
dev.off()
