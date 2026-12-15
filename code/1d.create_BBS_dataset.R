##########################
#
#
# Create the dataset for connecting abundance with cicadas
# need the lines for each BBS route?
# look at changes in average count per route w/in brood areas.
# Plot on a map as well, because the route is going to need a certain % of the stops to be within a brood area to count. Depending, on that map, might be possible to limit to routes only that are like entirely within brood areas. 
# steps:
# get bbs data
# filter to just the bbs routes that overlap cicada brood areas
# connect bbs data with cicada years + which brood
# average count per route within each brood area year combination
# Hm! Going to need to go much further back on the years that broods emerge, because bbs data goes so wonderfully far back.
# Hm, for the sake of the climate data perhaps limit to 1980+ routes.
# same things as MAPS, do the climate data in an ifelse statement.
##########################

#If you just want to use the Data Retriever from within R follow these instuctions run the following commands in R. This will create a local Python installation that will only be used by R and install the needed Python package for you.

#install.packages('reticulate') # Install R package for interacting with Python
#reticulate::install_miniconda() # Install Python
#reticulate::py_install('retriever') # Install the Python retriever package
#install.packages('rdataretriever') # Install the R package for running the retriever
#rdataretriever::get_updates() # Update the available datasets

Sys.setenv(
  RETICULATE_PYTHON =
    "C:/Users/ijbg/AppData/Local/r-miniconda/envs/r-reticulate/python.exe"
)

library(dplyr)
library(sf)
library(terra)
library(rdataretriever)
library(reticulate)
library(ggplot2)

#if we don't have the bbs files, we'll need to make them. Using just one file as an example.
if(!file.exists("data/bbs/bbs_route_years.csv")) {
  
  # helpful documentation vignette:
  #https://cran.r-project.org/web/packages/rdataretriever/vignettes/breed-bird-survey-analysis.html
  
  #otherwise, we don't have the files so let's fetch them.
  rdataretriever::get_updates()
  bbs <- rdataretriever::fetch('breed-bird-survey')
  
  surveys <- bbs$counts |>
    dplyr::select(-stoptotal) |> #this variable is otherwise likely to confuse me later. it's how many stops that species was seen on, but we don't need that.
    #keep only years 1980+ for which we have climate data.
    dplyr::filter(year >= 1980)
  
  write.csv(surveys, "data/bbs/bbs_surveys.csv", row.names = FALSE)
  
  #right, also we need a summary of what routes were run each year
  
  route_years <- surveys |>
    dplyr::group_by(year, routedataid, statenum, route) |>
    dplyr::distinct(year, routedataid, statenum, route) |>
    ungroup() 
  
  write.csv(route_years, "data/bbs/bbs_route_years.csv", row.names = FALSE)
  
  #get the unique sites..
  sites <-bbs$routes
  write.csv(sites, "data/bbs/bbs_unique_sites.csv", row.names = FALSE)
  
  #and be sure we can translate the species codes when we need to
  species <- bbs$species |>
    dplyr::select(species_id, aou, english_common_name, genus, species) |>
    dplyr::mutate(sci_name = paste(genus, species)) |>
    dplyr::rename(Species.Name = english_common_name) |>
    dplyr::select(-genus, -species)
  
  write.csv(species, "data/bbs/bbs_species_codes.csv", row.names = FALSE)
}

#unzip the bbs_surveys if it's zipped
ifelse(
  !file.exists("data/bbs/bbs_surveys.csv") & file.exists("data/bbs/bbs_surveys.zip"),
  unzip("data/bbs_surveys.zip"),
  "bbs surveys already unzipped.")

#read bbs files in.
route_years <- read.csv("data/bbs/bbs_route_years.csv")
surveys <- read.csv("data/bbs/bbs_surveys.csv")
sites <- read.csv("data/bbs/bbs_unique_sites.csv")
species <- read.csv("data/bbs/bbs_species_codes.csv")

# get gps stop locations for the bbs routes (these are created from taking a shape file of the bbs routes and placing gps points every .5 mile along them, and was done by Grace DiCecco.)
gps_pts <- sf::read_sf("Z:/Databases/BBS/GPS_stoplocations/BBS_routes_USandCanada/bbs_routes_usandcanada.shp")
crs_bbs <- sf::st_crs(gps_pts)

#check that the mapping is okay...
ggplot(gps_pts) +
  geom_sf()
#yay! tis!

#read in cicada information
cicada <- read_sf(dsn = "data/cicada/periodical_cicada_with_county.gdb") |>
  #put in same crs
  st_transform(crs_bbs) |>
  #merge within each brood. very excellently this can be done within dplyr
  group_by(BROOD_NAME) |>
  summarize(.groups = "keep")

#keep only bbs routes with overlap with cicada brood areas.
bbs_cicada_routes <- gps_pts |>
  st_join(cicada, join = st_within) |>
  #keep only routes with overlap
  filter(!is.na(BROOD_NAME))
write_sf(bbs_cicada_routes, "data/bbs/bbs_cicada_routes.shp")
ggplot() +
  geom_sf(data = cicada, color = "lightblue") +
  geom_sf(data = bbs_cicada_routes)

  #ah, but we are going to need to cut out routes with more than 2 overlaps with cicadas..
duplicates <- bbs_cicada_routes |>
  group_by(rteno) |>
  summarize(n = n()) |>
  filter(n > 2)

df_bbs_cicada_routes <- bbs_cicada_routes |>
  filter(!rteno %in% duplicates$rteno) |>
  #okay and then let's make this version just a df and not sf
  st_drop_geometry() 
  #and then for double brood areas, we'll cut those later after the cicada year information has been added, because we want both cicada years but to then slice to just the first instance of all the other years. 
  #813 routes total within cicada areas (if sliced to just the first instance.)

#cool, yay :) honestly that sample size is probably sufficient, with 813 routes I don't think I need to worry about routes that are only partially within the cicada brood areas.

