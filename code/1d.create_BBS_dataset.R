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

library(dplyr)
library(sf)
library(terra)
library(rdataretriever)
library(reticulate)

rdataretriever::get_updates()
rdataretriever::fetch('breed-bird-survey')
