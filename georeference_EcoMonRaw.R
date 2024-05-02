###############################################################
###############################################################
#########             ECOMON ZP DATA      #####################
###############################################################
## by: Alexandra Cabanelas
###############################################################
## Adding regions to data from polygon shapefile data
## 

## ------------------------------------------ ##
#            Packages -----
## ------------------------------------------ ##

library(tidyverse) #v2.0.0
#library(rgeos) #now retired
#library(rgdal) #now retired
# can use sf/stars/terra instead 
library(sp) #v2.1.4 #deprecated?? check; run script without this loaded
library(sf) #1.0.15
library(terra) #1.7.71

## ------------------------------------------ ##
#            Data -----
## ------------------------------------------ ##

###########
## -- BIO data
###########

# can download EcoMon data from 
#https://www.ncei.noaa.gov/access/metadata/landing-page/bin/iso?id=gov.noaa.nodc:0187513 
# NCEI Accession 0187513 v3.3 
eco <- read.csv("raw/EcoMon_Plankton_Data_v3_8.csv", header = TRUE)

# 289 columns; to make all columns viewable
#rstudioapi::writeRStudioPreference("data_viewer_max_columns", 1000L)

# creating separate day, month, year columns 
eco <- tidyr::separate(eco, date, c('day','month','year'), sep = "-", 
                       remove = FALSE)

# add numeric month 
eco$monthNum <- match(eco$month,month.abb)

#move numeric month column next to month name 
eco <- subset(eco, select=c(cruise_name:month, monthNum, year:lopame_100m3))

# year column is currently class character, change to class numeric 
eco$year <- as.numeric(eco$year)

#add 4 digit yr to year column (currently is 2 digit yr)
# if year is >50 then add 1900, if its <50 add 2000 (this won't work past year 2050..)
eco <- eco %>%
  mutate(year = ifelse(year >50, year +1900, year +2000))

# Need to turn abundance data into spatial points df 
coordinates(eco) <- ~ lon + lat #sp package

####################

###########
## -- SHAPEFILES 
########### 

# The EcoMon data download comes with two shapefiles: EcomonStrata_v4 & EcomonStrata_v4b
# 

# visually (in ArcMap) the main difference I observe is that v4b contains 
#just NES relevant locations whereas v4 extends down to florida and includes
#more areas offshelf and to the north/northeast of Gulf of Maine
#P-town coast not included in v4b and in general v4 includes more coastal zones 

# There currently are 47 ECOMON strata used to randomly select plankton stations
#from Cape Hatteras, North Carolina, to Cape Sable, Nova Scotia. 
# These strata comprise 4 regions: Mid-Atlantic Bight, Southern New England, Georges Bank, and
#Gulf of Maine. 


# ------  EcomonStrata_v4 = 
# An additional 59 strata were created to encompass sampling from past programs 
#and potential future sampling work along the entire US east coast.
# These strata extend from Miami, Florida to the Scotian Shelf, and off the shelf edge
#out to 3000-m of depth.
# Naming of the strata = numeric 1 to 106, except for two strata that are split
#into two polygons. 
  # Strata 38 and 48 are split and the names were changed to distinguish E & W polygons.
    #381 = 38 east
    #382 = 38 west
    #481 = 48 east
    #482 = 48 west
# 108 total polygons.

# ------  EcomonStrata_v4b = 
# Naming of the strata = numeric 1 to 47, except for one stratum that is split into
#two polygons. 
  # Strata 38 is split and the name was changed to distinguish the E & W polygons.
    #381 = 38 east
    #382 = 38 west
# 48 total polygons.

EMstrat <- st_read("raw/EcomonStrata_v4.shp") #108 polygons
# v4 created 08JUN2012
# st_read from sf package

EMstrat_b <- st_read("raw/EcomonStrata_v4b.shp") #48 polygons 
# v4b created 04JAN2016

plot(EMstrat_b)
plot(EMstrat_b["Region"])
plot(st_geometry(EMstrat_b))
plot(EMstrat_b, graticule = st_crs(EMstrat_b), axes = TRUE)
plot(st_geometry(EMstrat_b), col = "#f2f2f2", bg = "skyblue")

st_geometry_type(EMstrat)
st_geometry_type(EMstrat_b)

st_crs(EMstrat) #coordinate reference system is critical but not provided
st_crs(EMstrat_b)

# CRS WGS 84
EMstrat <- st_set_crs(EMstrat, 4326)
EMstrat_b <- st_set_crs(EMstrat_b, 4326)

st_crs(EMstrat) #coordinate reference system set to WGS84
st_crs(EMstrat_b)

st_bbox(EMstrat) #extent of our outline
st_bbox(EMstrat_b) 

# some polygons in the v4 shp are "not closed" - honestly not sure what this means as they look okay
#Points of LinearRing do not form a closed linestring
!st_is_valid(EMstrat)
plot(EMstrat[!st_is_valid(EMstrat), ])

which(!st_is_valid(EMstrat))
which(!st_is_valid(EMstrat_b))

EMstrat_merged_int <- dplyr::intersect(EMstrat, EMstrat_b)
#raster::intersect(EMstrat, EMstrat_b)
#st_intersects(EMstrat, EMstrat_b)

which(!st_is_valid(EMstrat_merged_int))
EMstrat_merged_int <- st_make_valid(EMstrat_merged_int)

ggplot() + 
  geom_sf(data = EMstrat_merged_int, size = 1.5, color = "black", fill = "cyan1") + 
  coord_sf()

EMstrat_b %>%
  ggplot() +
  geom_sf()
#  coord_sf()

EMstrat_merged_int1 <- st_as_sf(EMstrat_merged_int)
eco_sf1 <- st_as_sf(eco, coords = c("lon", "lat"), crs = st_crs(EMstrat_merged_int1))

eco_sf <- st_as_sf(eco, coords = c("lon", "lat"), crs = st_crs(EMstrat_merged_int))
#joined_data <- st_join(eco_sf, EMstrat_merged_int)
#intersection <- st_intersection(eco_sf, EMstrat_merged_int)


eco_sf1 <- st_as_sf(eco, coords = c("lon", "lat"))
st_crs(eco_sf1) <- st_crs(EMstrat_merged_int)
# ST join and st intersection still not working 

sp::over(eco_sf, EMstrat_merged_int)
sp::over(eco, EMstrat_merged_int)

over(eco_sf1, EMstrat_merged_int[,"Region"])


# Need to turn abundance data into spatial points df 
coordinates(eco) <- ~ lon + lat

a.data <- over(eco, ecomap[,"Region"])
eco$Region <- a.data$Region
eco1 <- as.data.frame(eco)

#move region column 
eco1 <- subset(eco1, select=c(cruise_name, Region, station:lopame_100m3))

#write.csv(eco1, "output/EcoMon_Plankton_Data_v3_8_withREGION.csv", 
#          row.names = FALSE)

################################################################

# Add region type to df 
b.data <- over(eco, ecomap[,"Type"])
eco$type <- b.data$Type
eco2 <- as.data.frame(eco)

#move region & type columns 
eco2 <- subset(eco2, select=c(cruise_name, Region, type, station:lopame_100m3))

#write.csv(eco2, "output/EcoMon_Plankton_Data_v3_8_withRegionType.csv",
#          row.names = FALSE)


##### keeping all info from shapefile
c.data <- over(eco, ecomap)
eco$Name <- c.data$Name
eco$NumofPoly <- c.data$NumofPoly
eco$NumofSta <- c.data$NumofSta
eco$Region <- c.data$Region
eco$Area <- c.data$Area
eco$Type <- c.data$Type

eco1a <- as.data.frame(eco)

#move region & type columns 
eco1a <- subset(eco1a, select=c(cruise_name, season:Type, station:lopame_100m3))

#write.csv(eco1a, "output/EcoMon_Plankton_Data_v3_8_withALLSPF_INFO.csv",
#          row.names = FALSE)







##
lon <- eco$lon
lat <- eco$lat
# Initialize vectors
rgn <- rep(0, length(lat))
strat <- rep(0, length(lat))

# Create plot
plot(NULL, xlim = range(lon), ylim = range(lat), xlab = "Longitude (º)", ylab = "Latitude (º)")

for (j in 1:47) {
  x <- eco[[j]]$x
  y <- eco[[j]]$y
  cx <- eco[[j]]$cx
  cy <- eco[[j]]$cy
  
  in_polygon <- point.in.polygon(lon, lat, x, y)
  strat[in_polygon] <- j
  
  if (j <= 13) { # MAB
    rgn[in_polygon] <- 1
    lines(x, y, col = "red")
    text(cx, cy, labels = j)
  } else if (j > 13 && j <= 25) { # SNE
    rgn[in_polygon] <- 2
    lines(x, y, col = "blue")
    text(cx, cy, labels = j)
  } else if (j > 25 && j <= 32) { # GB
    rgn[in_polygon] <- 3
    lines(x, y, col = "darkgreen")
    text(cx, cy, labels = j)
  } else { # GOM
    rgn[in_polygon] <- 4
    lines(x, y, col = "magenta")
    text(cx, cy, labels = j)
  }
}


# Add legend
legend("bottomright", legend = c("MAB", "SNE", "GB", "GoM"), col = c("red", "blue", "darkgreen", "magenta"), lwd = 1)

# Add title
title("Strata and Regions")



# maybe should end up with columns: 
# "region" "strata_47" "strata_46" "strata_26" 



## ------------------------------------------ ##
#            Data Citation -----
## ------------------------------------------ ##

#NOAA Fisheries Northeast Fisheries Science Center (2019). Zooplankton and 
    #ichthyoplankton abundance and distribution in the North Atlantic collected 
    #by the Ecosystem Monitoring (EcoMon) Project from 1977-02-13 to 2021-11-15 
    #(NCEI Accession 0187513). NOAA National Centers for Environmental Information. 
    #Dataset. https://www.ncei.noaa.gov/archive/accession/0187513. Accessed [01MAY2024].