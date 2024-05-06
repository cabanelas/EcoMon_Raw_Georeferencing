###############################################################
###############################################################
#########             ECOMON ZP DATA      #####################
###############################################################
## by: Alexandra Cabanelas
###############################################################
## Adding regions & spatial information to raw EcoMon data from polygon 
## shapefile data
## Georeferencing EcoMon data

## ------------------------------------------ ##
#            Packages -----
## ------------------------------------------ ##

library(tidyverse) #v2.0.0
#library(rgeos) #now retired
#library(rgdal) #now retired
# can use sf/stars/terra instead 
library(sp) #v2.1.4 #deprecated?? check; run script without this loaded
library(sf) #v1.0.15
library(terra) #v1.7.71
library(ggOceanMaps) #v2.2.0
library(ggspatial) #v1.1.8
library(cowplot) #v1.1.3

#or just run
#librarian::shelf(tidyverse, sp, sf, terra, ggOceanMaps, ggpatial, cowplot)

## ------------------------------------------ ##
#            Data -----
## ------------------------------------------ ##

###########
## -- BIO data
###########

# can download EcoMon data from 
#https://www.ncei.noaa.gov/access/metadata/landing-page/bin/iso?id=gov.noaa.nodc:0187513 
# NCEI Accession 0187513 v3.3 
 
eco <- read.csv(file.path("raw", "EcoMon_Plankton_Data_v3_8.csv"),
                header = TRUE)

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

####################

###########
## -- SHAPEFILES 
########### 

# can download EcoMon shapefiles data from 
#https://www.ncei.noaa.gov/access/metadata/landing-page/bin/iso?id=gov.noaa.nodc:0187513 
# NCEI Accession 0187513 v3.3 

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

EMstrat <- st_read(file.path("raw", "EcomonStrata_v4.shp")) #108 polygons
# v4 created 08JUN2012
# st_read from sf package
st_layers(file.path("raw", "EcomonStrata_v4.shp"))

EMstrat_b <- st_read(file.path("raw", "EcomonStrata_v4b.shp")) #48 polygons 
# v4b created 04JAN2016
st_layers(file.path("raw", "EcomonStrata_v4b.shp"))


################################################################

# some polygons in the v4 shp are "not closed" - honestly not sure what this means as they look okay
#Points of LinearRing do not form a closed linestring
!st_is_valid(EMstrat)
plot(EMstrat[!st_is_valid(EMstrat), ])

# check validity of geometry 
which(!st_is_valid(EMstrat))
which(!st_is_valid(EMstrat_b))

# check the geometry type of objects
st_geometry_type(EMstrat)
st_geometry_type(EMstrat_b)

st_crs(EMstrat) #coordinate reference system is critical but not provided
st_crs(EMstrat_b)

# CRS WGS 84
EMstrat <- st_set_crs(EMstrat, 4326)
EMstrat_b <- st_set_crs(EMstrat_b, 4326)

st_crs(EMstrat) #coordinate reference system set to WGS84
st_crs(EMstrat_b)

# combine both shapefiles 
EMstrat_tog <- rbind(EMstrat, EMstrat_b)
EMstrat_tog_val <- st_make_valid(EMstrat_tog) #CRS

st_bbox(EMstrat) #extent of our outline
st_bbox(EMstrat_b) 

# make an invalid geometry valid
EMstrat_valid <- st_make_valid(EMstrat)
EMstrat_b_valid <- st_make_valid(EMstrat_b)

## merge shp - not sure if this makes sense
EMstrat_merged_int <- dplyr::intersect(EMstrat, EMstrat_b)
EMstrat_merged_int <- st_make_valid(EMstrat_merged_int)

EMstrat_merged_int_valid <- dplyr::intersect(EMstrat_valid, EMstrat_b_valid)

st_intersects(EMstrat_valid, EMstrat_b_valid)

which(!st_is_valid(EMstrat_merged_int))


## ------------------------------------------ ##
#         Merging bio EcoMon + geo/shp  -----
## ------------------------------------------ ##
# Need to add the regions + other spatial information to the EcoMon data based 
#on lat and lon 

eco1<-eco

# Need to turn abundance data into spatial points df ; sp package
coordinates(eco1) <- ~ lon + lat #makes it a SpatialPointsDataFrame

# makes it a SpatialPolygonsDataFrame
EMstrat_tog_val1 <- as(EMstrat_tog_val, "Spatial") 

# attribute table of a shapefile
names(EMstrat_tog_val1@data)

# check Coordinate Reference System
st_crs(eco1) 

# set CRS to match shapefile/polygon CRS
proj4string(EMstrat_tog_val1)
eco1@proj4string <- EMstrat_tog_val1@proj4string
#st_crs(eco1) <- st_crs(EMstrat_tog_val1) - DOESNT WORK
#proj4string(eco1a) <- CRS("+proj=longlat +datum=WGS84")

plot(EMstrat_tog_val1)
points(eco1, pch=20)

# assign lat lon points from abundance df to polygon from shp
all.data <- sp::over(eco1, EMstrat_tog_val1) 

# extract features 
eco1$Name <- all.data$Name
eco1$NumofPoly <- all.data$NumofPoly
eco1$NumofSta <- all.data$NumofSta
eco1$Region <- all.data$Region
eco1$Area <- all.data$Area
eco1$Type <- all.data$Type

eco_fin <- as.data.frame(eco1)

#move region & type columns 
eco_fin <- subset(eco_fin, select=c(cruise_name, Region:Type, station:lopame_100m3))

#write.csv(eco_fin, 
#          file.path("output","EcoMon_Plankton_Data_v3_8_georef.csv"),
#          row.names = FALSE)

# maybe should end up with columns: 
# "region" "strata_47" "strata_46" "strata_26" 


## ------------------------------------------ ##
#            Comparing shp1 & shp2  -----
## ------------------------------------------ ##

#plot EMstrat
plot(EMstrat_valid)
plot(EMstrat_valid["Region"])
plot(EMstrat_valid$geometry[EMstrat_valid$Region %in% c("SNE", "MAB")], 
     main = "Map of Regions SNE and MAB")
plot(EMstrat_valid$geometry[EMstrat_valid$Region %in% c("SNE", "MAB")], 
     col = ifelse(EMstrat_valid$Region %in% "SNE", "blue", "red"),
     main = "Map of Regions SNE and MAB")
legend("topright", legend = c("SNE", "MAB"), fill = c("blue", "red"))
plot(st_geometry(EMstrat_valid))
plot(st_geometry(EMstrat_valid), col = "#f2f2f2", bg = "skyblue")

#plot EMstrat_b
plot(EMstrat_b)
plot(EMstrat_b["Region"])
plot(EMstrat_b$geometry[EMstrat_b$Region %in% c("SNE", "MAB")], 
     col = ifelse(EMstrat_b$Region %in% "SNE", "blue", "red"),
     main = "Map of Regions SNE and MAB")
legend("topright", legend = c("SNE", "MAB"), fill = c("blue", "red"))
plot(st_geometry(EMstrat_b))
plot(st_geometry(EMstrat_b), col = "#f2f2f2", bg = "skyblue")
plot(EMstrat_b, graticule = st_crs(EMstrat_b), axes = TRUE)

###############################

EMstrat_b %>%
  ggplot() +
  geom_sf()
#  coord_sf()

EMstrat_b %>%
  ggplot() +
  geom_sf() +
  geom_point(data = eco, aes(x = lon, y = lat), 
             color = "red", size = 1, 
             alpha=0.1)

ggplot() + 
  geom_sf(data = EMstrat_valid, aes(fill = Region), size = 1.5) + 
  coord_sf()
ggplot() + 
  geom_sf(data = EMstrat_valid, aes(fill = Type), size = 1.5) + 
  coord_sf()

NES_shp1 <- ggplot() + 
  geom_sf(data = filter(EMstrat_valid, Region %in% c("MAB", "SNE", "GOM", "GB")), 
          aes(fill = Type), size = 1.5) + 
  coord_sf()

###############################
ggplot() + 
  geom_sf(data = EMstrat_merged_int, size = 1.5, color = "black", fill = "cyan1") + 
  coord_sf()

NES_shp2 <- ggplot() + 
  geom_sf(data = EMstrat_merged_int, aes(fill = Type), size = 1.5) + 
  coord_sf() #same as plotting EMstrat_b

plot_grid(NES_shp1,NES_shp2)

###############################
types_NES_shp1 <- unique(EMstrat_valid$Type)
types_NES_shp2 <- unique(EMstrat_merged_int$Type)

# Find "Type" values that differ between the two objects
diff_types <- setdiff(types_NES_shp1, types_NES_shp2)

# Filter geometries for the differing "Type" values in each object
NES_shp1_diff <- ggplot() + 
  geom_sf(data = filter(EMstrat_valid, Type %in% diff_types), aes(fill = Type), size = 1.5) + 
  coord_sf()

NES_shp2_diff <- ggplot() + 
  geom_sf(data = filter(EMstrat_merged_int, Type %in% diff_types), aes(fill = Type), size = 1.5) + 
  coord_sf()

# Plot the differing "Type" values
plot_grid(NES_shp1_diff, NES_shp2_diff)

###############################

Sta_NES_shp1 <- unique(EMstrat_valid$NumofSta)
Sta_NES_shp2 <- unique(EMstrat_merged_int$NumofSta)

# Find "Type" values that differ between the two objects
diff_Sta <- setdiff(Sta_NES_shp1, Sta_NES_shp2)

# Filter geometries for the differing "Type" values in each object
NES_shp1_diff_Sta <- ggplot() + 
  geom_sf(data = filter(EMstrat_valid, NumofSta %in% diff_Sta), 
          aes(fill = NumofSta), size = 1.5) + 
  coord_sf()

NES_shp2_diff_Sta <- ggplot() + 
  geom_sf(data = filter(EMstrat_merged_int, NumofSta %in% diff_Sta), 
          aes(fill = NumofSta), size = 1.5) + 
  coord_sf()

# Plot the differing "Type" values
plot_grid(NES_shp1_diff_Sta, NES_shp2_diff_Sta)





## ------------------------------------------ ##
#       Other merging approaches I tried  -----
## ------------------------------------------ ##

#eco1 <- spTransform(eco1, CRS(wgs84))
#eco1 <- spTransform(eco1, CRS("+init=epsg:4326"))
#proj4string(eco1) <- CRS("+init=epsg:4326")
#checkh <- st_join(eco_sf1, C2HECKEMstrat_merged_int)

#EMstrat_valid_sp <- as(st_geometry(EMstrat_valid), "Spatial")
#EMstrat_valid_sp <- as(EMstrat_valid, "Spatial")
#sf:::as_Spatial(nc$geom)
#aa <- over(eco1, EMstrat_valid_sp)
#aa2 <- over(eco1, EMstrat_tog_val1)
## checking if eco_fin and aa are the same
#identical(eco_fin, aa2)

##########
##########

head(EMstrat_tog_val1@data)

#using sf package
eco_sf <- sf::st_as_sf(eco,
             coords = c("lon","lat"), 
             crs = 4326) #or crs=st_crs(EMstrat_tog_val)

# why does this result in 65110 obs? instead of 32693
eco_joined <- sf::st_intersection(eco_sf, EMstrat_tog_val)
#eco_sf %>%
#  sf::st_intersection(EMstrat_tog_val) %>%
#  sf::st_set_geometry(NULL)

eco_joined_MAB <- eco_joined %>%
  filter(Region == "MAB")

ggplot() + 
  geom_sf(data = eco_joined_MAB, 
          aes(fill = Type), size = 1.5) + 
  coord_sf()

ggplot() + 
  geom_point(data = filter(eco_fin, Region %in% c("MAB")), 
          aes(x = lon, y = lat, fill = Type), size = 1.5) + 
  coord_sf()


##########
##########

EMstrat_merged_int1 <- st_as_sf(EMstrat_merged_int)
eco_sf1 <- st_as_sf(eco, coords = c("lon", "lat"), 
                    crs = st_crs(EMstrat_merged_int))

joined_data <- st_join(eco_sf1, EMstrat_merged_int1)
#joined_data1 <- st_join(eco_sf1, EMstrat_tog_val1)
identical(eco_fin, joined_data)

joined_data2 <- st_join(eco_sf1, EMstrat_merged_int1,
                           join = st_within)

coordinates <- st_coordinates(joined_data)

# Convert the coordinates to a data frame
coordinates_df <- as.data.frame(coordinates)

# Rename the columns
names(coordinates_df) <- c("lon", "lat")

# Combine the coordinates with other columns from joined_data
joined_data <- cbind(joined_data, coordinates_df)

joined_data <- joined_data %>%
  mutate(Region = case_when(
    is.na(Region) ~ "Outside",
    TRUE ~ Region
  ))


MAB <- joined_data %>%
  filter(Region == "MAB")

plot(MAB)

GOM <- joined_data %>%
  filter(Region == "GOM")

plot(GOM)

ggplot() + 
  geom_sf(data = GOM, aes(color = Type), size = 1.5) + 
  coord_sf()












## ------------------------------------------ ##
#            Data Citation -----
## ------------------------------------------ ##

#NOAA Fisheries Northeast Fisheries Science Center (2019). Zooplankton and 
    #ichthyoplankton abundance and distribution in the North Atlantic collected 
    #by the Ecosystem Monitoring (EcoMon) Project from 1977-02-13 to 2021-11-15 
    #(NCEI Accession 0187513). NOAA National Centers for Environmental Information. 
    #Dataset. https://www.ncei.noaa.gov/archive/accession/0187513. Accessed [01MAY2024].



## ------------------------------------------ ##
#            Session Info -----
## ------------------------------------------ ##
# when I initially wrote script

#>sessionInfo()

#R version 4.3.3 (2024-02-29 ucrt)
#Platform: x86_64-w64-mingw32/x64 (64-bit)
#Running under: Windows 11 x64 (build 22631)

#Matrix products: default

#locale:
#[1] LC_COLLATE=English_United States.utf8 
#[2] LC_CTYPE=English_United States.utf8   
#[3] LC_MONETARY=English_United States.utf8
#[4] LC_NUMERIC=C                          
#[5] LC_TIME=English_United States.utf8    

#time zone: America/New_York
#tzcode source: internal

#attached base packages:
#[1] stats     graphics  grDevices utils     datasets  methods  
#[7] base     

#other attached packages:
#[1] cowplot_1.1.3     ggspatial_1.1.8   ggOceanMaps_2.2.0
#[4] terra_1.7-29      sf_1.0-15         sp_1.6-1         
#[7] lubridate_1.9.3   forcats_1.0.0     stringr_1.5.1    
#[10] dplyr_1.1.4       purrr_1.0.2       readr_2.1.4      
#[13] tidyr_1.3.1       tibble_3.2.1      ggplot2_3.5.0    
#[16] tidyverse_2.0.0  

#loaded via a namespace (and not attached):
#[1] utf8_1.2.4         generics_0.1.3     lwgeom_0.2-13     
#[4] class_7.3-22       KernSmooth_2.23-22 stringi_1.8.3     
#[7] lattice_0.22-5     hms_1.1.3          magrittr_2.0.3    
#[10] grid_4.3.3         timechange_0.3.0   e1071_1.7-14      
#[13] DBI_1.2.2          fansi_1.0.6        scales_1.3.0      
#[16] codetools_0.2-19   abind_1.4-5        cli_3.6.2         
#[19] rlang_1.1.3        units_0.8-5        munsell_0.5.0     
#[22] withr_3.0.0        parallel_4.3.3     tools_4.3.3       
#[25] tzdb_0.4.0         colorspace_2.1-0   vctrs_0.6.5       
#[28] R6_2.5.1           proxy_0.4-27       lifecycle_1.0.4   
#[31] classInt_0.4-10    pkgconfig_2.0.3    pillar_1.9.0      
#[34] gtable_0.3.4       glue_1.7.0         Rcpp_1.0.12       
#[37] tidyselect_1.2.0   rstudioapi_0.15.0  compiler_4.3.3    
#[40] stars_0.6-2  


#> R.version
                                
#platform       x86_64-w64-mingw32               
#arch           x86_64                           
#os             mingw32                          
#crt            ucrt                             
#system         x86_64, mingw32                  
#status                                          
#major          4                                
#minor          3.3                              
#year           2024                             
#month          02                               
#day            29                               
#svn rev        86002                            
#language       R                                
#version.string R version 4.3.3 (2024-02-29 ucrt)
#nickname       Angel Food Cake                  




### relevant links
#https://stackoverflow.com/questions/13316185/r-convert-zipcode-or-lat-long-to-county/20131701#20131701
#https://stackoverflow.com/questions/57892671/assign-a-geographic-point-to-a-group-defined-by-a-polygon-in-r-tidyverse-method
#https://stackoverflow.com/questions/8751497/latitude-longitude-coordinates-to-state-code-in-r/8751965#8751965
#https://rfrelat.github.io/Spatial1_LoadExtractGIS.html