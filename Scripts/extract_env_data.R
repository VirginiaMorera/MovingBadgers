# Housekeeping ####
rm(list = ls())
source("Scripts/setup.R")

# Load and prep data ####

## Load clean data ####
clean_data <- readRDS("Data/Clean_data.RDS")
metadata <- read_csv("G:/Shared drives/Badger (2 projects 2024) DAFM/DATA/UCD_Badger_Data/All_BAdgers/collar_metadata.csv") %>% 
  mutate(Deployment_Date = dmy(Deployment_Date)) 

## Remove first 2 days after capture ####
# (avoid capture effects on behaviour)

final_data <-  clean_data %>% 
  group_by(Collar_ID) %>% 
  filter(DateTimeUTC > Deployment_Date + 2) %>% 
  ungroup()

## Turn data into sf ####

final_data_sf <- final_data %>% 
  st_as_sf(coords = c("longitude", "latitude"), crs = st_crs(4326)) %>% 
  mutate(Month = as.factor(Month), 
  )

# transform into ITM (need planar crs for kernel measurements etc)
final_data_ITM <- final_data_sf %>% 
  st_transform(2157)

# Extract env data in study areas ####

## Create polygons of each study area #### 

bbox_sf <- final_data_ITM  %>% 
  split(.$County, drop = TRUE)  %>% 
  map(function(x) {
    st_sf(
      group = x$County[1],
      geometry = st_as_sfc(st_bbox(x))
    )
  }) %>% 
list_rbind()  
  
## Extract the clips of land use gdb at each study area ####
# the Land Use 2018 geodatabase is so heavy it can't be loaded in full into R 
# so we will clip just the polygons we want without loading it. 

# land_cover_gpk <- "C:/Users/Virginia/Dropbox/Virginia_post_UB/02_Badger_tracking/MovingBadgers/Data/Env_vars/NationalLandCover2018ITM.gpkg"
land_cover_gpk <- "C:/Users/morer/Dropbox/Virginia_post_UB/02_Badger_tracking/MovingBadgers/Data/Env_vars/NationalLandCover2018ITM.gpkg"

st_layers(land_cover_gpk)


study_areas <- seq_len(nrow(bbox_sf)) %>%
  map(function(i) {
    
    # Select one bounding box
    bbox <- bbox_sf[i, ]
    
    #select points 
    
    # Convert polygon to WKT
    wkt <- bbox %>%
      st_geometry() %>%
      st_as_text()
    
    # Read only features overlapping the bounding box
    st_read(
      dsn = land_cover_gpk,
      layer = "NATIONAL_LAND_COVER_MAP_ITM",
      wkt_filter = wkt,
      quiet = TRUE
    ) %>% 
      st_intersection(bbox) %>% 
      select(LEVEL_2_VALUE, LEVEL_2_ID) 
    
  })

names(study_areas) <- bbox_sf$group

study_areas_df <- study_areas %>% 
  map_df(as_tibble, .id = "County") %>% 
  st_as_sf(sf_column_name = "SHAPE") %>% 
  st_set_geometry("geometry") %>% 
  mutate(Area = set_units(st_area(.), "km2")) %>% 
  mutate(
    LandUseCat = case_match(
      LEVEL_2_VALUE, 
      "Buildings" ~ "Artificial Surfaces", 
      "Ways" ~ "Artificial Surfaces", 
      "Other Artificial Surfaces" ~ "Artificial Surfaces",
      "Bare Soil and Disturbed Ground" ~ "Exposed Surfaces", 
      "Exposed Rock and Sediments" ~ "Exposed Surfaces",
      "Artificial Waterbodies" ~ "Waterbodies",
      "Rivers and Streams" ~ "Waterbodies",
      "Lakes and Ponds" ~ "Waterbodies",
      "Improved Grassland" ~ "Grassland",
      "Wet Grassland" ~ "Grassland",
      "Amenity Grassland" ~ "Grassland",
      "Dry grassland" ~ "Grassland",
      "Hedgerows" ~ "Hedgerows and Treelines",
      "Treelines" ~ "Hedgerows and Treelines",
      "Blanket Bog" ~ "Peatland",
      "Cutover Bog" ~ "Peatland",
      "Raised Bog" ~ "Peatland",
      "Bare Peat" ~ "Peatland",
      "Fens" ~ "Peatland",
      "Mixed Forest" ~ "Mixed and Transitional Forest",
      "Transitional Forest" ~ "Mixed and Transitional Forest",
      "Cultivated Land" ~ "Cultivated Land",                    
      "Broadleaved Forest and Woodland" ~ "Broadleaved Forest and Woodland",
      "Scrub" ~"Scrub",
      "Coniferous Forest" ~ "Coniferous Forest",
      "Wet Heath" ~ "Wet Heath", 
      "Bracken" ~ "Bracken",
      "Swamp" ~ "Swamp"
    )) %>% 
  filter(LandUseCat %!in% c("Swamp", "Bracken", "Wet Heath", "Exposed Surfaces"))

points_joined <- final_data_ITM %>% 
  st_join(study_areas_df, join = st_intersects)
  
ggplot() + 
  geom_bar(data = points_joined %>% 
             filter(LandUseCat != "Waterbodies"), 
           aes(x = County.y, fill = LandUseCat), 
           position = "fill") + 
  # scale_fill_viridis_d() +
  theme_bw() + 
  ggtitle("Positions") + 
  
ggplot() + 
  geom_bar(data = study_areas_df %>% 
             filter(LandUseCat != "Waterbodies"), 
           aes(x = County, fill = LandUseCat), 
           position = "fill") + 
  # scale_fill_viridis_d() +
  theme_bw() + 
  ggtitle("Availability")


points_sum <- points_joined %>% 
  st_drop_geometry() %>% 
  group_by(County.x, LandUseCat) %>% 
  summarise(count = n()) %>%
  mutate(percentage = round((count / sum(count)) * 100, 2)) %>% 
  select(County = County.x, LandUseCat, Percentage_Use = percentage) 

study_areas_sum <- study_areas_df %>% 
  st_drop_geometry() %>% 
  group_by(County, LandUseCat) %>% 
  summarise(count = n()) %>%
  mutate(Percentage_Available = round((count / sum(count)) * 100, 2)) %>% 
  left_join(points_sum)

write.csv(study_areas_sum, file = "used_vs_available.csv")

# try this tomorrow 
xx <- st_distance(
  final_data_ITM, 
  study_areas_df %>% 
    filter(LandUseCat == "Hedgerows and Treelines")
  )

# 3. Find the minimum distance for each point to the nearest polygon
nearest_dist <- apply(xx, 1, min)

# 4. Add the distance to your points data frame
final_data_ITM <- final_data_ITM %>%  
  mutate(nearest_hedge = nearest_dist)


ggplot(final_data_ITM)  + 
  geom_histogram(aes(x = nearest_hedge)) + 
  theme_bw() + 
  facet_wrap(~County, scales = "free")

ggplot() + 
  geom_histogram(
    data = points_joined, 
    aes(x = as.numeric(TimeDif_group/60))) +  
  theme_bw() + 
  facet_wrap(~LandUseCat, scales = "free") + 
  labs(x = "Time between fixes (min)")
