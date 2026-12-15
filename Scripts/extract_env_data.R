# Housekeeping ####
rm(list = ls())
source("Scripts/setup.R")

# Load and prep data ####

## Load clean data ####
clean_data <- readRDS("Data/all_badgers_20m_recurse.RDS") %>% 
  mutate(County_Dist = paste(County, Disturbance, sep = "_"))

# Extract env data in study areas ####

## Extract the clips of land use gdb at each study area ####
# the Land Use 2018 geodatabase is so heavy it can't be loaded in full into R 
# so we will clip just the polygons we want without loading it. 

land_cover_gpk <- "G:/Shared drives/Badger (2 projects 2024) DAFM/DATA/Environmental_data/NationalLandCover2018ITM.gpkg"

st_layers(land_cover_gpk)


study_areas <- seq_len(length(unique(clean_data$County_Dist))) %>%
  purrr::map(function(i) {
    
    # Select one bounding box
    # bbox <- bbox_sf[i, ]
    
    # Select one dataset and turn into wkt object
    mch <- clean_data %>% 
      filter(County_Dist == unique(clean_data$County_Dist)[i]) %>% 
      st_union() %>% 
      st_convex_hull() 
    
    wtk <- mch%>% 
      st_as_text()
    
    # # Convert polygon to WKT
    # wkt <- bbox %>%
    #   st_geometry() %>%
    #   st_as_text()
 
    # Read only features overlapping the bounding box
    st_read(
      dsn = land_cover_gpk,
      layer = "NATIONAL_LAND_COVER_MAP_ITM",
      wkt_filter = wtk,
      quiet = TRUE
    ) %>% 
      st_intersection(mch) %>% 
      select(LEVEL_2_VALUE, LEVEL_2_ID) 
    
  }, .progress = TRUE)

names(study_areas) <- unique(clean_data$County_Dist)

study_areas_df <- study_areas %>% 
  map_df(as_tibble, .id = "County") %>% 
  st_as_sf(sf_column_name = "SHAPE") %>% 
  st_set_geometry("geometry") %>% 
  mutate(Area = set_units(st_area(.), "km2")) %>% 
  mutate(
    LandUseCat = recode_values(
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
  filter(LandUseCat %!in% c("Swamp", "Bracken", "Wet Heath", "Exposed Surfaces")) %>% 
  separate(County, into = c("County_LandUse", "Disturbance_LandUse"), sep = "_")

points_joined <- clean_data %>% 
  st_join(study_areas_df, join = st_intersects)

landuse_palette <- c(
  "Artificial Surfaces"              = "#595959",
  "Broadleaved Forest and Woodland"  = "#216E39",
  "Coniferous Forest"                = "#145B70",
  "Cultivated Land"                  = "#D9944A",
  "Grassland"                        = "#85BC65",
  "Hedgerows and Treelines"          = "#D4D64F",
  "Mixed and Transitional Forest"   = "#82733D",
  "Peatland"                         = "#79506B",
  "Scrub"                            = "#B5A69A"
)


ggplot() + 
  geom_bar(data = points_joined %>% 
             filter(LandUseCat != "Waterbodies"), 
           aes(x = County, fill = LandUseCat), 
           position = "fill") + 
  scale_fill_manual(values = landuse_palette)+
  theme_bw() + 
  # facet_wrap(~Disturbance, nrow = 2) + 
  ggtitle("Positions") + 
  
ggplot() + 
  geom_bar(data = study_areas_df %>% 
             filter(LandUseCat != "Waterbodies"), 
           aes(x = County_LandUse, fill = LandUseCat), 
           position = "fill") + 
  scale_fill_manual(values = landuse_palette)+
  theme_bw() + 
  # facet_wrap(~Disturbance_LandUse, nrow = 2) + 
  ggtitle("Availability")


points_sum <- points_joined %>% 
  st_drop_geometry() %>% 
  group_by(County, Disturbance, LandUseCat) %>% 
  summarise(count = n()) %>%
  mutate(percentage = round((count / sum(count)) * 100, 2)) %>% 
  select(County, LandUseCat, Disturbance, Percentage_Use = percentage) 

study_areas_sum <- study_areas_df %>% 
  st_drop_geometry() %>% 
  group_by(County_LandUse, Disturbance_LandUse, LandUseCat) %>% 
  summarise(count = n()) %>%
  mutate(Percentage_Available = round((count / sum(count)) * 100, 2)) %>% 
  rename(County = County_LandUse, Disturbance = Disturbance_LandUse) %>% 
  left_join(points_sum)

write.csv(study_areas_sum, file = "Outputs/used_vs_available.csv")


ggplot(points_joined %>% filter(County != "Derry")) + 
  geom_boxplot(aes(x = LandUseCat, y = revisits, fill = LandUseCat)) +
  labs(x = "Land Use", y = "Number of revisits") + 
  facet_wrap(~County, scales = "free") + 
  scale_fill_manual(values = landuse_palette) +
  theme_bw() +
  theme(axis.title.x=element_blank(),
        axis.text.x=element_blank()) 

ggplot(points_joined %>% filter(County != "Derry")) + 
  geom_histogram(aes(fill = LandUseCat, x = totaltime), binwidth = 100) +
  labs(x = "Residence time") + 
  facet_grid(LandUseCat~County, scales = "free") + 
  theme_bw()






# This works but takes ages 
xx <- st_distance(
  clean_data, 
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
