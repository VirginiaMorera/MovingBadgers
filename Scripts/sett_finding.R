# Housekeeping ####
rm(list = ls())
source("Scripts/setup.R")

# Load and prep data ####

## Load clean data ####
clean_data <- readRDS("Data/all_badgers_20m_recurse.RDS")
sett_locs <- readRDS("C:/Users/Virginia/Dropbox/Virginia_post_UB/05_Badgers/Towards2030/Data/sett_all_2025.RDS") %>% 
  filter(YEAR_FOUND >2014)

## Add bout id ####
clean_data <- clean_data %>% 
  mutate(Bout_ID = paste(Collar_ID, Bout, paste = "_"))

slice_ends <- function(data, n1, n2){
  
  data_1 <- data %>%
    slice_head(n = n1)
  
  data_2 <- data %>%
    slice_tail(n = n2)
  
  rbind(data_1, data_2)
  
}


setts <- clean_data %>% 
  group_by(Bout_ID) %>% 
  slice_ends(2, 2)


## spatial plots to check for outliers ####

plot_collar <- function(collar_id) {
  
  df1 <- clean_data %>% 
    filter(Collar_ID == collar_id) %>% 
    st_as_sf(coords = c("longitude", "latitude"), crs = 2157)
  
  s1 <- setts %>% 
    filter(Collar_ID == collar_id) %>% 
    st_as_sf(coords = c("longitude", "latitude"), crs = 2157)
  
  bbox <- st_as_sf(st_as_sfc(st_bbox(df1)))
  
  setts1 <- st_filter(sett_locs, bbox, .predicate = st_within)
  
  ggplot() + 
    geom_sf(data = df1,
            alpha = 0.2) + 
    geom_sf(data = s1, 
            aes(col = totaltime)) + 
    scale_colour_viridis_c() + 
    new_scale_colour() +
    geom_sf(data = setts1, 
            aes(col = factor(YEAR_FOUND)), 
            shape = 12, size = 5) + 
    labs(
      title = collar_id,
      subtitle = paste("GPS fixes:", nrow(df1)),
      x = "Longitude",
      y = "Latitude"
    ) +
    theme_bw() +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}


collar_ids <- union(clean_data$Collar_ID, setts$Collar_ID)

plots <- map(collar_ids, plot_collar)

pages <- marrangeGrob(
  grobs = plots,
  nrow = 2,
  ncol = 2,
  top = NULL
)

ggsave(
  filename = "setts.pdf",
  plot = pages,
  width = 12,
  height = 10,
  units = "in"
)



clean_data <- clean_data %>% 
  