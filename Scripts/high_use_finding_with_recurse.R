# Housekeeping ####

rm(list = ls())
source("Scripts/setup.R")

# Read data ####

## Tracking data ####
# Reproject to ITM and turn back to normal df

badgers_all =readRDS("Data/Clean_data.RDS") %>% 
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) %>% 
  st_transform(2157) %>% 
  mutate(longitude = st_coordinates(.)[,1], 
         latitude = st_coordinates(.)[,2], 
         site_ID = paste(County, Disturbance, sep ="_")) %>% 
  st_drop_geometry()

## Sett data ####
setts <- readRDS("C:/Users/morer/Dropbox/Virginia_post_UB/05_Badgers/Towards2030/Data/sett_all_2025.RDS")
setts <- readRDS("C:/Users/Virginia/Dropbox/Virginia_post_UB/05_Badgers/Towards2030/Data/sett_all_2025.RDS")

# Select one individual ####

inds <- unique(badgers_all$Collar_ID)

ind <- badgers_all %>% 
  select(x = longitude, 
         y = latitude, 
         timestamp = DateTimeUTC, 
         id = Collar_ID, 
         steplength = p2pdist, 
         h_acc = h_acc_est) %>% 
  filter(id == inds[1])

ggplot(ind) + 
  geom_histogram(aes(x = steplength), bins = 100) + 
  scale_x_continuous(breaks = seq(0, 600, by = 20)) + 
  theme_bw()

ggplot(ind) + 
  geom_histogram(aes(x = h_acc), bins = 50) + 
  # scale_x_continuous(breaks = seq(0, 600, by = 20)) + 
  theme_bw()

ind <- ind %>% 
  select(-steplength, -h_acc) %>% 
  as.data.frame()

# run recursion function ####
rec = getRecursions(ind, 20, timeunits = "mins") 

# add recursion data to original dataset ####
ind_rec <- ind %>% 
  mutate(revisits = rec$revisits, 
         totaltime = rec$residenceTime) %>% 
  st_as_sf(coords = c("x", "y"), crs = 2157)

# extract bounding box for ind track ####
bbox <- st_as_sf(st_as_sfc(st_bbox(ind_rec)))

# select known setts withind bbox 
ind_setts <- st_filter(setts, bbox, .predicate = st_within)

ggplot() + 
  geom_sf(data = bbox, col = "red", fill = NA) + 
  geom_sf(data = ind_rec, aes(col = revisits, size = totaltime), alpha = 0.5) + 
  geom_sf(data = ind_setts, shape = 12, size = 5, col = "red") + 
  scale_colour_viridis_c(option = "E") + 
  theme_bw()


# Define function to analyse and plot each individual ####

plot_individual <- function(ind_id, tracking_data, sett_data, radius = 5) {
  
  # Select individual
  ind <- tracking_data %>% 
    filter(Collar_ID == ind_id) %>% 
    select(x = longitude, 
           y = latitude, 
           timestamp = DateTimeUTC, 
           id = Collar_ID) %>% 
    arrange(timestamp) %>% 
    as.data.frame()
  
  # Run recursion function
  rec <- getRecursions(ind, radius, timeunits = "mins")
  
  # Add recursion data to original dataset
  ind_rec <- ind %>% 
    mutate(revisits = rec$revisits, 
           totaltime = rec$residenceTime) %>% 
    st_as_sf(coords = c("x", "y"), crs = 2157)
  
  # Extract bounding box for individual track
  bbox <- st_as_sf(st_as_sfc(st_bbox(ind_rec)))
  
  # Select known setts within bounding box
  ind_setts <- st_filter(sett_data, bbox, .predicate = st_within)
  
  # Produce plot
  p <- ggplot() + 
    geom_sf(data = bbox, col = "red", fill = NA) + 
    geom_sf(data = ind_rec, 
            aes(col = revisits, size = totaltime), 
            alpha = 0.5) + 
    scale_colour_viridis_c(option = "E") +
    labs(title = ind_id,
         colour = "Revisits",
         size = "Residence time (min)",
         x = NULL,
         y = NULL) +
    new_scale_colour() +
    geom_sf(data = ind_setts, 
            shape = 12, size = 5, aes(col = MAIN_SETT)) + 
    scale_colour_brewer(palette = "Set1") + 
    labs(colour = "Main sett") +
    theme_bw(base_size = 9) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      legend.position = "bottom",
      legend.box = "vertical",
      axis.text = element_blank(),
      axis.ticks = element_blank()
    )
  
  return(list(plot = p, data = ind_rec))
  
}


# Apply function to all individuals ####

inds <- unique(badgers_all$Collar_ID)

results <- inds %>% 
  set_names() %>% 
  purrr::map(
    ~ plot_individual(
      ind_id = .x,
      tracking_data = badgers_all,
      sett_data = setts,
      radius = 20
    ),
    .progress = TRUE
  )


# Extract plots and arrange into a multipage 4 x 4 grid ####

plots <- purrr::map(results, "plot")

plots_pdf <- marrangeGrob(
  grobs = plots,
  nrow = 2,
  ncol = 2
)


# Export multipage PDF ####

ggsave(
  filename = "Badger_recursions_all_individuals.pdf",
  plot = plots_pdf,
  device = "pdf",
  width = 16,
  height = 16,
  units = "in"
)

# Extract data ####

badgers_rec <- purrr::map(results, "data") %>%
  dplyr::bind_rows()


badgers_rec <- badgers_rec %>% 
  rename(DateTimeUTC = timestamp, Collar_ID = id) %>%  
  right_join(badgers_all, by = c("Collar_ID", "DateTimeUTC"))


saveRDS(badgers_rec, file = "all_badgers_20m_recurse.RDS")
