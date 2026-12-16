# Housekeeping ####
rm(list = ls())
source("Scripts/setup.R")

# Load and prep data ####

## Load clean data ####
clean_data <- readRDS("Data/Clean_data.RDS")

## Load metadata ####
metadata <- read_csv("G:/Shared drives/Badger (2 projects 2024) DAFM/DATA/UCD_Badger_Data/All_BAdgers/collar_metadata.csv") %>% 
  mutate(Deployment_Date = dmy(Deployment_Date), 
         Recovery_Date = dmy(Collar_Recovered)) 

## Turn data into sf ####

final_data_sf <- clean_data %>% 
  st_as_sf(coords = c("longitude", "latitude"), crs = st_crs(4326)) %>% 
  mutate(Month = as.factor(Month)) %>% 
  st_transform(2157)

## Count locs per badger ####
loc_count <- final_data_sf %>% 
  st_drop_geometry() %>% 
  group_by(Badger_ID) %>% 
  summarise(n_locs = n())

# Home range analysis ####

## Kernels by ID ####

### turn data into track object ####
trk <- final_data_sf %>%
  mutate(x = st_coordinates(.)[,1],
         y = st_coordinates(.)[,2]) %>%
  st_drop_geometry() %>% 
  mk_track(.x = x, .y = y,
           .t = DateTimeUTC,
           id = Badger_ID,
           crs = st_crs(final_data_sf)$epsg, 
           all_cols = T)

### nest by ID ####
trk_list <- trk %>% 
  nest(data = -Badger_ID)

### calculate kernel surface ####

# akde takes longer!! revert to kde if strapped for time 
trk_kde <- trk_list %>%
  mutate(kde = purrr::map(data, ~ hr_akde(.x, levels = c(0.50, 0.95)))) 

### calculate 50% and 95% isopleths ####
trk_kde <- trk_kde %>%
  mutate(
    isopleths = purrr::map(kde, ~ hr_isopleths(.x)),
    kde95 = purrr::map(isopleths, ~ filter(.x, level == 0.95)),
    kde50 = purrr::map(isopleths, ~ filter(.x, level == 0.50))
  )

# unnest 50% kernels
kde50 <- trk_kde %>% 
  select(Badger_ID, kde50) %>% 
  unnest(kde50)

st_geometry(kde50) <- "geometry"

# unnest 95% kernels
kde95 <- trk_kde %>% 
  select(Badger_ID, kde95) %>% 
  unnest(kde95)

st_geometry(kde95) <- "geometry"

### put all kernels together ####
all_kernels <- bind_rows(kde50, kde95) %>% 
  mutate(level = paste("kde", level, sep = "_"))  
  
### Join with metadata  ####
# but remove all collar-specific variables or we'll have duplicated rows 
# for badgers that have been collared twice

all_kernels <- metadata %>% 
  select(Badger_ID, County, Disturbance) %>% 
  distinct() %>% 
  right_join(all_kernels) %>% 
  st_as_sf(., sf_column_name = "geometry") %>% 
  mutate(area = as.numeric(conv_unit(area, "m2", "km2"))) %>% 
  left_join(loc_count) 

### Plot kernels ####
saveRDS(all_kernels_plot, file = "Outputs/all_kernel_plots.RDS")

# Kernels are plotted on html through a Quarto document called kernel_pots.qmd
# Available now at https://rpubs.com/V_Morera-Pujol/badger_kernels

### Plot kernel size vs n fixes ####

kernel_sizes_wide <- all_kernels %>%  
  st_drop_geometry() %>% 
  pivot_wider(names_from = what, 
              values_from = area) 

ggplot(kernel_sizes_wide) + 
  geom_point(aes(y = estimate, x = n_locs, col = level)) + 
  # geom_ribbon(aes(ymin = `lci (0.95)`, 
  #                 ymax = `uci (0.95)`, 
  #                 x = n_locs, 
  #                 fill = level), alpha = 0.5) +
  geom_smooth(aes(y = estimate, x = n_locs, col = level), method = "loess") +
  theme_bw()


### Boxplots of kernel size ####
ggplot(all_kernels %>% filter(what == "estimate" & level == "kde_0.5")) + 
  geom_boxplot(aes(x = County, fill = Disturbance, y = area)) +
  theme_bw() + 
  ggtitle("Home range size (50% akde)")  +

ggplot(all_kernels %>% filter(what == "estimate" & level == "kde_0.95")) + 
  geom_boxplot(aes(x = County, fill = Disturbance, y = area)) +
  theme_bw() + 
  ggtitle("Territory size (95% akde)")  


## Kernels by ID and month  #### 

### nest by ID and month ####
trk_list_m <- trk %>% 
  nest(data = c(-Badger_ID, -Year_Month_lab))

### remove months with less than 10 fixes ####
count <- trk_list_m %>% 
  group_by(Badger_ID, Year_Month_lab) %>% 
  summarise(n = map_dbl(data, nrow)) %>% 
  filter(n> 10) %>% 
  mutate(ID_month = paste0(Badger_ID, Year_Month_lab))

trk_list_m <- trk_list_m %>% 
  mutate(ID_month = paste0(Badger_ID, Year_Month_lab)) %>% 
  filter(ID_month %in% count$ID_month) %>% 
  select(-ID_month)

### calculate kernel surface ####

# (with automatically calculated h for each)
trk_kde_m <- trk_list_m %>%
  mutate(kde = purrr::map(data, ~ hr_akde(.x, levels = c(0.50, 0.95))))  


### calculate 50% and 95% isopleths ####
trk_kde_m <- trk_kde_m %>%
  mutate(
    isopleths = purrr::map(kde, ~ hr_isopleths(.x)),
    kde95 = purrr::map(isopleths, ~ filter(.x, level == 0.95)),
    kde50 = purrr::map(isopleths, ~ filter(.x, level == 0.50))
  )


# unnest 50% kernels
kde50_m <- trk_kde_m %>% 
  select(Badger_ID, Year_Month_lab, kde50) %>% 
  unnest(kde50)

st_geometry(kde50_m) <- "geometry"

# unnest 95% kernels
kde95_m <- trk_kde_m %>% 
  select(Badger_ID, Year_Month_lab, kde95) %>% 
  unnest(kde95)

st_geometry(kde95_m) <- "geometry"

### put all kernels together ####
metadata <- metadata %>% 
  select(Badger_ID, County, Disturbance) %>% 
  distinct()
  
all_kernels_m <- bind_rows(kde50_m, kde95_m) %>% 
  # select(-what) %>% 
  mutate(level = paste("kde", level, sep = "_")) %>% 
  left_join(metadata) %>% 
  separate(Year_Month_lab, into = c("Year", "Month_lab"), sep = "_") %>%
  mutate(Month_lab = factor(Month_lab, levels = c("Jan", "Feb", "Mar",
                                                  "Apr", "May", "Jun", 
                                                  "Jul", "Aug", "Sep", 
                                                  "Oct", "Nov", "Dec"))) %>% 
  filter(what == "estimate")


### obtain kernel sizes ####

loc_count_m <- clean_data %>% 
  group_by(Badger_ID, Year_Month_lab) %>% 
  summarise(n_locs = n()) %>% 
  separate(Year_Month_lab, into = c("Year", "Month_lab"), sep = "_")


kernel_sizes_m <- all_kernels_m %>% 
  select(County, Disturbance, Badger_ID, Year, Month_lab, area, level)  %>% 
  st_drop_geometry() %>% 
  mutate(area = as.numeric(conv_unit(area, "m2", "km2"))) %>% 
  left_join(loc_count_m, by = c("Badger_ID", "Year", "Month_lab")) %>% 
  mutate(County = as.factor(County), 
         Disturbance = as.factor(Disturbance), 
         Badger_ID = as.factor(Badger_ID), 
         level = as.factor(level)) %>% 
  mutate(Month_lab = factor(Month_lab, levels = c("Jan", "Feb", "Mar",
                                                  "Apr", "May", "Jun", 
                                                  "Jul", "Aug", "Sep", 
                                                  "Oct", "Nov", "Dec")))


### Plot kernel size vs n fixes ####
ggplot(kernel_sizes_m) + 
  geom_point(aes(y = area, x = n_locs, col = level)) + 
  geom_smooth(aes(y = area, x = n_locs, col = level), method = "loess") +
  # facet_wrap(~level) +
  theme_bw()

### Plot kernels spatially ####

ggplot() + 
  geom_sf(data = all_kernels_m %>% filter(County == "Roscommon" & level == "kde_0.95"), 
          aes(fill = Badger_ID), alpha = 0.5) + 
  geom_sf(data = all_kernels_m %>% filter(County == "Roscommon" & level == "kde_0.5"), 
          aes(fill = Badger_ID)) + 
  theme_bw() + 
  facet_wrap(~Year+Month_lab, nrow = 2) +
  ggtitle("Roscommon") 

ggplot() + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Monaghan" & level == "kde_0.95" & Disturbance == "High"), 
          aes(fill = Badger_ID), alpha = 0.5) + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Monaghan" & level == "kde_0.5"& Disturbance == "High"), 
          aes(fill = Badger_ID)) + 
  theme_bw() + 
  facet_wrap(~Month_lab) + 
  ggtitle("Monaghan high disturbance") +

ggplot() + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Monaghan" & level == "kde_0.95" & Disturbance == "Low"), 
          aes(fill = Badger_ID), alpha = 0.5) + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Monaghan" & level == "kde_0.5"& Disturbance == "Low"), 
          aes(fill = Badger_ID)) + 
  theme_bw() + 
  facet_wrap(~Month_lab) + 
  ggtitle("Monaghan low disturbance") 

ggplot() + 
  geom_sf(data = all_kernels_m 
          %>% filter(County == "Kilkenny" & level == "kde_0.95" & Disturbance == "High"), 
          aes(fill = Badger_ID), alpha = 0.5) + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Kilkenny" & level == "kde_0.5" & Disturbance == "High"), 
          aes(fill = Badger_ID)) + 
  theme_bw() + 
  facet_wrap(~Month_lab) +
  ggtitle("Kilkenny high disturbance") + 

ggplot() + 
  geom_sf(data = all_kernels_m 
          %>% filter(County == "Kilkenny" & level == "kde_0.95" & Disturbance == "Low"), 
          aes(fill = Badger_ID), alpha = 0.5) + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Kilkenny" & level == "kde_0.5" & Disturbance == "Low"), 
          aes(fill = Badger_ID)) + 
  theme_bw() + 
  facet_wrap(~Month_lab) +
  ggtitle("Kilkenny low disturbance") 

ggplot() + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Donegal" & level == "kde_0.95" & Disturbance == "High"), 
          aes(fill = Badger_ID), alpha = 0.5) + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Donegal" & level == "kde_0.5" & Disturbance == "High"), 
          aes(fill = Badger_ID)) + 
  theme_bw() + 
  facet_wrap(~Month_lab) +
  ggtitle("Donegal high disturbance")  

ggplot() + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Meath" & level == "kde_0.95", Disturbance == "High"), 
          aes(fill = Badger_ID), alpha = 0.5) + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Meath" & level == "kde_0.5", Disturbance == "High"), 
          aes(fill = Badger_ID)) + 
  theme_bw() + 
  facet_wrap(~Month_lab) + 
  ggtitle("Meath high disturbance") +

ggplot() + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Meath" & level == "kde_0.95", Disturbance == "Low"), 
          aes(fill = Badger_ID), alpha = 0.5) + 
  geom_sf(data = all_kernels_m %>% 
            filter(County == "Meath" & level == "kde_0.5", Disturbance == "Low"), 
          aes(fill = Badger_ID)) + 
  theme_bw() + 
  facet_wrap(~Month_lab) + 
  ggtitle("Meath low disturbance")

ggplot() + 
  geom_sf(data = all_kernels_m %>% filter(County == "Derry" & level == "kde_0.95"), 
          aes(fill = Badger_ID), alpha = 0.5) + 
  geom_sf(data = all_kernels_m %>% filter(County == "Derry" & level == "kde_0.5"), 
          aes(fill = Badger_ID)) + 
  theme_bw() + 
  facet_wrap(~Month_lab) + 
  ggtitle("Derry") 

ggplot() + 
  geom_sf(data = all_kernels_m %>% filter(County == "Cork" & level == "kde_0.95"), 
          aes(fill = Badger_ID), alpha = 0.5) + 
  geom_sf(data = all_kernels_m %>% filter(County == "Cork" & level == "kde_0.5"), 
          aes(fill = Badger_ID)) + 
  theme_bw() + 
  facet_wrap(~Month_lab) + 
  ggtitle("Cork") 



### Boxplots of kernel size ####
ggplot(kernel_sizes_m %>% filter(level == "kde_0.95")) + 
  geom_boxplot(aes(x = Month_lab, fill = Disturbance, y = area)) + 
  theme_bw() + 
  facet_wrap(~County, scales = "free_y") +
  ggtitle("Territory (95% akde)") 
  
ggplot(kernel_sizes_m %>% filter(level == "kde_0.5")) + 
  geom_boxplot(aes(x = Month_lab, fill = Disturbance, y = area)) + 
  theme_bw() +
  facet_wrap(~County, scales = "free_y") +
  ggtitle("Home range (50% akde)") 

ggplot(kernel_sizes_m %>% filter(level == "kde_0.5")) + 
  geom_boxplot(aes(x = Month_lab, fill = Disturbance, y = area)) + 
  theme_bw() +
  facet_wrap(~Disturbance, scales = "free_y") +
  ggtitle("Home range (50% akde)") +

ggplot(kernel_sizes_m %>% filter(level == "kde_0.95")) + 
  geom_boxplot(aes(x = Month_lab, fill = Disturbance, y = area)) + 
  theme_bw() +
  facet_wrap(~Disturbance, scales = "free_y") +
  ggtitle("Territory (95% akde)") +
  
plot_layout(ncol = 1)



# Movement metrics ####

## By ID ####

tracks_with_mov_met <- trk_list %>% 
  mutate(straightness = map(data, ~straightness(.x)), 
         msd = map(data, ~ msd(.x)), 
         cum_dist = map(data, ~cum_dist(.x)),
         tot_dist = map(data, ~tot_dist(.x)), 
         intensity_use = map(data, ~intensity_use(.x)), 
         sinuosity = map(data, ~sinuosity(.x)), 
         angle_corr = map(data, ~tac(.x))) %>% 
  select(-data) %>% 
  unnest(c(straightness, msd, cum_dist, tot_dist, intensity_use, sinuosity, angle_corr))

class(tracks_with_mov_met) <- NULL
tracks_with_mov_met <- as.data.frame(tracks_with_mov_met) %>% 
  left_join(metadata) %>% 
  left_join(loc_count)

mov_met <- tracks_with_mov_met %>% 
  mutate(straightness = as.numeric(straightness),
         msd = as.numeric(msd),
         cum_dist = as.numeric(cum_dist), 
         tot_dist = as.numeric(tot_dist),
         intensity_use = as.numeric(tot_dist),
         sinuosity = as.numeric(sinuosity),
         angle_corr = as.numeric(angle_corr)) %>% 
  pivot_longer(cols = straightness:angle_corr, values_to = "Value", names_to = "Variable")


ggplot(mov_met %>% filter(n_locs < 2000)) +
  geom_point(aes(x = n_locs, y = Value)) +
  geom_smooth(aes(x = n_locs, y = Value)) + 
  facet_wrap(~Variable, scales = "free_y") + 
  theme_bw()



ggplot(
  mov_met %>% 
    filter(County %in% c("Kilkenny", "Meath", "Monaghan") &
           Variable %in% c("msd", "tot_dist"))) + 
  geom_boxplot(aes(x = County, y = Value, fill = Disturbance)) +
  geom_point(aes(x = County, y = Value, group = Disturbance),
             shape = 1,
             alpha = 0.5,
             position = position_jitterdodge(
               jitter.width = 0.2,
               dodge.width = 0.8
             )) +
  facet_wrap(~Variable, scale = "free_y") + 
  theme_bw()

## By ID and month ####

tracks_with_mov_met_m <- trk_list_m %>% 
  mutate(straightness = map(data, ~straightness(.x)), 
         msd = map(data, ~ msd(.x)), 
         cum_dist = map(data, ~cum_dist(.x)),
         tot_dist = map(data, ~tot_dist(.x)), 
         intensity_use = map(data, ~intensity_use(.x)), 
         sinuosity = map(data, ~sinuosity(.x)), 
         angle_corr = map(data, ~tac(.x))) %>% 
  select(-data) %>% 
  unnest(c(straightness, msd, cum_dist, tot_dist, intensity_use, sinuosity, angle_corr))

class(tracks_with_mov_met_m) <- NULL
tracks_with_mov_met_m <- as.data.frame(tracks_with_mov_met_m) %>% 
  separate(Year_Month_lab, into = c("Year", "Month_lab"), sep = "_") %>% 
  left_join(metadata) %>% 
  left_join(loc_count_m, by = c("Badger_ID", "Year", "Month_lab")) %>% 
  mutate(Month_lab = factor(Month_lab, levels = c("Jan", "Feb", "Mar",
                                                  "Apr", "May", "Jun", 
                                                  "Jul", "Aug", "Sep", 
                                                  "Oct", "Nov", "Dec")))

mov_met_m <- tracks_with_mov_met_m %>% 
  mutate(straightness = as.numeric(straightness),
         msd = as.numeric(msd),
         cum_dist = as.numeric(cum_dist), 
         tot_dist = as.numeric(tot_dist),
         intensity_use = as.numeric(tot_dist),
         sinuosity = as.numeric(sinuosity),
         angle_corr = as.numeric(angle_corr)) %>% 
  pivot_longer(cols = straightness:angle_corr, values_to = "Value", names_to = "Variable")


ggplot(mov_met_m) +
  geom_point(aes(x = n_locs, y = Value, col = Disturbance)) +
  geom_smooth(aes(x = n_locs, y = Value, col = Disturbance)) + 
  facet_wrap(~Variable, scales = "free_y") + 
  theme_bw()


ggplot(
  mov_met_m %>% 
    filter(County != "Roscommon" &
             Variable %in% c("msd", "tot_dist", "angle_corr", "sinuosity"))) + 
  geom_boxplot(aes(x = Month_lab, y = Value, fill = Disturbance)) + 
  facet_wrap(~Variable, scale = "free") + 
  theme_bw() 

ggplot(mov_met_m %>% filter(County == "Meath")) + 
  geom_boxplot(aes(x = Month_lab, y = Value, fill = Disturbance)) + 
  facet_wrap(~Variable, scale = "free") + 
  theme_bw() + 
  ggtitle("Meath")

ggplot(mov_met_m %>% filter(County == "Monaghan")) + 
  geom_boxplot(aes(x = Month_lab, y = Value, fill = Disturbance)) + 
  facet_wrap(~Variable, scale = "free") + 
  theme_bw() + 
  ggtitle("Monaghan")

ggplot(mov_met_m %>% filter(County == "Kilkenny")) + 
  geom_boxplot(aes(x = Month_lab, y = Value, fill = Disturbance)) + 
  facet_wrap(~Variable, scale = "free") + 
  theme_bw() + 
  ggtitle("Kilkenny")

## By Bout ####

### create bout ID to link back to rest of data ####
trk_bout <- trk %>% 
  mutate(Bout_ID = paste(Badger_ID, Date, Bout, sep = "_"))

### nest by Bout ID ####
trk_list_b <- trk_bout %>% 
  nest(data = c(-Bout_ID))

### remove bouts with less than 4 fixes ####
count <- trk_list_b %>% 
  group_by(Bout_ID) %>% 
  summarise(n = map_dbl(data, nrow)) %>% 
  filter(n > 3) 

trk_list_b <- trk_list_b %>% 
  filter(Bout_ID %in% count$Bout_ID)

### calculate movement metrics ####
tracks_with_mov_met_b <- trk_list_b %>% 
  mutate(straightness = map(data, ~straightness(.x)), 
         msd = map(data, ~ msd(.x)), 
         cum_dist = map(data, ~cum_dist(.x)),
         tot_dist = map(data, ~tot_dist(.x)), 
         intensity_use = map(data, ~intensity_use(.x)), 
         sinuosity = map(data, ~sinuosity(.x)), 
         angle_corr = map(data, ~tac(.x))) %>% 
  select(-data) %>% 
  unnest(c(straightness, msd, cum_dist, tot_dist, intensity_use, sinuosity, angle_corr))

#### extract metrics and reconstruct dataframe ####
class(tracks_with_mov_met_b) <- NULL

tracks_with_mov_met_b_df <- as.data.frame(tracks_with_mov_met_b) %>% 
  separate(Bout_ID, into = c("Badger_ID", "Date", "Bout"), sep = "_") %>% 
  mutate(Date = ymd(Date), 
         Bout = as.numeric(Bout))
  
meta2 <- clean_data %>% 
  st_drop_geometry() %>% 
  select(County, Badger_ID, Disturbance, Sex, Status, Collar_ID, Deployment_Date, Bout, 
         Date, Month, Month_lab, Year_Month_lab) %>% 
  distinct()

tracks_with_mov_met_b_df <- tracks_with_mov_met_b_df %>% 
  left_join(meta2)

mov_met_b <- tracks_with_mov_met_b_df %>% 
  mutate(straightness = as.numeric(straightness),
         msd = as.numeric(msd),
         cum_dist = as.numeric(cum_dist), 
         tot_dist = as.numeric(tot_dist),
         intensity_use = as.numeric(tot_dist),
         sinuosity = as.numeric(sinuosity),
         angle_corr = as.numeric(angle_corr)) %>% 
  pivot_longer(cols = straightness:angle_corr, values_to = "Value", names_to = "Variable")


ggplot(
  mov_met_b %>% 
    filter(County %in% c("Monaghan", "Kilkenny"), 
           Variable %in% c("intensity_use", "msd", "straightness", "angle_corr"))) + 
  geom_boxplot(aes(x = Month_lab, y = Value, fill = Sex)) + 
  facet_wrap(County~Variable, scale = "free_y", ncol = 4) + 
  theme_bw() 


## NSD by collar_ID 
trk <- final_data_sf %>%
  mutate(x = st_coordinates(.)[,1],
         y = st_coordinates(.)[,2]) %>%
  st_drop_geometry() %>% 
  mk_track(.x = x, .y = y,
           .t = DateTimeUTC,
           id = Badger_ID,
           crs = st_crs(final_data_sf)$epsg, 
           all_cols = T)

### nest by ID ####
trk_list <- trk %>% 
  nest(data = -Badger_ID)

tracks_with_mov_met <- trk_list %>% 
  mutate(nsd = map(data, ~nsd(.x))) %>% 
  select(-data) %>% 
  as_tibble() %>% 
  unnest(nsd)


final_data_sf <- final_data_sf %>% 
  mutate(nsd = tracks_with_mov_met$nsd)


## Smoothed nsd ####

final_data_sf <- final_data_sf %>%
group_by(Badger_ID) %>%
  arrange(DateTimeUTC, .by_group = TRUE) %>%
  mutate(
    nsd_smooth_12 = slider::slide_index_dbl(
      .x = nsd,
      .i = DateTimeUTC,
      .f = ~ median(.x, na.rm = TRUE),
      .before = hours(6),
      .after = hours(6)
    ) 
  ) %>%
  ungroup()


## plot and save ####
plot_list <- final_data_sf %>%
  group_by(Badger_ID) %>%
  group_split() %>%
  set_names(map_chr(., ~ as.character(first(.x$Badger_ID)))) %>%
  map(~ ggplot(.x, aes(x = DateTimeUTC)) +
        geom_line(aes(y = nsd), colour = "grey75", linewidth = 0.3) +
        geom_line(aes(y = nsd_smooth_12), colour = "steelblue", linewidth = 0.8) +
        facet_wrap(~Badger_ID, scales = "free") +
        labs(x = "Date", y = "Net squared displacement") +
        theme_bw())  

# Arrange plots into a 2x2 grid
plot_grid <- marrangeGrob(
  grobs = plot_list,
  nrow = 2,
  ncol = 2,
  top = NULL
)

# Save as a multi-page PDF
ggsave(
  filename = "Outputs/Badger_NSD_Plots.pdf",
  plot = plot_grid,
  width = 12,
  height = 8,
  units = "in"
)
