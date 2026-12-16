# Housekeeping ####
rm(list = ls())
source("Scripts/setup.R")

# Clean tracking data ####
df <- read_csv("G:/Shared drives/Badger (2 projects 2024) DAFM/DATA/UCD_Badger_Data/All_BAdgers/All_GPS_DATA_UNCLEANED_FROM_GRAFANA/All_Collars_Locations_Only-data-2026-12-14 11_11_08.csv")

## select columns, format datetimes ####
all_data_clean <- df %>% 
  select(ID = deviceName, Time, h_acc_est, Latitude = latitude, Longitude = longitude) %>% 
  mutate(DateTime = ymd_hms(Time),
         DateTimeLoc = force_tz(DateTime, tzone = "Europe/Dublin"), 
         DateTimeUTC = with_tz(DateTimeLoc, tzone = "UTC")) %>% 
  dplyr::arrange(ID, DateTimeUTC) %>% 
  mutate(RowN = 1:nrow(.))
  
## calculate p2p time ####
all_data_clean <- all_data_clean %>% 
  group_by(ID) %>% 
  mutate(
    TimeDif = DateTimeUTC - lag(DateTimeUTC), 
    TimeDif = if_else(is.na(TimeDif), as.difftime(0, units = "secs"), TimeDif), 
    TimeDif = as.numeric(TimeDif, units = "mins")
  )

ggplot(all_data_clean %>% filter(TimeDif < 1500)) + 
  geom_histogram(aes(x = TimeDif)) + 
  geom_vline(aes(xintercept = 360), col = "red")

## separate data in bouts ####
all_data_clean2 <- all_data_clean %>% 
  group_by(ID) %>% 
  mutate(
    NewBout = TimeDif > 360, # if time dif is bigger than 360 min make new bout
    Bout = cumsum(NewBout) + 1, # everytime newbout = TRUE, add a value to Bout (so a bout count)
    Hour = hour(DateTimeUTC),
    Minute = minute(DateTimeUTC),
    Date = as_date(DateTimeUTC),
    Time = hms::as_hms(DateTimeUTC),
    Week = week(DateTimeUTC), 
    Month = month(DateTimeUTC),
    Month_lab = month(DateTimeUTC, label = T),
    Year_Month_lab = paste(year(DateTimeUTC), Month_lab, sep = "_"),
    Hours_since_19 = if_else(Hour > 12, Hour - 18, Hour + 6), 
    Hours_around_midnight = if_else(Hour > 12, Hour-24, Hour), 
    TimeShift = hms::as_hms(DateTimeUTC + 12*60*60)) %>% 
  st_as_sf(coords = c("Longitude", "Latitude"), crs = 4326)  %>%   
  group_by(ID, Bout) %>% 
  mutate(
    TimeDif_group = replace(TimeDif, 1, 0), 
    CumTime_group = cumsum(TimeDif_group), # time dif but now the first one of each bout is 0
    Prev_acc = lag(h_acc_est), 
    p2pdist = as.numeric(st_distance(geometry, lag(geometry), by_element = T)), #dist btw fixes in m
    p2pspeed_ms = p2pdist/(TimeDif_group*60), # speed m/s
    p2pspeed_kmh = (p2pdist/1000)/(TimeDif_group/60)) %>%  #speed km/h
  ungroup() %>% 
  mutate(longitude = st_coordinates(.)[,"X"], latitude = st_coordinates(.)[,"Y"]) %>% 
  st_drop_geometry()

## filter by p2ptime and distance ####

ggplot(all_data_clean2) + 
  geom_histogram(aes(x = p2pdist), binwidth = 100) 

ggplot(all_data_clean2 %>% filter(p2pspeed_kmh <25)) + 
  geom_histogram(aes(x = p2pspeed_kmh), binwidth = 0.1) 


# let's filter speeds under 5km/h based on the histogram and also Acevedo et al 2019 

all_data_clean2 <- all_data_clean2 %>% 
  filter(p2pspeed_kmh<5)

## filter devices with >10 positions ####
retain <- all_data_clean2 %>% 
  group_by(ID) %>% 
  tally() %>% 
  filter(n > 10) %>%
  print(n = 100)  

final_data <- all_data_clean2 %>% 
  filter(ID %in% retain$ID) %>% 
  rename(Collar_ID = ID)


# Load and clean metadata ####
metadata <- read_csv("G:/Shared drives/Badger (2 projects 2024) DAFM/DATA/UCD_Badger_Data/All_BAdgers/collar_metadata.csv") %>% 
  mutate(Deployment_Date = dmy(Deployment_Date), 
         Recovery_Date = dmy(Collar_Recovered)) 

# merge data and metadata ####
final_data_meta <- left_join(final_data, metadata)

## filter out all positions before deployment date ####

final_data2 <- final_data_meta %>% 
  # mutate(Pre_deploymet = if_else(DateTimeUTC >= Deployment_Date, "Yes", "No"))
  filter(DateTimeUTC >= Deployment_Date + 1) %>% 
  filter(DateTimeUTC < Recovery_Date | is.na(Recovery_Date)) %>% 
  select(County, Disturbance, Sex, Status, Badger_ID, Collar_ID, Deployment_Date, 
         DateTimeUTC, longitude, latitude, h_acc_est, DateTimeLoc, Bout, Date, 
         Hour, Minute, Week, Month, Month_lab, Year_Month_lab, Hours_since_19, 
         Hours_around_midnight, TimeShift, TimeDif_group, CumTime_group, TimeDif, 
         Prev_acc, p2pdist, p2pspeed_ms, p2pspeed_kmh)

loc_count <- final_data2 %>% 
  group_by(Collar_ID) %>% 
  summarise(n_locs = n())

# Several plots ####

## spatial plots to check for outliers ####

plot_list <- final_data2 %>%
  split(.$Collar_ID) %>%
  imap(~ ggplot(.x, aes(x = longitude, y = latitude)) +
         geom_point(size = 0.5, alpha = 0.5) +
         coord_quickmap() +
         labs(
           title = .y,
           subtitle = paste("GPS fixes:", nrow(.x)),
           x = "Longitude",
           y = "Latitude"
         ) +
         theme_bw() +
         theme(
           plot.title = element_text(face = "bold"),
           panel.grid.minor = element_blank()
         )
  )

# Split plots into groups of four

plot_pages <- plot_list %>%
  split(ceiling(seq_along(.) / 4)) %>%
  map(~ wrap_plots(.x, ncol = 2, nrow = 2))

# Print to pdf
pdf("Badger_Collar_GPS_Plots.pdf",
    width = 11.7,
    height = 8.3,
    onefile = TRUE)
walk(plot_pages, print)
dev.off()

## Fix time ####
# at what minute do fixes happen? should have three peaks, as it should be every 20 min (+/- fix acquisition time)
ggplot(final_data2) + 
  geom_bar(aes(x = Minute)) + 
  scale_x_continuous(breaks = seq(0, 60, by = 10)) +
  theme_bw() + 
  facet_wrap(~County+Collar_ID, scales = "free_y")

## Time between fixes ####
# histogram of time between fixes. A device with many fixes with longer time between them may be malfunctioning
ggplot(final_data2) +
  geom_histogram(aes(x = TimeDif_group)) +
  theme_bw() + 
  labs(title = "Time between fixes (min)") + 
  facet_wrap(~County+Collar_ID, scales = "free")

## Effect of cold fixes? ####
# USe this to assess the length of bouts. Too many too short bouts may indicate an issue with hot/cold fixes
ggplot(final_data2) + 
  geom_line(aes(x = CumTime_group, y = Bout, group = Bout)) + 
  geom_point(aes(x = CumTime_group, y = Bout, col = h_acc_est)) + 
  scale_color_viridis_c() +
  theme_bw() + 
  facet_wrap(~Collar_ID, scales = "free")

## Fixes througout the day ####
# timing of fixes throughout the day 
ggplot(final_data2) + 
  geom_line(aes(x = TimeShift, y = Date, group = Bout)) + 
  geom_point(aes(x = TimeShift, y = Date, col = TimeShift)) + 
  scale_color_viridis_c(
    breaks = seq(7 * 3600, 21 * 3600, by = 7200),
    labels = function(x) {
      format(hms::as_hms((x - 12 * 3600) %% (24 * 3600)))
    }
  ) +
  scale_x_time(date_labels = "%H:%M") +
  scale_y_date(date_labels = "%Y-%m-%d") + 
  theme_bw() + 
  theme(
    axis.text.x = element_blank()) +
  labs(colour = "Time") + 
  facet_wrap(~Collar_ID, scales = "free_y")

## Calendar ####

final_data2 %>% 
  group_by(Disturbance, Sex, County, Badger_ID) %>% 
  summarise(First_fix = min(Date), 
            Last_fix = max(Date)) %>% 
  ggplot() + 
  geom_segment(aes(x = First_fix, xend = Last_fix, y = Badger_ID, col = County, linetype = Sex), 
               linewidth = 1) + 
  facet_wrap(~Disturbance, ncol = 1, scales = "free_y") + 
  theme_bw()

# Save clean data ####
saveRDS(final_data2, file = "Data/Clean_data.RDS")
