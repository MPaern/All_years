# Equinor report figures


# setup -------------------------

library(tidyverse)
library(ggplot2)
library(dplyr)
library(suncalc)
library(suntools)
library(lubridate)
library(readr)
library(esquisse)
library(mgcv)
library(pROC)
# library(MetBrewer)
# library(purrr)
# library(sp)
# library(sf)
# library(hms)
# library(maptools)
# library(ggcorrplot)

# read data in -------------------------------

cm25 <- read.csv("data/2025/cm_2025_night.csv")
cm24 <- read.csv("data/2024/cm_2024_night.csv")
cm26 <- read.csv("data/2026/cm_2026_night.csv")
cmw <- read.csv("data/winter/cm_winter.csv")

# datetime into Posixct, truncated = 3 makes midnight an actual time.
cm25$datetime <- ymd_hms(cm25$datetime, tz = "Europe/Oslo", truncated = 3)
cm24$datetime <- ymd_hms(cm24$datetime, tz = "Europe/Oslo", truncated = 3)
cm26$datetime <- ymd_hms(cm26$datetime, tz = "Europe/Oslo", truncated = 3)

#cm24 cm-04 few days missing?

id <- read.csv("P:/SW_CoastalMonitoring/Data_collection_2024/CM-04/WAV/KPRO_V1_25.07.2024_CM-04/id.csv")
id <- id %>% 
  mutate(
    filename = OUT.FILE.FS,
    autoid = AUTO.ID.,
    Site = "CM-04",
    datetime = as.POSIXct(paste(DATE, TIME),format = "%d/%m/%Y %H:%M:%S",tz = "Europe/Oslo"),
    DATE = as.character(as.Date(DATE, format = "%d/%m/%Y")),
    DATE.12 = as.character(as.Date(DATE.12, format = "%d/%m/%Y"))
  )


cm24 <- bind_rows(
  cm24,
  id %>% select(any_of(names(cm24)))
)

#winter 

cmw <- cmw %>%
  mutate(manual = id,
         DATE.12 = DATE_12,
         MATCH.RATIO = MATCH_RATIO) %>%
  separate_rows(manual, sep = "_")
cmw <- cmw %>%
  mutate(
    datetime = as.POSIXct(datetime, format = "%Y-%m-%d %H:%M:%S", tz = "Europe/Oslo"),
    datetime_12 = as.POSIXct(datetime_12, format = "%Y-%m-%d %H:%M:%S", tz = "Europe/Oslo")
  )

cm25 <- cm25 %>% rename(MATCH.RATIO = MATCH_RATIO,
                        DATE.12 = DATE_12)

ov25 <- read.csv("data/2025/overview_2025.csv")
ov25$type[ov25$Site == "CM-01"] <- "coast"
ov25$type[ov25$Site %in% c("CM-07", "CM-41")] <- "lake"
ov24 <- read.csv("data/2024/overview_2024.csv")
ov24$type[ov24$Site == "CM-01"] <- "coast"
ov24$type[ov24$Site %in% c("CM-07", "CM-41")] <- "lake"
ov26 <- read.csv("data/2026/overview_2026.csv")
ov26$type[ov26$Site == "CM-01"] <- "coast"
ov26$type[ov26$Site %in% c("CM-07", "CM-41")] <- "lake"

# dates when detectors were working

on24 <- read.csv("data/2024/NoBats_2024.csv")
on24 <- on24 %>% rename(DATE.12 = Date)
on25 <- read.csv("data/2025/NoBats_2025.csv")
on25 <- on25 %>% rename(DATE.12 = Date)
on26 <- read.csv("data/2026/NoBats2026.csv")
on26 <- on26 %>% rename(DATE.12 = Date)

# Detector not working---------------
## put together all years


# active nights
active <- function(d, fmt = NULL) {
  d %>%
    transmute(Site    = as.character(Site),
              DATE.12 = if (is.null(fmt)) as.Date(DATE.12)
              else as.Date(as.character(DATE.12), format = fmt)) %>% #added format
    distinct()
}

active_nights <- bind_rows(active(cm24), active(cm25), active(cm26), active(cmw),
                    active(on24), active(on25), active(on26, fmt = "%d/%m/%Y")) %>%
  distinct() %>% 
  filter(DATE.12 >= as.Date("2024-06-15"))

# activity minutes for one species
nightly_activity <- function(datasets, autoid_code, match_ratio = 0.5, active_nights) {
  nights <- bind_rows(lapply(datasets, function(d) {
    d %>%
      filter(autoid %in% autoid_code, MATCH.RATIO >= match_ratio) %>%
      transmute(Site    = as.character(Site),
                DATE.12 = as.Date(DATE.12),
                minute  = floor_date(datetime, "minute"))
  })) %>%
    distinct(Site, DATE.12, minute) %>%
    count(Site, DATE.12, name = "activity_min")
  
  active_nights %>%
    left_join(nights, by = c("Site", "DATE.12")) %>%
    mutate(activity_min = replace_na(activity_min, 0),
           year = format(DATE.12, "%Y"))
}

pnat <- nightly_activity(list(cm24, cm25, cm26), "PIPNAT", match_ratio = 0.5, active_nights = active_nights)
ppyg <- nightly_activity(list(cm24, cm25, cm26), "PIPPYG", match_ratio = 0.5, active_nights = active_nights)
enil <- nightly_activity(list(cm24, cm25, cm26), "EPTNIL", match_ratio = 0.5, active_nights = active_nights)
mysp <- nightly_activity(list(cm24, cm25, cm26), c("MYODAU", "MYONAT", "MYOMYS", "MYOBRA"), match_ratio = 0.5, active_nights = active_nights)


#plot
pnat_all <- ggplot(pnat, aes(x = DATE.12, y = activity_min)) +
  geom_point(color = "cyan3", size = 3, alpha = 0.8) +
  geom_smooth(aes(group = year), method = "loess", span = 0.2, color = "darkblue", fill = "blue", se = TRUE) +
  ylab("Activity minutes") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity") +
  theme_minimal()

pnat_all

pnat_yr <- pnat%>%
  mutate(DATE_plot = as.Date(format(DATE.12, "2000-%m-%d")))  # same dummy year for all


ggplot(pnat_yr, aes(DATE_plot, activity_min, color = year, fill = year)) +
  geom_point(size = 2, alpha = 0.4) +
  geom_smooth(aes(group = year), 
              method = "gam", 
              formula = y ~ s(x, k = 15),
              method.args = list(gamma = 0.5), # <--- Reduces penalty, increases amplitude
              linewidth = 1.2, 
              se = TRUE) +
  scale_x_date(limits = as.Date(c("2000-03-11", "2000-10-16")),
               date_breaks = "1 month", date_labels = "%b") +
  ylab("Activity minutes across all sites") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity") +
  theme_minimal()


# 0-inflated data

ggplot(pnat_yr, aes(x = DATE_plot, y = activity_min, color = year, fill = year)) +
  geom_point(size = 2, alpha = 0.4) +
  geom_smooth(
    data = subset(pnat_yr, activity_min > 0), 
    aes(group = year), 
    method = "gam", 
    formula = y ~ s(x, k = 15),
    linewidth = 1.2, 
    se = TRUE
  ) +
  scale_color_viridis_d(option = "plasma") +
  scale_fill_viridis_d(option = "plasma", alpha = 0.2) + 
  
  scale_x_date(limits = as.Date(c("2000-03-11", "2000-10-16")),
               date_breaks = "1 month", date_labels = "%b") +
  ylab("Activity minutes across all sites") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity") +
  theme_minimal()

ggplot(pnat_yr, aes(x = DATE_plot, y = activity_min, color = year, fill = year)) +
  geom_point(size = 2, alpha = 0.4) +
  geom_smooth(
    data = subset(pnat_yr, activity_min > 1), 
    aes(group = year), 
    method = "gam", 
    formula = y ~ s(x, k = 15),
    linewidth = 1.2, 
    se = TRUE,
    alpha = 0.2
  ) +
  scale_color_manual(values = c("2024" = "#003333", 
                                "2025" = "#01665e", 
                                "2026" = "#66ffff")) +
  scale_fill_manual(values = c("2024" = "#003333", 
                               "2025" = "#01665e", 
                               "2026" = "#66cccc")) +
  
  scale_x_date(limits = as.Date(c("2000-03-11", "2000-10-20")),
               date_breaks = "1 month", date_labels = "%b") +
  coord_cartesian(ylim = c(0, 300))+
  ylab("Activity minutes across all sites") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity") +
  theme_minimal()

# lakes vs coast

pnat_yr$type <- coalesce(
  ov24$type[match(pnat_yr$Site, ov24$Site)],
  ov25$type[match(pnat_yr$Site, ov25$Site)]
)

summary(is.na(pnat_yr$type))

ggplot(filter(pnat_yr, type == "coast"), aes(x = DATE_plot, y = activity_min, color = year, fill = year)) +
  geom_point(size = 2, alpha = 0.4) +
  geom_smooth(
    data = subset(filter(pnat_yr, type == "coast"), activity_min > 1), 
    aes(group = year), 
    method = "loess", 
    # formula = y ~ s(x, k = 15),
    linewidth = 1.2, 
    se = TRUE,
    alpha = 0.2
  ) +
  scale_color_manual(values = c("2024" = "#003333", 
                                "2025" = "#01665e", 
                                "2026" = "#66ffff")) +
  scale_fill_manual(values = c("2024" = "#003333", 
                               "2025" = "#01665e", 
                               "2026" = "#66cccc")) +
  
  scale_x_date(limits = as.Date(c("2000-03-11", "2000-10-20")),
               date_breaks = "1 month", date_labels = "%b") +
  #coord_cartesian(ylim = c(0, 300))+
  ylab("Activity minutes across all sites") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity") +
  theme_minimal()

## plots for missing data-----------------


observed <- bind_rows(active(cm24), active(cm25), active(cm26), active(cmw)) %>%
  distinct() %>% mutate(Type = "Observed")

nodata <- bind_rows(active(on24, fmt = "%d/%m/%Y"), active(on25, fmt = "%d/%m/%Y"),
                    active(on26, fmt = "%d/%m/%Y")) %>%
  distinct() %>% mutate(Type = "NoData")

# build dataset

active_all <- bind_rows(observed, nodata) %>%
  distinct(Site, DATE.12, .keep_all = TRUE)

active_all <- active_all %>% mutate(year = year(DATE.12))

# add winter sites to table

winter_start <- as.Date("2025-10-22")
winter_end   <- as.Date("2026-03-24")

winter_sites <- tibble(Site = c("CM-03", "CM-04", "CM-06", "CM-17", "CM-05", "CM-21", "CM-56"))

gaps <- tribble(
  ~Site,   ~from,                 ~to,
  "CM-21", as.Date("2025-12-30"), as.Date("2026-01-07"),
  "CM-05", as.Date("2026-01-05"), as.Date("2026-01-07"),
  "CM-03", as.Date("2025-12-18"), as.Date("2026-01-07")
)

gap_nights <- gaps %>%
  rowwise() %>% mutate(DATE.12 = list(seq(from, to, by = "day"))) %>% ungroup() %>%
  select(Site, DATE.12) %>% unnest(DATE.12)

# winter nights = NoData, except the gaps
winter_nights <- expand_grid(winter_sites, DATE.12 = seq(winter_start, winter_end, by = "day")) %>%
  anti_join(gap_nights, by = c("Site", "DATE.12")) %>%
  mutate(Type = "NoData")

# Observed + NoData only 
active_all <- bind_rows(active_all %>% select(Site, DATE.12, Type), winter_nights) %>%
  distinct(Site, DATE.12, .keep_all = TRUE) %>%
  mutate(year = year(DATE.12))

# plus the gaps as explicit Missing rows
plot_src <- bind_rows(active_all %>% select(Site, DATE.12, Type),
                      gap_nights %>% mutate(Type = "Missing")) %>%
  distinct(Site, DATE.12, .keep_all = TRUE) %>%
  mutate(year = year(DATE.12))

all_dates <- plot_src %>%
  group_by(Site, year) %>%
  summarise(first = min(DATE.12), last = max(DATE.12), .groups = "drop") %>%
  rowwise() %>%
  mutate(DATE.12 = list(seq(first, last, by = "day"))) %>%
  ungroup() %>%
  select(Site, year, DATE.12) %>%
  unnest(DATE.12) %>%
  left_join(plot_src %>% select(Site, DATE.12, Type), by = c("Site", "DATE.12")) %>%
  mutate(Type = factor(replace_na(Type, "Missing"),
                       levels = c("Observed", "NoData", "Missing")),
         plot_date = as.Date(format(DATE.12, "2001-%m-%d")))

# plot with all together
ggplot(all_dates, aes(plot_date, Site, fill = Type)) +
  geom_tile(height = 0.85) +
  facet_grid(year ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_fill_manual(values = c(Observed = "cornflowerblue", NoData = "grey", Missing = "red"),
                    drop = FALSE) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b", expand = c(0, 0)) +
  labs(title = "Observed and missing nights for all years", x = NULL, y = NULL, fill = NULL) +
  theme_minimal() +
  theme(panel.grid = element_blank())

# separate plots for years

plot_year <- function(y, data = all_dates) {
  d <- data %>% filter(year == y)
  
  ggplot(d, aes(x = DATE.12, y = Site, color = Type)) +
    geom_point(size = 2) +
    scale_color_manual(values = c(Observed = "aquamarine4", NoData = "darkgrey", Missing = "red"),
                       drop = FALSE) +
    scale_x_date(limits = as.Date(c(paste0(y, "-01-01"), paste0(y, "-07-31"))),
                 date_breaks = "1 month", date_labels = "%b",
                 expand = expansion(mult = 0.01)) +
    scale_y_discrete(expand = expansion(mult = c(0.01, 0.01))) +
    labs(title = paste("Observed and Missing Dates for", y),
         x = NULL, y = NULL, color = NULL) +
    theme_minimal()
}

plot_year(2026)


# more nights are nobats, have to make a new nobats file to get the correct 


missing_nights <- all_dates %>%
  filter(Type == "Missing") %>%
  select(year, Site, DATE.12) %>%
  arrange(year, Site, DATE.12)

write.csv(missing_nights, "missing_nights_for_correction.csv")

# fixed the nobats files with new dates format=date.12 and time +-1h









# 2025--------------------------------------

# 2025 Pnat plot all sites

pnat25 <- cm25 %>% filter(autoid == "PIPNAT", MATCH_RATIO >= 0.5) %>% droplevels()
pnat25$type <- ov25$type[match(pnat25$Site, ov25$Site)]
pnat25$DATE <- as.Date(pnat25$DATE)
summary(is.na(pnat25$DATE))

pnat25$datetime <- as.POSIXct(pnat25$datetime)

pnat.plot.25 <- ggplot(pnat25, aes(x = DATE)) + 
  stat_count(geom = "point", aes(y = ..count..),
             color = "cyan3", size = 4) +
  scale_x_date(
    limits = as.Date(c("2025-03-11", "2025-10-16"))) + 
  ylab("N recordings across all sites 2025") + 
  xlab("") + 
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2025") + 
  theme_minimal() 

pnat.plot.25

# match ratio 0.5 does not change it so much, most matches fall above that line



# activity minutes

pnat25_min <- pnat25 %>%
  filter(MATCH_RATIO > 0.5) %>%
  mutate(minute = floor_date(datetime, "minute"),
         DATE   = as.Date(minute)) %>%
  distinct(Site, minute, .keep_all = TRUE)   # one row per site-minute


pnat.plot.25.min <- ggplot(pnat25_min, aes(x = DATE)) + 
  stat_count(geom = "point", color = "cyan3", size = 4) +
  scale_x_date(limits = as.Date(c("2025-03-11", "2025-10-16"))) + 
  ylab("Activity minutes across all sites 2025") + 
  xlab("") + 
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2025") + 
  theme_minimal()

pnat.plot.25.min

pnat25_min_6 <- pnat25 %>%
  filter(MATCH_RATIO > 0.6) %>%
  mutate(minute = floor_date(datetime, "minute"),
         DATE   = as.Date(minute)) %>%
  distinct(Site, minute, .keep_all = TRUE)   # one row per site-minute


pnat.plot.25.min.6 <- ggplot(pnat25_min_6, aes(x = DATE)) + 
  stat_count(geom = "point", color = "cyan3", size = 4) +
  scale_x_date(limits = as.Date(c("2025-03-11", "2025-10-16"))) + 
  ylab("Activity minutes across all sites 2025") + 
  xlab("") + 
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2025") + 
  theme_minimal()

pnat.plot.25.min.6

# new plot


# threshold > 0.5
pnat_0.5 <- pnat25 %>%
  filter(MATCH_RATIO > 0.5) %>%
  mutate(minute = floor_date(datetime, "minute"), DATE = as.Date(minute)) %>%
  distinct(Site, minute, .keep_all = TRUE) %>%
  count(DATE, name = "activity_minutes") %>%
  mutate(threshold = "Threshold > 0.5")   

# threshold > 0.6
pnat_0.6 <- pnat25 %>%
  filter(MATCH_RATIO > 0.6) %>%
  mutate(minute = floor_date(datetime, "minute"), DATE = as.Date(minute)) %>%
  distinct(Site, minute, .keep_all = TRUE) %>%
  count(DATE, name = "activity_minutes") %>%
  mutate(threshold = "Threshold > 0.6") 

# combine
pnat_combined <- bind_rows(pnat_0.5, pnat_0.6)

ggplot(pnat_combined, aes(x = DATE, y = activity_minutes, color = threshold, fill = threshold)) +
  geom_point(alpha = 0.3, size = 1) +
  geom_smooth(method = "loess", se = TRUE, linewidth = 1.2, span = 0.3) +
  scale_x_date(limits = as.Date(c("2025-03-11", "2025-10-16"))) +
  scale_color_manual(values = c("Threshold > 0.5" = "cyan3", "Threshold > 0.6" = "orange2")) +
  scale_fill_manual(values = c("Threshold > 0.5" = "cyan3", "Threshold > 0.6" = "orange2")) +
  ylab("Activity minutes across all sites") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle activity 2025",
          subtitle = "Comparing match ratio 0.5 and 0.6") +
  theme_minimal() +
  theme(legend.position = "bottom")


# smooth plot

daily25 <- pnat25_min %>%
  count(DATE, name = "activity_min") %>%
  complete(DATE = seq(as.Date("2025-03-11"), as.Date("2025-10-16"), by = "day"),
           fill = list(activity_min = 0))

ggplot(daily25, aes(DATE, activity_min)) +
  geom_point(color = "cyan3", size = 3) +
  geom_smooth(method = "loess", span = 0.3, color = "black", fill = "grey70") +
  scale_x_date(limits = as.Date(c("2025-03-11", "2025-10-16"))) +
  ylab("Activity minutes across all sites 2025") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2025") +
  theme_minimal()

ggplot(daily25, aes(DATE, activity_min)) +
  geom_point(color = "cyan3", size = 3) +
  geom_smooth(method = "gam", formula = y ~ s(x, k = 10),
              method.args = list(family = quasipoisson)) +
  scale_x_date(limits = as.Date(c("2025-03-11", "2025-10-16"))) +
  ylab("Activity minutes across all sites 2025") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2025") +
  theme_minimal()



# 2024 ----------------------------------------------

pnat24 <- cm24 %>% filter(autoid == "PIPNAT") %>% droplevels()
pnat24$type <- ov24$type[match(pnat24$Site, ov24$Site)]
pnat24$DATE <- as.Date(pnat24$DATE)

pnat24$datetime <- as.POSIXct(pnat24$datetime)

pnat.plot.24 <- ggplot(pnat24, aes(x = DATE)) + 
  stat_count(geom = "point", aes(y = ..count..),
             color = "green3", size = 4) +
  scale_x_date(
    limits = as.Date(c("2024-06-15", "2024-10-16"))) + 
  ylab("N recordings across all sites 2024") + 
  xlab("") + 
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2024") + 
  theme_minimal() 

pnat.plot.24

# activity minutes

pnat24_min <- pnat24 %>%
  filter(MATCH.RATIO > 0.5) %>%
  mutate(minute = floor_date(datetime, "minute"),
         DATE   = as.Date(minute)) %>%
  distinct(Site, minute, .keep_all = TRUE)   # one row per site-minute


pnat.plot.24.min <- ggplot(pnat24_min, aes(x = DATE)) + 
  stat_count(geom = "point", color = "green3", size = 4) +
  scale_x_date(limits = as.Date(c("2024-06-15", "2024-10-16"))) + 
  ylab("Activity minutes across all sites 2024") + 
  xlab("") + 
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2024") + 
  theme_minimal()

pnat.plot.24.min

# smooth plot


daily24 <- pnat24_min %>%
  count(DATE, name = "activity_min") %>%
  complete(DATE = seq(as.Date("2024-06-15"), as.Date("2024-10-16"), by = "day"),
           fill = list(activity_min = 0))

ggplot(daily24, aes(DATE, activity_min)) +
  geom_point(color = "green3", size = 3) +
  geom_smooth(method = "loess", span = 0.3, color = "black", fill = "grey70") +
  scale_x_date(limits = as.Date(c("2024-06-15", "2024-10-16"))) +
  ylab("Activity minutes across all sites 2024") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2024") +
  theme_minimal()

ggplot(daily24, aes(DATE, activity_min)) +
  geom_point(color = "green3", size = 3) +
  geom_smooth(method = "gam", formula = y ~ s(x, k = 10),
              method.args = list(family = quasipoisson)) +
  scale_x_date(limits = as.Date(c("2024-06-15", "2024-10-16"))) +
  ylab("Activity minutes across all sites 2024") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2024") +
  theme_minimal()

# 2026-----------------------------------------------

pnat26 <- cm26 %>% filter(autoid == "PIPNAT") %>% droplevels()
pnat26$type <- ov26$type[match(pnat26$Site, ov26$Site)]
pnat26$DATE <- as.Date(pnat26$DATE)

pnat26$datetime <- as.POSIXct(pnat26$datetime)

pnat.plot.26 <- ggplot(pnat26, aes(x = DATE)) + 
  stat_count(geom = "point", aes(y = ..count..),
             color = "purple3", size = 4) +
  scale_x_date(
    limits = as.Date(c("2026-03-11", "2026-07-20"))) + 
  ylab("N recordings across all sites 2026") + 
  xlab("") + 
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2026") + 
  theme_minimal() 

pnat.plot.26

# activity minutes

pnat26_min <- pnat26 %>%
  filter(MATCH.RATIO > 0.5) %>%
  mutate(minute = floor_date(datetime, "minute"),
         DATE   = as.Date(minute)) %>%
  distinct(Site, minute, .keep_all = TRUE)   # one row per site-minute


pnat.plot.26.min <- ggplot(pnat26_min, aes(x = DATE)) + 
  stat_count(geom = "point", color = "purple3", size = 4) +
  scale_x_date(limits = as.Date(c("2026-03-11", "2026-07-20"))) + 
  ylab("Activity minutes across all sites 2026") + 
  xlab("") + 
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2026") + 
  theme_minimal()

pnat.plot.26.min

# smooth plot


daily26 <- pnat26_min %>%
  count(DATE, name = "activity_min") %>%
  complete(DATE = seq(as.Date("2026-03-11"), as.Date("2026-07-20"), by = "day"),
           fill = list(activity_min = 0))

ggplot(daily26, aes(DATE, activity_min)) +
  geom_point(color = "purple3", size = 3) +
  geom_smooth(method = "loess", span = 0.3, color = "black", fill = "grey70") +
  scale_x_date(limits = as.Date(c("2026-03-11", "2026-07-20"))) +
  ylab("Activity minutes across all sites 2026") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2026") +
  theme_minimal()

ggplot(daily26, aes(DATE, activity_min)) +
  geom_point(color = "purple3", size = 3) +
  geom_smooth(method = "gam", formula = y ~ s(x, k = 10),
              method.args = list(family = quasipoisson)) +
  scale_x_date(limits = as.Date(c("2026-03-11", "2026-07-20"))) +
  ylab("Activity minutes across all sites 2026") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity 2026") +
  theme_minimal()

## with spring data, compare 6 sites---------------


pnat26_clean <- pnat26 %>%
  mutate(
    Site = as.character(Site),
    autoid = as.character(autoid)
  )

spring_clean <- spring %>%
  separate_rows(id, sep = "_") %>% 
  filter(
    id == "PNAT"
  ) %>% 
  mutate(
    Site = as.character(Site),
    autoid = as.character(autoid)
  )

# combine
combined_pnat2026 <- bind_rows(pnat26_clean, spring_clean)

# Check the structure of the combined data frame
str(combined_pnat2026)

combined_pnat2026 <- combined_pnat2026 %>%
  distinct(filename, .keep_all = TRUE)

# plot 2026 minutes vs combined minutes

combined_pnat2026_min <- combined_pnat2026 %>%
  filter(Site %in% c("CM-03", "CM-04", "CM-05", "CM-17", "CM-21", "CM-56")) %>% 
  filter(MATCH.RATIO > 0.5) %>%
  mutate(minute = floor_date(datetime, "minute"), 
         DATE   = as.Date(minute)) %>%
  distinct(Site, minute, .keep_all = TRUE) %>%
  count(DATE, name = "activity_minutes")

pnat26_min_2 <- pnat26_min %>% 
  filter(Site %in% c("CM-03", "CM-04", "CM-05", "CM-17", "CM-21", "CM-56")) %>% 
  mutate(minute = floor_date(datetime, "minute"), 
         DATE   = as.Date(minute)) %>%
  count(DATE, name = "activity_minutes")

df1 <- combined_pnat2026_min %>%
  mutate(Dataset = "Manual spring")

df2 <- pnat26_min_2 %>%
  mutate(Dataset = "AutoID")

# combine
plot_data <- bind_rows(df1, df2)

# plot
ggplot(plot_data, aes(x = DATE, y = activity_minutes, color = Dataset, fill = Dataset)) +
  geom_point(alpha = 0.3, size = 1) +
  geom_smooth(method = "loess", se = TRUE, linewidth = 1.2, span = 0.3) +
  scale_x_date(limits = as.Date(c("2026-03-24", "2026-07-20"))) + 
  scale_color_manual(values = c("Manual spring" = "cyan3", "AutoID" = "orange2")) +
  scale_fill_manual(values = c("Manual spring" = "cyan3", "AutoID" = "orange2")) +
  ylab("Activity minutes across all sites") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle activity comparison 2026",
          subtitle = "Comparing 6 locations, one has manually indentified April") +
  theme_minimal() +
  theme(legend.position = "bottom")

all_years <- bind_rows(
  daily24 %>% mutate(year = "2024"),
  daily25 %>% mutate(year = "2025"),
  daily26 %>% mutate(year = "2026")
) %>%
  mutate(DATE_plot = as.Date(format(DATE, "2000-%m-%d")))  # same dummy year for all


ggplot(all_years, aes(DATE_plot, activity_min, color = year, fill = year)) +
  geom_point(size = 2, alpha = 0.5) +
  geom_smooth(method = "loess", span = 0.3, alpha = 0.15) +
  scale_x_date(limits = as.Date(c("2000-03-11", "2000-10-16")),
               date_breaks = "1 month", date_labels = "%b") +
  ylab("Activity minutes across all sites") +
  xlab("") +
  ggtitle("Nathusius' pipistrelle (Pipistrellus nathusii) activity") +
  theme_minimal()

# NoID graph--------------------
spp <- c("PIPNAT", "PIPPYG", "EPTNIL", "NoID", "MYODAU")

make_daily <- function(dat, start, end) {
  dat %>%
    filter(autoid %in% spp,
           autoid == "NoID" | MATCH_RATIO > 0.4) %>%
    mutate(minute = floor_date(datetime, "minute"), DATE = as.Date(minute)) %>%
    distinct(Site, autoid, minute, .keep_all = TRUE) %>%
    count(DATE, autoid, name = "activity_min") %>%
    complete(DATE = seq(as.Date(start), as.Date(end), by = "day"),
             autoid = spp, fill = list(activity_min = 0))
}

# 2024

daily24_spp <- make_daily(cm24, "2024-06-15", "2024-10-16")

ggplot(daily24_spp, aes(DATE, activity_min, color = autoid, fill = autoid)) +
  geom_point(size = 1.5, alpha = 0.3) +
  geom_smooth(method = "gam", formula = y ~ s(x, k = 10),
             method.args = list(family = quasipoisson), alpha = 0.15) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  ylab("Activity minutes across all sites 2024") +
  xlab("") +
  theme_minimal()

# 2025

daily25_spp <- make_daily(cm25, "2025-03-11", "2025-10-16")

ggplot(daily25_spp, aes(DATE, activity_min, color = autoid, fill = autoid)) +
  geom_point(size = 1.5, alpha = 0.3) +
  geom_smooth(method = "gam", formula = y ~ s(x, k = 10),
              method.args = list(family = quasipoisson), alpha = 0.15) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  ylab("Activity minutes across all sites 2025") +
  xlab("") +
  theme_minimal()

# 2026

daily26_spp <- make_daily(cm26, "2026-03-11", "2026-07-20")

ggplot(daily26_spp, aes(DATE, activity_min, color = autoid, fill = autoid)) +
  geom_point(size = 1.5, alpha = 0.3) +
  geom_smooth(method = "gam", formula = y ~ s(x, k = 10),
              method.args = list(family = quasipoisson), alpha = 0.15) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  ylab("Activity minutes across all sites 2026") +
  xlab("") +
  theme_minimal()

# activity minutes in 7 sites that were up all winter 2025/2026 from 2024-2026------------

sites <- c("CM-03", "CM-04", "CM-05", "CM-06", "CM-09", "CM-17", "CM-21", "CM-56")
start <- as.Date("2024-06-20")
end   <- as.Date("2026-07-30")

# automatic IDs - PNAT
autoid_7sites <- bind_rows(
  cm24 %>% 
    filter(Site %in% sites),
  cm25 %>% 
    filter(Site %in% sites),
  cm26 %>% 
    # datetime border here
    filter(Site %in% sites, datetime >= as.POSIXct("2026-04-24 00:00:00", tz = "Europe/Oslo"))
) %>%
  filter(autoid == "PIPNAT", MATCH.RATIO > 0.5) %>%
  select(Site, datetime)

# manual IDs
manualw <- cmw %>%
  filter(manual == "PNAT") %>%
  select(Site, datetime)

all_7sites <- bind_rows(autoid_7sites, manualw) %>%
  mutate(minute = floor_date(datetime, "minute")) %>%
  distinct(Site, minute) %>%                 # also removes duplicates
  mutate(DATE = as.Date(minute, tz = "Europe/Oslo")) %>%
  filter(DATE >= start, DATE <= end) %>%
  count(Site, DATE, name = "activity_min") %>%
  complete(Site = sites,
           DATE = seq(start, end, by = "day"),
           fill = list(activity_min = 0)) %>%
  mutate(Site = factor(Site),
         day  = as.numeric(DATE - start))

m2 <- gam(activity_min ~ s(day, k = 80) + s(Site, bs = "re"),
          family = nb(), method = "REML", data = all_7sites)

gam.check(m2) #low k


newd <- tibble(day = 0:as.numeric(end - start), Site = all_7sites$Site[1])
pr <- predict(m2, newd, type = "link", se.fit = TRUE, exclude = "s(Site)")

newd <- newd %>%
  mutate(DATE = start + day,
         fit = exp(pr$fit),
         lwr = exp(pr$fit - 1.96 * pr$se.fit),
         upr = exp(pr$fit + 1.96 * pr$se.fit))

daily_mean <- all_7sites %>% group_by(DATE) %>% summarise(activity_min = mean(activity_min))

ggplot() +
  geom_point(data = daily_mean, aes(DATE, activity_min),
             color = "cyan4", alpha = 0.4, size = 1.5) +
  geom_ribbon(data = newd, aes(DATE, ymin = lwr, ymax = upr), alpha = 0.2) +
  geom_line(data = newd, aes(DATE, fit), linewidth = 1) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b %y") +
  ylab("Activity minutes per site per day") +
  xlab("") +
  theme_minimal()


# with autoid for cmw too

auto_7sites_auto <- bind_rows(
  cm24 %>% 
    filter(Site %in% sites),
  cm25 %>% 
    filter(Site %in% sites) %>% 
    select(-datetime_12),
  cm26 %>% 
    filter(Site %in% sites),
  cmw
) %>%
  filter(autoid == "PIPNAT", MATCH.RATIO > 0.5) %>%
  select(Site, datetime)

all_7sites_auto <- auto_7sites_auto %>%
  mutate(minute = floor_date(datetime, "minute")) %>%
  distinct(Site, minute) %>%                 # also removes duplicates
  mutate(DATE = as.Date(minute, tz = "Europe/Oslo")) %>%
  filter(DATE >= start, DATE <= end) %>%
  count(Site, DATE, name = "activity_min") %>%
  complete(Site = sites,
           DATE = seq(start, end, by = "day"),
           fill = list(activity_min = 0)) %>%
  mutate(Site = factor(Site),
         day  = as.numeric(DATE - start))

m2_auto <- gam(activity_min ~ s(day, k = 80) + s(Site, bs = "re"),
          family = nb(), method = "REML", data = all_7sites_auto)

gam.check(m2_auto) #low k


newd_auto <- tibble(day = 0:as.numeric(end - start), Site = all_7sites_auto$Site[1])
pr_auto <- predict(m2_auto, newd_auto, type = "link", se.fit = TRUE, exclude = "s(Site)")

newd_auto <- newd_auto %>%
  mutate(DATE = start + day,
         fit = exp(pr_auto$fit),
         lwr = exp(pr_auto$fit - 1.96 * pr_auto$se.fit),
         upr = exp(pr_auto$fit + 1.96 * pr_auto$se.fit))

daily_mean_auto <- all_7sites_auto %>% group_by(DATE) %>% summarise(activity_min = mean(activity_min))

ggplot() +
  geom_point(data = daily_mean_auto, aes(DATE, activity_min),
             color = "cyan4", alpha = 0.4, size = 1.5) +
  geom_ribbon(data = newd_auto, aes(DATE, ymin = lwr, ymax = upr), alpha = 0.2) +
  geom_line(data = newd_auto, aes(DATE, fit), linewidth = 1) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b %y") +
  ylab("Activity minutes per site per day") +
  xlab("") +
  theme_minimal()

# both:
  
both <- bind_rows(newd  %>% mutate(src = "autoid + manual"),
                  newd_auto %>% mutate(src = "autoid only"))

ggplot(both, aes(DATE, fit, color = src, fill = src)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.15, color = NA) +
  geom_line(linewidth = 1) +
  coord_cartesian() +
  theme_minimal()

border <- as.POSIXct("2026-04-24 00:00:00", tz = "Europe/Oslo")

make_daily <- function(x) {
  x %>%
    filter(Site %in% sites) %>%
    mutate(minute = floor_date(datetime, "minute")) %>%
    distinct(Site, minute) %>%
    mutate(DATE = as.Date(minute, tz = "Europe/Oslo")) %>%
    filter(DATE >= start, DATE <= end) %>%
    count(Site, DATE, name = "activity_min") %>%
    complete(Site = sites, DATE = seq(start, end, by = "day"),
             fill = list(activity_min = 0)) %>%
    mutate(Site = factor(Site, levels = sites),
           day  = as.numeric(DATE - start))
}

fit_curve <- function(daily) {
  m    <- gam(activity_min ~ s(day, k = 80) + s(Site, bs = "re"),
              family = nb(), method = "REML", data = daily)
  newd <- tibble(day = 0:as.numeric(end - start), Site = daily$Site[1])
  pr   <- predict(m, newd, type = "link", se.fit = TRUE, exclude = "s(Site)")
  list(model = m,
       curve = newd %>% mutate(DATE = start + day,
                               fit = exp(pr$fit),
                               lwr = exp(pr$fit - 1.96 * pr$se.fit),
                               upr = exp(pr$fit + 1.96 * pr$se.fit)))
}

# shared automatic part: cm24, cm25, cm26 after the border
base <- bind_rows(cm24 %>% filter(Site %in% sites),
                  cm25 %>% filter(Site %in% sites),
                  cm26 %>% filter(Site %in% sites, datetime >= border)) %>%
  filter(autoid == "PIPNAT", MATCH.RATIO > 0.5) %>%
  select(Site, datetime)

# the only part that differs: cmw
cmw_manual <- cmw %>% filter(Site %in% sites, manual== "PNAT") %>% select(Site, datetime)
cmw_auto   <- cmw %>% filter(Site %in% sites, autoid == "PIPNAT", MATCH.RATIO > 0.5) %>% select(Site, datetime)

all_7sites      <- make_daily(bind_rows(base, cmw_manual))
all_7sites_auto <- make_daily(bind_rows(base, cmw_auto))
stopifnot(nrow(all_7sites) == 6168, nrow(all_7sites_auto) == 6168)

fm <- fit_curve(all_7sites)
fa <- fit_curve(all_7sites_auto)

both <- bind_rows(fm$curve %>% mutate(src = "autoid + manual"),
                  fa$curve %>% mutate(src = "autoid only"))

ggplot(both, aes(DATE, fit, color = src, fill = src)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.15, color = NA) +
  geom_line(linewidth = 1) +
  theme_minimal()



## compare years for 7 locations for activity peaks:-------
### PNAT-----------
compare <- all_7sites_auto %>%
  mutate(
    DATE = as.Date(DATE),
    year = year(DATE)
  ) %>%
  filter(
    month(DATE) >= 8,
    (month(DATE) < 12 |
       (month(DATE) == 12 & day(DATE) == 1)),
    year %in% c(2024, 2025, 2026)
  )


compare <- compare %>%
  mutate(
    DATE = as.Date(DATE, tz = "Europe/Oslo"),
    period_day = make_date(
      2000,
      month(DATE),
      day(DATE)
    )
  ) %>%
  group_by(Site, year, period_day) %>%
  summarise(
    activity_min = mean(activity_min, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(compare,
       aes(x = period_day,
           y = activity_min,
           colour = factor(year),
           group = year)) +
  geom_line(linewidth = 0.8, alpha = 0.8) +
  facet_wrap(~Site, scales = "free_y") +
  scale_x_date(date_labels = "%d.%m",
               date_breaks = "1 month") +
  labs(
    title = "Daily activity comparison between years",
    x = "Date",
    y = "Activity (minutes)",
    colour = "Year"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

compare_mean <- compare %>%
  group_by(year, period_day) %>%
  summarise(
    activity_min = mean(activity_min, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(compare_mean,
       aes(x = period_day,
           y = activity_min,
           colour = factor(year),
           group = year)) +
  geom_line(linewidth = 1) +
  scale_x_date(
    date_labels = "%d.%m",
    date_breaks = "1 month"
  ) +
  labs(
    title = "Average activity across all sites",
    x = "Date",
    y = "Mean activity (minutes)",
    colour = "Year"
  ) +
  theme_minimal()

ggplot(compare_mean,
       aes(x = period_day, y = activity_min,
           colour = factor(year), fill = factor(year), group = year)) +
  geom_point(alpha = 0.25, size = 1.2) +
  geom_smooth(method = "loess", span = 0.3, linewidth = 1, alpha = 0.15) +
  scale_x_date(date_labels = "%d.%m", date_breaks = "1 month") +
  coord_cartesian(ylim = c(0, NA)) +
  labs(title = "Average activity across all sites",
       x = "Date", y = "Mean activity (minutes)",
       colour = "Year", fill = "Year") +
  theme_minimal()

## with DATE-12 for pnat

night_of <- function(dt) as.Date(dt - 12 * 3600, tz = "Europe/Oslo")

mean(night_of(cm24$datetime) == as.Date(cm24$DATE.12), na.rm = TRUE)


nightly <- auto_7sites_auto %>%                    # Site, datetime
  filter(Site %in% sites) %>%
  mutate(Site    = as.character(Site),
         minute  = floor_date(datetime, "minute"),
         DATE.12 = night_of(datetime)) %>%         # or use your DATE.12 column
  distinct(Site, DATE.12, minute) %>%
  count(Site, DATE.12, name = "activity_min")

nightly_eff <- active_all %>%
  filter(Site %in% sites) %>%
  distinct(Site, DATE.12) %>%
  left_join(nightly, by = c("Site", "DATE.12")) %>%
  mutate(activity_min = replace_na(activity_min, 0))

compare <- nightly_eff %>%
  mutate(year = year(DATE.12)) %>%
  filter(year %in% 2024:2026,
         DATE.12 >= make_date(year, 8, 1),
         DATE.12 <= make_date(year, 12, 1)) %>%
  mutate(period_day = make_date(2000, month(DATE.12), day(DATE.12))) %>%
  select(Site, year, period_day, activity_min)

compare_mean <- compare %>%
  group_by(year, period_day) %>%
  summarise(activity_min = mean(activity_min), n_sites = n(), .groups = "drop")

ggplot(compare_mean,
       aes(x = period_day,
           y = activity_min,
           colour = factor(year),
           group = year)) +
  geom_line(linewidth = 1) +
  scale_x_date(
    date_labels = "%d.%m",
    date_breaks = "1 month"
  ) +
  labs(
    title = "Average activity across all sites",
    x = "Date",
    y = "Mean activity (minutes)",
    colour = "Year"
  ) +
  theme_minimal()

ggplot(compare_mean,
       aes(x = period_day, y = activity_min,
           colour = factor(year), fill = factor(year), group = year)) +
  geom_point(alpha = 0.25, size = 1.2) +
  geom_smooth(method = "loess", span = 0.3, linewidth = 1, alpha = 0.15) +
  scale_x_date(date_labels = "%d.%m", date_breaks = "1 month") +
  coord_cartesian(ylim = c(0, NA)) +
  labs(title = "Average activity across all sites",
       x = "Date", y = "Mean activity (minutes)",
       colour = "Year", fill = "Year") +
  theme_minimal()

m <- gam(activity_min ~ year + s(doy, by = year, k = 15) + s(Site, bs = "re"),
         family = nb(), method = "REML", data = compare_m)

newd <- expand_grid(doy = 0:122, year = levels(compare_m$year)) %>%
  mutate(year = factor(year, levels = levels(compare_m$year)),
         Site = compare_m$Site[1])

pr <- predict(m, newd, type = "link", se.fit = TRUE, exclude = "s(Site)")

newd <- newd %>%
  mutate(period_day = as.Date("2000-08-01") + doy,
         fit = exp(pr$fit),
         lwr = exp(pr$fit - 1.96 * pr$se.fit),
         upr = exp(pr$fit + 1.96 * pr$se.fit))

ggplot(newd, aes(period_day, fit, colour = year, fill = year)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) +
  scale_x_date(date_labels = "%d.%m", date_breaks = "1 month") +
  labs(x = "Date", y = "Activity minutes per site and night",
       colour = "Year", fill = "Year") +
  theme_minimal()

m_common <- gam(activity_min ~ year + s(doy, k = 15) + s(Site, bs = "re"),
                family = nb(), method = "REML", data = compare_m)
m_year   <- gam(activity_min ~ year + s(doy, by = year, k = 15) + s(Site, bs = "re"),
                family = nb(), method = "REML", data = compare_m)
AIC(m_common, m_year)
anova(m_common, m_year, test = "Chisq")


# get gam to work with compare_mean

# 1. Prepare compare_mean for GAM (add numeric doy and factor year)
compare_mean_gam <- compare_mean %>%
  mutate(
    year = factor(year),
    doy  = as.numeric(period_day - as.Date("2000-08-01"))
  )

# 2. Fit GAM without s(Site, bs = "re") since data is already averaged per day
m_mean <- gam(
  activity_min ~ year + s(doy, by = year, k = 15),
  family = tw(link = "log"),
  method = "REML",
  data = compare_mean_gam
)

# 3. Build prediction grid across Aug 1 to Dec 1 (0 to 122 days)
newd_mean <- expand_grid(
  doy  = 0:122,
  year = levels(compare_mean_gam$year)
) %>%
  mutate(
    year       = factor(year, levels = levels(compare_mean_gam$year)),
    period_day = as.Date("2000-08-01") + doy
  )

# 4. Predict on the link scale and back-transform with exp()
pr_mean <- predict(m_mean, newdata = newd_mean, type = "link", se.fit = TRUE)

newd_mean <- newd_mean %>%
  mutate(
    fit = exp(pr_mean$fit),
    lwr = exp(pr_mean$fit - 1.96 * pr_mean$se.fit),
    upr = exp(pr_mean$fit + 1.96 * pr_mean$se.fit)
  )

# 5. Plot fitted GAM curves + confidence ribbons
ggplot(newd_mean, aes(x = period_day, y = fit, colour = year, fill = year)) +
  geom_point(
    data = compare_mean_gam,
    aes(x = period_day, y = activity_min),
    alpha = 0.25,
    size = 1.2
  ) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) +
  scale_x_date(date_labels = "%d.%m", date_breaks = "1 month") +
  coord_cartesian(ylim = c(0, NA)) +
  labs(
    title = "GAM smooth of mean activity across sites",
    x = "Date",
    y = "Mean activity (minutes)",
    colour = "Year",
    fill = "Year"
  ) +
  theme_minimal()

library(dplyr)
library(tidyr)
library(mgcv)
library(ggplot2)

# 1. Inspect data first to make sure activity_min and period_day have non-NA values
summary(compare_mean)

compare_mean_gam <- compare_mean %>%
  filter(!is.na(period_day), !is.na(activity_min)) %>%
  mutate(
    year = factor(year),
    doy  = as.numeric(period_day - as.Date("2000-08-01"))
  )

# 2. Fit Gaussian GAM on the direct mean scale (no exp() collapse to 0)
m_mean <- gam(
  activity_min ~ year + s(doy, by = year, k = 12),
  family = gaussian(),
  method = "REML",
  data = compare_mean_gam
)

# 3. Predict directly on the response scale
newd_mean <- expand_grid(
  doy  = 0:122,
  year = levels(compare_mean_gam$year)
) %>%
  mutate(
    year       = factor(year, levels = levels(compare_mean_gam$year)),
    period_day = as.Date("2000-08-01") + doy
  )

pr_mean <- predict(m_mean, newdata = newd_mean, type = "response", se.fit = TRUE)

newd_mean <- newd_mean %>%
  mutate(
    fit = pmax(pr_mean$fit, 0),
    lwr = pmax(pr_mean$fit - 1.96 * pr_mean$se.fit, 0),
    upr = pmax(pr_mean$fit + 1.96 * pr_mean$se.fit, 0)
  )

# 4. Plot points and GAM smooths
ggplot(newd_mean, aes(x = period_day, y = fit, colour = year, fill = year)) +
  geom_point(
    data = compare_mean_gam,
    aes(x = period_day, y = activity_min),
    alpha = 0.5,
    size = 2
  ) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1.1) +
  scale_x_date(date_labels = "%d.%m", date_breaks = "1 month") +
  coord_cartesian(ylim = c(0, NA)) +
  labs(
    title = "GAM smooth of mean activity across sites",
    x = "Date",
    y = "Mean activity (minutes)",
    colour = "Year",
    fill = "Year"
  ) +
  theme_minimal()

# gam, but median, 
# 7 levels

compare_m <- compare_m %>%
  mutate(Site = recode(Site, "CM-09" = "CM-56"))

newd_all <- expand_grid(doy = 0:122, year = levels(compare_m$year), Site = levels(compare_m$Site)) %>%
  mutate(year = factor(year, levels = levels(compare_m$year)),
         Site = factor(Site, levels = levels(compare_m$Site)))

newd_all$fit <- predict(m_year, newd_all, type = "response")

gam_mean <- newd_all %>%
  group_by(year, doy) %>%
  summarise(fit = mean(fit), .groups = "drop") %>%
  mutate(period_day = as.Date("2000-08-01") + doy)

library(mgcv); library(dplyr); library(tidyr); library(ggplot2)

compare <- compare %>%
  mutate(Site = recode(Site, "CM-09" = "CM-56"))

# 1. data: day number within the window (0 = 1 Aug, 122 = 1 Dec)
d <- compare %>%
  mutate(doy  = as.numeric(period_day - as.Date("2000-08-01")),
         year = factor(year),
         Site = factor(Site),
         activity_min = round(activity_min))

# 2. model: own seasonal curve per year, random effect for site
m <- gam(activity_min ~ year + s(doy, by = year, k = 15) + s(Site, bs = "re"),
         family = nb(), method = "REML", data = d)
summary(m)
gam.check(m)

# 3. predictions for an average site
newd <- expand_grid(doy = 0:122, year = levels(d$year)) %>%
  mutate(year = factor(year, levels = levels(d$year)),
         Site = d$Site[1])                                   # placeholder, ignored by exclude

pr <- predict(m, newd, type = "link", se.fit = TRUE, exclude = "s(Site)")

newd <- newd %>%
  mutate(period_day = as.Date("2000-08-01") + doy,
         fit = exp(pr$fit),
         lwr = exp(pr$fit - 1.96 * pr$se.fit),
         upr = exp(pr$fit + 1.96 * pr$se.fit))

# 4. raw daily means for the points
daily_mean <- d %>%
  group_by(year, period_day) %>%
  summarise(activity_min = mean(activity_min), .groups = "drop")

# 5. plot
ggplot() +
  geom_point(data = daily_mean, aes(period_day, activity_min, colour = year),
             alpha = 0.25, size = 1.3) +
  geom_ribbon(data = newd, aes(period_day, ymin = lwr, ymax = upr, fill = year),
              alpha = 0.15) +
  geom_line(data = newd, aes(period_day, fit, colour = year), linewidth = 1) +
  scale_x_date(date_labels = "%d.%m", date_breaks = "1 month") +
  coord_cartesian(ylim = c(0, NA)) +
  labs(title = "Nathusius' pipistrelle activity, 1 Aug to 1 Dec",
       x = "Date", y = "Activity minutes per site and night",
       colour = "Year", fill = "Year") +
  theme_minimal()

# only predict where the year has data

rng <- d %>% group_by(year) %>%
  summarise(lo = min(doy), hi = max(doy), .groups = "drop")

newd <- expand_grid(doy = 0:122, year = levels(d$year)) %>%
  mutate(year = factor(year, levels = levels(d$year)), Site = d$Site[1]) %>%
  left_join(rng, by = "year") %>%
  filter(doy >= lo, doy <= hi) %>%
  select(-lo, -hi)

pr    <- predict(m, newd, type = "link", se.fit = TRUE, exclude = "s(Site)")
fit_l <- as.numeric(pr$fit); se <- as.numeric(pr$se.fit)

newd <- newd %>%
  mutate(period_day = as.Date("2000-08-01") + doy,
         fit = exp(fit_l), lwr = exp(fit_l - 1.96 * se), upr = exp(fit_l + 1.96 * se))

## two species plots side by side------

# 1. nightly activity per species (zeros only on active nights)
# 1. Standardize cmw to match the KPRO schema expected by nightly_activity()
# Replace manual_code with the species code(s) in `manual` (e.g., "Pnat" or c("Pnat", "Pnat_maybe"))

effort <- active_nights %>% distinct(Site, DATE.12)



prep_manual_df <- function(df, manual_codes, target_autoid) {
  df %>%
    filter(manual %in% manual_codes) %>%
    mutate(
      autoid      = target_autoid,
      MATCH.RATIO = Inf
    )
}

cmw_pnat <- prep_manual_df(cmw, manual_codes = "PNAT", target_autoid = "PIPNAT")
cmw_ppyg <- prep_manual_df(cmw, manual_codes = "PPYG", target_autoid = "PIPPYG")

# 2. Run nightly_activity() as usual, including the prepped cmw data
pnat <- nightly_activity(
  datasets     = list(cm24, cm25, cm26, cmw_pnat),
  autoid_code  = "PIPNAT",
  match_ratio  = 0.5,
  active_nights = effort
)

ppyg <- nightly_activity(
  datasets     = list(cm24, cm25, cm26, cmw_ppyg),
  autoid_code  = "PIPPYG",
  match_ratio  = 0.5,
  active_nights = effort
)

pnat <- pnat %>%
  mutate(Site = recode(Site, "CM-09" = "CM-56"))
ppyg <- ppyg %>%
  mutate(Site = recode(Site, "CM-09" = "CM-56"))

# 2. same preparation for both: 1 Aug to 1 Dec, 2024 and 2025
prep <- function(nightly) {
  nightly %>%
   # filter(Site %in% sites) %>% # remove this line to use all sites
    mutate(year = year(DATE.12)) %>%
    filter(year %in% c(2024, 2025),
           DATE.12 >= make_date(year, 8, 1),
           DATE.12 <= make_date(year, 12, 1)) %>%
    mutate(period_day = make_date(2000, month(DATE.12), day(DATE.12))) %>%
    select(Site, year, period_day, activity_min)
}

# 3. GAM per species: own curve per year, random effect for site
fit_curve <- function(compare) {
  d <- compare %>%
    mutate(doy  = as.numeric(period_day - as.Date("2000-08-01")),
           year = factor(year),
           Site = droplevels(factor(Site)),
           activity_min = round(activity_min))
  
  m <- gam(activity_min ~ year + s(doy, by = year, k = 15) + s(Site, bs = "re"),
           family = nb(), method = "REML", data = d)
  
  rng <- d %>% group_by(year) %>%
    summarise(lo = min(doy), hi = max(doy), .groups = "drop")   # only predict where the year has data
  
  newd <- expand_grid(doy = 0:122, year = levels(d$year)) %>%
    mutate(year = factor(year, levels = levels(d$year)), Site = d$Site[1]) %>%
    left_join(rng, by = "year") %>%
    filter(doy >= lo, doy <= hi) %>%
    select(-lo, -hi)
  
  newd %>%
    mutate(period_day = as.Date("2000-08-01") + doy,
           fit = as.numeric(predict(m, newd, type = "response", exclude = "s(Site)"))) %>%
    select(year, period_day, fit)
}

curves <- bind_rows(
  fit_curve(prep(pnat)) %>% mutate(species = "Nathusius' pipistrelle"),
  fit_curve(prep(ppyg)) %>% mutate(species = "Soprano pipistrelle")
) %>%
  mutate(species = factor(species, levels = c("Nathusius' pipistrelle", "Soprano pipistrelle")))

# 4. plot: lines only, 2025 solid, 2024 dotted
cols <- c("Nathusius' pipistrelle" = "#01665E", "Soprano pipistrelle" = "#80CDC1")

ggplot(curves, aes(period_day, fit, colour = species, linetype = year)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~ species, nrow = 1) +
  scale_colour_manual(values = cols, guide = "none") +
  scale_linetype_manual(values = c("2024" = "dotted", "2025" = "solid")) +
  scale_x_date(date_labels = "%d.%m", date_breaks = "1 month") +
  expand_limits(y = 0) +
  labs(x = "Date", y = "Activity minutes per site and night", linetype = "Year") +
  theme_minimal()

# 2nd version

x_start <- as.Date("2000-08-01")
x_end   <- as.Date("2000-12-01")        # change to "2000-11-01" if you want it to end there

ggplot(curves, aes(period_day, fit, colour = species, linetype = year)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~ species, nrow = 1) +
  scale_colour_manual(values = cols, guide = "none") +
  scale_linetype_manual(values = c("2024" = "dotted", "2025" = "solid")) +
  scale_x_date(limits = c(x_start, x_end),
               breaks = seq(x_start, x_end, by = "month"),
               labels = function(x) month.abb[lubridate::month(x)],
               expand = expansion(mult = 0.01)) +
  expand_limits(y = 0) +
  labs(x = NULL, y = "Activity minutes per site and night", linetype = "Year") +
  theme_minimal()

#3rd

ggplot(curves, aes(period_day, fit, colour = species, linetype = year)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~ species, nrow = 1) +
  scale_colour_manual(values = cols, guide = "none") +
  scale_linetype_manual(values = c("2024" = "dotted", "2025" = "solid")) +
  scale_x_date(limits = c(x_start, x_end),
               breaks = seq(x_start, x_end, by = "month"),
               labels = function(x) month.abb[lubridate::month(x)],
               expand = expansion(mult = 0.01)) +
  expand_limits(y = 0) +
  labs(x = NULL, y = "Activity minutes per site and night", linetype = "Year") +
  theme_minimal() +
  theme(
    panel.grid      = element_blank(),                            # no background lines
    axis.line       = element_line(colour = "black", linewidth = 0.5),
    axis.ticks      = element_line(colour = "black", linewidth = 0.5),
    axis.ticks.length = unit(3, "pt"),
    panel.spacing.x = unit(2.5, "lines")                          # more air between the plots
  )

#4th

ggplot(curves, aes(period_day, fit, colour = species, linetype = year)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~ species, nrow = 1, scales = "free_y") +
  scale_colour_manual(values = cols, guide = "none") +
  scale_linetype_manual(values = c("2024" = "dotted", "2025" = "solid")) +
  scale_x_date(limits = c(x_start, x_end),
               breaks = seq(x_start, x_end, by = "month"),
               labels = function(x) month.abb[lubridate::month(x)],
               expand = expansion(mult = 0.01)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Activity minutes per detector night", linetype = "Year") +
  theme_minimal() +
  theme(
    panel.grid        = element_blank(),
    axis.line         = element_line(colour = "black", linewidth = 0.5),
    axis.ticks        = element_line(colour = "black", linewidth = 0.5),
    axis.ticks.length = unit(3, "pt"),
    strip.text = element_text(size = 14)
  )

#5th

ggplot(curves, aes(period_day, fit, colour = species, linetype = year)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~ species, nrow = 1, scales = "free_y") +
  scale_colour_manual(values = cols, guide = "none") +
  scale_linetype_manual(values = c("2024" = "dotted", "2025" = "solid")) +
  scale_x_date(limits = c(x_start, x_end),
               breaks = seq(x_start, x_end, by = "month"),
               labels = function(x) month.abb[lubridate::month(x)],
               expand = expansion(mult = 0.01)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Activity minutes per detector night", linetype = "Year") +
  theme_minimal() +
  theme(
    panel.grid        = element_blank(),
    axis.line         = element_line(colour = "black", linewidth = 0.5),
    axis.ticks        = element_line(colour = "black", linewidth = 0.5),
    axis.ticks.length = unit(3, "pt"),
    strip.background  = element_rect(fill = "white", colour = "black", linewidth = 0.5),
    strip.text        = element_text(size = 12)
  )

# remove CM-09

drop_site <- "CM-09"

compare_x <- compare %>% filter(!Site %in% drop_site)

compare_mean_x <- compare_x %>%
  group_by(year, period_day) %>%
  summarise(activity_min = mean(activity_min, na.rm = TRUE), .groups = "drop")

ggplot(compare_mean_x,
       aes(period_day, activity_min,
           colour = factor(year), fill = factor(year), group = year)) +
  geom_point(alpha = 0.25, size = 1.2) +
  geom_smooth(method = "loess", span = 0.3, linewidth = 1, alpha = 0.15) +
  scale_x_date(date_labels = "%d.%m", date_breaks = "1 month") +
  coord_cartesian(ylim = c(0, NA)) +
  labs(title = paste("Average activity without", paste(drop_site, collapse = ", ")),
       x = "Date", y = "Mean activity (minutes)", colour = "Year", fill = "Year") +
  theme_minimal()


### PPYG------------








# winter--------------------
# checking how many bats were out during daytime- 1 out outside of +-1 h window.
# sunset and sunrise times

cmw$DATE <- as.Date(cmw$DATE)

sun_input <- cmw %>%
  distinct(Site, date = DATE) %>%
  left_join(
    ov25 %>% select(Site, latitude, longitude),
    by = "Site"
  )

sun_times <- bind_cols(
  sun_input %>% select(Site, DATE = date),
  suncalc::getSunlightTimes(
    data = sun_input %>%
      transmute(date = date, lat = latitude, lon = longitude),
    keep = c("sunrise", "sunset"),
    tz = "Europe/Oslo"
  ) %>%
    select(sunrise, sunset)
)

cmw_sun <- cmw %>%
  left_join(sun_times, by = c("Site", "DATE"))

cmw_daytime <- cmw_sun %>%
  filter(
    !is.na(sunrise), !is.na(sunset),
    datetime >= sunrise,
    datetime <= sunset
  )

cmw_daytime$manual <- factor(cmw_daytime$manual)

summary(cmw_daytime$manual)

night_windows <- sun_times %>%
  arrange(Site, DATE) %>%
  group_by(Site) %>%
  mutate(
    next_sunrise = lead(sunrise)
  ) %>%
  ungroup() %>%
  filter(
    !is.na(sunset),
    !is.na(next_sunrise)
  ) %>%
  transmute(
    Site,
    night_start = sunset - 3600,
    night_end = next_sunrise + 3600
  )

cmw_night <- cmw %>%
  inner_join(
    night_windows,
    by = "Site",
    relationship = "many-to-many"
  ) %>%
  filter(
    datetime >= night_start,
    datetime <= night_end
  ) %>%
  select(-night_start, -night_end)

cmw_night$manual <- factor(cmw_night$manual)
cmw$manual <- factor(cmw$manual)

summary(cmw_night$manual)
summary(cmw$manual)

# second try

site_coords <- ov25 %>% distinct(Site, latitude, longitude)

sun_grid <- cmw %>%
  group_by(Site) %>%
  summarise(first = min(DATE) - 1, last = max(DATE) + 1, .groups = "drop") %>%
  rowwise() %>%
  mutate(DATE = list(seq(first, last, by = "day"))) %>%
  ungroup() %>%
  select(-first, -last) %>%
  unnest(DATE) %>%
  left_join(site_coords, by = "Site")


sun <- getSunlightTimes(
  data = sun_grid %>% transmute(date = DATE, lat = latitude, lon = longitude),
  keep = c("sunrise", "sunset"), tz = "Europe/Oslo"
)

sun_times <- bind_cols(sun_grid %>% select(Site, DATE),
                       sun %>% select(sunrise, sunset))

# night of date d = sunset(d) - 1h  to  sunrise(d+1) + 1h
night_windows <- sun_times %>%
  transmute(Site, night_date = DATE, night_start = sunset - 3600) %>%
  left_join(sun_times %>% transmute(Site, night_date = DATE - 1,
                                    night_end = sunrise + 3600),
            by = c("Site", "night_date")) %>%
  filter(!is.na(night_start), !is.na(night_end))

cmw_night <- cmw %>%
  inner_join(night_windows,
             by = join_by(Site, between(datetime, night_start, night_end))) %>%
  select(-night_start, -night_end)


cmw_night$manual <- factor(cmw_night$manual)
cmw$manual <- factor(cmw$manual)

summary(cmw_night$manual)
summary(cmw$manual)


# files daytime

ppyg_missing <- cmw %>%
  filter(manual == "PPYG") %>%
  anti_join(cmw_night, by = "filename") %>%
  distinct(filename, .keep_all = TRUE)

ppyg_missing %>% select(file, Site, datetime)

# check if new nighttime dataset differs from the old one, cm is full, cm24 is old night

cm <- read.csv("C:/Users/mapa/OneDrive - Norwegian University of Life Sciences/Documents/R for data/Overview of sites/cm_all.csv")

site_coords24 <- ov24 %>% distinct(Site, latitude, longitude)

cm$DATE <- as.Date(cm$DATE)

sun_grid24 <- cm %>%
  group_by(Site) %>%
  summarise(first = min(DATE) - 1, last = max(DATE) + 1, .groups = "drop") %>%
  rowwise() %>%
  mutate(DATE = list(seq(first, last, by = "day"))) %>%
  ungroup() %>%
  select(-first, -last) %>%
  unnest(DATE) %>%
  left_join(site_coords24, by = "Site")


sun24 <- getSunlightTimes(
  data = sun_grid24 %>% transmute(date = DATE, lat = latitude, lon = longitude),
  keep = c("sunrise", "sunset"), tz = "Europe/Oslo"
)

sun_times24 <- bind_cols(sun_grid24 %>% select(Site, DATE),
                       sun24 %>% select(sunrise, sunset))

# night of date d = sunset(d) - 1h  to  sunrise(d+1) + 1h
night_windows24 <- sun_times24 %>%
  transmute(Site, night_date = DATE, night_start = sunset - 3600) %>%
  left_join(sun_times24 %>% transmute(Site, night_date = DATE - 1,
                                    night_end = sunrise + 3600),
            by = c("Site", "night_date")) %>%
  filter(!is.na(night_start), !is.na(night_end))

cm <- cm %>%
  mutate(
    datetime = as.POSIXct(
      paste(DATE, TIME),
      format = "%Y-%m-%d %H:%M:%S",
      tz = "Europe/Oslo"))

cm_night24 <- cm %>%
  inner_join(night_windows24,
             by = join_by(Site, between(datetime, night_start, night_end))) %>%
  select(-night_start, -night_end)

cm24_missing <- cm24 %>%
  anti_join(cm_night24, by = "filename") %>%
  distinct(filename, .keep_all = TRUE)

cm24 %>%
  count(filename) %>%
  filter(n > 1) %>%
  summarise(
    duplicated_filenames = n(),
    extra_rows = sum(n - 1)
  )

cm_night24 %>%
  count(filename) %>%
  filter(n > 1) %>%
  summarise(
    duplicated_filenames = n(),
    extra_rows = sum(n - 1)
  )

n_distinct(cm24$filename)
n_distinct(cm_night24$filename)
n_distinct(cm24_missing$filename)


## winter infobox-----------

pnat_winter <- cmw %>%
  filter(DATE >= "2025-12-01" & DATE <= "2026-02-28",
         id == "PNAT") %>% 
  mutate(minute = floor_date(datetime, "minute"))%>%
  distinct(minute, .keep_all = TRUE)

pnat_winter %>%
  count(Site, sort = TRUE)

pnat_winter %>%
  filter(Site == "CM-03")

this <- print(pnat_winter %>% filter(Site == "CM-03"), n = Inf)

# Finding out what should be match ratios based on manual data----------------
 # some code from Judith's MS thesis, but based on minutes and improved
## Spring dataset -------------

winter_all <- read.csv("data/winter/cm_winter_total.csv")

str(winter_all)  #602554

winter_all <- winter_all %>% 
  mutate(
    datetime = as.POSIXct(
      paste(DATE, TIME),
      format = "%d/%m/%Y %H:%M:%S",
      tz = "Europe/Oslo"
    )
  )

winter_all$DATE <- as.Date(winter_all$DATE, format =  "%d/%m/%Y")

winter_all <- winter_all %>%
  mutate(id = if_else(DATE == "2026-01-05" & id == "ENIL",
                      "Noise",
                      id))

spring_all <- winter_all %>%
  filter(DATE > "2026-03-24") #86458

# choose

winter <- winter_all %>%
  mutate(across(c(autoid, Site), as.factor)) %>% 
  select(IN.FILE, filename, DURATION, 
                DATE, TIME, HOUR,
                DATE.12, TIME.12, HOUR.12,
                autoid, PULSES, MATCHING, MATCH.RATIO, ALTERNATE.1,
                ALTERNATE.2 , id, Site, datetime)

spring <- spring_all %>% 
  mutate(across(c(autoid, Site), as.factor)) %>% 
  select(IN.FILE, filename, DURATION, 
         DATE, TIME, HOUR,
         DATE.12, TIME.12, HOUR.12,
         autoid, PULSES, MATCHING, MATCH.RATIO, ALTERNATE.1,
         ALTERNATE.2 , id, Site, datetime)
  

## Valerie data --------------

cm14 <- read.csv("data/2025/id14.csv")

cm14 <- cm14 %>%
  mutate(id = MANUAL.ID) %>%
  separate_rows(id, sep = "_")

cm14 <- cm14 %>% 
  mutate(
    datetime = as.POSIXct(
      paste(DATE, TIME),
      format = "%Y-%m-%d %H:%M:%S",
      tz = "Europe/Oslo"
    )
  )

ggplot(
  cm14 %>% filter(id %in% c("CNIL", "MDAU", "PPYG", "PNAT", "VMUR", "MYSP", "NNOC", "NYCT")),
  aes(x = datetime, y = id, color = id)) +
  geom_point(size = 2) +
  theme_minimal() +
  scale_x_datetime() +
  scale_y_discrete(expand = expansion(mult = c(0.01, 0.01))) +
  labs(title = "Observed bats in CM-14 2025", x = "Date", y = "Species")


## Big manual dataset----------

big_all <- read.csv("data/CM_manualIDs_allavailable_subsets.csv")
big_all[1] <- NULL

str(big_all) # 89556 obs

# dataset already deconstructed, have to put together again, while keeping the MATCH.RATIO of the row that has it. 

big <- big_all %>% # 70354 obs
  group_by(filename) %>%
  mutate(
    id = paste(na.omit(manualid), collapse = "_")
  ) %>%
  ungroup() %>%
  distinct(filename, .keep_all = TRUE) %>%
  select(-manualid)

# check if df seems ok

str(big) 
head(big)
colSums(is.na(big))

big %>%
  filter(!autoid %in% c("NoID", "NOISE", "Noise")) %>%
  summarise(
    n_NA = sum(is.na(MATCH.RATIO)),
    percentage_NA = mean(is.na(MATCH.RATIO)) * 100
  )

# 0 missing match ratios, we can proceed

big  <- big %>%
  rename(Site = site) %>% 
  mutate(across(c(autoid, Site, newauto), as.factor))

big <- big %>% 
  mutate(
    datetime = as.POSIXct(
      paste(DATE, TIME),
      format = "%d/%m/%Y %H:%M:%S",
      tz = "Europe/Oslo"
    )
  )

## function- code for activity minutes and probability------------
 # takes data, autoid id and manual id as values. 
analyse_species <- function(data, autoid_code, id_code,
                            target_probs  = c(0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9),
                            drop_blank_id = FALSE) {
  
  # --- 1. calls of this species, with 0/1 'correct' and the minute they fall in
  label <- paste(autoid_code, collapse = "+")
  
  d <- data %>% filter(autoid %in% autoid_code)          # was: autoid == autoid_code
  
  n_blank <- sum(is.na(d$id) | trimws(d$id) == "")
  message(label, ": ", nrow(d), " calls, ", n_blank, " with blank manual id")
  
  d <- d %>%
    mutate(MATCH.RATIO = as.numeric(MATCH.RATIO),
           correct = as.integer(sapply(
             strsplit(coalesce(as.character(id), ""), "_"),
             function(x) any(x %in% id_code)
           )),   # blank/NA id counts as wrong
           minute      = floor_date(datetime, "minute")) %>% # rounds up to lower minute
    filter(!is.na(MATCH.RATIO))
  
  # --- 2. one row per site-minute (best match ratio, any correct call)
  m <- d %>%
    group_by(Site, minute) %>%
    summarise(MATCH.RATIO = max(MATCH.RATIO), correct = max(correct), .groups = "drop")
  
  # --- 3. minute-level logistic model (only if there is something to model)
  can_fit <- n_distinct(m$correct) == 2 && n_distinct(m$MATCH.RATIO) > 1
  fit     <- if (can_fit) glm(correct ~ MATCH.RATIO, family = binomial, data = m) else NULL
  
  informative <- FALSE
  b <- c(NA_real_, NA_real_)
  if (can_fit) {
    cf <- summary(fit)$coefficients
    if ("MATCH.RATIO" %in% rownames(cf)) {
      b <- unname(coef(fit))
      informative <- isTRUE(b[2] > 0 && cf["MATCH.RATIO", "Pr(>|z|)"] < 0.05)
    }
  }
  if (!informative)
    warning(autoid_code, ": match ratio does not predict correct IDs in this data ",
            "(no variation, no slope, or slope not positive and significant); no cut-offs given.")
  rng <- range(m$MATCH.RATIO)
  
  # --- 4. counts in activity minutes at a given cut-off
  total_min <- n_distinct(d$Site, d$minute)
  true_min  <- d %>% filter(correct == 1) %>% distinct(Site, minute) %>% nrow()
  
  minute_stats <- function(c) {
    if (is.na(c)) return(tibble(Minutes_retained = NA_integer_,
                                Minutes_retained_correct = NA_integer_))
    kept <- d %>% filter(MATCH.RATIO >= c)
    tibble(Minutes_retained = n_distinct(kept$Site, kept$minute),
           Minutes_retained_correct = kept %>% filter(correct == 1) %>%
             distinct(Site, minute) %>% nrow())
  }
  
  # --- 5. cut-off table
  tab <- tibble(Probability = target_probs) %>%
    mutate(
      Raw_cutoff   = if (informative) (qlogis(Probability) - b[1]) / b[2] else NA_real_,
      Cutoff_Ratio = case_when(is.na(Raw_cutoff)    ~ NA_real_,
                               Raw_cutoff < rng[1]  ~ rng[1],
                               Raw_cutoff > rng[2]  ~ NA_real_,
                               TRUE ~ Raw_cutoff),
      stats = lapply(Cutoff_Ratio, minute_stats)
    ) %>%
    unnest(stats) %>%
    mutate(
      Minutes_lost           = total_min - Minutes_retained,
      Percent_loss           = round(Minutes_lost / total_min * 100, 2),
      Minutes_retained_false = Minutes_retained - Minutes_retained_correct,
      Precision              = round(Minutes_retained_correct / Minutes_retained, 3),
      True_minutes_lost      = true_min - Minutes_retained_correct,
      Recall                 = round(Minutes_retained_correct / true_min, 3)
    ) %>%
    select(Probability, Cutoff_Ratio, Minutes_retained, Minutes_retained_false,
           Precision, True_minutes_lost, Recall, Percent_loss)
  
  list(table    = tab,
       baseline = c(total_minutes = total_min, true_minutes = true_min,
                    precision_no_filter = round(true_min / total_min, 3)),
       model    = fit, minutes = m, calls = d)
}

## check different datasets--------

pnat <- analyse_species(big, autoid_code = "PIPNAT", id_code = "PNAT")
pnat$table
pnat$baseline        
summary(pnat$model)

pnat_s <- analyse_species(spring, autoid_code = "PIPNAT", id_code = "PNAT")
pnat_s$table
pnat_s$baseline        
summary(pnat_s$model)


enil <- analyse_species(big, autoid_code = "EPTNIL", id_code = c("CNIL", "NYCT"))
enil$table
enil$baseline        
summary(enil$model)

enil_s <- analyse_species(spring, autoid_code = "EPTNIL", id_code = "ENIL")
enil_s$table
enil_s$baseline        
summary(enil_s$model)


ppyg <- analyse_species(big, autoid_code = "PIPPYG", id_code = "PPYG")
ppyg$table
ppyg$baseline        
summary(ppyg$model)

ppyg_s <- analyse_species(spring, autoid_code = "PIPPYG", id_code = "PPYG")
ppyg_s$table
ppyg_s$baseline        
summary(ppyg_s$model)


mysp <- analyse_species(big, autoid_code = c("MYODAU", "MYOMYS", "MYOBRA", "MYONAT"), id_code = c("MDAU", "MYSP"))
mysp$table
mysp$baseline       
summary(mysp$model)

mysp_s <- analyse_species(spring, autoid_code = c("MYODAU", "MYOMYS", "MYOBRA", "MYONAT"), id_code = c("MDAU", "MYSP"))
mysp_s$table
mysp_s$baseline     
summary(mysp_s$model)


## check how many calls are lost with higher cutoffs----------

cutoff_cost <- function(res, cutoffs) {
  d         <- res$calls
  total_min <- res$baseline[["total_minutes"]]
  true_min  <- res$baseline[["true_minutes"]]
  
  # model-estimated probability of a correct minute at each cut-off
  prob <- if (is.null(res$model)) {
    rep(NA_real_, length(cutoffs))
  } else {
    as.numeric(predict(res$model, data.frame(MATCH.RATIO = cutoffs), type = "response"))
  }
  
  bind_rows(lapply(cutoffs, function(c) {
    keep <- d$MATCH.RATIO >= c
    ok   <- keep & d$correct == 1
    ret  <- n_distinct(d$Site[keep], d$minute[keep])   # minutes with a call above the cut-off
    cor  <- n_distinct(d$Site[ok],   d$minute[ok])     # ... of which a correct call is retained
    tibble(cutoff           = c,
           minutes_retained = ret,
           pct_minutes_lost = round(100 * (1 - ret / total_min), 1),
           precision        = round(cor / ret, 3),
           recall           = round(cor / true_min, 3),
           bias_pct         = round(100 * (ret / true_min - 1), 1))
  })) %>%
    mutate(probability = round(prob, 3), .after = cutoff)
}

cutoff_cost(ppyg, c(0.5, 0.6, 0.7))
cutoff_cost(ppyg_s, c(0.4, 0.48, 0.5, 0.55, 0.6, 0.61))

cutoff_cost(pnat, c(0.5, 0.6, 0.7))
cutoff_cost(pnat_s, c(0.45, 0.47, 0.5, 0.55, 0.6))

cutoff_cost(mysp, c(0.5, 0.6, 0.7))
cutoff_cost(mysp_s, c(0.3, 0.4, 0.45, 0.5))

cutoff_cost(enil, c(0.5, 0.6, 0.7))


# new cutoff cost with more info in output
cutoff_cost2 <- function(res, cutoffs) {
  d         <- res$calls
  total_min <- res$baseline[["total_minutes"]]
  true_min  <- res$baseline[["true_minutes"]]
  false_min <- total_min - true_min  # Total background/false minutes
  
  bind_rows(lapply(cutoffs, function(c) {
    keep <- d$MATCH.RATIO >= c
    ok   <- keep & d$correct == 1
    
    # Get distinct site-minute pairs
    retained_pairs <- distinct(d[keep, ], Site, minute)
    correct_pairs  <- distinct(d[ok, ],   Site, minute)
    
    ret <- nrow(retained_pairs)
    cor <- nrow(correct_pairs)
    
    # Retained minutes that do not contain a correct call (false retained minutes)
    false_ret <- nrow(anti_join(retained_pairs, correct_pairs, by = c("Site", "minute")))
    
    tibble(
      cutoff               = c,
      minutes_retained     = ret,
      pct_true_min_lost    = round(100 * (1 - cor / true_min), 1),    # % of true minutes missed (1 - Recall)
      nr_true_min_lost     = round(true_min * pct_true_min_lost / 100),
      pct_false_min_lost   = round(100 * (1 - false_ret / false_min), 1), # % of false minutes successfully filtered out
      nr_flase_min_lost    = round(false_min * pct_false_min_lost / 100),
      precision            = round(cor / ret, 3),
      recall               = round(cor / true_min, 3),
      bias_pct             = round(100 * (ret / true_min - 1), 1)
    )
  }))
}

cutoff_cost2(ppyg, c(0.5, 0.6, 0.7))
cutoff_cost2(ppyg_s, c(0.5, 0.6, 0.7))

cutoff_cost2(pnat, c(0.5, 0.6, 0.7))
cutoff_cost2(pnat_s, c(0.5, 0.6, 0.7))

cutoff_cost2(mysp, c(0.5, 0.6, 0.7))
cutoff_cost2(mysp_s, c(0.5, 0.6, 0.7))

cutoff_cost2(enil, c(0.5, 0.6, 0.7))
cutoff_cost2(enil_s, c(0.5, 0.6, 0.7, 0.8, 0.9))


## what's happening with enil-------------

enil$minutes %>%
  group_by(correct) %>%
  summarise(
    n = n(),
    mean = mean(MATCH.RATIO),
    median = median(MATCH.RATIO),
    sd = sd(MATCH.RATIO),
    min = min(MATCH.RATIO),
    max = max(MATCH.RATIO)
  )

enil_cost <- cutoff_cost(
  enil,
  cutoffs = seq(0.3, 0.9, by = 0.1)
)

enil_cost

ggplot(enil$minutes,
       aes(x = MATCH.RATIO, fill = factor(correct))) +
  geom_density(alpha = 0.4) +
  labs(
    title = "Enil correct ID-s vs KPRO match ratio",
    x = "MATCH.RATIO",
    fill = "Correct identification"
  ) +
  theme_classic()

ggplot(pnat$minutes,
       aes(x = MATCH.RATIO, fill = factor(correct))) +
  geom_density(alpha = 0.4) +
  labs(
    title = "Enil correct ID-s vs KPRO match ratio",
    x = "MATCH.RATIO",
    fill = "Correct identification"
  ) +
  theme_classic()

ggplot(ppyg$minutes,
       aes(x = MATCH.RATIO, fill = factor(correct))) +
  geom_density(alpha = 0.4) +
  labs(
    title = "Enil correct ID-s vs KPRO match ratio",
    x = "MATCH.RATIO",
    fill = "Correct identification"
  ) +
  theme_classic()

ggplot(mysp$minutes,
       aes(x = MATCH.RATIO, fill = factor(correct))) +
  geom_density(alpha = 0.4) +
  labs(
    title = "Enil correct ID-s vs KPRO match ratio",
    x = "MATCH.RATIO",
    fill = "Correct identification"
  ) +
  theme_classic()

ggplot(enil$minutes,
       aes(x = MATCH.RATIO, fill = factor(correct))) +
  geom_density(alpha = 0.4) +
  labs(
    title = "Enil correct ID-s vs KPRO match ratio",
    x = "MATCH.RATIO",
    fill = "Correct identification"
  ) +
  theme_classic()

# make dataset and see if removing low nr of matches changes things

enil_big <-  big %>% 
  filter(autoid == "EPTNIL") %>% 
  mutate(minute = floor_date(datetime, "minute"))

data_2024 <- read.csv("data/2024/cm_all_2024_v2.csv")

# remove noise bc it has duplicate filenames

data_2024 <- data_2024 %>% 
  filter(AUTO.ID. != "Noise") %>% 
  rename(filename = OUT.FILE.FS)

str(data_2024)


enil_big <- enil_big %>%
  left_join(
    data_2024 %>%
      select(filename, MATCHING, PULSES),
    by = "filename"
  )

enil_big %>%
  summarise(
    n = n(),
    missing_MATCHING = sum(is.na(MATCHING)),
    missing_PULSES = sum(is.na(PULSES))
  )

# are low matching values connected to wrong ID-s?

matching_values <- enil_big %>%
  group_by(MATCHING) %>%
  summarise(
    n = n(),
    correct = sum(correct == 1),
    incorrect = n-correct,
    percent_correct = correct * 100 /n,
    mean_ratio = mean(MATCH.RATIO, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(MATCHING)

print(matching_values)

enil_big %>% filter(autoid == "EPTNIL", !has_code(id, "CNIL")) %>% count(id, sort = TRUE)

# usually nyctaloid, that also includes Enil and doesn't help us. 
#  id                    n
#  NYCT                319
#  PPYG_NYCT            53
#  Noise                50
#  NYCT_MYSP            12
#  NYCT_NoID             6
#  NoID                  6
#  Noise_Noise           6
#  Noise_Noise_Noise     6
#  MYSP_NYCT             4
#  MYSP_NYCT_PPYG        4

## separating lakes and coast-----------

big$type <- ov24$type[match(big$Site, ov24$Site)]

big_coast <- big %>% 
  filter(type == "coast")
big_lake <- big %>% 
  filter(type == "lake")

# 28384 + 41970 = 70354, correct

pnat_c <- analyse_species(big_coast, autoid_code = "PIPNAT", id_code = "PNAT")
pnat_c$table
pnat_c$baseline        
summary(pnat_c$model)

pnat_l <- analyse_species(big_lake, autoid_code = "PIPNAT", id_code = "PNAT")
pnat_l$table
pnat_l$baseline        
summary(pnat_l$model)


enil_c <- analyse_species(big_coast, autoid_code = "EPTNIL", id_code = c("CNIL", "NYCT"))
enil_c$table
enil_c$baseline        
summary(enil_c$model)

enil_l <- analyse_species(big_lake, autoid_code = "EPTNIL", id_code = c("CNIL", "NYCT"))
enil_l$table
enil_l$baseline        
summary(enil_l$model)


ppyg_c <- analyse_species(big_coast, autoid_code = "PIPPYG", id_code = "PPYG")
ppyg_c$table
ppyg_c$baseline        
summary(ppyg_c$model)

ppyg_l <- analyse_species(big_lake, autoid_code = "PIPPYG", id_code = "PPYG")
ppyg_l$table
ppyg_l$baseline        
summary(ppyg_l$model)


mysp_c <- analyse_species(big_coast, autoid_code = c("MYODAU", "MYOMYS", "MYOBRA", "MYONAT"), id_code = c("MDAU", "MYSP"))
mysp_c$table
mysp_c$baseline       
summary(mysp_c$model)

mysp_l <- analyse_species(big_lake, autoid_code = c("MYODAU", "MYOMYS", "MYOBRA", "MYONAT"), id_code = c("MDAU", "MYSP"))
mysp_l$table
mysp_l$baseline     
summary(mysp_l$model)



## is lower match ratio logical when there are more bat species in the file?------------


f <- big %>%
  filter(autoid == "PIPPYG") %>%
  mutate(
    n_species = lengths(strsplit(id, "_", fixed = TRUE)),
    has_ppyg  = has_code(id, "PPYG"),
    outcome   = case_when(has_ppyg & n_species == 1 ~ "PPYG only",
                          has_ppyg & n_species  > 1 ~ "PPYG + other species",
                          TRUE                      ~ "no PPYG"),
    ratio_bin = cut(MATCH.RATIO, c(0, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.99, 1),
                    include.lowest = TRUE)
  )

tab <- f %>%
  count(ratio_bin, outcome) %>%
  group_by(ratio_bin) %>%
  mutate(pct = 100 * n / sum(n),
         bin_label = paste0(ratio_bin, "\nn=", sum(n))) %>%
  ungroup()

ggplot(tab, aes(bin_label, pct, fill = outcome)) +
  geom_col() +
  labs(title = "Share of several species in a file on different match ratios" ,x = "match ratio (files per bin)", y = "% of PIPPYG-labelled files") +
  theme_minimal()

f$mixed <- f$n_species > 1
summary(glm(mixed ~ MATCH.RATIO, family = binomial, data = f))   # negative slope = more mixed at low ratio
cor.test(f$MATCH.RATIO, f$n_species, method = "spearman")

prec <- f %>%
  group_by(ratio_bin) %>%
  summarise(files = n(), ok = sum(has_ppyg), .groups = "drop") %>%
  rowwise() %>%
  mutate(prec = ok / files,
         lo = binom.test(ok, files)$conf.int[1],
         hi = binom.test(ok, files)$conf.int[2]) %>%
  ungroup()

ggplot(prec, aes(ratio_bin, prec)) +
  geom_pointrange(aes(ymin = lo, ymax = hi)) +
  geom_hline(yintercept = 0.9, linetype = "dashed") +
  coord_cartesian(ylim = c(0.5, 1)) +
  labs(x = "match ratio", y = "share of files containing PPYG") +
  theme_minimal()

sub <- f %>% filter(MATCH.RATIO >= 0.5, MATCH.RATIO < 0.6)
binom.test(sum(sub$has_ppyg), nrow(sub), p = 0.9, alternative = "greater")

sub <- sub %>% mutate(cluster = paste(Site, as.Date(datetime)))
cl  <- split(sub$has_ppyg, sub$cluster)
set.seed(1)
boot <- replicate(2000, mean(unlist(sample(cl, length(cl), replace = TRUE))))
quantile(boot, c(0.025, 0.975))


mod <- glm(mixed ~ MATCH.RATIO, family = binomial, data = f)
predict(mod, data.frame(MATCH.RATIO = c(0.5, 0.75, 1)), type = "response")

# observed, not modelled
f %>% group_by(ratio_bin) %>%
  summarise(files = n(),
            pct_mixed    = round(100 * mean(mixed), 1),
            pct_with_ppyg = round(100 * mean(has_ppyg), 1))

# among the mixed files only: do they still contain PPYG?
f %>% filter(mixed) %>% group_by(ratio_bin) %>%
  summarise(files = n(), pct_with_ppyg = round(100 * mean(has_ppyg), 1))


# daytime activity--------------------------
 
big_all <- read.csv("data/CM_manualIDs_allavailable_subsets.csv")
big_all[1] <- NULL

str(big_all) # 89556 obs

# dataset already deconstructed, have to put together again, while keeping the MATCH.RATIO of the row that has it. 

big  <- big_all %>%
  rename(Site = site) %>% 
  mutate(across(c(autoid, Site, newauto, manualid), as.factor))

big <- big %>% 
  mutate(
    datetime = as.POSIXct(
      paste(DATE, TIME),
      format = "%d/%m/%Y %H:%M:%S",
      tz = "Europe/Oslo"
    )
  )

big <- big %>% 
  filter(!autoid %in% c("NOISE", "Noise")) %>% 
  mutate(autolid = droplevels(autoid))


big <- big %>% 
  filter(!manualid %in% c("NOISE", "Noise")) %>% 
  mutate(manualid = droplevels(manualid))

summary(big$manualid)
summary(big$autoid)


tz_rec <- "Europe/Oslo"          # the zone the recorder clocks showed (see the check below)

# 1. sites with coordinates (check the column names in ov24)
coords <- ov24 %>%
  transmute(Site = as.character(Site), latitude, longitude) %>%
  distinct()

# 2. sunrise and sunset for each site and date that occurs in the data
big <- big %>%
  mutate(Site = as.character(Site),
         date = as.Date(datetime, tz = tz_rec))

sun_input <- big %>% distinct(Site, date) %>% left_join(coords, by = "Site")

sun <- getSunlightTimes(
  data = sun_input %>% transmute(date, lat = latitude, lon = longitude),
  keep = c("sunrise", "sunset"), tz = tz_rec)

sun_times <- bind_cols(sun_input %>% select(Site, date),
                       sun %>% select(sunrise, sunset))

# 3. flag the daytime files
big_sun <- big %>%
  left_join(sun_times, by = c("Site", "date")) %>%
  mutate(daytime = datetime >= sunrise & datetime <= sunset)

table(big_sun$daytime, useNA = "ifany")

daytime_files <- big_sun %>%
  filter(daytime) %>%
  select(filename, Site, datetime, sunrise, sunset, autoid, manualid, MATCH.RATIO) %>% mutate(min_to_sunset = round(as.numeric(difftime(sunset, datetime, units = "mins")), 1))

# pull all files and check!

# copy files to folder

output <-"C:/Users/mapa/OneDrive - Norwegian University of Life Sciences/Desktop/Sound examples/Daytime24"

dir.name <- str_c(output)

# 1. Collapse your 20 filenames into an exact regex match
target_pattern <- paste0("^(", paste(daytime_files$filename, collapse = "|"), ")$")

# 2. Unique directories for the sites in your 20 rows
data_dirs <- unique(file.path(
  "P:/SW_CoastalMonitoring/Data_collection_2024",
  daytime_files$Site,
  "WAV"
))

# 3. Only return files matching those names
matched_files <- list.files(
  path       = data_dirs,
  pattern    = target_pattern,
  recursive  = TRUE,
  full.names = TRUE
)

# Sweden conference-------------------------------------

## Migration windows------------------------------------

# all_dates has all dates, I can cut winter out of it, but it should have all dates for all locations for all years now. 

# make a pnat dataset, with year as column, for activity minutes and activity min/h

zeros_to_add <- all_dates %>%
  filter(Type %in% c("Observed", "NoData")) %>%
  transmute(Site = as.character(Site), DATE.12 = as.Date(DATE.12)) %>%
  distinct() %>%
  anti_join(pnat, by = c("Site", "DATE.12")) %>%
  mutate(activity_min = 0, year = format(DATE.12, "%Y"))

pnat_full <- bind_rows(pnat, zeros_to_add) %>% arrange(Site, DATE.12)

# hourly dataset for pnat

tz_rec <- "Europe/Oslo"

# +-1h hours
coords <- bind_rows(ov24, ov25) %>%
  transmute(Site = as.character(Site), latitude, longitude) %>%
  group_by(Site) %>%
  summarise(latitude  = mean(latitude,  na.rm = TRUE),
            longitude = mean(longitude, na.rm = TRUE),
            .groups = "drop")

stopifnot(!anyDuplicated(coords$Site))
anyNA(coords)                        

nights <- active_nights %>%
  distinct(Site, DATE.12) %>%
  left_join(coords, by = "Site")

sunset_t  <- getSunlightTimes(data = transmute(nights, date = DATE.12,     lat = latitude, lon = longitude),
                              keep = "sunset",  tz = tz_rec)$sunset
sunrise_t <- getSunlightTimes(data = transmute(nights, date = DATE.12 + 1, lat = latitude, lon = longitude),
                              keep = "sunrise", tz = tz_rec)$sunrise

windows <- nights %>%
  mutate(night_start = sunset_t - 3600, night_end = sunrise_t + 3600) %>%
  filter(!is.na(night_start), !is.na(night_end)) %>%
  select(Site, DATE.12, night_start, night_end)

# separate the minutes
hour_grid <- windows %>%
  rowwise() %>%
  mutate(hour_start = list(seq(floor_date(night_start, "hour"),
                               floor_date(night_end,   "hour"), by = "hour"))) %>%
  ungroup() %>%
  unnest(hour_start) %>%
  mutate(minutes_in_window = as.numeric(difftime(pmin(hour_start + 3600, night_end),
                                                 pmax(hour_start, night_start), units = "mins")),
         hour       = hour(hour_start),
         night_hour = (hour + 12) %% 24)

# activity minutes  per hour
mins <- bind_rows(lapply(list(cm24, cm25, cm26), function(d) {
  d %>%
    filter(autoid %in% "PIPNAT", MATCH.RATIO >= 0.5) %>%
    transmute(Site = as.character(Site), DATE.12 = as.Date(DATE.12),
              minute = with_tz(floor_date(datetime, "minute"), tz_rec))
})) %>%
  distinct(Site, DATE.12, minute) %>%
  inner_join(windows, by = c("Site", "DATE.12")) %>%
  filter(minute >= floor_date(night_start, "minute"), minute <= night_end) %>%   # inside the window only
  mutate(hour_start = floor_date(minute, "hour")) %>%
  count(Site, DATE.12, hour_start, name = "activity_min")

# zeros for the hours inside the window that have no detections
pnat_hourly <- hour_grid %>%
  left_join(mins, by = c("Site", "DATE.12", "hour_start")) %>%
  mutate(activity_min  = replace_na(activity_min, 0),
         activity_prop = pmin(activity_min / minutes_in_window, 1),
         year          = format(DATE.12, "%Y"))

# add zeros for all sites from noData dates.

make_hour_grid <- function(night_df, coords, tz_rec = "Europe/Oslo") {
  nights <- night_df %>% distinct(Site, DATE.12) %>% left_join(coords, by = "Site")
  
  sunset_t <- nights %>%
    transmute(date = DATE.12, lat = latitude, lon = longitude) %>%
    getSunlightTimes(data = ., keep = "sunset", tz = tz_rec) %>% pull(sunset)
  sunrise_t <- nights %>%
    transmute(date = DATE.12 + 1, lat = latitude, lon = longitude) %>%
    getSunlightTimes(data = ., keep = "sunrise", tz = tz_rec) %>% pull(sunrise)
  
  nights %>%
    mutate(night_start = sunset_t - 3600, night_end = sunrise_t + 3600) %>%
    filter(!is.na(night_start), !is.na(night_end)) %>%
    select(Site, DATE.12, night_start, night_end) %>%
    rowwise() %>%
    mutate(hour_start = list(seq(floor_date(night_start, "hour"),
                                 floor_date(night_end,   "hour"), by = "hour"))) %>%
    ungroup() %>%
    unnest(hour_start) %>%
    mutate(minutes_in_window = as.numeric(difftime(pmin(hour_start + 3600, night_end),
                                                   pmax(hour_start, night_start), units = "mins")),
           hour       = hour(hour_start),
           night_hour = (hour + 12) %% 24)
}

# nights the detector was working (Observed / NoData) that pnat_hourly does not have
missing_nights <- all_dates %>%
  filter(Type %in% c("Observed", "NoData")) %>%
  transmute(Site = as.character(Site), DATE.12 = as.Date(DATE.12), Type) %>%
  distinct() %>%
  anti_join(pnat_hourly, by = c("Site", "DATE.12"))

zero_hours <- make_hour_grid(missing_nights, coords) %>%
  mutate(activity_min  = 0,
         activity_prop = 0,
         year          = format(DATE.12, "%Y"))

pnat_hourly_full <- bind_rows(pnat_hourly, zero_hours) %>%
  arrange(Site, DATE.12, hour_start)

# make sure winter dates are not in dataset

cut_start <- as.Date("2025-10-22")
cut_end   <- as.Date("2026-03-15")

pnat_hourly_full <- pnat_hourly_full %>%
  filter(DATE.12 < cut_start | DATE.12 > cut_end)

pnat_full <- pnat_full %>%
  filter(DATE.12 < cut_start | DATE.12 > cut_end)

# only coast datasets too

coast_sites <- bind_rows(ov24, ov25, ov26) %>%
  filter(type == "coast") %>%
  distinct(Site) %>%
  pull(Site)

### make plots with migration windows----------

pnat_full <- pnat_full %>%
  mutate(plot_date = as.Date(format(DATE.12, "%Y-%m-%d")))

pnat_hourly_full <- pnat_hourly_full %>%
  mutate(plot_date = as.Date(format(DATE.12, "%Y-%m-%d")))

pnat_full_c <- pnat_full %>%
  filter(Site %in% coast_sites)

pnat_hourly_full_c <- pnat_hourly_full %>%
  filter(Site %in% coast_sites)

# with whole dataset

df_gam <- pnat_full %>%
  mutate(
    year = factor(year),
    Site = factor(Site),
    doy = yday(as.Date(plot_date))
  ) %>%
  filter(!is.na(doy), !is.na(activity_min))

# Fit with Site as a random effect: s(Site, bs = "re")
gam_re <- gam(
  activity_min ~ year + s(doy, k = 7) + s(Site, bs = "re"),
  data = df_gam,
  family = tw(),
  method = "REML" # REML is recommended when estimating random effects
)

ilink <- family(gam_re)$linkinv

# Note: mgcv still requires a valid Site value in newdata even when excluded
pred_grid <- expand.grid(
  doy = seq(min(df_gam$doy), max(df_gam$doy), by = 1),
  year = levels(df_gam$year)[1],
  Site = levels(df_gam$Site)[1]
)

# exclude = "s(Site)" sets the site random effect to 0 (the population mean on the link scale)
pred_link <- predict(
  gam_re,
  newdata = pred_grid,
  type = "link",
  se.fit = TRUE,
  exclude = "s(Site)"
)

pred_grid <- pred_grid %>%
  mutate(
    fit = ilink(pred_link$fit),
    lower = ilink(pred_link$fit - 1.96 * pred_link$se.fit),
    upper = ilink(pred_link$fit + 1.96 * pred_link$se.fit),
    plot_date = as.Date(doy - 1, origin = "2000-01-01")
  )

ggplot(pred_grid, aes(x = plot_date, y = fit)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25, fill = "steelblue") +
  geom_line(color = "steelblue", linewidth = 1) +
  scale_x_date(date_labels = "%b", date_breaks = "1 month") +
  labs(
    title = "Seasonal Activity Across All Sites (95% CI)",
    x = "Month",
    y = "Predicted activity_min (typical site)"
  ) +
  theme_minimal()

# separate years with whole df

gam_year_re <- gam(
  activity_min ~ year + s(doy, by = year, k = 7) + s(Site, bs = "re"),
  data = df_gam,
  family = tw(),
  method = "REML"
)

ilink <- family(gam_year_re)$linkinv

pred_by_year <- df_gam %>%
  group_by(year) %>%
  summarise(min_doy = min(doy), max_doy = max(doy), .groups = "drop") %>%
  rowwise() %>%
  do({
    data.frame(
      year = .$year,
      doy = seq(.$min_doy, .$max_doy, by = 1),
      Site = levels(df_gam$Site)[1] 
    )
  }) %>%
  ungroup() %>%
  mutate(
    year = factor(year, levels = levels(df_gam$year)),
    Site = factor(Site, levels = levels(df_gam$Site))
  )

pred_link_yr <- predict(
  gam_year_re,
  newdata = pred_by_year,
  type = "link",
  se.fit = TRUE,
  exclude = "s(Site)"
)

pred_by_year <- pred_by_year %>%
  mutate(
    fit = ilink(pred_link_yr$fit),
    lower = ilink(pred_link_yr$fit - 1.96 * pred_link_yr$se.fit),
    upper = ilink(pred_link_yr$fit + 1.96 * pred_link_yr$se.fit),
    plot_date = as.Date(doy - 1, origin = "2000-01-01")
  )

ggplot(pred_by_year, aes(x = plot_date, y = fit, color = year, fill = year)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, color = NA) +
  geom_line(linewidth = 1) +
  scale_x_date(date_labels = "%b", date_breaks = "1 month") +
  scale_color_manual(values = c(
    "2024" = "#0072B2",
    "2025" = "#E69F00",
    "2026" = "#009E73"
  )) +
  scale_fill_manual(values = c(
    "2024" = "#0072B2",
    "2025" = "#E69F00",
    "2026" = "#009E73"
  )) +
  labs(
    title = "Seasonal Activity of Nathusius' pipistrelle in three recording periods",
    x = "Month",
    y = "Predicted activity minutes",
    color = "Year",
    fill = "Year"
  ) +
  theme_minimal()

# separate years with coastal df

df_gam <- pnat_full_c %>%
  mutate(
    year = factor(year),
    Site = factor(Site),
    doy = yday(as.Date(plot_date))
  ) %>%
  filter(!is.na(doy), !is.na(activity_min))

gam_year_re <- gam(
  activity_min ~ year + s(doy, by = year, k = 7) + s(Site, bs = "re"),
  data = df_gam,
  family = tw(),
  method = "REML"
)

ilink <- family(gam_year_re)$linkinv

pred_by_year <- df_gam %>%
  group_by(year) %>%
  summarise(min_doy = min(doy), max_doy = max(doy), .groups = "drop") %>%
  rowwise() %>%
  do({
    data.frame(
      year = .$year,
      doy = seq(.$min_doy, .$max_doy, by = 1),
      Site = levels(df_gam$Site)[1] # dummy placeholder; excluded in predict()
    )
  }) %>%
  ungroup() %>%
  mutate(
    year = factor(year, levels = levels(df_gam$year)),
    Site = factor(Site, levels = levels(df_gam$Site))
  )

pred_link_yr <- predict(
  gam_year_re,
  newdata = pred_by_year,
  type = "link",
  se.fit = TRUE,
  exclude = "s(Site)"
)

pred_by_year <- pred_by_year %>%
  mutate(
    fit = ilink(pred_link_yr$fit),
    lower = ilink(pred_link_yr$fit - 1.96 * pred_link_yr$se.fit),
    upper = ilink(pred_link_yr$fit + 1.96 * pred_link_yr$se.fit),
    plot_date = as.Date(doy - 1, origin = "2000-01-01")
  )

ggplot(pred_by_year, aes(x = plot_date, y = fit, color = year, fill = year)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, color = NA) +
  geom_line(linewidth = 1) +
  scale_x_date(date_labels = "%b", date_breaks = "1 month") +
  labs(
    title = "Seasonal Activity by Year Across All Sites (95% CI)",
    x = "Month",
    y = "Predicted activity_min (typical site)"
  ) +
  theme_minimal()


## 90% activity dates on different years-------------------
# how to get 90% activity of that data?

















## Weather factors------------------------------------------
# maybe also light? 
# read weather data in
# make numbers with 0.05 accuracy or something weather pages say to do.


weather24 <- read.csv("data/2024/WeatherData2024night.csv")
weather25 <- read.csv("data/2025/WeatherData2025night.csv")
weather26 <- read.csv("data/2026/WeatherData2026night.csv")

# datetime 00
weather24 <- weather24 %>%
  mutate(datetime = parse_date_time(
    datetime,
    orders = c("ymd HMS", "ymd"),
    tz = "UTC"
  ))

weather25 <- weather25 %>%
  mutate(datetime = parse_date_time(
    datetime,
    orders = c("ymd HMS", "ymd"),
    tz = "UTC"
  ))

weather26 <- weather26 %>%
  mutate(datetime = parse_date_time(
    datetime,
    orders = c("ymd HMS", "ymd"),
    tz = "UTC"
  ))

# values more manageable
# round temperature to 2 decimal points 

weather24 <- weather24 %>%
  mutate(
    air_temperature_2m <- round(air_temperature_2m, 2),
    air_pressure_at_sea_level = round(air_pressure_at_sea_level, 1),
    cloud_area_fraction = round(cloud_area_fraction, 2),
    relative_humidity_2m = round(relative_humidity_2m, 2),
    precipitation_amount = round(precipitation_amount, 1),
    wind_speed_10m = round(wind_speed_10m, 1),
    wind_direction_10m = round(wind_direction_10m, 0)
  )

weather25 <- weather25 %>%
  mutate(
    air_temperature_2m <- round(air_temperature_2m, 2),
    air_pressure_at_sea_level = round(air_pressure_at_sea_level, 1),
    cloud_area_fraction = round(cloud_area_fraction, 2),
    relative_humidity_2m = round(relative_humidity_2m, 2),
    precipitation_amount = round(precipitation_amount, 1),
    wind_speed_10m = round(wind_speed_10m, 1),
    wind_direction_10m = round(wind_direction_10m, 0)
  )

weather26 <- weather26 %>%
  mutate(
    air_temperature_2m <- round(air_temperature_2m, 2),
    air_pressure_at_sea_level = round(air_pressure_at_sea_level, 1),
    cloud_area_fraction = round(cloud_area_fraction, 2),
    relative_humidity_2m = round(relative_humidity_2m, 2),
    precipitation_amount = round(precipitation_amount, 1),
    wind_speed_10m = round(wind_speed_10m, 1),
    wind_direction_10m = round(wind_direction_10m, 0)
  )

weather24<- weather24 %>% 
  rename(Site = name)

weather <- bind_rows(
  weather24,
  weather25,
  weather26
)
  
## Match the two datasets----------

# 1. Standardize hourly timestamp in Europe/Oslo and UTC

pnat_aligned <- pnat_hourly_full %>%
  mutate(
    Site = as.character(Site),
    # Build true Europe/Oslo timestamp from the Date column + hour column
    dt_oslo = make_datetime(
      year = year(DATE.12),
      month = month(DATE.12),
      day = day(DATE.12),
      hour = as.integer(hour),
      min = 0L,
      sec = 0L,
      tz = "Europe/Oslo"
    ),
    dt_utc = with_tz(dt_oslo, "UTC")
  ) %>%
  filter(!is.na(dt_oslo))

weather_aligned <- weather %>%
  mutate(
    Site = as.character(Site),
    dt_utc = floor_date(as.POSIXct(datetime, tz = "UTC"), "hour")
  ) %>%
  distinct(Site, dt_utc, .keep_all = TRUE)

dat_wx <- pnat_aligned %>%
  left_join(weather_aligned, by = c("Site", "dt_utc"), suffix = c("", "_wx")) %>%
  mutate(
    Site = factor(Site),
    doy = yday(dt_oslo),
    hour_oslo = hour(dt_oslo),
    present = as.numeric(activity_min > 0)
  ) %>%
  filter(!is.na(activity_min))

# Quick check: how many rows matched weather data?
# mean(!is.na(dat_wx$air_temperature_2m))  0.9877381

# Example with 3 weather variables + seasonality + hour + Site random effect
# Use k = 7 for doy given your partial-year windows; k = 24 (bs = "cc") for 24-hour cycle
library(mgcv)

# 1. Use bam() with discrete = TRUE and a fixed p (e.g. 1.52 from your earlier fit)
#    Also use s(hour_oslo, k = 8) instead of bs = "cc" if hour_oslo only covers partial hours
gam_wx_fast <- bam(
  activity_min ~
    s(doy, k = 7) +
    s(hour_oslo, k = 8) +
    s(air_temperature_2m, k = 5) +
    s(wind_speed_10m, k = 5) +
    precipitation_amount +
    s(Site, bs = "re"),
  data = dat_wx,
  family = Tweedie(p = 1.52, link = "log"),
  method = "fREML",
  discrete = TRUE,
  select = TRUE
)

summary(gam_wx_fast)


library(dplyr)
library(ggplot2)
library(mgcv)

ilink <- family(gam_wx_fast)$linkinv

# Reference values (medians for continuous predictors; first level for factors)
ref_doy  <- median(dat_wx$doy, na.rm = TRUE)
ref_hour <- median(dat_wx$hour_oslo, na.rm = TRUE)
ref_temp <- median(dat_wx$air_temperature_2m, na.rm = TRUE)
ref_wind <- median(dat_wx$wind_speed_10m, na.rm = TRUE)
ref_rain <- median(dat_wx$precipitation_amount, na.rm = TRUE)
ref_site <- levels(dat_wx$Site)[1]

# 1. Temperature curve (across 1st to 99th percentile of observed temp)
temp_seq <- seq(
  quantile(dat_wx$air_temperature_2m, 0.01, na.rm = TRUE),
  quantile(dat_wx$air_temperature_2m, 0.99, na.rm = TRUE),
  length.out = 100
)

grid_temp <- data.frame(
  doy = ref_doy,
  hour_oslo = ref_hour,
  air_temperature_2m = temp_seq,
  wind_speed_10m = ref_wind,
  precipitation_amount = ref_rain,
  Site = factor(ref_site, levels = levels(dat_wx$Site))
)

pred_temp <- predict(gam_wx_fast, newdata = grid_temp, type = "link", se.fit = TRUE, exclude = "s(Site)")
grid_temp <- grid_temp %>%
  mutate(
    fit = ilink(pred_temp$fit),
    lower = ilink(pred_temp$fit - 1.96 * pred_temp$se.fit),
    upper = ilink(pred_temp$fit + 1.96 * pred_temp$se.fit)
  )

ggplot(grid_temp, aes(x = air_temperature_2m, y = fit)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25, fill = "#0072B2") +
  geom_line(color = "#0072B2", linewidth = 1) +
  labs(
    title = "Effect of Air Temperature on Predicted Activity",
    x = "Air temperature at 2m (°C)",
    y = "Predicted activity_min (typical site)"
  ) +
  theme_minimal()

# 2. Wind speed curve (across 1st to 99th percentile of observed wind)
wind_seq <- seq(
  quantile(dat_wx$wind_speed_10m, 0.01, na.rm = TRUE),
  quantile(dat_wx$wind_speed_10m, 0.99, na.rm = TRUE),
  length.out = 100
)

grid_wind <- data.frame(
  doy = ref_doy,
  hour_oslo = ref_hour,
  air_temperature_2m = ref_temp,
  wind_speed_10m = wind_seq,
  precipitation_amount = ref_rain,
  Site = factor(ref_site, levels = levels(dat_wx$Site))
)

pred_wind <- predict(gam_wx_fast, newdata = grid_wind, type = "link", se.fit = TRUE, exclude = "s(Site)")
grid_wind <- grid_wind %>%
  mutate(
    fit = ilink(pred_wind$fit),
    lower = ilink(pred_wind$fit - 1.96 * pred_wind$se.fit),
    upper = ilink(pred_wind$fit + 1.96 * pred_wind$se.fit)
  )

ggplot(grid_wind, aes(x = wind_speed_10m, y = fit)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25, fill = "#E69F00") +
  geom_line(color = "#E69F00", linewidth = 1) +
  labs(
    title = "Effect of Wind Speed on Predicted Activity",
    x = "Wind speed at 10m (m/s)",
    y = "Predicted activity_min (typical site)"
  ) +
  theme_minimal()

## Temperature, wind speed, precipitation--------------

library(dplyr)
library(lubridate)

extra_wx <- c(
  "air_pressure_at_sea_level",
  "cloud_area_fraction",
  "relative_humidity_2m",
  "wind_direction_10m"
)

core_wx <- c("air_temperature_2m", "wind_speed_10m", "precipitation_amount")
all_wx <- c(core_wx, extra_wx)

dat_seasons <- dat_wx %>%
  mutate(
    season = case_when(
      month(dt_oslo) <= 5 ~ "Spring",
      (month(dt_oslo) == 8 & day(dt_oslo) >= 15) | month(dt_oslo) > 8 ~ "Autumn",
      TRUE ~ NA_character_
    ),
    season = factor(season, levels = c("Spring", "Autumn"))
  ) %>%
  filter(!is.na(season))

# 1. Summary stats (min, median, max, % NA, unique values) overall and by season
dat_seasons %>%
  group_by(season) %>%
  summarise(
    n_rows = n(),
    mean_activity = mean(activity_min, na.rm = TRUE),
    prop_zero = mean(activity_min == 0, na.rm = TRUE),
    across(
      all_of(all_wx),
      list(
        med = ~ median(.x, na.rm = TRUE),
        iqr = ~ IQR(.x, na.rm = TRUE),
        na_pct = ~ round(100 * mean(is.na(.x)), 1),
        n_uniq = ~ n_distinct(.x, na.rm = TRUE)
      ),
      .names = "{.col}__{.fn}"
    ),
    .groups = "drop"
  ) %>%
  print(width = Inf)

# 2. Check correlations among candidate weather variables (excluding wind_direction_10m)
cor_cand <- cor(
  dat_seasons[, c(core_wx, "air_pressure_at_sea_level", "cloud_area_fraction", "relative_humidity_2m")],
  use = "pairwise.complete.obs"
)
round(cor_cand, 2)

library(mgcv)

wx_cols_used <- c(
  "air_temperature_2m",
  "wind_speed_10m",
  "precipitation_amount",
  "air_pressure_at_sea_level",
  "cloud_area_fraction",
  "relative_humidity_2m"
)

dat_mod <- dat_seasons %>%
  filter(if_all(all_of(c("activity_min", "doy", "hour_oslo", "Site", wx_cols_used)), ~ !is.na(.x)))

bam_spring_autumn <- bam(
  activity_min ~
    season +
    s(hour_oslo, by = season, k = 8) +
    s(air_temperature_2m, by = season, k = 5) +
    s(wind_speed_10m, by = season, k = 5) +
    s(air_pressure_at_sea_level, by = season, k = 5) +
    s(cloud_area_fraction, by = season, k = 5) +
    s(relative_humidity_2m, by = season, k = 5) +
    precipitation_amount +
    s(Site, bs = "re"),
  data = dat_mod,
  family = Tweedie(p = 1.52, link = "log"),
  method = "fREML",
  discrete = TRUE,
  select = TRUE
)

summary(bam_spring_autumn)


ilink <- family(bam_spring_autumn)$linkinv
ref_hour <- median(dat_mod$hour_oslo, na.rm = TRUE)
ref_site <- levels(dat_mod$Site)[1]

# Overall medians for non-plotted predictors
meds <- lapply(dat_mod[, wx_cols_used], median, na.rm = TRUE)

plot_season_weather <- function(var_name, x_label, fill_col_map, col_col_map) {
  vals <- dat_mod[[var_name]]
  x_seq <- seq(
    quantile(vals, 0.01, na.rm = TRUE),
    quantile(vals, 0.99, na.rm = TRUE),
    length.out = 100
  )
  
  grid_df <- expand.grid(
    season = levels(dat_mod$season),
    x_val = x_seq,
    stringsAsFactors = FALSE
  ) %>%
    mutate(
      season = factor(season, levels = levels(dat_mod$season)),
      hour_oslo = ref_hour,
      Site = factor(ref_site, levels = levels(dat_mod$Site))
    )
  
  for (nm in wx_cols_used) {
    grid_df[[nm]] <- if (nm == var_name) grid_df$x_val else meds[[nm]]
  }
  
  pr <- predict(
    bam_spring_autumn,
    newdata = grid_df,
    type = "link",
    se.fit = TRUE,
    exclude = "s(Site)"
  )
  
  grid_df <- grid_df %>%
    mutate(
      fit = ilink(pr$fit),
      lower = ilink(pr$fit - 1.96 * pr$se.fit),
      upper = ilink(pr$fit + 1.96 * pr$se.fit)
    )
  
  ggplot(grid_df, aes(x = x_val, y = fit, color = season, fill = season)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, color = NA) +
    geom_line(linewidth = 1) +
    scale_color_manual(values = col_col_map) +
    scale_fill_manual(values = fill_col_map) +
    labs(
      title = paste("Spring vs. Autumn Effect:", x_label),
      x = x_label,
      y = "Predicted activity_min (typical site)",
      color = "Period",
      fill = "Period"
    ) +
    theme_minimal()
}

pal <- c("Spring" = "#009E73", "Autumn" = "#D55E00")

plot_season_weather("air_temperature_2m", "Air temperature at 2m (°C)", pal, pal)
plot_season_weather("wind_speed_10m", "Wind speed at 10m (m/s)", pal, pal)
plot_season_weather("relative_humidity_2m", "Relative humidity (%)", pal, pal)
plot_season_weather("cloud_area_fraction", "Cloud area fraction", pal, pal)
plot_season_weather("air_pressure_at_sea_level", "Sea-level air pressure (hPa)", pal, pal)


summary(bam_spring_autumn)$dev.expl
gam.check(bam_spring_autumn)

# Optional leaner model dropping non-significant precipitation_amount
bam_sa_lean <- bam(
  activity_min ~
    season +
    s(hour_oslo, by = season, k = 8) +
    s(air_temperature_2m, by = season, k = 5) +
    s(wind_speed_10m, by = season, k = 5) +
    s(air_pressure_at_sea_level, by = season, k = 5) +
    s(cloud_area_fraction, by = season, k = 5) +
    s(relative_humidity_2m, by = season, k = 5) +
    s(Site, bs = "re"),
  data = dat_mod,
  family = Tweedie(p = 1.52, link = "log"),
  method = "fREML",
  discrete = TRUE,
  select = TRUE
)

AIC(bam_spring_autumn, bam_sa_lean)
summary(bam_sa_lean)$dev.expl

library(patchwork)

p_temp  <- plot_season_weather("air_temperature_2m", "Air temperature at 2m (°C)", pal, pal)
p_wind  <- plot_season_weather("wind_speed_10m", "Wind speed at 10m (m/s)", pal, pal)
p_pres  <- plot_season_weather("air_pressure_at_sea_level", "Sea-level pressure (hPa)", pal, pal)
p_hum   <- plot_season_weather("relative_humidity_2m", "Relative humidity (%)", pal, pal)
p_cloud <- plot_season_weather("cloud_area_fraction", "Cloud area fraction", pal, pal)

(p_temp | p_wind) /
  (p_pres | p_hum) /
  (p_cloud | plot_spacer())

## season specific-------------

ilink <- family(bam_spring_autumn)$linkinv
ref_site <- levels(dat_mod$Site)[1]

# Season-specific medians for holding non-plotted predictors at typical seasonal values
season_meds <- dat_mod %>%
  group_by(season) %>%
  summarise(
    hour_oslo = median(hour_oslo, na.rm = TRUE),
    across(all_of(wx_cols_used), ~ median(.x, na.rm = TRUE)),
    .groups = "drop"
  )

plot_season_weather_free <- function(var_name, x_label, pal) {
  # Build a prediction grid clipped to each season's own 1st–99th percentile
  grid_df <- dat_mod %>%
    group_by(season) %>%
    summarise(
      xmin = quantile(.data[[var_name]], 0.01, na.rm = TRUE),
      xmax = quantile(.data[[var_name]], 0.99, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    rowwise() %>%
    do({
      data.frame(
        season = .$season,
        x_val = seq(.$xmin, .$xmax, length.out = 100),
        stringsAsFactors = FALSE
      )
    }) %>%
    ungroup() %>%
    mutate(
      season = factor(season, levels = levels(dat_mod$season)),
      Site = factor(ref_site, levels = levels(dat_mod$Site))
    ) %>%
    left_join(season_meds, by = "season")
  
  # Overwrite the focal predictor with its season-specific sequence
  grid_df[[var_name]] <- grid_df$x_val
  
  pr <- predict(
    bam_spring_autumn,
    newdata = grid_df,
    type = "link",
    se.fit = TRUE,
    exclude = "s(Site)"
  )
  
  grid_df <- grid_df %>%
    mutate(
      fit = ilink(pr$fit),
      lower = ilink(pr$fit - 1.96 * pr$se.fit),
      upper = ilink(pr$fit + 1.96 * pr$se.fit)
    )
  
  ggplot(grid_df, aes(x = x_val, y = fit, color = season, fill = season)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25, color = NA) +
    geom_line(linewidth = 1) +
    facet_wrap(~ season, scales = "free") +
    scale_color_manual(values = pal, guide = "none") +
    scale_fill_manual(values = pal, guide = "none") +
    labs(
      title = x_label,
      x = x_label,
      y = "Predicted activity_min"
    ) +
    theme_minimal()
}

pal <- c("Spring" = "#009E73", "Autumn" = "#D55E00")

p_temp  <- plot_season_weather_free("air_temperature_2m", "Air temperature at 2m (°C)", pal)
p_wind  <- plot_season_weather_free("wind_speed_10m", "Wind speed at 10m (m/s)", pal)
p_pres  <- plot_season_weather_free("air_pressure_at_sea_level", "Sea-level pressure (hPa)", pal)
p_hum   <- plot_season_weather_free("relative_humidity_2m", "Relative humidity (%)", pal)
p_cloud <- plot_season_weather_free("cloud_area_fraction", "Cloud area fraction", pal)

# Print individually so each Spring/Autumn pair is large and legible
p_temp
p_wind
p_pres
p_hum
p_cloud

library(dplyr)
library(ggplot2)
library(mgcv)

ilink <- family(bam_spring_autumn)$linkinv
ref_site <- levels(dat_mod$Site)[1]

season_meds <- dat_mod %>%
  group_by(season) %>%
  summarise(
    hour_oslo = median(hour_oslo, na.rm = TRUE),
    across(all_of(wx_cols_used), ~ median(.x, na.rm = TRUE)),
    .groups = "drop"
  )

plot_season_weather_free <- function(var_name, x_label, pal, zero_min = FALSE) {
  grid_df <- dat_mod %>%
    group_by(season) %>%
    summarise(
      xmin = if (zero_min) 0 else quantile(.data[[var_name]], 0.01, na.rm = TRUE),
      xmax = quantile(.data[[var_name]], 0.99, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    rowwise() %>%
    do({
      data.frame(
        season = .$season,
        x_val = seq(.$xmin, max(.$xmax, .$xmin + 0.1), length.out = 100),
        stringsAsFactors = FALSE
      )
    }) %>%
    ungroup() %>%
    mutate(
      season = factor(season, levels = levels(dat_mod$season)),
      Site = factor(ref_site, levels = levels(dat_mod$Site))
    ) %>%
    left_join(season_meds, by = "season")
  
  grid_df[[var_name]] <- grid_df$x_val
  
  pr <- predict(
    bam_spring_autumn,
    newdata = grid_df,
    type = "link",
    se.fit = TRUE,
    exclude = "s(Site)"
  )
  
  grid_df <- grid_df %>%
    mutate(
      fit = ilink(pr$fit),
      lower = ilink(pr$fit - 1.96 * pr$se.fit),
      upper = ilink(pr$fit + 1.96 * pr$se.fit)
    )
  
  ggplot(grid_df, aes(x = x_val, y = fit, color = season, fill = season)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25, color = NA) +
    geom_line(linewidth = 1) +
    facet_wrap(~ season, scales = "free") +
    scale_color_manual(values = pal, guide = "none") +
    scale_fill_manual(values = pal, guide = "none") +
    labs(
      title = x_label,
      x = x_label,
      y = "Predicted activity_min"
    ) +
    theme_minimal()
}

pal <- c("Spring" = "#009E73", "Autumn" = "#D55E00")

p_rain <- plot_season_weather_free("precipitation_amount", "Precipitation amount (mm)", pal, zero_min = TRUE)
p_rain

fit_one_season <- function(season_name) {
  df_s <- dat_mod %>%
    filter(season == season_name) %>%
    droplevels()
  
  bam(
    activity_min ~
      s(hour_oslo, k = 8) +
      s(air_temperature_2m, k = 5) +
      s(wind_speed_10m, k = 5) +
      s(air_pressure_at_sea_level, k = 5) +
      s(cloud_area_fraction, k = 5) +
      s(relative_humidity_2m, k = 5) +
      precipitation_amount +
      s(Site, bs = "re"),
    data = df_s,
    family = Tweedie(p = 1.52, link = "log"),
    method = "fREML",
    discrete = TRUE,
    select = TRUE
  )
}

bam_spring <- fit_one_season("Spring")
bam_autumn <- fit_one_season("Autumn")

summary(bam_spring)
summary(bam_autumn)

## separate models


wx_six <- c(
  "air_temperature_2m",
  "wind_speed_10m",
  "air_pressure_at_sea_level",
  "cloud_area_fraction",
  "relative_humidity_2m",
  "precipitation_amount"
)

plot_single_season_var <- function(mod, df_season, season_label, var_name, x_label, color_hex, zero_min = FALSE) {
  ilink <- family(mod)$linkinv
  ref_site <- levels(df_season$Site)[1]
  ref_hour <- median(df_season$hour_oslo, na.rm = TRUE)
  
  # Medians for all 6 weather variables within this season
  meds <- lapply(df_season[, wx_six, drop = FALSE], median, na.rm = TRUE)
  
  x_vals <- df_season[[var_name]]
  xmin <- if (zero_min) 0 else quantile(x_vals, 0.01, na.rm = TRUE)
  xmax <- quantile(x_vals, 0.99, na.rm = TRUE)
  x_seq <- seq(xmin, max(xmax, xmin + 0.1), length.out = 100)
  
  grid_df <- data.frame(
    hour_oslo = ref_hour,
    Site = factor(ref_site, levels = levels(df_season$Site)),
    x_val = x_seq,
    stringsAsFactors = FALSE
  )
  
  for (nm in wx_six) {
    grid_df[[nm]] <- if (nm == var_name) grid_df$x_val else meds[[nm]]
  }
  
  pr <- predict(
    mod,
    newdata = grid_df,
    type = "link",
    se.fit = TRUE,
    exclude = "s(Site)"
  )
  
  grid_df <- grid_df %>%
    mutate(
      season = season_label,
      fit = ilink(pr$fit),
      lower = ilink(pr$fit - 1.96 * pr$se.fit),
      upper = ilink(pr$fit + 1.96 * pr$se.fit)
    )
  
  ggplot(grid_df, aes(x = x_val, y = fit)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25, fill = color_hex) +
    geom_line(color = color_hex, linewidth = 1) +
    labs(
      title = paste0(season_label, ": ", x_label),
      x = x_label,
      y = "Predicted activity_min"
    ) +
    theme_minimal()
}

df_spring <- dat_mod %>% filter(season == "Spring") %>% droplevels()
df_autumn <- dat_mod %>% filter(season == "Autumn") %>% droplevels()

var_specs <- list(
  list(var = "air_temperature_2m",     label = "Air temperature at 2m (°C)", zero_min = FALSE),
  list(var = "wind_speed_10m",         label = "Wind speed at 10m (m/s)",    zero_min = FALSE),
  list(var = "air_pressure_at_sea_level",label = "Sea-level pressure (hPa)",   zero_min = FALSE),
  list(var = "cloud_area_fraction",    label = "Cloud area fraction",        zero_min = FALSE),
  list(var = "relative_humidity_2m",   label = "Relative humidity (%)",      zero_min = FALSE),
  list(var = "precipitation_amount",   label = "Precipitation amount (mm)",  zero_min = TRUE)
)

col_spring <- "#009E73"
col_autumn <- "#D55E00"

paired_plots <- lapply(var_specs, function(sp) {
  p_sp <- plot_single_season_var(
    bam_spring, df_spring, "Spring", sp$var, sp$label, col_spring, zero_min = sp$zero_min
  )
  p_au <- plot_single_season_var(
    bam_autumn, df_autumn, "Autumn", sp$var, sp$label, col_autumn, zero_min = sp$zero_min
  )
  p_sp | p_au
})

names(paired_plots) <- sapply(var_specs, function(sp) sp$var)

# Print each variable's Spring (left) vs. Autumn (right) pair
paired_plots$air_temperature_2m
paired_plots$wind_speed_10m
paired_plots$air_pressure_at_sea_level
paired_plots$cloud_area_fraction
paired_plots$relative_humidity_2m
paired_plots$precipitation_amount

library(dplyr)
library(mgcv)

wx_four <- c(
  "air_temperature_2m",
  "wind_speed_10m",
  "air_pressure_at_sea_level",
  "precipitation_amount"
)

fit_one_season_4wx <- function(season_name) {
  df_s <- dat_seasons %>%
    filter(
      season == season_name,
      if_all(all_of(c("activity_min", "hour_oslo", "Site", wx_four)), ~ !is.na(.x))
    ) %>%
    droplevels()
  
  bam(
    activity_min ~
      s(hour_oslo, k = 8) +
      s(air_temperature_2m, k = 5) +
      s(wind_speed_10m, k = 5) +
      s(air_pressure_at_sea_level, k = 5) +
      precipitation_amount +
      s(Site, bs = "re"),
    data = df_s,
    family = Tweedie(p = 1.52, link = "log"),
    method = "fREML",
    discrete = TRUE,
    select = TRUE
  )
}

df_spring_4 <- dat_seasons %>%
  filter(season == "Spring", if_all(all_of(c("activity_min", "hour_oslo", "Site", wx_four)), ~ !is.na(.x))) %>%
  droplevels()

df_autumn_4 <- dat_seasons %>%
  filter(season == "Autumn", if_all(all_of(c("activity_min", "hour_oslo", "Site", wx_four)), ~ !is.na(.x))) %>%
  droplevels()

bam_spring_4 <- fit_one_season_4wx("Spring")
bam_autumn_4 <- fit_one_season_4wx("Autumn")

summary(bam_spring_4)
summary(bam_autumn_4)

library(ggplot2)
library(patchwork)

plot_single_season_4wx <- function(mod, df_season, season_label, var_name, x_label, color_hex, zero_min = FALSE) {
  ilink <- family(mod)$linkinv
  ref_site <- levels(df_season$Site)[1]
  ref_hour <- median(df_season$hour_oslo, na.rm = TRUE)
  
  meds <- lapply(df_season[, wx_four, drop = FALSE], median, na.rm = TRUE)
  
  x_vals <- df_season[[var_name]]
  xmin <- if (zero_min) 0 else quantile(x_vals, 0.01, na.rm = TRUE)
  xmax <- quantile(x_vals, 0.99, na.rm = TRUE)
  x_seq <- seq(xmin, max(xmax, xmin + 0.1), length.out = 100)
  
  grid_df <- data.frame(
    hour_oslo = ref_hour,
    Site = factor(ref_site, levels = levels(df_season$Site)),
    x_val = x_seq,
    stringsAsFactors = FALSE
  )
  
  for (nm in wx_four) {
    grid_df[[nm]] <- if (nm == var_name) grid_df$x_val else meds[[nm]]
  }
  
  pr <- predict(
    mod,
    newdata = grid_df,
    type = "link",
    se.fit = TRUE,
    exclude = "s(Site)"
  )
  
  grid_df <- grid_df %>%
    mutate(
      fit = ilink(pr$fit),
      lower = ilink(pr$fit - 1.96 * pr$se.fit),
      upper = ilink(pr$fit + 1.96 * pr$se.fit)
    )
  
  ggplot(grid_df, aes(x = x_val, y = fit)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25, fill = color_hex) +
    geom_line(color = color_hex, linewidth = 1) +
    labs(
      title = paste0(season_label, ": ", x_label),
      x = x_label,
      y = "Predicted activity_min"
    ) +
    theme_minimal()
}

var_specs_4 <- list(
  list(var = "air_temperature_2m",      label = "Air temperature at 2m (°C)", zero_min = FALSE),
  list(var = "wind_speed_10m",          label = "Wind speed at 10m (m/s)",    zero_min = FALSE),
  list(var = "air_pressure_at_sea_level", label = "Sea-level pressure (hPa)",   zero_min = FALSE),
  list(var = "precipitation_amount",    label = "Precipitation amount (mm)",  zero_min = TRUE)
)

paired_plots_4 <- lapply(var_specs_4, function(sp) {
  p_sp <- plot_single_season_4wx(
    bam_spring_4, df_spring_4, "Spring", sp$var, sp$label, "#009E73", zero_min = sp$zero_min
  )
  p_au <- plot_single_season_4wx(
    bam_autumn_4, df_autumn_4, "Autumn", sp$var, sp$label, "#D55E00", zero_min = sp$zero_min
  )
  p_sp | p_au
})

names(paired_plots_4) <- sapply(var_specs_4, function(sp) sp$var)

paired_plots_4$air_temperature_2m
paired_plots_4$wind_speed_10m
paired_plots_4$air_pressure_at_sea_level
paired_plots_4$precipitation_amount

library(ggplot2)
library(patchwork)

# Helper to format left (Spring) and right (Autumn) panels in a row
make_row <- function(pair_plot, show_y_left = TRUE) {
  p_left <- pair_plot[[1]] +
    labs(title = sub("^Spring:\\s*", "", pair_plot[[1]]$labels$title)) +
    theme(plot.title = element_text(size = 11, face = "bold"))
  
  p_right <- pair_plot[[2]] +
    labs(
      title = sub("^Autumn:\\s*", "", pair_plot[[2]]$labels$title),
      y = NULL
    ) +
    theme(plot.title = element_text(size = 11, face = "bold"))
  
  if (!show_y_left) {
    p_left <- p_left + labs(y = NULL)
  }
  
  p_left | p_right
}

fig_4x2 <- (
  make_row(paired_plots_4$air_temperature_2m,      show_y_left = TRUE) /
    make_row(paired_plots_4$wind_speed_10m,          show_y_left = TRUE) /
    make_row(paired_plots_4$air_pressure_at_sea_level, show_y_left = TRUE) /
    make_row(paired_plots_4$precipitation_amount,    show_y_left = TRUE)
) +
  plot_annotation(
    title = "Nathusius' Pipistrelle Predicted Activity Across Weather Predictors",
    subtitle = "Left: Spring (through June, green) | Right: Autumn (mid-August onward, orange) — free y-axes",
    caption = "Ribbons show 95% CIs at a typical site (s(Site) excluded) with other predictors at seasonal medians.",
    theme = theme(
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 11, color = "grey30"),
      plot.caption = element_text(size = 9, color = "grey40")
    )
  )

fig_4x2

# year as fixed factor

library(dplyr)
library(lubridate)
library(mgcv)

df_spring_4 <- df_spring_4 %>%
  mutate(year_f = factor(year(dt_oslo))) %>%
  droplevels()

df_autumn_4 <- df_autumn_4 %>%
  mutate(year_f = factor(year(dt_oslo))) %>%
  droplevels()

bam_spring_yr <- bam(
  activity_min ~
    year_f +
    s(hour_oslo, k = 8) +
    s(air_temperature_2m, k = 5) +
    s(wind_speed_10m, k = 5) +
    s(air_pressure_at_sea_level, k = 5) +
    precipitation_amount +
    s(Site, bs = "re"),
  data = df_spring_4,
  family = Tweedie(p = 1.52, link = "log"),
  method = "fREML",
  discrete = TRUE,
  select = TRUE
)

bam_autumn_yr <- bam(
  activity_min ~
    year_f +
    s(hour_oslo, k = 8) +
    s(air_temperature_2m, k = 5) +
    s(wind_speed_10m, k = 5) +
    s(air_pressure_at_sea_level, k = 5) +
    precipitation_amount +
    s(Site, bs = "re"),
  data = df_autumn_4,
  family = Tweedie(p = 1.52, link = "log"),
  method = "fREML",
  discrete = TRUE,
  select = TRUE
)

summary(bam_spring_yr)
summary(bam_autumn_yr)
AIC(bam_spring_4, bam_spring_yr)
AIC(bam_autumn_4, bam_autumn_yr)

library(dplyr)
library(ggplot2)
library(mgcv)
library(patchwork)

plot_single_season_yr <- function(mod, df_season, season_label, var_name, x_label, color_hex, zero_min = FALSE) {
  ilink <- family(mod)$linkinv
  ref_site <- levels(df_season$Site)[1]
  ref_year <- levels(df_season$year_f)[1]
  ref_hour <- median(df_season$hour_oslo, na.rm = TRUE)
  
  meds <- lapply(df_season[, wx_four, drop = FALSE], median, na.rm = TRUE)
  
  x_vals <- df_season[[var_name]]
  xmin <- if (zero_min) 0 else quantile(x_vals, 0.01, na.rm = TRUE)
  xmax <- quantile(x_vals, 0.99, na.rm = TRUE)
  x_seq <- seq(xmin, max(xmax, xmin + 0.1), length.out = 100)
  
  grid_df <- data.frame(
    hour_oslo = ref_hour,
    Site = factor(ref_site, levels = levels(df_season$Site)),
    year_f = factor(ref_year, levels = levels(df_season$year_f)),
    x_val = x_seq,
    stringsAsFactors = FALSE
  )
  
  for (nm in wx_four) {
    grid_df[[nm]] <- if (nm == var_name) grid_df$x_val else meds[[nm]]
  }
  
  pr <- predict(
    mod,
    newdata = grid_df,
    type = "link",
    se.fit = TRUE,
    exclude = "s(Site)"
  )
  
  grid_df <- grid_df %>%
    mutate(
      fit = ilink(pr$fit),
      lower = ilink(pr$fit - 1.96 * pr$se.fit),
      upper = ilink(pr$fit + 1.96 * pr$se.fit)
    )
  
  ggplot(grid_df, aes(x = x_val, y = fit)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25, fill = color_hex) +
    geom_line(color = color_hex, linewidth = 1) +
    labs(
      title = paste0(season_label),
      x = x_label,
      y = "Predicted activity (min/h)"
    ) +
    theme_minimal()
}

var_specs_4 <- list(
  list(var = "air_temperature_2m",      label = "Air temperature (°C)", zero_min = FALSE),
  list(var = "wind_speed_10m",          label = "Wind speed (m/s)",    zero_min = FALSE),
  list(var = "air_pressure_at_sea_level", label = "Air pressure (hPa)",   zero_min = FALSE),
  list(var = "precipitation_amount",    label = "Precipitation (mm)",  zero_min = TRUE)
)

paired_plots_yr <- lapply(var_specs_4, function(sp) {
  p_sp <- plot_single_season_yr(
    bam_spring_yr, df_spring_4, "Spring", sp$var, sp$label, "#009E73", zero_min = sp$zero_min
  )
  p_au <- plot_single_season_yr(
    bam_autumn_yr, df_autumn_4, "Autumn", sp$var, sp$label, "#D55E00", zero_min = sp$zero_min
  )
  p_sp | p_au
})

names(paired_plots_yr) <- sapply(var_specs_4, function(sp) sp$var)

paired_plots_yr$air_temperature_2m
paired_plots_yr$wind_speed_10m
paired_plots_yr$air_pressure_at_sea_level
paired_plots_yr$precipitation_amount

library(ggplot2)
library(patchwork)

# Extract Spring (left) and Autumn (right) panels, removing all subplot titles and y labels
clean_pair <- function(pair_plot, top_row = FALSE) {
  p_sp <- pair_plot[[1]] +
    labs(
      title = if (top_row) "Spring" else NULL,
      y = NULL
    ) +
    theme(
      plot.title = element_text(size = 13, face = "bold", hjust = 0.5)
    )
  
  p_au <- pair_plot[[2]] +
    labs(
      title = if (top_row) "Autumn" else NULL,
      y = NULL
    ) +
    theme(
      plot.title = element_text(size = 13, face = "bold", hjust = 0.5)
    )
  
  p_sp | p_au
}

grid_4x2 <- (
  clean_pair(paired_plots_yr$air_temperature_2m,      top_row = TRUE) /
    clean_pair(paired_plots_yr$wind_speed_10m,          top_row = FALSE) /
    clean_pair(paired_plots_yr$air_pressure_at_sea_level, top_row = FALSE) /
    clean_pair(paired_plots_yr$precipitation_amount,    top_row = FALSE)
)

# Dedicated vertical y-axis title spanning all 4 rows on the left
y_title_panel <- ggplot() +
  annotate(
    "text",
    x = 0.5,
    y = 0.5,
    label = "Predicted activity (min/h)",
    angle = 90,
    size = 4.2
  ) +
  theme_void()

final_4x2 <- (y_title_panel | grid_4x2) +
  plot_layout(widths = c(0.04, 1))

final_4x2

## Wind----------------------------------------

# make wind plot- the wind at night usually and then next to it the wind bats use to fly.

library(dplyr)
library(ggplot2)
library(patchwork)

# 16 compass sectors (22.5 degrees each, centered on 0 = N, 22.5 = NNE, ..., 337.5 = NNW)
library(dplyr)
library(ggplot2)
library(patchwork)

dir_labels <- c(
  "N", "NNE", "NE", "ENE",
  "E", "ESE", "SE", "SSE",
  "S", "SSW", "SW", "WSW",
  "W", "WNW", "NW", "NNW"
)

wind_rate_df <- dat_seasons %>%
  filter(!is.na(wind_direction_10m), !is.na(activity_min)) %>%
  mutate(
    dir_shifted = (wind_direction_10m + 11.25) %% 360,
    sector_idx = floor(dir_shifted / 22.5) + 1,
    sector = factor(dir_labels[sector_idx], levels = dir_labels),
    sector_deg = (sector_idx - 1) * 22.5
  ) %>%
  group_by(season, sector, sector_deg) %>%
  summarise(
    n_hours = n(),
    mean_activity = mean(activity_min, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(season) %>%
  mutate(
    pct_hours = 100 * n_hours / sum(n_hours),
    scale_factor = max(pct_hours, na.rm = TRUE) / max(mean_activity, na.rm = TRUE),
    mean_activity_scaled = mean_activity * scale_factor
  ) %>%
  ungroup()

# plot

make_wind_rate_rose <- function(
    df_sub,
    season_name,
    bar_fill,
    line_col,
    bar_label = "Wind hours (%)",
    line_label = "Mean activity (min/hr)"
) {
  df_ord <- df_sub %>% arrange(sector_deg)
  
  # Close the periodic loop at 360 degrees (identical to 0 degrees / N)
  x_knots <- c(df_ord$sector_deg, 360)
  y_knots <- c(df_ord$mean_activity_scaled, df_ord$mean_activity_scaled[1])
  
  sp <- spline(x = x_knots, y = y_knots, n = 361, method = "periodic")
  smooth_df <- data.frame(
    sector_deg = sp$x,
    mean_activity_scaled = pmax(sp$y, 0),
    series = line_label,
    stringsAsFactors = FALSE
  )
  
  bars_df <- df_sub %>%
    mutate(series = bar_label)
  
  max_r <- max(c(df_sub$pct_hours, smooth_df$mean_activity_scaled), na.rm = TRUE) * 1.12
  peak_rate <- max(df_sub$mean_activity, na.rm = TRUE)
  
  ggplot() +
    geom_col(
      data = bars_df,
      aes(x = sector_deg, y = pct_hours, fill = series),
      width = 20,
      alpha = 0.35,
      color = "white",
      linewidth = 0.3
    ) +
    geom_path(
      data = smooth_df,
      aes(x = sector_deg, y = mean_activity_scaled, color = series),
      linewidth = 1.15
    ) +
    geom_point(
      data = df_sub,
      aes(x = sector_deg, y = mean_activity_scaled),
      color = line_col,
      size = 2
    ) +
   # geom_text(
   #   data = df_sub %>% filter(mean_activity >= quantile(mean_activity, 0.75, na.rm = TRUE)),
    #  aes(x = sector_deg, y = mean_activity_scaled, label = round(mean_activity, 2)),
   #   color = line_col,
   #   size = 2.6,
   #   vjust = -0.6
  #  ) +
    scale_fill_manual(
      name = NULL,
      values = setNames(bar_fill, bar_label)
    ) +
    scale_color_manual(
      name = NULL,
      values = setNames(line_col, line_label)
    ) +
    coord_polar(start = 0) +
    scale_x_continuous(
      limits = c(0, 360),
      breaks = seq(0, 337.5, by = 22.5),
      labels = dir_labels
    ) +
    scale_y_continuous(limits = c(0, max_r)) +
    labs(
      title = season_name,
      subtitle = sprintf("Peak mean activity = %.2f min/hr", peak_rate),
      x = NULL,
      y = "Wind share (%)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 12),
      plot.subtitle = element_text(size = 8.5, color = "grey35"),
      axis.text.x = element_text(size = 8.5, face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

p_rate_spring <- make_wind_rate_rose(
  wind_rate_df %>% filter(season == "Spring"),
  "Spring",
  bar_fill = "#7FBC8C",
  line_col = "#006D5B",
  bar_label = "Spring wind hours (%)",
  line_label = "Spring mean activity (min/hr)"
)

p_rate_autumn <- make_wind_rate_rose(
  wind_rate_df %>% filter(season == "Autumn"),
  "Autumn",
  bar_fill = "#E69F66",
  line_col = "#B23A00",
  bar_label = "Autumn wind hours (%)",
  line_label = "Autumn mean activity (min/hr)"
)

(p_rate_spring | p_rate_autumn) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")



## only for coastal data------------------------------

# align weather

pnat_aligned_c <- pnat_hourly_full_c %>%
  mutate(
    Site = as.character(Site),
    # Build true Europe/Oslo timestamp from the Date column + hour column
    dt_oslo = make_datetime(
      year = year(DATE.12),
      month = month(DATE.12),
      day = day(DATE.12),
      hour = as.integer(hour),
      min = 0L,
      sec = 0L,
      tz = "Europe/Oslo"
    ),
    dt_utc = with_tz(dt_oslo, "UTC")
  ) %>%
  filter(!is.na(dt_oslo))

weather_aligned <- weather %>%
  mutate(
    Site = as.character(Site),
    dt_utc = floor_date(as.POSIXct(datetime, tz = "UTC"), "hour")
  ) %>%
  distinct(Site, dt_utc, .keep_all = TRUE)

dat_wxc <- pnat_aligned_c %>%
  left_join(weather_aligned, by = c("Site", "dt_utc"), suffix = c("", "_wx")) %>%
  mutate(
    Site = factor(Site),
    doy = yday(dt_oslo),
    hour_oslo = hour(dt_oslo),
    present = as.numeric(activity_min > 0)
  ) %>%
  filter(!is.na(activity_min))

dat_seasons_c <- dat_wxc %>%
  mutate(
    season = case_when(
      month(dt_oslo) <= 5 ~ "Spring",
      (month(dt_oslo) == 8 & day(dt_oslo) >= 15) | month(dt_oslo) > 8 ~ "Autumn",
      TRUE ~ NA_character_
    ),
    season = factor(season, levels = c("Spring", "Autumn"))
  ) %>%
  filter(!is.na(season))


dir_labels <- c(
  "N", "NNE", "NE", "ENE",
  "E", "ESE", "SE", "SSE",
  "S", "SSW", "SW", "WSW",
  "W", "WNW", "NW", "NNW"
)

wind_rate_df_c <- dat_seasons_c %>%
  filter(!is.na(wind_direction_10m), !is.na(activity_min)) %>%
  mutate(
    dir_shifted = (wind_direction_10m + 11.25) %% 360,
    sector_idx = floor(dir_shifted / 22.5) + 1,
    sector = factor(dir_labels[sector_idx], levels = dir_labels),
    sector_deg = (sector_idx - 1) * 22.5
  ) %>%
  group_by(season, sector, sector_deg) %>%
  summarise(
    n_hours = n(),
    mean_activity = mean(activity_min, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(season) %>%
  mutate(
    pct_hours = 100 * n_hours / sum(n_hours),
    scale_factor = max(pct_hours, na.rm = TRUE) / max(mean_activity, na.rm = TRUE),
    mean_activity_scaled = mean_activity * scale_factor
  ) %>%
  ungroup()

# plot

make_wind_rate_rose <- function(
    df_sub,
    season_name,
    bar_fill,
    line_col,
    bar_label = "Wind hours (%)",
    line_label = "Mean activity (min/hr)"
) {
  df_ord <- df_sub %>% arrange(sector_deg)
  
  # Close the periodic loop at 360 degrees (identical to 0 degrees / N)
  x_knots <- c(df_ord$sector_deg, 360)
  y_knots <- c(df_ord$mean_activity_scaled, df_ord$mean_activity_scaled[1])
  
  sp <- spline(x = x_knots, y = y_knots, n = 361, method = "periodic")
  smooth_df <- data.frame(
    sector_deg = sp$x,
    mean_activity_scaled = pmax(sp$y, 0),
    series = line_label,
    stringsAsFactors = FALSE
  )
  
  bars_df <- df_sub %>%
    mutate(series = bar_label)
  
  max_r <- max(c(df_sub$pct_hours, smooth_df$mean_activity_scaled), na.rm = TRUE) * 1.12
  peak_rate <- max(df_sub$mean_activity, na.rm = TRUE)
  
  ggplot() +
    geom_col(
      data = bars_df,
      aes(x = sector_deg, y = pct_hours, fill = series),
      width = 20,
      alpha = 0.35,
      color = "white",
      linewidth = 0.3
    ) +
    geom_path(
      data = smooth_df,
      aes(x = sector_deg, y = mean_activity_scaled, color = series),
      linewidth = 1.15
    ) +
    geom_point(
      data = df_sub,
      aes(x = sector_deg, y = mean_activity_scaled),
      color = line_col,
      size = 2
    ) +
    # geom_text(
    #   data = df_sub %>% filter(mean_activity >= quantile(mean_activity, 0.75, na.rm = TRUE)),
    #  aes(x = sector_deg, y = mean_activity_scaled, label = round(mean_activity, 2)),
    #   color = line_col,
    #   size = 2.6,
    #   vjust = -0.6
    #  ) +
    scale_fill_manual(
      name = NULL,
      values = setNames(bar_fill, bar_label)
    ) +
    scale_color_manual(
      name = NULL,
      values = setNames(line_col, line_label)
    ) +
    coord_polar(start = 0) +
    scale_x_continuous(
      limits = c(0, 360),
      breaks = seq(0, 337.5, by = 22.5),
      labels = dir_labels
    ) +
    scale_y_continuous(limits = c(0, max_r)) +
    labs(
      title = season_name,
      subtitle = sprintf("Peak mean activity = %.2f min/hr", peak_rate),
      x = NULL,
      y = "Wind share (%)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 12),
      plot.subtitle = element_text(size = 8.5, color = "grey35"),
      axis.text.x = element_text(size = 8.5, face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

p_rate_spring_c <- make_wind_rate_rose(
  wind_rate_df_c %>% filter(season == "Spring"),
  "Spring",
  bar_fill = "#7FBC8C",
  line_col = "#006D5B",
  bar_label = "Spring wind hours (%)",
  line_label = "Spring mean activity (min/hr)"
)

p_rate_autumn_c <- make_wind_rate_rose(
  wind_rate_df_c %>% filter(season == "Autumn"),
  "Autumn",
  bar_fill = "#E69F66",
  line_col = "#B23A00",
  bar_label = "Autumn wind hours (%)",
  line_label = "Autumn mean activity (min/hr)"
)

(p_rate_spring_c | p_rate_autumn_c) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

# with activity minutes:

dir_labels <- c(
  "N", "NNE", "NE", "ENE",
  "E", "ESE", "SE", "SSE",
  "S", "SSW", "SW", "WSW",
  "W", "WNW", "NW", "NNW"
)

wind_total_df <- dat_seasons %>%
  filter(!is.na(wind_direction_10m), !is.na(activity_min)) %>%
  mutate(
    dir_shifted = (wind_direction_10m + 11.25) %% 360,
    sector_idx = floor(dir_shifted / 22.5) + 1,
    sector = factor(dir_labels[sector_idx], levels = dir_labels),
    sector_deg = (sector_idx - 1) * 22.5
  ) %>%
  group_by(season, sector, sector_deg) %>%
  summarise(
    n_hours = n(),
    total_activity_min = sum(activity_min, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(season) %>%
  mutate(
    pct_hours = 100 * n_hours / sum(n_hours),
    scale_factor = max(pct_hours, na.rm = TRUE) / max(total_activity_min, na.rm = TRUE),
    total_activity_scaled = total_activity_min * scale_factor
  ) %>%
  ungroup()

make_wind_total_rose <- function(df_sub, season_name, bar_fill, line_col) {
  df_ord <- df_sub %>% arrange(sector_deg)
  
  x_knots <- c(df_ord$sector_deg, 360)
  y_knots <- c(df_ord$total_activity_scaled, df_ord$total_activity_scaled[1])
  
  sp <- spline(x = x_knots, y = y_knots, n = 361, method = "periodic")
  smooth_df <- data.frame(
    sector_deg = sp$x,
    total_activity_scaled = pmax(sp$y, 0),
    series = "Total activity (min)",
    stringsAsFactors = FALSE
  )
  
  bars_df <- df_sub %>%
    mutate(series = "Wind hours (%)")
  
  max_r <- max(c(df_sub$pct_hours, smooth_df$total_activity_scaled), na.rm = TRUE) * 1.12
  peak_min <- max(df_sub$total_activity_min, na.rm = TRUE)
  
  ggplot() +
    geom_col(
      data = bars_df,
      aes(x = sector_deg, y = pct_hours, fill = series),
      width = 20,
      alpha = 0.35,
      color = "white",
      linewidth = 0.3
    ) +
    geom_path(
      data = smooth_df,
      aes(x = sector_deg, y = total_activity_scaled, color = series),
      linewidth = 1.15
    ) +
    geom_point(
      data = df_sub,
      aes(x = sector_deg, y = total_activity_scaled),
      color = line_col,
      size = 2
    ) +
    geom_text(
      data = df_sub %>% filter(total_activity_min >= quantile(total_activity_min, 0.75, na.rm = TRUE)),
      aes(x = sector_deg, y = total_activity_scaled, label = round(total_activity_min, 0)),
      color = line_col,
      size = 2.6,
      vjust = -0.6
    ) +
    scale_fill_manual(name = NULL, values = setNames(bar_fill, "Wind hours (%)")) +
    scale_color_manual(name = NULL, values = setNames(line_col, "Total activity (min)")) +
    coord_polar(start = 0) +
    scale_x_continuous(
      limits = c(0, 360),
      breaks = seq(0, 337.5, by = 22.5),
      labels = dir_labels
    ) +
    scale_y_continuous(limits = c(0, max_r)) +
    labs(
      title = season_name,
      subtitle = sprintf("Peak sector total = %.0f min", peak_min),
      x = NULL,
      y = "Wind share (%)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 12),
      plot.subtitle = element_text(size = 8.5, color = "grey35"),
      axis.text.x = element_text(size = 8.5, face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

p_tot_spring <- make_wind_total_rose(
  wind_total_df %>% filter(season == "Spring"),
  "Spring (through June)",
  bar_fill = "#7FBC8C",
  line_col = "#006D5B"
)

p_tot_autumn <- make_wind_total_rose(
  wind_total_df %>% filter(season == "Autumn"),
  "Autumn (mid-August onward)",
  bar_fill = "#E69F66",
  line_col = "#B23A00"
)

p_tot_spring | p_tot_autumn

# coast:

wind_total_df_c <- dat_seasons_c %>%
  filter(!is.na(wind_direction_10m), !is.na(activity_min)) %>%
  mutate(
    dir_shifted = (wind_direction_10m + 11.25) %% 360,
    sector_idx = floor(dir_shifted / 22.5) + 1,
    sector = factor(dir_labels[sector_idx], levels = dir_labels),
    sector_deg = (sector_idx - 1) * 22.5
  ) %>%
  group_by(season, sector, sector_deg) %>%
  summarise(
    n_hours = n(),
    total_activity_min = sum(activity_min, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(season) %>%
  mutate(
    pct_hours = 100 * n_hours / sum(n_hours),
    scale_factor = max(pct_hours, na.rm = TRUE) / max(total_activity_min, na.rm = TRUE),
    total_activity_scaled = total_activity_min * scale_factor
  ) %>%
  ungroup()

make_wind_total_rose <- function(df_sub, season_name, bar_fill, line_col) {
  df_ord <- df_sub %>% arrange(sector_deg)
  
  x_knots <- c(df_ord$sector_deg, 360)
  y_knots <- c(df_ord$total_activity_scaled, df_ord$total_activity_scaled[1])
  
  sp <- spline(x = x_knots, y = y_knots, n = 361, method = "periodic")
  smooth_df <- data.frame(
    sector_deg = sp$x,
    total_activity_scaled = pmax(sp$y, 0),
    series = "Total activity (min)",
    stringsAsFactors = FALSE
  )
  
  bars_df <- df_sub %>%
    mutate(series = "Wind hours (%)")
  
  max_r <- max(c(df_sub$pct_hours, smooth_df$total_activity_scaled), na.rm = TRUE) * 1.12
  peak_min <- max(df_sub$total_activity_min, na.rm = TRUE)
  
  ggplot() +
    geom_col(
      data = bars_df,
      aes(x = sector_deg, y = pct_hours, fill = series),
      width = 20,
      alpha = 0.35,
      color = "white",
      linewidth = 0.3
    ) +
    geom_path(
      data = smooth_df,
      aes(x = sector_deg, y = total_activity_scaled, color = series),
      linewidth = 1.15
    ) +
    geom_point(
      data = df_sub,
      aes(x = sector_deg, y = total_activity_scaled),
      color = line_col,
      size = 2
    ) +
  #  geom_text(
  #    data = df_sub %>% filter(total_activity_min >= quantile(total_activity_min, 0.75, na.rm = TRUE)),
   #   aes(x = sector_deg, y = total_activity_scaled, label = round(total_activity_min, 0)),
   #   color = line_col,
   #   size = 2.6,
   #   vjust = -0.6
   # ) +
    scale_fill_manual(name = NULL, values = setNames(bar_fill, "Wind hours (%)")) +
    scale_color_manual(name = NULL, values = setNames(line_col, "Total activity (min)")) +
    coord_polar(start = 0) +
    scale_x_continuous(
      limits = c(0, 360),
      breaks = seq(0, 337.5, by = 22.5),
      labels = dir_labels
    ) +
    scale_y_continuous(limits = c(0, max_r)) +
    labs(
      title = season_name,
      subtitle = sprintf("Peak sector total = %.0f min", peak_min),
      x = NULL,
      y = "Wind share (%)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 12),
      plot.subtitle = element_text(size = 8.5, color = "grey35"),
      axis.text.x = element_text(size = 8.5, face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

p_tot_spring_c <- make_wind_total_rose(
  wind_total_df_c %>% filter(season == "Spring"),
  "Spring",
  bar_fill = "#7FBC8C",
  line_col = "#006D5B"
)

p_tot_autumn_c <- make_wind_total_rose(
  wind_total_df_c %>% filter(season == "Autumn"),
  "Autumn",
  bar_fill = "#E69F66",
  line_col = "#B23A00"
)

p_tot_spring_c | p_tot_autumn_c
