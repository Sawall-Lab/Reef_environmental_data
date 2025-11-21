## Temperature reef

library(tidyr)
library(ggplot2)
library(dplyr)
library(lubridate)

setwd("~/Documents/BIOS/0_Projects/12_ENCORE/Environmental_parameters/Processing_2025/Temperature")


# Import clean HOBO temperature data
# File name = "HOBO_site_startDate_endDate" (e.g., "HOBO_HR_20240621_20250230")
# one header row and 2 columns
# column 1: "DateTime", 
# column 2: "S/N_....", - serial number of the HOBO logger (e.g., "S/N_2700945")

# Read and process all CSV files from the "Temperature_reef" folder
combined_temperature <- lapply(list.files("Temperature", pattern = "\\.csv$", full.names = TRUE), function(file) {
  df <- read.csv(file)
  
  # Rename the 2nd column to a consistent name (e.g., "Temp")
  if (ncol(df) >= 2) {
    names(df)[2] <- "Temp"
  }
  tag <- substr(basename(file), 6, 7)  # Get 6th and 7th letters from just the filename
  df$Site <- tag
  return(df)
}) %>% bind_rows() %>%
  select(-any_of(c("X", "X.1")))  # Drop extra columns if existing 



# Convert DateTime column from character to POSIXct
combined_temperature$DateTime <- as.POSIXct(combined_temperature$DateTime, format = "%m/%d/%y %H:%M", tz = "UTC")

# check data set an remove rows with NAs
str(combined_temperature)

any(is.na(combined_temperature$DateTime))
sum(is.na(combined_temperature$DateTime))
combined_temperature[is.na(combined_temperature$DateTime), ]

combined_temperature <- combined_temperature[!is.na(combined_temperature$DateTime), ]


### plot ------------
library(ggplot2)

ggplot(combined_temperature, aes(x = DateTime, y = Temp)) +
  geom_point(size = 0.3) + 
  facet_wrap(~Site, ncol = 1) +
  scale_x_datetime(
    date_breaks = "2 month",
    date_labels = "%b %y") +
  #limits = as.POSIXct(c("2022-09-16 00:00:00", "2022-12-08 00:00:00")),
  #expand = c(0.1,0.1)) +
  # scale_y_continuous(expand = c(0, 0), limits = c(18,30)) +
  #scale_color_manual(values = c("2" = "skyblue", "3" = "#007BA7", "6" = "blue", "1" = "lightcoral", "4" = "red", "5" = "darkred")) +
  # scale_linetype_manual(values = c("1" = "solid", "2" = "solid", "3" = "dashed",
  #                                 "4" = "dashed", "5" = "dotted", "6" = "dotted")) +
  labs(
    # title = "POM Trends Over Time by Treatment",
    x = "Date",
    y = "Temperature [°C]",
    linetype = "Site"
  ) +
  theme_linedraw() +
  theme(
    axis.text.x = element_text(size = 14, angle = 45, hjust = 1),  # X-axis tick labels
    axis.text.y = element_text(size = 14),   # Y-axis tick labels
    axis.title.x = element_text(size = 14),
    axis.title.y = element_text(size = 14),
    # panel.grid.major.x = element_blank(),  # removes major vertical lines
    panel.grid.minor.x = element_blank()   # removes minor vertical lines
  )

ggsave("Temperature_reef.png", width = 8, height = 5, dpi = 300)