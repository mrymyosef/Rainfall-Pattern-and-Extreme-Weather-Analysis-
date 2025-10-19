
install.packages("climatol")
library(readxl)
library(tidyverse)
library(ggplot2)
library(climatol)
library(geosphere)
library(lubridate)
library(openxlsx)
install.packages("Kendall")
library(Kendall)
library(zoo)


data <- read_excel("~/Desktop/data.xlsx")

# Count NA values per column
colSums(is.na(data))

# Count NA values per row
rowSums(is.na(data))


# 1️⃣ Create the completeness table
completeness_table <- data.frame(
  Variable = colnames(data),
  Missing_Values = colSums(is.na(data)),
  Complete_Percent = round(100 * (1 - colSums(is.na(data)) / nrow(data)), 1)
)

# 2️⃣ View the table in R console
print(completeness_table)

# 3️⃣ Optional: export to Excel in your Desktop folder

library(openxlsx)
write.xlsx(completeness_table, "/Users/mariamyoussef/Desktop/Data_Completeness.xlsx", rowNames = FALSE)



# Negative rainfall
data %>% filter(Rainfall < 0)

# Temperature outliers
data %>% filter(`Air Temperature Max Db` > 60 | `Air Temperature Min Db` < -80)

# Wind speed negative
data %>% filter(`Wind Mean Speed` < 0)

ggplot(data, aes(y = `Wind Mean Speed`)) +
  geom_boxplot(fill = "lightgreen") +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(
    title = "Boxplot of Wind Mean Speed",
    y = "Wind Mean Speed (m/s)"
  )



# Filter rows where pressure is outside realistic bounds
data %>% filter(`Pressure Mean Sea Level` < 800 | `Pressure Mean Sea Level` > 1100)



ggplot(data, aes(y = Rainfall)) +
  geom_boxplot(fill = "skyblue", color = "darkblue", outlier.color = "red", outlier.shape = 16) +
  labs(title = "Rainfall Outliers", y = "Rainfall (mm)")


data$Date <- as.Date(with(data, paste(Year, Month, Day, sep = "-")), format = "%Y-%m-%d")

data$Rainfall <- as.numeric(data$Rainfall)


ggplot(data, aes(x = Date, y = Rainfall)) +
  geom_point(aes(color = Rainfall < 0), size = 3, alpha = 0.8) +
  scale_color_manual(values = c("FALSE" = "skyblue3", "TRUE" = "red2"),
                     labels = c("Normal", "Negative")) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed", linewidth = 0.7) +
  labs(
    title = "Rainfall Over Time (Highlighting Negative Values)",
    x = "Date",
    y = "Rainfall (mm)",
    color = "Value Type"
  ) +
  theme_minimal(base_size = 14)




summary(data$Rainfall)      # Min, median, mean, quartiles


hist(data$Rainfall, 
     breaks = 50, 
     col = "skyblue", 
     main = "Rainfall Distribution", 
     xlab = "Rainfall (mm)", 
     probability = TRUE)   # scale to probability for density

# Add density line
lines(density(data$Rainfall, bw = 1), col = "red", lwd = 2)




# Visualize
ggplot(data, aes(x = Date, y = Rainfall)) +
  geom_point(aes(color = Rainfall < 0), size = 3) +
  scale_color_manual(values = c("FALSE" = "blue", "TRUE" = "red"),
                     labels = c("Normal", "Negative")) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Checking Negative Rainfall Values",
       x = "Date", y = "Rainfall (mm)", color = "Data Type") +
  theme_minimal()




# Check elevation distribution
summary(data$Elevation)

summary(data$`Pressure Mean Sea Level`)
summary(data$`Pressure_max_sea_level`)

data %>% 
  summarise(min_elev = min(Elevation, na.rm = TRUE),
            max_elev = max(Elevation, na.rm = TRUE))

install.packages("e1071")
library(e1071)
skewness(data$Rainfall, na.rm = TRUE)

ggplot(data, aes(x = Rainfall)) +
  geom_histogram(bins = 30, fill = "skyblue3", color = "black") +
  labs(title = "Rainfall Distribution", x = "Rainfall (mm)", y = "Frequency") +
  theme_minimal()


ggplot(data, aes(x = Date, y = `Air Temperature Mean Db`)) +
  geom_line(color = "orange", linewidth = 1) +
  labs(title = "Temperature Trend Over Time", x = "Date", y = "Mean Temperature (°C)") +
  theme_minimal()


ggplot(data, aes(x = Date)) +
  geom_line(aes(y = `Pressure Max Station Level`, color = "Station Level")) +
  geom_line(aes(y = `Pressure Mean Sea Level`, color = "Sea Level")) +
  labs(title = "Pressure Trends Comparison", x = "Date", y = "Pressure (hPa)", color = "Type") +
  theme_minimal()

#Detect Sudden Jumps or Flat Sections

ggplot(data, aes(x = Date, y = Rainfall)) +
  geom_line(color = "steelblue", linewidth = 1) +
  labs(title = "Rainfall Continuity Check", x = "Date", y = "Rainfall (mm)") +
  theme_minimal()





# Compare station records over time using temp
data %>%
  group_by(`Station Number`, Year) %>%
  summarise(mean_temp = mean(`Air Temperature Mean Db`, na.rm = TRUE))


## ggplot for air temperature over year 
data %>%
  group_by(`Station Number`, Year) %>%
  summarise(mean_temp = mean(`Air Temperature Mean Db`, na.rm = TRUE)) %>%
  ggplot(aes(x = Year, y = mean_temp, color = as.factor(`Station Number`))) +
  geom_line() +
  labs(title = "Mean Temperature Over Time by Station")


##Plot pressure sea level  over time per station

data %>%
  group_by(`Station Number`, Year) %>%
  summarise(mean_pressure = mean(`Pressure Mean Sea Level`, na.rm=TRUE)) %>%
  ggplot(aes(x=Year, y=mean_pressure, color=factor(`Station Number`))) +
  geom_line() +
  labs(title="Mean Sea Level Pressure Over Time by Station")

## optional draw both mean sea level pressure vs mean station level 

data %>%
  group_by(`Station Number`, Year) %>%
  summarise(
    mean_pressure_sea = mean(`Pressure Mean Sea Level`, na.rm=TRUE),
    mean_pressure_station = mean(`Pressure Mean Station Level`, na.rm=TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = c(mean_pressure_sea, mean_pressure_station),
               names_to = "Pressure_Type", values_to = "Pressure") %>%
  ggplot(aes(x = Year, y = Pressure, color = Pressure_Type)) +
  geom_line() +
  facet_wrap(~`Station Number`) +
  labs(title = "Pressure Over Time by Station", y = "Pressure (hPa)")


## optional  draw all the component rainfall , temperature , pressure sea , pressure station 

## consistancy 

# Compare station vs. sea-level pressure sensor 

data <- data %>%
  mutate(pressure_diff = `Pressure Mean Sea Level` - `Pressure Mean Station Level`)

summary(data$pressure_diff)
hist(data$pressure_diff, breaks=50, col="lightblue",
     main="Station vs Sea Level Pressure Difference", xlab="Pressure difference (hPa)")


ggplot(data, aes(x = Date)) +
  geom_line(aes(y = `Pressure Max Station Level`, color = "Station Level")) +
  geom_line(aes(y = `Pressure Mean Sea Level`, color = "Sea Level")) +
  labs(title = "Pressure Trends Comparison",
       x = "Date", y = "Pressure (hPa)", color = "Type") +
  theme_minimal()




# Daily max-min difference across stations
rain_diff <-data %>%
  group_by(Year, Month, Day) %>%
  summarise(
    max_rain = max(Rainfall, na.rm = TRUE),
    min_rain = min(Rainfall, na.rm = TRUE),
    diff = max_rain - min_rain
  ) %>%
  filter(diff > 50)  # threshold for inconsistency


library(dplyr)
library(ggplot2)

# Create a proper Date column
rain_diff <- rain_diff %>%
  mutate(Date = as.Date(paste(Year, Month, Day, sep = "-")))

library(scales)

ggplot(rain_diff, aes(x = Date, y = diff)) +
  geom_line(color = "blue") +
  geom_hline(yintercept = 50, linetype = "dashed", color = "red") +
  labs(title = "Daily Rainfall Difference Across Stations",
       x = "Date",
       y = "Max - Min Rainfall (mm)") +
  scale_x_date(date_breaks = "1 month", date_labels = "%b %Y") +  # adjust breaks as needed
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


summary(rain_diff$diff)

hist(rain_diff$diff, breaks = 50, col = "skyblue",
     main = "Histogram of Daily Rainfall Differences",
     xlab = "Max - Min Rainfall (mm)")


# Example: compute distance between two stations
#distHaversine(c(lon1, lat1), c(lon2, lat2))

## daily 
daily_stats <- data %>%
  group_by(Year, Month, Day) %>%
  summarise(
    mean_rain_all   = mean(Rainfall, na.rm = TRUE),
    median_rain_all = median(Rainfall, na.rm = TRUE),
    mean_rain_nonzero   = ifelse(any(Rainfall > 0),
                                 mean(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    median_rain_nonzero = ifelse(any(Rainfall > 0),
                                 median(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    sd_rain_all   = sd(Rainfall, na.rm = TRUE),
    iqr_rain_all  = IQR(Rainfall, na.rm = TRUE),
    sd_rain_nonzero  = ifelse(any(Rainfall > 0),
                              sd(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    iqr_rain_nonzero = ifelse(any(Rainfall > 0),
                              IQR(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    total_rain = sum(Rainfall, na.rm = TRUE),
    rainy_days = sum(Rainfall > 0, na.rm = TRUE),
    total_days = n(),
    freq_wet_days = rainy_days / total_days,
    .groups = "drop"
  )

head(daily_stats)
summary(daily_stats)

library(ggplot2)

ggplot(daily_stats, aes(x = as.Date(paste(Year, Month, Day, sep = "-")), y = mean_rain_all)) +
  geom_line(color = "steelblue") +
  labs(title = "Daily Mean Rainfall Over Time",
       x = "Date", y = "Mean Rainfall (mm)") +
  theme_minimal()

summary_table <- daily_stats %>%
  summarise(
    avg_mean_rain = mean(mean_rain_all, na.rm = TRUE),
    avg_median_rain = mean(median_rain_all, na.rm = TRUE),
    avg_total_rain = mean(total_rain, na.rm = TRUE),
    avg_rainy_days = mean(rainy_days, na.rm = TRUE),
    avg_freq_wet_days = mean(freq_wet_days, na.rm = TRUE)
  )

install.packages("knitr")
library(knitr)

kable(summary_table, caption = "Overall Summary of Rainfall Statistics")






## monthly 

monthly_stats <- data %>%
  group_by(Year, Month) %>%
  summarise(
    # Central tendency (all days)
    mean_rain_all   = mean(Rainfall, na.rm = TRUE),
    median_rain_all = median(Rainfall, na.rm = TRUE),
    
    # Central tendency (non-zero days only)
    mean_rain_nonzero   = ifelse(any(Rainfall > 0),
                                 mean(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    median_rain_nonzero = ifelse(any(Rainfall > 0),
                                 median(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    
    # Dispersion (all days)
    sd_rain_all   = sd(Rainfall, na.rm = TRUE),
    iqr_rain_all  = IQR(Rainfall, na.rm = TRUE),
    
    # Dispersion (non-zero days only)
    sd_rain_nonzero  = ifelse(any(Rainfall > 0),
                              sd(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    iqr_rain_nonzero = ifelse(any(Rainfall > 0),
                              IQR(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    
    # Totals
    total_rain = sum(Rainfall, na.rm = TRUE),
    rainy_days = sum(Rainfall > 0, na.rm = TRUE),
    total_days = n(),  # total number of days in that year
    freq_wet_days = rainy_days / total_days,  # proportion of wet days
    .groups = "drop"
  )

head(monthly_stats)



## yealy 

annual_stats <- data %>%
  group_by(Year) %>%
  summarise(
    mean_rain_all   = mean(Rainfall, na.rm = TRUE),
    median_rain_all = median(Rainfall, na.rm = TRUE),
    mean_rain_nonzero   = ifelse(any(Rainfall > 0),
                                 mean(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    median_rain_nonzero = ifelse(any(Rainfall > 0),
                                 median(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    sd_rain_all   = sd(Rainfall, na.rm = TRUE),
    iqr_rain_all  = IQR(Rainfall, na.rm = TRUE),
    sd_rain_nonzero  = ifelse(any(Rainfall > 0),
                              sd(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    iqr_rain_nonzero = ifelse(any(Rainfall > 0),
                              IQR(Rainfall[Rainfall > 0], na.rm = TRUE), 0),
    total_rain = sum(Rainfall, na.rm = TRUE),
    rainy_days = sum(Rainfall > 0, na.rm = TRUE),
    total_days = n(),  # total number of days in that year
    freq_wet_days = rainy_days / total_days,  # proportion of wet days
    .groups = "drop"
    
  )

head(annual_stats)


write.xlsx(list(
  Daily = daily_stats,
  Monthly = monthly_stats,
  Annual = annual_stats
), file = "/Users/mariamyoussef/Desktop/Rainfall_Statistics.xlsx")

## trend analysis for rainfall.
annual_rain <- data %>%
  group_by(Year) %>%
  summarise(
    total_rain = sum(Rainfall, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(annual_rain, aes(x = Year, y = total_rain)) +
  geom_line(color = "blue") +
  geom_point(color = "darkblue") +
  geom_smooth(method = "lm", se = TRUE, color = "red", linetype = "dashed") +
  labs(title = "Annual Rainfall Totals",
       x = "Year", y = "Total Rainfall (mm)") +
  theme_minimal()


----------------------------
 ## descriptive statistics 

  ggplot(daily_stats, aes(x = Date, y = mean_rain_all)) +
  geom_line(color = "blue", linewidth = 0.8) +
  labs(
    title = "Daily Mean Rainfall",
    x = "Date",
    y = "Mean Rainfall (mm)"
  ) +
  theme_minimal(base_size = 14)
  
  
 
  ggplot(daily_stats, aes(x = Date, y = median_rain_all)) +
    geom_line(color = "blue", linewidth = 0.8) +
    labs(
      title = "Daily Median Rainfall",
      x = "Date",
      y = "Mean Rainfall (mm)"
    ) +
    theme_minimal(base_size = 14)
  
  
  ggplot(daily_stats, aes(x = Date, y = mean_rain_nonzero)) +
    geom_line(color = "darkgreen", linewidth = 0.8) +
    labs(
      title = "Daily Mean Rainfall (Non-Zero Days)",
      x = "Date",
      y = "Median Rainfall (mm)"
    ) +
    theme_minimal(base_size = 14)
  
  
  
  ggplot(daily_stats, aes(x = Date, y = mean_rain_nonzero)) +
    geom_line(color = "darkgreen", linewidth = 0.8) +
    labs(
      title = "Daily Mean Rainfall (Non-Zero Days)",
      x = "Date",
      y = "Median Rainfall (mm)"
    ) +
    theme_minimal(base_size = 14)
  
  
  
  
  
  ggplot(daily_stats, aes(x = Date, y = median_rain_nonzero)) +
    geom_line(color = "darkgreen", linewidth = 0.8) +
    labs(
      title = "Daily Median Rainfall (Non-Zero Days)",
      x = "Date",
      y = "Median Rainfall (mm)"
    ) +
    theme_minimal(base_size = 14)
  
  
  
  ggplot(monthly_stats, aes(x = as.numeric(Month), y = mean_rain_all, group = Year, color = Year)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    scale_x_continuous(breaks = 1:12, labels = month.abb) +
    labs(
      title = "Monthly Mean Rainfall by Year",
      x = "Month",
      y = "Mean Rainfall (mm)",
      color = "Year"
    ) +
    theme_minimal(base_size = 14)
  
  
  
  
  ggplot(monthly_stats, aes(x = as.numeric(Month), y = median_rain_all, group = Year, color = Year)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    scale_x_continuous(breaks = 1:12, labels = month.abb) +
    labs(
      title = "Monthly Median Rainfall by Year",
      x = "Month",
      y = "Mean Rainfall (mm)",
      color = "Year"
    ) +
    theme_minimal(base_size = 14)
  

  ggplot(monthly_stats, aes(x = as.numeric(Month), y = mean_rain_nonzero, group = Year, color = Year)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    scale_x_continuous(breaks = 1:12, labels = month.abb) +
    labs(
      title = "Monthly Mean Rainfall (Non-Zero Days) by Year",
      x = "Month",
      y = "Median Rainfall (mm)",
      color = "Year"
    ) +
    theme_minimal(base_size = 14)
  
 -------------------------- 
  
  
  
  
  
  
  
  
  ggplot(monthly_stats, aes(x = as.numeric(Month), y = median_rain_nonzero, group = Year, color = Year)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    scale_x_continuous(breaks = 1:12, labels = month.abb) +
    labs(
      title = "Monthly Median Rainfall (Non-Zero Days) by Year",
      x = "Month",
      y = "Median Rainfall (mm)",
      color = "Year"
    ) +
    theme_minimal(base_size = 14)
  

  
   library(ggplot2)
ggplot(annual_stats, aes(x = Year, y = mean_rain_all)) +
  geom_line(color = "blue", linewidth = 1) +
  geom_point(size = 2) +
  labs(title = "Mean Annual Rainfall",
       x = "Year", y = "Mean Rainfall (mm)") +
  theme_minimal()


library(ggplot2)
ggplot(annual_stats, aes(x = Year, y = median_rain_all)) +
  geom_line(color = "blue", linewidth = 1) +
  geom_point(size = 2) +
  labs(title = "Median Annual Rainfall",
       x = "Year", y = "Mean Rainfall (mm)") +
  theme_minimal()


ggplot(annual_stats, aes(x = Year, y = mean_rain_nonzero)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  geom_point(size = 2) +
  labs(title = "Mean Annual Rainfall (Non-Zero Days)",
       x = "Year", y = "Median Rainfall (mm)") +
  theme_minimal()




ggplot(annual_stats, aes(x = Year, y = median_rain_nonzero)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  geom_point(size = 2) +
  labs(title = "Median Annual Rainfall (Non-Zero Days)",
       x = "Year", y = "Median Rainfall (mm)") +
  theme_minimal()


----------------------------








##Statistical Trend Test
trend_model <- lm(total_rain ~ Year, data = annual_rain)
summary(trend_model)

MannKendall(annual_rain$total_rain)

--------------------
#Identify extreme rainfall days

#You can define extreme rainfall as top 5% of daily rainfall, or you can use Rx1day thresholds:
  
  # Example: top 5% rainfall
  extreme_rain <- data %>%
  filter(Rainfall > quantile(Rainfall, 0.95, na.rm = TRUE))  # top 5% of rainfall
  
  
wind_summary <- extreme_rain %>%
  group_by(`Wind Prevailing Direction`) %>%
  summarise(
    mean_wind_speed = mean(`Wind Mean Speed`, na.rm = TRUE),
    max_wind_speed  = max(`Wind Max Speed`, na.rm = TRUE),
    n_days = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_wind_speed))


ggplot(wind_summary, aes(x = `Wind Prevailing Direction`, 
                         y = mean_wind_speed, 
                         fill = n_days)) +
  geom_col() +
  labs(title = "Wind Speed on Extreme Rainfall Days",
       x = "Wind Direction",
       y = "Mean Wind Speed (m/s)",
       fill = "Number of Days") +
  theme_minimal()


  
#Visualize with a bar chart
wind_summary <- wind_summary %>%
  rename(
    Wind_Dir = `Wind Prevailing Direction`,
    Wind_Speed = `Wind Mean Speed`
  )

ggplot(wind_summary, aes(x = Wind_Dir, y = Wind_Speed, fill = n_days)) +
  geom_col() +
  labs(title = "Wind Speed on Extreme Rainfall Days",
       x = "Wind Direction",
       y = "Mean Wind Speed (m/s)",
       fill = "Number of Days") +
  theme_minimal()


#Scatter plot for wind vs rainfall

ggplot(extreme_rain, aes(x =`Wind Prevailing Direction`, y = Rainfall, color = Prev)) +
  geom_point(alpha = 0.7) +
  labs(title = "Wind Speed vs Rainfall on Extreme Rainfall Days",
       x = "Wind Mean Speed (m/s)",
       y = "Rainfall (mm)") +
  theme_minimal()



# Assuming your dataframe is df with columns: Date, Rainfall for time series 
  data$Date <- as.Date(paste(data$Year, data$Month, data$Day, sep = "-"))

## optional but useful 
data$Year <- as.integer(format(data$Date, "%Y"))
data$Month <- as.integer(format(data$Date, "%m"))


# --- Monthly Climatology (average across years) ---
monthly_climatology <- data %>%
  group_by(Month) %>%
  summarise(
    Mean_Rainfall = mean(Rainfall, na.rm = TRUE),
    Median_Rainfall = median(Rainfall, na.rm = TRUE),
    SD_Rainfall = sd(Rainfall, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(monthly_climatology, aes(x = Month, y = Mean_Rainfall)) +
  geom_line(color = "blue", size = 1.2) +
  geom_point(color = "red", size = 2) +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  labs(title = "Monthly Climatology: Average Rainfall",
       x = "Month", y = "Average Rainfall (mm)") +
  theme_minimal()

----------------
  data$Date <- as.Date(paste(data$Year, data$Month, data$Day, sep = "-"))
data$Year <- as.integer(format(data$Date, "%Y"))

#maximum daily rainfall
  
rx1day <- data %>%
  group_by(Year) %>%
  summarise(Rx1day = max(Rainfall, na.rm = TRUE),
            .groups = "drop")

rx1day


#Maximum 5-day rainfall (Rx5day)

rx5day <- data %>%
  arrange(Date) %>%
  group_by(Year) %>%
  summarise(
    Rx5day = max(rollsum(Rainfall, k = 5, fill = NA, align = "right"), na.rm = TRUE),
    .groups = "drop"
  )

rx5day

#Simple Daily Intensity Index (SDII)

sdii <- data %>%
  group_by(Year) %>%
  summarise(
    SDII = sum(Rainfall, na.rm = TRUE) / sum(Rainfall > 0, na.rm = TRUE),
    .groups = "drop"
  )

sdii

# combine all indicates 
rainfall_indices <- rx1day %>%
  left_join(rx5day, by = "Year") %>%
  left_join(sdii, by = "Year")

rainfall_indices


# Annual totals ( prepare annual summary ) 
annual_totals <- data %>%
  group_by(Year) %>%
  summarise(
    Total_Rainfall = sum(Rainfall, na.rm = TRUE),
    Rx1day = max(Rainfall, na.rm = TRUE),
    Rx5day = max(rollsum(Rainfall, 5, fill = NA, align = "right"), na.rm = TRUE),
    SDII = sum(Rainfall, na.rm = TRUE)/sum(Rainfall > 0, na.rm = TRUE),
    .groups = "drop"
  )

#Plot Annual Total Rainfall

ggplot(annual_totals, aes(x = Year, y = Total_Rainfall)) +
  geom_line(color = "blue", size = 1.2) +
  geom_point(color = "darkblue") +
  geom_smooth(method = "lm", color = "red", linetype = "dashed") +
  labs(title = "Annual Total Rainfall",
       x = "Year", y = "Total Rainfall (mm)") +
  theme_minimal()


----------
  
  annual_totals <- annual_totals %>%
  mutate(
    Rx1day_scaled = Rx1day * 5,  # adjust factor for visibility
    Rx5day_scaled = Rx5day * 2,  # adjust factor for visibility
    SDII_scaled = SDII * 50
  )

ggplot() +
  geom_line(data = annual_totals, aes(x = Year, y = Total_Rainfall, color = "Total Rainfall"), size = 1.2) +
  geom_line(data = annual_totals, aes(x = Year, y = Rx1day_scaled, color = "Rx1day"), size = 1.2) +
  geom_line(data = annual_totals, aes(x = Year, y = Rx5day_scaled, color = "Rx5day"), size = 1.2) +
  geom_line(data = annual_totals, aes(x = Year, y = SDII_scaled, color = "SDII"), size = 1.2, linetype = "dashed") +
  
  scale_y_continuous(
    name = "Rainfall / Scaled Values",
    sec.axis = sec_axis(~./50, name = "SDII (mm/day)")
  ) +
  
  scale_color_manual(
    name = "Index",
    values = c("Total Rainfall" = "blue",
               "Rx1day" = "darkgreen",
               "Rx5day" = "purple",
               "SDII" = "orange")
  ) +
  
  labs(title = "Annual Rainfall Indices (Scaled for Visibility)",
       x = "Year") +
  theme_minimal() +
  theme(legend.position = "bottom")



--------------
  
  # Make sure you have Year, Month, Rainfall
  monthly_rain <- data %>%
  group_by(Year, Month) %>%
  summarise(
    Total_Rainfall = sum(Rainfall, na.rm = TRUE),
    .groups = "drop"
  )


ggplot(monthly_rain, aes(x = Month, y = factor(Year), fill = Total_Rainfall)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "lightyellow", high = "darkblue", name = "Rainfall (mm)") +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  labs(title = "Monthly Rainfall Heatmap",
       x = "Month",
       y = "Year") +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 8))



--------------
  # Add decade column
  data <- data %>%
  mutate(
    Decade = paste0(floor(Year / 10) * 10, "s"),
    # Define seasons
    Season = case_when(
      Month %in% c(12, 1, 2) ~ "Winter",
      Month %in% c(3, 4, 5) ~ "Spring",
      Month %in% c(6, 7, 8) ~ "Summer",
      Month %in% c(9, 10, 11) ~ "Autumn"
    )
  )

#Aggregate seasonal rainfal

seasonal_rain <- data %>%
  group_by(Decade, Season, Year) %>%
  summarise(
    Seasonal_Rainfall = sum(Rainfall, na.rm = TRUE),
    .groups = "drop"
  )

#Create boxplots by decade and season

ggplot(seasonal_rain, aes(x = Season, y = Seasonal_Rainfall, fill = Decade)) +
  geom_boxplot() +
  labs(title = "Seasonal Rainfall Distribution Over Decades",
       x = "Season",
       y = "Seasonal Rainfall (mm)") +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal()


------------------------
  
  #Count how many days exceed that threshold
  
  # Define threshold
  threshold <- 50

# Count number of extreme rainfall days per year
pot_events <- data %>%
  group_by(Year) %>%
  summarise(
    extreme_days = sum(Rainfall > threshold, na.rm = TRUE),
    max_rain = max(Rainfall, na.rm = TRUE),
    mean_rain_extreme = mean(Rainfall[Rainfall > threshold], na.rm = TRUE),
    .groups = "drop"
  )
  

#Visualize the trend over time

ggplot(pot_events, aes(x = Year, y = extreme_days)) +
  geom_col(fill = "steelblue") +
  geom_smooth(method = "lm", color = "red", linetype = "dashed") +
  labs(
    title = "Number of Extreme Rainfall Days (>50 mm)",
    x = "Year",
    y = "Number of Days"
  ) +
  theme_minimal()

------------------
  
#Extract annual maximum rainfall
  
  # Install required package if not installed
  install.packages("extRemes")  # for extreme value analysis
library(extRemes)
library(dplyr)

# Calculate annual maximum rainfall (block maxima)
annual_max <- data %>%
  group_by(Year) %>%
  summarise(max_rain = max(Rainfall, na.rm = TRUE)) %>%
  filter(!is.na(max_rain))   # remove missing years

#Fit a GEV distribution to annual maxima



# Fit Generalized Extreme Value (GEV) distribution
gev_fit <- fevd(annual_max$max_rain, type = "GEV")



# Display parameter estimates
summary(gev_fit)



#Visualize the fitted GEV distribution

plot(gev_fit)

#Estimate return levels (e.g., 10-year or 50-year events)

# Calculate rainfall amount expected once every 10, 20, 50 years
return_levels <- return.level(gev_fit, return.period = c(10, 20, 50, 100))
return_levels


plot(return_levels,
     main = "Return Level Plot for Annual Maximum Rainfall",
     xlab = "Return Period (years)",
     ylab = "Rainfall (mm)")

---------------------
  
  
# Make sure you have your annual maxima data
  
  annual_max <- data %>%
  group_by(Year) %>%
  summarise(max_rain = max(Rainfall, na.rm = TRUE)) %>%
  filter(!is.na(max_rain))
  
#Install and load required packages

install.packages("trend")   # for Mann-Kendall and Sen’s slope
library(trend)

#Apply the Mann–Kendall trend test

# Mann–Kendall test for trend

mk_result <- mk.test(annual_max$max_rain)

# View the result
mk_result

# Create a summary table for Mann–Kendall test
mk_summary <- data.frame(
  Statistic = c("S", "Var(S)", "Tau", "Z-value", "p-value", "Trend Interpretation"),
  Value = c(-3.00, 44.33, -0.143, -0.300, 0.7639, "No significant trend")
)

# Display table in R
print(mk_summary)


#Apply Sen’s slope estimator

sen_result <- sens.slope(annual_max$max_rain)
sen_result

#Visualize the trend

library(ggplot2)

ggplot(annual_max, aes(x = Year, y = max_rain)) +
  geom_line(color = "blue") +
  geom_point(color = "darkblue") +
  geom_smooth(method = "lm", color = "red", linetype = "dashed") +
  labs(
    title = "Trend in Annual Maximum Rainfall",
    x = "Year",
    y = "Annual Max Rainfall (mm)"
  ) +
  theme_minimal()

--------------
  
  head(extreme_rain)


#Define your thresholds

library(dplyr)

threshold_rain <- 50
threshold_wind <- 15
threshold_pressure <- 1000

data_flags <- data %>%
  mutate(
    high_rain   = `Rainfall` > threshold_rain,
    strong_wind = `Wind Mean Speed` > threshold_wind,
    low_pressure = `Pressure Mean Sea Level` < threshold_pressure,
    compound_event = high_rain & (strong_wind | low_pressure)
  )


# Count how many compound storm days
sum(data_flags$compound_event, na.rm = TRUE)

# Or summarize by year
data_flags %>%
  group_by(Year) %>%
  summarise(storm_days = sum(compound_event, na.rm = TRUE))

#Make sure you actually have a Date column

data_flags <- data_flags %>%
  mutate(
    Date = as.Date(paste(Year, Month, Day, sep = "-"))
  )

#visulaize 

ggplot(data_flags, aes(x = Date, y = Rainfall, color = compound_event)) +
  geom_point() +
  scale_color_manual(values = c("FALSE" = "skyblue", "TRUE" = "red")) +
  labs(title = "Compound Events: High Rainfall + Wind/Low Pressure",
       x = "Date", y = "Rainfall (mm)", color = "Compound Event") +
  theme_minimal()

------------------------------------
  
# Install and load required packages
  
install.packages("Kendall")
install.packages("trend")
library(Kendall)
library(trend)

#annual rainfall totals
  
  annual_totals <- data %>%
  group_by(Year) %>%
  summarise(Total_Rainfall = sum(Rainfall, na.rm = TRUE))

  
#Mann–Kendall Test
  
  mk_test <- MannKendall(annual_totals$Total_Rainfall)
  mk_test

#Sen’s Slope Estimator
  
  sen_slope <- sens.slope(annual_totals$Total_Rainfall)
  sen_slope
  
#Apply Pettitt test
  
  pettitt_result <- pettitt.test(annual_totals$Total_Rainfall)
  pettitt_result
  
#Find the corresponding year of change
  
  change_index <- pettitt_result$estimate
  change_year <- annual_totals$Year[change_index]
  change_year
  
#Visualize the change point
  
  library(ggplot2)
  
  
  ggplot(annual_totals, aes(x = Year, y = Total_Rainfall)) +
    geom_line(color = "skyblue") +
    geom_point() +
    geom_vline(xintercept = change_year, color = "red", linetype = "dashed", size = 1) +
    labs(title = "Annual Rainfall with Pettitt Change Point",
         x = "Year", y = "Total Rainfall (mm)") +
    theme_minimal()
  
 # moving 10-year window averages 
  
  install.packages("zoo")
  library(zoo)
 
 # Prepare your data
  
  annual_totals <- data %>%
    group_by(Year) %>%
    summarise(Total_Rainfall = sum(Rainfall, na.rm = TRUE))
  
  annual_totals <- annual_totals %>% arrange(Year)
  
  
  # Example of using rollapply in mutate
  library(dplyr)
  
# Calculate 10-year moving mean and variance
  
  # Compute rolling mean and variance
  annual_totals <- annual_totals %>%
    mutate(
      mov_mean = rollapply(Total_Rainfall, width = 10, FUN = mean, align = "right", fill = NA, na.rm = TRUE),
      mov_var  = rollapply(Total_Rainfall, width = 10, FUN = var,  align = "right", fill = NA, na.rm = TRUE)
    )
  
#Visualize moving mean and variance
  
  annual_totals$mov_mean <- as.numeric(as.character(annual_totals$mov_mean))
  annual_totals$mov_var  <- as.numeric(as.character(annual_totals$mov_var))
  
  library(ggplot2)
  
  
#Plot moving mean & total rainfall (line plot)
  
  ggplot(annual_totals, aes(x = Year)) +
    geom_line(aes(y = Total_Rainfall), color = "skyblue", size = 1) +
    geom_line(aes(y = mov_mean), color = "red", size = 1.2, linetype = "dashed", na.rm = TRUE) +
    labs(title = "Annual Rainfall with 10-Year Moving Mean",
         x = "Year", y = "Total Rainfall (mm)") +
    theme_minimal()
  
#Plot moving variance
  ggplot(annual_totals, aes(x = Year, y = mov_var)) +
    geom_line(color = "darkgreen", size = 1.2, na.rm = TRUE) +
    labs(title = "10-Year Moving Variance of Annual Rainfall",
         x = "Year", y = "Variance (mm^2)") +
    theme_minimal()
  
  -----------
    
#Prepare climate index data
    
  
 # Example ENSO data (Year, ENSO_index)
    enso_data <- read_excel("/Users/mariamyoussef/Desktop/nao.xlsx")
  head(enso_data)
  
  
  
  # Columns: Year, ENSO_index
  
problem
  rainfall_data <- rainfall %>%
    mutate(Year = as.integer(Year))
  
  enso_data <- enso_data %>%
    mutate(Year = as.integer(Year))
  
  head(enso_data$Year)
  
  head(enso_data)
  
  # Merge datasets by 'Year'
  
  combined_data <- rainfall_data %>%
    left_join(enso_data, by = "Year") %>%
    left_join(nao_data, by = "Year")
  
  
 
 # Check correlation
  
  cor(rain_climate$Total_Rainfall, rain_climate$ENSO_index, use = "complete.obs", method = "pearson")
  
  
  #Spearman correlation (non-parametric)
  
  cor(rain_climate$Total_Rainfall, rain_climate$ENSO_index, use = "complete.obs", method = "spearman")
  
  
# Visualize relationship
  
  library(ggplot2)
  
  ggplot(rain_climate, aes(x = ENSO_index, y = Total_Rainfall)) +
    geom_point(color = "blue") +
    geom_smooth(method = "lm", color = "red", se = TRUE) +
    labs(title = "Rainfall vs ENSO Index",
         x = "ENSO Index", y = "Total Annual Rainfall (mm)") +
    theme_minimal()
  
  ----------
    
#days or events where rainfall exceeded a threshold
    
    # Example thresholds (you can adjust)
    thresholds <- c(20, 50, 80)
  
 # Identify exceedance days
  
  flood_thresholds <- data %>%
    mutate(
      flood_20mm = Rainfall > 20,
      flood_50mm = Rainfall > 50,
      flood_80mm = Rainfall > 80
    )
  
#Count how many flood-like events per year
  
  flood_summary <- flood_thresholds %>%
    group_by(Year) %>%
    summarise(
      days_above_20mm = sum(flood_20mm, na.rm = TRUE),
      days_above_50mm = sum(flood_50mm, na.rm = TRUE),
      days_above_80mm = sum(flood_80mm, na.rm = TRUE)
    )
  
  #Visualize trends
  
  library(ggplot2)
  
  ggplot(flood_summary, aes(x = Year)) +
    geom_line(aes(y = days_above_50mm), color = "blue", size = 1.2) +
    geom_point(aes(y = days_above_50mm), color = "darkblue", size = 2) +
    labs(
      title = "Trend in Days with Heavy Rainfall (>50 mm/day)",
      x = "Year", y = "Number of Days"
    ) +
    theme_minimal()
    
#connect flood-prone days with wind or pressure
  
  storm_conditions <- data %>%
    filter(Rainfall > 50) %>%  # or your threshold
    summarise(
      mean_wind_speed = mean(`Wind Mean Speed`, na.rm = TRUE),
      mean_pressure = mean(`Pressure Mean Sea Level`, na.rm = TRUE),
      min_pressure  = min(`Pressure Mean Sea Level`, na.rm = TRUE),
      max_pressure  = max(`Pressure Mean Sea Level`, na.rm = TRUE),
      n_days = n()
    )
  
 # Define the threshold dynamically
  
  threshold <- quantile(data$Rainfall, 0.9, na.rm = TRUE)  # top 10% rainfall
  extreme_days <- data %>% filter(Rainfall > threshold)
  
  
#Visualize wind–rain relationship
  
  ggplot(extreme_days, aes(x = Rainfall, y = `Wind Mean Speed`)) +
    geom_point(color = "blue", alpha = 0.6, size = 2) +
    geom_smooth(method = "lm", color = "red", se = TRUE) +
    labs(
      title = "Wind Speed vs. Extreme Rainfall Days",
      x = "Daily Rainfall (mm)",
      y = "Mean Wind Speed (m/s)"
    ) +
    theme_minimal()
  
  
  #Visualize presuure relationship
  
  ggplot(extreme_days, aes(x = Rainfall, y = `Pressure Mean Sea Level`)) +
    geom_point(color = "darkgreen", alpha = 0.6, size = 2) +
    geom_smooth(method = "lm", color = "red", se = TRUE) +
    labs(
      title = "Pressure vs. Extreme Rainfall Days",
      x = "Daily Rainfall (mm)",
      y = "Mean Sea Level Pressure (hPa)"
    ) +
    theme_minimal()
  
#Visualize joint conditions — Wind + Pressure
  
  ggplot(extreme_days, aes(x = `Pressure Mean Sea Level`, 
                           y = `Wind Mean Speed`, 
                           color = Rainfall)) +
    geom_point(size = 3, alpha = 0.8) +
    scale_color_gradient(low = "yellow", high = "darkblue") +
    labs(
      title = "Joint Behavior of Pressure, Wind, and Rainfall",
      x = "Mean Sea Level Pressure (hPa)",
      y = "Mean Wind Speed (m/s)",
      color = "Rainfall (mm)"
    ) +
    theme_minimal()
  
  # Multiple linear regression model
  rain_model <- lm(Rainfall ~ `Wind Mean Speed` + `Pressure Mean Sea Level`, data = extreme_days)
  
  # View model summary
  summary(rain_model)
  
  # Visualize the relationship (2D regression surface)
   
  library(ggplot2)
  
  ggplot(extreme_days, aes(x = `Pressure Mean Sea Level`, 
                           y = `Wind Mean Speed`, 
                           color = Rainfall)) +
    geom_point(size = 3, alpha = 0.8) +
    geom_smooth(method = "lm", se = TRUE, color = "red") +
    scale_color_gradient(low = "yellow", high = "darkblue") +
    labs(
      title = "Rainfall Dependence on Wind and Pressure",
      x = "Mean Sea Level Pressure (hPa)",
      y = "Mean Wind Speed (m/s)",
      color = "Rainfall (mm)"
    ) +
    theme_minimal()
  
  
  # Synoptic markers
  
  library(dplyr)
  library(ggplot2)
  
  # Define thresholds
  rain_threshold <- quantile(data$Rainfall, 0.85, na.rm = TRUE)  # top 15% rainfall
  pressure_threshold <- quantile(data$`Pressure Mean Sea Level`, 0.15, na.rm = TRUE)  # lowest 15% pressure
  
# Combine Year, Month, and Day into a Date
  
  library(dplyr)
  library(lubridate)
  
  data <- data %>%
    mutate(Date = make_date(Year, Month, Day))
  
  
  
  
  # Identify storm/flood candidate days
  storm_days <- data %>%
    filter(Rainfall > rain_threshold & `Pressure Mean Sea Level` < pressure_threshold) %>%
    select(Date, Rainfall, `Pressure Mean Sea Level`, `Wind Mean Speed`, `Wind Prevailing Direction`)
  
  # View potential flood-producing storm events
  nrow(storm_days)
  head(storm_days)
  print(storm_days)
  
  
  #Visualize candidate flood-producing storms
  
  library(ggplot2)
  
  ggplot(storm_days, aes(x = `Pressure Mean Sea Level`, y = Rainfall, label = Date)) +
    geom_point(color = "steelblue", size = 3, alpha = 0.7) +
    geom_text(vjust = -0.5, size = 3) +
    labs(title = "Candidate Flood-Producing Storm Days",
         x = "Sea-Level Pressure (hPa)",
         y = "Rainfall (mm)") +
    theme_minimal()
  
  --------------------------
    
   # Compound indices
    
    rain_threshold <- quantile(data$Rainfall, 0.85, na.rm = TRUE)          # top 15% rainfall
  wind_threshold <- quantile(data$`Wind Mean Speed`, 0.85, na.rm = TRUE) # top 15% wind
    
  
  #Create a compound index in your data
  
  data_compound <- data %>%
    mutate(
      high_rain = Rainfall > rain_threshold,
      strong_wind = `Wind Mean Speed` > wind_threshold,
      compound_event = high_rain & strong_wind
    )
  
  #Count and summarize compound events
  
  summary_compound <- data_compound %>%
    summarise(
      total_days = n(),
      high_rain_days = sum(high_rain, na.rm = TRUE),
      strong_wind_days = sum(strong_wind, na.rm = TRUE),
      compound_days = sum(compound_event, na.rm = TRUE),
      compound_proportion = compound_days / total_days
    )
  
  summary_compound
  
  # Visualize compound events
  
  library(ggplot2)
  
  ggplot(data_compound, aes(x = `Wind Mean Speed`, y = Rainfall, color = compound_event)) +
    geom_point(alpha = 0.7, size = 3) +
    scale_color_manual(values = c("grey", "red"), labels = c("Normal", "Compound Event")) +
    labs(title = "Compound Rainfall + Wind Events",
         x = "Wind Mean Speed (m/s)",
         y = "Rainfall (mm)",
         color = "Event Type") +
    theme_minimal()
  
  #Timeline of compound events
  
  ggplot(data_compound, aes(x = Date, y = as.numeric(compound_event))) +
    geom_point(color = "red", size = 2) +
    scale_y_continuous(breaks = c(0,1), labels = c("No", "Yes")) +
    labs(title = "Timeline of Compound Events",
         x = "Date",
         y = "Compound Event") +
    theme_minimal()
  
  
  ------------------------
    
  
  library(dplyr)
  library(lubridate)
  library(ggplot2)
  
  # Ensure Date column exists
  rain_diff <- rain_diff %>%
    mutate(Date = as.Date(paste(Year, Month, Day, sep = "-"), format = "%Y-%m-%d"))
  
  # Filter valid rows
  rain_clean <- rain_diff %>%
    filter(!is.na(Date) & !is.na(`Rainfall`))
  
  # Daily rainfall plot
  ggplot(rain_clean, aes(x = Date, y = `Rainfall`)) +
    geom_line(color = "blue") +
    labs(title = "Daily Rainfall Across Stations",
         x = "Date", y = "Rainfall (mm)") +
    theme_minimal()

  # Weekly aggregation (average or sum)
  rain_weekly <- rain_clean %>%
    mutate(Week = floor_date(Date, unit = "week", week_start = 1)) %>%
    group_by(Week) %>%
    summarise(Rainfall = sum(Rainfall_mm, na.rm = TRUE))  # or mean()
  
  # Plot weekly rainfall
  ggplot(rain_weekly, aes(x = Week, y = Rainfall)) +
    geom_line(color = "blue") +
    labs(title = "Weekly Rainfall Across Stations",
         x = "Week", y = "Total Rainfall (mm)") +
    theme_minimal()
  
  
  # Monthly aggregation
  rain_monthly <- rain_clean %>%
    mutate(Month = floor_date(Date, unit = "month")) %>%
    group_by(Month) %>%
    summarise(Rainfall = sum(Rainfall_mm, na.rm = TRUE))  # or mean()
  
  # Plot monthly rainfall
  ggplot(rain_monthly, aes(x = Month, y = Rainfall)) +
    geom_line(color = "blue") +
    labs(title = "Monthly Rainfall Across Stations",
         x = "Month", y = "Total Rainfall (mm)") +
    theme_minimal()
  
  ----------------------------
  
  import pandas as pd
  import numpy as np
  
  # Load your dataset
  df = pd.read_csv('data.csv', parse_dates=['date'])
  
  # Ensure your date is datetime
  df['date'] = pd.to_datetime(df['date'])
  
  # Create additional time columns
  df['year'] = df['date'].dt.year
  df['month'] = df['date'].dt.month
  df['day'] = df['date'].dt.day
  
  # Function to calculate statistics
  def rainfall_stats(group):
    total_rain = group['rainfall'].sum()
  mean_rain = group['rainfall'].mean()
  median_rain = group['rainfall'].median()
  std_rain = group['rainfall'].std()
  iqr_rain = group['rainfall'].quantile(0.75) - group['rainfall'].quantile(0.25)
  wet_days = (group['rainfall'] > 0).sum()
  total_days = len(group)
  wet_day_freq = wet_days / total_days
  
  return pd.Series({
    'total_rain': total_rain,
    'mean_rain': mean_rain,
    'median_rain': median_rain,
    'std_rain': std_rain,
    'iqr_rain': iqr_rain,
    'wet_days': wet_days,
    'wet_day_freq': wet_day_freq
  })
  
  # ---------------------------
  # Daily scale (here each day is a single row, so just calculate non-zero days)
  daily_stats = df.groupby('date').apply(rainfall_stats)
  
  # Monthly scale
  monthly_stats = df.groupby(['year', 'month']).apply(rainfall_stats)
  
  # Annual scale
  annual_stats = df.groupby('year').apply(rainfall_stats)
  
  # ---------------------------
  # Wind–rain interactions: extreme rainfall days
  extreme_threshold = df['rainfall'].quantile(0.95)  # top 5% rainfall
  extreme_rain_days = df[df['rainfall'] >= extreme_threshold]
  
  # Analyze wind patterns on extreme days
  wind_rain_stats = extreme_rain_days.groupby('wind_direction').agg({
    'wind_speed': ['mean', 'std'],
    'rainfall': ['mean', 'max']
  }).reset_index()
  
  # ---------------------------
  # Temperature–rainfall links
  # For example, correlation between daily rainfall and temperature
  temp_rain_corr = df[['temperature', 'rainfall']].corr().loc['temperature', 'rainfall']
  
  print("Daily stats sample:\n", daily_stats.head())
  print("Monthly stats sample:\n", monthly_stats.head())
  print("Annual stats sample:\n", annual_stats.head())
  print("Temperature-Rainfall correlation:", temp_rain_corr)
  print("Wind-Rain interactions on extreme days:\n", wind_rain_stats)
  
  
  
  
  import pandas as pd
  import numpy as np
  import matplotlib.pyplot as plt
  import seaborn as sns
  
  # Load dataset
  df = pd.read_csv('data.csv', parse_dates=['date'])
  
  # Create time columns
  df['year'] = df['date'].dt.year
  df['month'] = df['date'].dt.month
  df['day'] = df['date'].dt.day
  df['doy'] = df['date'].dt.dayofyear  # day of year
  
  # ---------------------------
  # Correlation with climate indices (ENSO, NAO)
  # Monthly aggregation for correlation
  monthly_data = df.groupby(['year', 'month']).agg({
    'rainfall': 'sum',
    'ENSO': 'mean',  # or latest monthly value
    'NAO': 'mean'
  }).reset_index()
  
  enso_corr = monthly_data['rainfall'].corr(monthly_data['ENSO'])
  nao_corr = monthly_data['rainfall'].corr(monthly_data['NAO'])
  
  print("Correlation with ENSO:", enso_corr)
  print("Correlation with NAO:", nao_corr)
  
  # ---------------------------
  # Seasonal shifts: wet season timing & peak intensity
  
  # Identify wet days and assign to wet season (example: months 6-9 as monsoon)
  wet_season_months = [6, 7, 8, 9]
  wet_season = df[df['month'].isin(wet_season_months)]
  
  # Peak rainfall day per year in wet season
  peak_rain_days = wet_season.groupby('year')['rainfall'].idxmax()
  peak_rain_info = df.loc[peak_rain_days, ['date', 'rainfall']]
  
  # Check if wet season is arriving earlier/later
  # Mean day-of-year of wet season rainfall
  wet_season_doy = wet_season.groupby('year')['doy'].mean().reset_index()
  wet_season_doy.rename(columns={'doy': 'mean_wet_season_doy'}, inplace=True)
  
  # Plot shifts over years
  plt.figure(figsize=(10,6))
  sns.lineplot(data=wet_season_doy, x='year', y='mean_wet_season_doy', marker='o')
  plt.title("Shift in Wet Season Timing Over Years")
  plt.ylabel("Mean Day of Year of Wet Season")
  plt.xlabel("Year")
  plt.show()
  
  # Peak rainfall intensity trend
  plt.figure(figsize=(10,6))
  sns.lineplot(data=peak_rain_info, x='date', y='rainfall', marker='o')
  plt.title("Peak Wet Season Rainfall Intensity Over Years")
  plt.ylabel("Peak Daily Rainfall (mm)")
  plt.xlabel("Year")
  plt.show()
  
  
    
  
  