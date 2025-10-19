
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

library(readxl)
data <- read_excel("data.xlsx")
View(data)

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

# Negative rainfall
data %>% filter(Rainfall < 0)

# Temperature outliers
data %>% filter(`Air Temperature Max Db` > 60 | `Air Temperature Min Db` < -80)

# Wind speed negative
data %>% filter(`Wind Mean Speed` < 0)

# Filter rows where pressure is outside realistic bounds
data %>% filter(`Pressure Mean Sea Level` < 800 | `Pressure Mean Sea Level` > 1100)

ggplot(data, aes(y = Rainfall)) +
  geom_boxplot(fill = "skyblue", color = "darkblue", outlier.color = "red", outlier.shape = 16) +
  labs(title = "Rainfall Outliers", y = "Rainfall (mm)")

summary(data$Rainfall)      # Min, median, mean, quartiles

hist(data$Rainfall, 
     breaks = 50, 
     col = "skyblue", 
     main = "Rainfall Distribution", 
     xlab = "Rainfall (mm)", 
     probability = TRUE)   # scale to probability for density

# Add density line
lines(density(data$Rainfall, bw = 1), col = "red", lwd = 2)

# Check elevation distribution
summary(data$Elevation)

summary(data$`Pressure Mean Sea Level`)
summary(data$`Pressure Max Sea Level`)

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
    total_days = n(),  # total number of days in that year
    freq_wet_days = rainy_days / total_days,  # proportion of wet days
    .groups = "drop"
  )

head(daily_stats)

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
), file = "Rainfall_Statistics.xlsx")

file.exists("Rainfall_Statistics.xlsx")

getwd()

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

##Statistical Trend Test
trend_model <- lm(total_rain ~ Year, data = annual_rain)
summary(trend_model)

MannKendall(annual_rain$total_rain)

--------------------
#Identify extreme rainfall days

#You can define extreme rainfall as top 5% of daily rainfall, or you can use Rx1day thresholds:
  
colnames(wind_summary)

  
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

# Rename columns correctly
wind_summary <- wind_summary %>%
  rename(
    Wind_Dir = `Wind Prevailing Direction`,
    Wind_Speed = mean_wind_speed
  )

# Create bar chart
ggplot(wind_summary, aes(x = Wind_Dir, y = Wind_Speed, fill = n_days)) +
  geom_col() +
  labs(
    title = "Wind Speed on Extreme Rainfall Days",
    x = "Wind Direction",
    y = "Mean Wind Speed (m/s)",
    fill = "Number of Days"
  ) +
  theme_minimal()

ggsave("wind_summary_chart.png", width = 8, height = 5)

#Scatter plot for wind vs rainfall

ggplot(extreme_rain, aes(x = `Wind Mean Speed`, y = Rainfall, color = `Wind Prevailing Direction`)) +
  geom_point(alpha = 0.7) +
  labs(
    title = "Wind Speed vs Rainfall on Extreme Rainfall Days",
    x = "Wind Mean Speed (m/s)",
    y = "Rainfall (mm)",
    color = "Wind Direction"
  ) +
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
    
    library(readxl)
  enso_data <- read_excel("nao.xlsx")
  View(enso_data)
    
 # Example ENSO data (Year, ENSO_index)
  head(enso_data)
  
  colnames(enso_data)
  
  # Columns: Year, ENSO_index
  
# problem
  rainfall_data <- data %>%
    mutate(Year = as.integer(Year))
  
  enso_data <- enso_data %>%
    mutate(Year = as.integer(Year))
  
  head(enso_data$Year)
  
  head(enso_data)
  
  head(rainfall_data)
  head(enso_data)
  
  # Merge datasets by 'Year' and check correlation
  
  library(dplyr)
  
  # Step 1: Create monthly rainfall averages (since ENSO data is monthly)
  rainfall_monthly <- rainfall_data %>%
    group_by(Year, Month) %>%
    summarise(Total_Rainfall = sum(Rainfall, na.rm = TRUE), .groups = "drop")
  
  # Step 2: Merge rainfall and ENSO data by Year and Month
  rain_climate <- rainfall_monthly %>%
    left_join(enso_data, by = c("Year", "Month"))
  
  # Step 3: Compute Pearson correlation
  correlation_result <- cor(
    rain_climate$Total_Rainfall,
    rain_climate$index,
    use = "complete.obs",
    method = "pearson"
  )
  
  # Step 4: Display the correlation
  correlation_result
  
  #Spearman correlation (non-parametric)
  
  cor(
    rain_climate$Total_Rainfall,
    rain_climate$index,
    use = "complete.obs",
    method = "spearman"
  )
  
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
  
  # Ensure your base data is 'data' or 'rainfall_data'
  # If 'rain_diff' is empty, use rainfall_data instead
  rain_clean <- rainfall_data %>%
    mutate(Date = as.Date(paste(Year, Month, Day, sep = "-"), format = "%Y-%m-%d")) %>%
    filter(!is.na(Date) & !is.na(Rainfall))
  
  # ✅ Check data
  head(rain_clean)
  
  # 📈 Daily rainfall plot
  ggplot(rain_clean, aes(x = Date, y = Rainfall)) +
    geom_line(color = "blue") +
    labs(
      title = "Daily Rainfall Across Stations",
      x = "Date",
      y = "Rainfall (mm)"
    ) +
    theme_minimal()
  
  # 📅 Weekly aggregation (sum of rainfall per week)
  rain_weekly <- rain_clean %>%
    mutate(Week = floor_date(Date, unit = "week", week_start = 1)) %>%
    group_by(Week) %>%
    summarise(Rainfall = sum(Rainfall, na.rm = TRUE))  # you can use mean() instead if needed
  
  # ✅ View weekly rainfall summary
  head(rain_weekly)
  
  library(dplyr)
  library(lubridate)
  library(ggplot2)
  
  # ✅ Use rainfall_data (not rain_diff)
  rain_clean <- rainfall_data %>%
    mutate(Date = as.Date(paste(Year, Month, Day, sep = "-"), format = "%Y-%m-%d")) %>%
    filter(!is.na(Date) & !is.na(Rainfall))
  
  # 📈 1️⃣ Daily rainfall plot
  ggplot(rain_clean, aes(x = Date, y = Rainfall)) +
    geom_line(color = "blue") +
    labs(
      title = "Daily Rainfall Across Stations",
      x = "Date",
      y = "Rainfall (mm)"
    ) +
    theme_minimal()
  
  # 📅 2️⃣ Weekly aggregation (total rainfall)
  rain_weekly <- rain_clean %>%
    mutate(Week = floor_date(Date, unit = "week", week_start = 1)) %>%
    group_by(Week) %>%
    summarise(Rainfall = sum(Rainfall, na.rm = TRUE))  # You can replace sum() with mean() if needed
  
  # Weekly rainfall plot
  ggplot(rain_weekly, aes(x = Week, y = Rainfall)) +
    geom_line(color = "blue") +
    labs(
      title = "Weekly Rainfall Across Stations",
      x = "Week",
      y = "Total Rainfall (mm)"
    ) +
    theme_minimal()
  
  # 📆 3️⃣ Monthly aggregation (total rainfall)
  rain_monthly <- rain_clean %>%
    mutate(Month = floor_date(Date, unit = "month")) %>%
    group_by(Month) %>%
    summarise(Rainfall = sum(Rainfall, na.rm = TRUE))
  
  # Monthly rainfall plot
  ggplot(rain_monthly, aes(x = Month, y = Rainfall)) +
    geom_line(color = "blue") +
    labs(
      title = "Monthly Rainfall Across Stations",
      x = "Month",
      y = "Total Rainfall (mm)"
    ) +
    theme_minimal()
  
  colnames(rain_clean)
  
  # Create rain_monthly
  
  library(dplyr)
  library(lubridate)
  
  rain_monthly <- rain_clean %>%
    mutate(Month = floor_date(Date, unit = "month")) %>%
    group_by(Month) %>%
    summarise(Rainfall = sum(Rainfall, na.rm = TRUE))
  
  dev.off()
  
  
  library(ggplot2)
  
  ggplot(rain_monthly, aes(x = Month, y = Rainfall)) +
    geom_line(color = "steelblue", linewidth = 1) +
    labs(
      title = "Monthly Rainfall Time Series",
      x = "Month",
      y = "Total Rainfall (mm)"
    ) +
    theme_minimal()
  
  # Visual Inspection of Rainfall Time Series
  
  # --- Load libraries ---
  library(dplyr)
  library(lubridate)
  library(ggplot2)
  
  # Aggregate to monthly rainfall
  rain_monthly <- rain_clean %>%
    mutate(Month = floor_date(Date, unit = "month")) %>%
    group_by(Month) %>%
    summarise(Rainfall = sum(Rainfall, na.rm = TRUE))
  
  # Line plot of the full time series
  ggplot(rain_monthly, aes(x = Month, y = Rainfall)) +
    geom_line(color = "steelblue", linewidth = 1) +
    labs(
      title = "Monthly Rainfall Time Series",
      x = "Month",
      y = "Total Rainfall (mm)"
    ) +
    theme_minimal()
  
  # Add Year and Month columns for seasonal analysis
  rain_monthly <- rain_monthly %>%
    mutate(
      Year = year(Month),
      Month_Num = month(Month),
      Month_Name = month(Month, label = TRUE, abbr = TRUE)
    )
  
  # Seasonal plot (mean rainfall for each month across years)
  seasonal_plot <- rain_monthly %>%
    group_by(Month_Name) %>%
    summarise(Avg_Rainfall = mean(Rainfall, na.rm = TRUE))
  
  ggplot(seasonal_plot, aes(x = Month_Name, y = Avg_Rainfall, group = 1)) +
    geom_line(color = "darkorange", linewidth = 1.2) +
    geom_point(color = "red", size = 2) +
    labs(
      title = "Average Monthly Rainfall (Seasonal Pattern)",
      x = "Month",
      y = "Average Rainfall (mm)"
    ) +
    theme_minimal()
  
  # Boxplot by month (to visualize distribution of rainfall)
  ggplot(rain_monthly, aes(x = Month_Name, y = Rainfall, fill = Month_Name)) +
    geom_boxplot(show.legend = FALSE, alpha = 0.7) +
    labs(
      title = "Distribution of Rainfall by Month",
      x = "Month",
      y = "Total Monthly Rainfall (mm)"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  # Load necessary packages
  
  install.packages("moments")
  library(moments)

  library(dplyr)
  library(ggplot2)
  library(zoo)       # for rolling calculations
  library(moments)   # for skewness and kurtosis
  
  rain_summary_stats <- rain_monthly %>%
    summarise(
      Mean = mean(Rainfall, na.rm = TRUE),
      Variance = var(Rainfall, na.rm = TRUE),
      Min = min(Rainfall, na.rm = TRUE),
      Max = max(Rainfall, na.rm = TRUE),
      Skewness = skewness(Rainfall, na.rm = TRUE),
      Kurtosis = kurtosis(Rainfall, na.rm = TRUE)
    )
  
  print("📊 Descriptive Statistics for Monthly Rainfall:")
  print(rain_summary_stats)
  
  library(openxlsx)
  write.xlsx(rain_summary_stats, "Rainfall_Descriptive_Statistics.xlsx")
  
  # Rolling mean and variance (detect heteroscedasticity)
  rain_roll <- rain_monthly %>%
    mutate(
      Rolling_Mean = rollmean(Rainfall, k = 12, fill = NA, align = "right"),   # 12-month window
      Rolling_Var  = rollapply(Rainfall, width = 12, FUN = var, fill = NA, align = "right")
    )
  
  # --- Rolling Mean Plot ---
  ggplot(rain_roll, aes(x = Month)) +
    geom_line(aes(y = Rainfall), color = "skyblue", alpha = 0.6) +
    geom_line(aes(y = Rolling_Mean), color = "red", linewidth = 1) +
    labs(
      title = "Rolling Mean of Monthly Rainfall (12-Month Window)",
      x = "Month",
      y = "Rainfall (mm)"
    ) +
    theme_minimal()
  
  # --- Rolling Variance Plot ---
  ggplot(rain_roll, aes(x = Month, y = Rolling_Var)) +
    geom_line(color = "darkgreen", linewidth = 1) +
    labs(
      title = "Rolling Variance of Monthly Rainfall (12-Month Window)",
      x = "Month",
      y = "Variance"
    ) +
    theme_minimal()
  
  # Histogram and Density Plot 
  ggplot(rain_monthly, aes(x = Rainfall)) +
    geom_histogram(aes(y = ..density..), bins = 30, fill = "steelblue", color = "white", alpha = 0.7) +
    geom_density(color = "red", linewidth = 1.2) +
    labs(
      title = "Histogram and Density of Monthly Rainfall",
      x = "Rainfall (mm)",
      y = "Density"
    ) +
    theme_minimal()
  
  # --- Load necessary libraries ---
  library(dplyr)
  library(zoo)
  library(ggplot2)
  library(tseries)   # For ADF and KPSS tests
  
  # --- Rolling mean and rolling variance ---
  roll_window <- 12  # 12 months ~ 1 year
  rain_monthly <- rain_monthly %>%
    mutate(
      roll_mean = rollmean(Rainfall, k = roll_window, fill = NA, align = "right"),
      roll_var  = rollapply(Rainfall, width = roll_window, FUN = var, fill = NA, align = "right")
    )
  
  # --- Plot rolling mean and variance ---
  ggplot(rain_monthly, aes(x = Month)) +
    geom_line(aes(y = Rainfall), color = "steelblue", linewidth = 1, alpha = 0.6) +
    geom_line(aes(y = roll_mean), color = "red", linewidth = 1) +
    geom_line(aes(y = roll_var), color = "green", linewidth = 1) +
    labs(
      title = "Monthly Rainfall with Rolling Mean (red) and Rolling Variance (green)",
      x = "Month",
      y = "Rainfall / Rolling Statistics"
    ) +
    theme_minimal()
  
  # --- Augmented Dickey-Fuller Test (ADF) ---
  adf_test <- adf.test(rain_monthly$Rainfall, alternative = "stationary")
  print(adf_test)
  
  # --- Load package ---
  library(openxlsx)
  
  # --- Extract ADF results into a data frame ---
  adf_results <- data.frame(
    Test = "ADF",
    Statistic = adf_test$statistic,
    Lag = adf_test$parameter,
    P_Value = adf_test$p.value,
    Alternative = adf_test$alternative
  )
  
  # --- Save to Excel ---
  write.xlsx(adf_results, file = "ADF_Test_Results.xlsx", sheetName = "ADF", rowNames = FALSE)
  
  # Optional: Print message
  cat("ADF test results saved to 'ADF_Test_Results.xlsx'\n")
  
  # --- KPSS Test ---
  kpss_test <- kpss.test(rain_monthly$Rainfall, null = "Level")
  print(kpss_test)
  
  # --- Load packages ---
  library(ggplot2)
  library(forecast)
  library(dplyr)
  
  # --- Convert to time series object ---
  # Assuming monthly data, start from first observation's year & month
  start_year <- as.numeric(format(min(rain_monthly$Month), "%Y"))
  start_month <- as.numeric(format(min(rain_monthly$Month), "%m"))
  
  rain_ts <- ts(rain_monthly$Rainfall, start = c(start_year, start_month), frequency = 12)
  
  # --- STL decomposition (additive) ---
  rain_stl <- stl(rain_ts, s.window = "periodic")
  
  # --- Plot STL decomposition ---
  autoplot(rain_stl) +
    ggtitle("STL Decomposition of Monthly Rainfall") +
    theme_minimal()
  
  # --- Optional: Seasonal subseries plot ---
  ggseasonplot(rain_ts, year.labels = TRUE, year.labels.left = TRUE) +
    ggtitle("Seasonal Subseries Plot of Monthly Rainfall") +
    ylab("Rainfall (mm)") +
    theme_minimal()
  
  # --- Load required packages ---
  library(ggplot2)
  library(forecast)
  
  # --- Convert to time series object if not done already ---
  start_year <- as.numeric(format(min(rain_monthly$Month), "%Y"))
  start_month <- as.numeric(format(min(rain_monthly$Month), "%m"))
  
  rain_ts <- ts(rain_monthly$Rainfall, start = c(start_year, start_month), frequency = 12)
  
  # --- Plot Autocorrelation Function (ACF) ---
  acf(rain_ts, main = "Autocorrelation Function (ACF) of Monthly Rainfall", lag.max = 36)
  
  # --- Plot Partial Autocorrelation Function (PACF) ---
  pacf(rain_ts, main = "Partial Autocorrelation Function (PACF) of Monthly Rainfall", lag.max = 36)
  
  # --- Optional: Using forecast package for nicer plotting ---
  ggAcf(rain_ts, lag.max = 36) + ggtitle("ACF Plot of Monthly Rainfall")
  ggPacf(rain_ts, lag.max = 36) + ggtitle("PACF Plot of Monthly Rainfall")
  
  # --- Load required packages ---
  install.packages("TSA")
  library(ggplot2)
  library(forecast)
  library(TSA)   # for periodogram
  
  # --- Convert to time series if not already done ---
  start_year <- as.numeric(format(min(rain_monthly$Month), "%Y"))
  start_month <- as.numeric(format(min(rain_monthly$Month), "%m"))
  rain_ts <- ts(rain_monthly$Rainfall, start = c(start_year, start_month), frequency = 12)
  
  # --- Seasonal Plot ---
  ggseasonplot(rain_ts, year.labels = TRUE, year.labels.left = TRUE) +
    ggtitle("Seasonal Plot of Monthly Rainfall") +
    ylab("Rainfall (mm)") +
    xlab("Month") +
    theme_minimal()
  
  # --- Subseries plot (monthly patterns across years) ---
  ggsubseriesplot(rain_ts) +
    ggtitle("Monthly Subseries Plot of Rainfall") +
    ylab("Rainfall (mm)") +
    xlab("Month") +
    theme_minimal()
  
  # --- Spectral Analysis (Periodogram) to detect dominant cycles ---
  rain_spec <- spec.pgram(rain_ts, log = "no", main = "Periodogram of Monthly Rainfall", taper = 0.1)
  
  # --- Install required packages if not already installed ---
  install.packages(c("forecast", "outliers", "ggplot2", "dplyr"))
  
  # --- Load libraries ---
  install.packages(c("forecast", "ggplot2", "dplyr", "zoo"))
  library(forecast)
  library(outliers)
  library(ggplot2)
  library(dplyr)
  
  # --- 1. Plot time series with visual anomalies ---
  ggplot(rain_monthly, aes(x = Month, y = Rainfall)) +
    geom_line(color = "steelblue", linewidth = 1) +
    geom_point(data = filter(rain_monthly, Rainfall > mean(Rainfall) + 2*sd(Rainfall)), 
               aes(x = Month, y = Rainfall), color = "red", size = 2) +
    labs(title = "Monthly Rainfall with Potential Anomalies",
         x = "Month",
         y = "Rainfall (mm)") +
    theme_minimal()
  
  # --- 2. Boxplot by Month/Season to identify extremes ---
  rain_monthly$MonthNum <- as.numeric(format(rain_monthly$Month, "%m"))
  
  ggplot(rain_monthly, aes(x = factor(MonthNum), y = Rainfall)) +
    geom_boxplot(fill = "lightblue") +
    labs(title = "Monthly Rainfall Distribution (Boxplot)",
         x = "Month",
         y = "Rainfall (mm)") +
    theme_minimal()
  
  # --- Install 'outliers' package if not installed ---
  install.packages("outliers")
  
  # --- Load libraries ---
  library(outliers)
  library(ggplot2)
  library(dplyr)
  library(zoo)
  
  # --- 3. Grubbs’ Test for single outlier detection ---
  grubbs_result <- grubbs.test(rain_monthly$Rainfall)
  print(grubbs_result)
  
  # --- 4. Optional: Use tsoutliers from forecast for multiple anomalies ---
  rain_ts <- ts(rain_monthly$Rainfall, start = c(start_year, start_month), frequency = 12)
  ts_outliers <- tsoutliers(rain_ts)
  print(ts_outliers)
  
  # --- 5. Highlight detected outliers in the time series ---
  outlier_idx <- ts_outliers$index
  ggplot(rain_monthly, aes(x = Month, y = Rainfall)) +
    geom_line(color = "steelblue", linewidth = 1) +
    geom_point(data = rain_monthly[outlier_idx, ], aes(x = Month, y = Rainfall), color = "red", size = 2) +
    labs(title = "Monthly Rainfall with Detected Outliers (tsoutliers)",
         x = "Month",
         y = "Rainfall (mm)") +
    theme_minimal()
  
  # --- Load libraries ---
  library(ggplot2)
  library(dplyr)
  library(zoo)
  
  # Example: Correlation between Rainfall and Mean Air Temperature
  # Make sure your dataset has these columns: Rainfall, Air Temperature Mean Db
  rain_exo <- rain_clean %>%
    mutate(Month = floor_date(Date, "month")) %>%
    group_by(Month) %>%
    summarise(
      Rainfall = sum(Rainfall, na.rm = TRUE),
      TempMean = mean(`Air Temperature Mean Db`, na.rm = TRUE)
    )
  
  # --- Scatter plot ---
  ggplot(rain_exo, aes(x = TempMean, y = Rainfall)) +
    geom_point(color = "steelblue") +
    geom_smooth(method = "lm", color = "red") +
    labs(title = "Scatter Plot: Rainfall vs Mean Temperature",
         x = "Mean Air Temperature (°C)",
         y = "Total Rainfall (mm)") +
    theme_minimal()
  
  # --- Calculate correlation coefficient ---
  cor_rain_temp <- cor(rain_exo$Rainfall, rain_exo$TempMean, use = "complete.obs")
  print(paste("Correlation between Rainfall and Mean Temperature:", round(cor_rain_temp, 3)))
  
  # --- Cross-Correlation Function (CCF) ---
  # To see lead-lag relationships
  ccf_result <- ccf(rain_exo$TempMean, rain_exo$Rainfall, lag.max = 12, main = "CCF: Rainfall vs Temperature")
  
  # --- Load required libraries ---
  library(Kendall)  # Mann-Kendall test
  library(trend)    # Sen's slope
  library(ggplot2)
  library(dplyr)
  library(lubridate)
  
  # --- Prepare monthly rainfall series if not already done ---
  rain_monthly <- rain_clean %>%
    mutate(Month = floor_date(Date, "month")) %>%
    group_by(Month) %>%
    summarise(Rainfall = sum(Rainfall, na.rm = TRUE))
  
  # --- 1. Mann-Kendall Trend Test ---
  mk_test <- MannKendall(rain_monthly$Rainfall)
  print(mk_test)
  
  # --- 2. Sen's Slope Estimator ---
  sen_slope <- sens.slope(rain_monthly$Rainfall)
  print(sen_slope)
  
  # --- 3. Plot rainfall with Sen's slope trend line ---
  rain_monthly <- rain_monthly %>%
    mutate(
      Trend = sen_slope$estimates * (1:nrow(rain_monthly)) + rain_monthly$Rainfall[1]
    )
  
  ggplot(rain_monthly, aes(x = Month)) +
    geom_line(aes(y = Rainfall), color = "steelblue", linewidth = 1) +
    geom_line(aes(y = Trend), color = "red", linewidth = 1, linetype = "dashed") +
    labs(
      title = "Monthly Rainfall with Sen's Slope Trend",
      x = "Month",
      y = "Total Rainfall (mm)"
    ) +
    theme_minimal()
  
  
  
  
  
  
    
    
  
  