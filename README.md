# Rainfall Patterns and Extreme Weather Events (2018–2024)

## Objective
To analyse rainfall variability, extreme rainfall events and potential flood risk using statistical and time-series methods.

## Data
Daily meteorological records from multiple stations, 2018–2024 (rainfall, temperature and pressure), with a data-completeness summary (`Data_Completeness.xlsx`).

## Methods
- Data cleaning, checks of data completeness and missing values across stations, and outlier detection.
- Seasonality and dependence: STL decomposition and autocorrelation analysis.
- Trend and change-point testing: Mann–Kendall test, Sen's slope and Pettitt test.
- Extreme value analysis: fitting the generalised extreme value (GEV) distribution.

**Software:** R (dplyr, ggplot2, lubridate, zoo, forecast, trend, Kendall, extRemes), Excel.

## Main findings
- No significant long-term trend in rainfall over the study period.
- Extreme rainfall events showed heavy-tailed behaviour.
- The results are relevant to flood-risk management and climate-resilience planning.

## Files
- `rainfall Project Complete Code 2.R`: full analysis code
- `rainfall Code project  1 .R`: earlier version of the analysis code
- `rainfall Project .pdf`: analysis report
- `steps of analysis .pdf`: outline of the analysis steps
- `Data_Completeness.xlsx`, `nao.xlsx`: supporting data files

<img width="468" height="173" alt="Summary figure" src="https://github.com/user-attachments/assets/e7a7f303-5969-4952-81c3-a36bb29441ef" />

## Author
Maryam Alburai, MSc Mathematics & Statistics ([github.com/mrymyosef](https://github.com/mrymyosef))
