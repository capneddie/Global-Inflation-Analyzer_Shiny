# global.R
library(shiny)
library(plotly)
library(dplyr)
library(tidyr)
library(forecast)
library(zoo)

# Read the API CSV file
raw_data <- read.csv("API_FP.CPI.TOTL.ZG_DS2_en_csv_v2_115367.csv", 
                     skip = 3,        # First 3 rows are metadata in API format
                     header = TRUE, 
                     stringsAsFactors = FALSE)

# Remove empty columns and indicator metadata columns
raw_data <- raw_data[, !names(raw_data) %in% c("Indicator.Name", "Indicator.Code", "")]

# Rename first two columns
names(raw_data)[1:2] <- c("Country", "Country_Code")

# Remove rows that are regions/groups (not actual countries) - optional
# raw_data <- raw_data[!grepl("^IDA|^IBRD|^IDA", raw_data$Country_Code), ]

# Reshape from wide to long
inflation_long <- raw_data %>%
  pivot_longer(
    cols = -c(Country, Country_Code),
    names_to = "Year",
    values_to = "Inflation"
  ) %>%
  mutate(
    Year = as.numeric(gsub("X", "", Year)),
    Inflation = as.numeric(Inflation)
  ) %>%
  filter(!is.na(Inflation), !is.na(Year))

# Create country choices for dropdown
country_choices <- sort(unique(inflation_long$Country))