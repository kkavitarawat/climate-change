
## Step 1: Install and load required packages

# Installs pacman only if you don't have it yet
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

# Checks, installs (only if missing), and loads all listed packages
pacman::p_load("tidyverse", "lubridate", "scales")

# Load libraries
library(tidyverse)
library(lubridate)
library(scales)

## STEP 2: Import the dataset

disasters_data <- read.csv("Dataset/6.csv", check.names = FALSE)


# Inspect the dataset
glimpse(disasters_data)
head(disasters_data)
summary(disasters_data)

# Check column names
names(disasters_data)


## STEP 3: Data preprocessing and cleaning

disasters_clean <- disasters_data %>%
  
  # Remove leading/trailing spaces from column names
  rename_with(trimws) %>%
  
  # Convert date columns into Date format
  mutate(
    `Begin Date` = as.Date(
      as.character(`Begin Date`),
      format = "%Y%m%d"
    ),
    
    `End Date` = as.Date(
      as.character(`End Date`),
      format = "%Y%m%d"
    )
  ) %>%
  
  # Remove records without valid starting dates
  filter(!is.na(`Begin Date`)) %>%
  
  # Remove duplicate disaster records
  distinct() %>%
  
  # Create year and decade variables
  mutate(
    Year = year(`Begin Date`),
    
    Decade = paste0(
      floor(Year / 10) * 10,
      "s"
    )
  ) %>%
  
  # Sort records chronologically
  arrange(`Begin Date`)


## STEP 4: Check the cleaned data

cat("Total records:", nrow(disasters_clean), "\n")

cat(
  "First disaster date:",
  as.character(min(disasters_clean$`Begin Date`)),
  "\n"
)

cat(
  "Last disaster date:",
  as.character(max(disasters_clean$`Begin Date`)),
  "\n"
)

# Check missing values
colSums(is.na(disasters_clean))


## STEP 5: Calculate annualized frequency by decade

# Determine the observation period
first_year <- min(year(disasters_clean$`Begin Date`))
last_date <- max(disasters_clean$`Begin Date`)

# Use the full decade for completed decades.
# For the final incomplete decade, use the actual
# observation period through the last available date.

annualized_frequency <- disasters_clean %>%
  
  mutate(
    Decade_Start = floor(Year / 10) * 10
  ) %>%
  
  group_by(Decade_Start) %>%
  
  summarise(
    Total_Disasters = n(),
    .groups = "drop"
  ) %>%
  
  mutate(
    
    Decade = paste0(Decade_Start, "s"),
    
    Period_Start = as.Date(
      paste0(Decade_Start, "-01-01")
    ),
    
    Period_End = as.Date(
      paste0(Decade_Start + 10, "-01-01")
    ),
    
    # Do not extend the final incomplete decade
    Period_End = pmin(
      Period_End,
      last_date + days(1)
    ),
    
    # Convert observed days into years
    Years_Observed = as.numeric(
      Period_End - Period_Start
    ) / 365.2425,
    
    # Calculate annualized disaster frequency
    Annualized_Frequency = Total_Disasters /
      Years_Observed
  ) %>%
  
  arrange(Decade_Start)


## STEP 6: Format the final analysis dataset

annualized_frequency <- annualized_frequency %>%
  
  mutate(
    Decade = factor(
      Decade,
      levels = Decade
    ),
    
    Annualized_Frequency = round(
      Annualized_Frequency,
      2
    )
  )

# Display results
print(annualized_frequency)


## STEP 7: Calculate the headline comparison

baseline_1980s <- annualized_frequency %>%
  filter(Decade_Start == 1980) %>%
  pull(Annualized_Frequency)

latest_frequency <- annualized_frequency %>%
  filter(Decade_Start == max(Decade_Start)) %>%
  pull(Annualized_Frequency)

increase_multiple <- latest_frequency /
  baseline_1980s

cat(
  "\n1980s annualized frequency:",
  baseline_1980s,
  "disasters per year\n"
)

cat(
  "Latest decade annualized frequency:",
  latest_frequency,
  "disasters per year\n"
)

cat(
  "Increase multiple:",
  round(increase_multiple, 1),
  "times\n"
)


## STEP 8: Create annotation labels

annualized_frequency <- annualized_frequency %>%
  
  mutate(
    Bar_Label = sprintf(
      "%.1f",
      Annualized_Frequency
    )
  )


## STEP 9: Generate the column chart

disaster_chart <- ggplot(
  annualized_frequency,
  aes(
    x = Decade,
    y = Annualized_Frequency
  )
) +
  
  # Column bars
  geom_col(
    fill = "#2878A5",
    width = 0.65
  ) +
  
  # Values displayed above each column
  geom_text(
    aes(label = Bar_Label),
    vjust = -0.6,
    size = 4.5,
    fontface = "bold",
    color = "#243746"
  ) +
  
  # Main title
  labs(
    title = "Disaster Frequency by Decade",
    
    # Subtitle
    subtitle = "Average number of disasters per year (1980–2024)",
    
    # Axis titles
    x = "Decade",
    
    y = "Annualized frequency (disasters per year)",
    
    # Caption and source
    caption = "Dataset Source: U.S. Billion-Dollar Weather and Climate Disasters (NOAA, NCEI)"
  ) +
  
  # Y-axis formatting
  scale_y_continuous(
    limits = c(0, NA),
    breaks = pretty_breaks(n = 6),
    expand = expansion(mult = c(0, 0.15))
  ) +
  my_theme

# Display chart
print(disaster_chart)


