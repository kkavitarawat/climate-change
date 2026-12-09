## Step 1: Install and load required packages

# Installs pacman only if you don't have it yet
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

# Checks, installs (only if missing), and loads all listed packages
pacman::p_load(  "ggplot2", "dplyr", "readr", "scales")

# Load libraries

library(ggplot2)
library(dplyr)
library(readr)
library(scales)

## Step 2: Import the dataset

temp_data <- read.csv("Dataset/2.csv", check.names = FALSE)

# Display the dataset
head(temp_data)

# Examine structure
str(temp_data)

# Summary statistics
summary(temp_data)

# Check column names
names(temp_data)

# Check missing values
colSums(is.na(temp_data))

## Step 3: Data preprocessing and cleaning

# Convert columns into numeric format

temp_data <- temp_data %>%
  mutate(
    Year = as.numeric(Year),
    `Departure from Average` =
      as.numeric(`Departure from Average`)
  )

# Remove missing and invalid observations

temp_clean <- temp_data %>%
  filter(
    !is.na(Year),
    !is.na(`Departure from Average`),
    Year >= 1850,
    Year <= 2025
  )

# Check cleaned dataset
head(temp_clean)

# Check number of observations
nrow(temp_clean)

# Check year range
range(temp_clean$Year)

## Step 4: Calculate decade averages

# Create decade variable and calculate averages

decade_avg <- temp_clean %>%
  mutate(
    Decade = floor(Year / 10) * 10
  ) %>%
  group_by(Decade) %>%
  summarise(
    Average_Temperature =
      mean(`Departure from Average`),
    Number_of_Years = n(),
    .groups = "drop"
  ) %>%
  mutate(
    Decade_Label = paste0(Decade, "s"),
    Period = ifelse(
      Decade >= 1970,
      "Recent Decades",
      "Earlier Decades"
    ),
    Completeness = ifelse(
      Number_of_Years < 10,
      "Partial Decade",
      "Complete Decade"
    )
  )

# Display decade averages

print(decade_avg)

# Check the summarized data

summary(decade_avg$Average_Temperature)


## Step 5: my_theme


## Step 6: Create the decade-average bar chart

# Create bar chart

decade_chart <- ggplot(
  decade_avg,
  aes(
    x = factor(Decade_Label,
               levels = Decade_Label),
    y = Average_Temperature,
    fill = Period
  )
) +
  
  # Draw decade-average bars
  
  geom_col(
    width = 0.75,
    color = "gray30"
  ) +
  
  # Add zero reference line
  
  geom_hline(
    yintercept = 0,
    color = "black",
    linewidth = 0.6
  ) +
  
  # Add values above or below bars
  
  geom_text(
    aes(
      label = sprintf("%.2f", Average_Temperature)
    ),
    vjust = ifelse(
      decade_avg$Average_Temperature >= 0,
      -0.5,
      1.4
    ),
    size = 2.8
  ) +
  
  # Identify partial decade
  
  annotate(
    "text",
    x = which(decade_avg$Decade == 2020),
    y = decade_avg$Average_Temperature[
      decade_avg$Decade == 2020
    ] + 0.12,
    label = "*",
    size = 5,
    fontface = "bold"
  ) +
  
  # Apply colors
  
  scale_fill_manual(
    values = c(
      "Earlier Decades" = "#7895B2",
      "Recent Decades" = "#D95F59"
    )
  ) +
  
  # Chart titles and labels
  
  labs(
    title = "Global Temperature Anomaly: Decade Averages (1850-2025)",
    
    subtitle = "Mean annual temperature anomaly (°C) across 14 complete decades",
    
    x = "Decade",
    
    y = "Average Temperature Departure (dataset units)",
    
    fill = "Time Period",
    
    caption = "Data Source: NOAA National Centers for Environmental Information (NCEI), Climate at a Glance"
  ) +
  
  # Format vertical axis
  
  scale_y_continuous(
    breaks = pretty_breaks(n = 8),
    expand = expansion(mult = c(0.08, 0.18))
  ) +
  
  # Apply professional theme
  
  my_theme

# Display chart

print(decade_chart)



## Step 7: Post-processing and validation

# Display recent decades only

recent_decades <- decade_avg %>%
  filter(Decade >= 1970)

print(recent_decades)

# Calculate change between consecutive decades

recent_decades <- recent_decades %>%
  arrange(Decade) %>%
  mutate(
    Change_From_Previous_Decade =
      Average_Temperature -
      lag(Average_Temperature)
  )

# Display comparison

print(recent_decades)

# Check whether each recent decade is warmer than the previous decade

recent_decades %>%
  filter(!is.na(Change_From_Previous_Decade)) %>%
  mutate(
    Warmer_Than_Previous = ifelse(
      Change_From_Previous_Decade > 0,
      "Yes",
      "No"
    )
  ) %>%
  print()


