## Step 1: Install and load packages

# Installs pacman only if you don't have it yet
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

# Checks, installs (only if missing), and loads all listed packages
pacman::p_load(  "ggplot2", "dplyr", "readr", "scales", "stringr")

# Load packages
library(ggplot2)
library(dplyr)
library(readr)
library(scales)
library(stringr)

## Step 2: Import the dataset
ice_data <- read.csv("Dataset/1.csv", check.names = FALSE)

# Display initial dataset
head(ice_data)
# Check dataset structure
str(ice_data)
# Check dimensions
dim(ice_data)


## Step 3: Preprocessing and data cleaning

# Remove leading and trailing spaces from column names
names(ice_data) <- trimws(names(ice_data))

# Check column names
print(names(ice_data))

# Convert columns into appropriate data types
ice_data$year <- as.numeric(ice_data$year)
ice_data$mo <- as.numeric(ice_data$mo)
ice_data$region <- trimws(as.character(ice_data$region))
ice_data$extent <- as.numeric(ice_data$extent)
ice_data$area <- as.numeric(ice_data$area)

# Filter September observations for Northern Hemisphere
ice_september <- subset(
  ice_data,
  mo == 9 & region == "N"
)

# Sort observations by year
ice_september <- ice_september[
  order(ice_september$year),
]

# Verify cleaned dataset
print(head(ice_september))
print(tail(ice_september))

# Check number of observations
nrow(ice_september)

## Step 4: Calculate percentage decline

# Identify first and latest observations
starting_year <- ice_september[
  which.min(ice_september$year), ]

ending_year <- ice_september[
  which.max(ice_september$year), ]

# Extract values
start_year <- starting_year$year
end_year <- ending_year$year

start_extent <- starting_year$extent
end_extent <- ending_year$extent

# Calculate absolute decline
absolute_decline <- start_extent - end_extent

# Calculate percentage decline
percentage_decline <- (
  absolute_decline / start_extent
) * 100

# Display results
cat("\n--- ARCTIC SEA ICE DECLINE ANALYSIS ---\n")

cat("Starting Year:", start_year, "\n")

cat("Starting Extent:",
    start_extent, "million km2\n")

cat("Latest Year:", end_year, "\n")

cat("Latest Extent:",
    end_extent, "million km2\n")

cat("Absolute Decline:",
    round(absolute_decline, 2), "million km2\n")

cat("Percentage Decline:",
    round(percentage_decline, 1), "%\n")

## Step 5: Prepare the latest-year highlight and trend line

# Identify latest year for highlighting
latest_point <- ice_september %>%
  slice_max(year, n = 1)

# Create annotation text
annotation_text <- paste0(
  latest_point$year,
  ": ",
  round(latest_point$extent, 2),
  " million km2\n",
  round(percentage_decline, 1),
  "% lower than 1979"
)

# Calculate linear trend
trend_model <- lm(
  extent ~ year,
  data = ice_september
)

# View trend model
summary(trend_model)

# Calculate trend statistics
trend_slope <- coef(trend_model)[2]

trend_r_squared <- summary(
  trend_model
)$r.squared

cat("Annual linear trend:",
    round(trend_slope, 3),
    "million km2 per year\n")

cat("R-squared:",
    round(trend_r_squared, 3), "\n")

## Step 6: Create the line chart

# Create Arctic Sea Ice Extent Line Chart

arctic_plot <- ggplot(
  ice_september,
  aes(x = year, y = extent)
) +
  
  # Historical sea ice extent line
  geom_line(
    aes(
      color = "September sea ice extent"
    ),
    linewidth = 1.1
  ) +
  
  # Historical observation points
  geom_point(
    color = "#2878B5",
    size = 2,
    alpha = 0.75
  ) +
  
  # Linear trend line
  geom_smooth(
    aes(
      linetype = "Long-term linear trend"
    ),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    color = "grey35",
    linewidth = 1
  ) +
  
  # Highlight latest year
  geom_point(
    data = latest_point,
    aes(
      x = year,
      y = extent,
      color = "Latest year (2026)"
    ),
    size = 4.5
  ) +
  
  # Latest year annotation
  geom_label(
    data = latest_point,
    aes(
      x = year,
      y = extent,
      label = annotation_text
    ),
    inherit.aes = FALSE,
    nudge_x = -2.2,
    nudge_y = 1.0,
    size = 3.5,
    fontface = "bold",
    fill = "#FFF1D6",
    color = "#7A4300",
    label.padding = unit(0.35, "lines")
  ) +
  
  # Chart title and subtitle
  labs(
    title = "Arctic Sea Ice Extent Trend (1979–2026)",
    
    subtitle = "Annual September Variations in Sea Ice Extent"
    ,
    
    x = "Year",
    
    y = "Sea Ice Extent (Million km²)",
    
    color = "Data series",
    
    linetype = "Trend",
    
    caption = "Data Source: National Snow and Ice Data Center (NSIDC), Sea Ice Index, Version 4 (G02135), September Month"
  ) + 
  
  # Color and line style
  scale_color_manual(
    values = c(
      "September sea ice extent" = "#2878B5",
      "Latest year (2026)" = "#E87518"
    )
  ) +
  
  scale_linetype_manual(
    values = c(
      "Long-term linear trend" = "dashed"
    )
  ) +
  
  # Axis formatting
  scale_x_continuous(
    breaks = seq(1980, 2025, by = 5),
    limits = c(1979, 2030),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  
  scale_y_continuous(
    limits = c(0, 9),
    breaks = seq(0, 9, by = 1),
    labels = scales::label_number()
  ) +
  my_theme

# Display chart
print(arctic_plot)