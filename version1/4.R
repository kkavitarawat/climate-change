

## Step 1: Install and load required packages

# Installs pacman only if you don't have it yet
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

# Checks, installs (only if missing), and loads all listed packages
pacman::p_load(  "ggplot2", "tidyverse", "ggrepel", "scales")

# Load libraries

library(tidyverse)
library(ggplot2)
library(ggrepel)
library(scales)



## Step 2: Import the dataset

co2_data <- read.csv("Dataset/4.csv", check.names = FALSE)

# Inspect original dataset
head(co2_data)
tail(co2_data)
str(co2_data)
summary(co2_data)

# Check column names
names(co2_data)


## Step 3: Data Preprocessing

# Keep only the required columns
co2_clean <- co2_data %>%
  select(year, mean, unc)

# Convert variables into appropriate formats
co2_clean <- co2_clean %>%
  mutate(
    year = as.integer(year),
    mean = as.numeric(mean),
    unc = as.numeric(unc)
  )

# Remove duplicate observations
co2_clean <- co2_clean %>%
  distinct(year, .keep_all = TRUE)

# Remove incomplete observations
co2_clean <- co2_clean %>%
  drop_na(year, mean, unc)

# Sort observations chronologically
co2_clean <- co2_clean %>%
  arrange(year)

# Check valid values
stopifnot(
  all(co2_clean$year >= 1900),
  all(is.finite(co2_clean$mean)),
  all(is.finite(co2_clean$unc)),
  all(co2_clean$unc >= 0)
)

# Check for consecutive annual observations
missing_years <- setdiff(
  seq(min(co2_clean$year), max(co2_clean$year)),
  co2_clean$year
)

if (length(missing_years) > 0) {
  print(paste(
    "Missing years:",
    paste(missing_years, collapse = ", ")
  ))
} else {
  print("No missing years in the annual sequence.")
}

# Inspect cleaned dataset
print(head(co2_clean))
print(summary(co2_clean))


## Step 4: Create Additional Variables

# Calculate uncertainty range
co2_clean <- co2_clean %>%
  mutate(
    lower = mean - unc,
    upper = mean + unc
  )

# Calculate year-to-year CO2 changes
co2_clean <- co2_clean %>%
  mutate(
    annual_change = mean - lag(mean),
    percentage_change =
      (annual_change / lag(mean)) * 100
  )

# Calculate increase from first observation
baseline_co2 <- first(co2_clean$mean)

co2_clean <- co2_clean %>%
  mutate(
    increase_from_baseline = mean - baseline_co2
  )


## Step 5: Create Policy Milestone Dataset


policy_milestones <- tibble(
  year = c(1979, 1988, 1992, 1997, 2005, 2015, 2018, 2021, 2023, 2024, 2025),
  
  policy = c(
    "World Climate Conference 1979",
    "IPCC Established 1988",
    "UNFCCC Adopted 1992",
    "Kyoto Protocol 1997",
    "Kyoto Protocol in Force 2005",
    "Paris Agreement 2015",
    "Initial IMO Strategy 2018",
    "Glasgow Climate Pact 2021",
    "Revised IMO Strategy 2023",
    "EU ETS Maritime 2024",
    "FuelEU Maritime 2025"
  )
)

# Check milestone dataset
print(policy_milestones)


## Step 6: Create Line Chart


# 1. Assign staggered heights and horizontal alignments
policy_milestones$y_pos <- c(
  420, # 1979: World Climate Conference
  402, # 1988: IPCC Established
  384, # 1992: UNFCCC Adopted
  420, # 1997: Kyoto Protocol
  402, # 2005: Kyoto Protocol in Force
  436, # 2015: Paris Agreement (moved higher to clear 2025)
  384, # 2018: Initial IMO Strategy
  348, # 2021: Glasgow Climate Pact
  402, # 2023: Revised IMO Strategy
  366, # 2024: EU ETS Maritime
  420  # 2025: FuelEU Maritime
)

policy_milestones$hjust_val <- c(
  0.5, # 1979
  0.5, # 1988
  0.5, # 1992
  0.5, # 1997
  0.5, # 2005
  1.0, # 2015: extends left so it never touches 2018–2025
  1.0, # 2018: extends left into open space above the line
  0.0, # 2021: extends right into open space
  0.0, # 2023: extends right into open space
  0.0, # 2024: extends right into open space
  0.0  # 2025: extends right into open space
)


co2_chart <- ggplot(
  co2_clean,
  aes(x = year, y = mean)
) +
  
  # Uncertainty range
  geom_ribbon(
    aes(
      ymin = lower,
      ymax = upper,
      fill = "Uncertainty range"
    ),
    alpha = 0.20
  ) +
  
  # CO2 trend line
  geom_line(
    aes(color = "Annual mean CO2"),
    linewidth = 1.1
  ) +
  
  # Data points
  geom_point(
    aes(color = "Annual mean CO2"),
    size = 1.5
  ) +
  
  # Policy milestone reference lines
  geom_vline(
    data = policy_milestones,
    aes(
      xintercept = year,
      linetype = "Policy milestones"
    ),
    color = "firebrick",
    linewidth = 0.65,
    alpha = 0.85
  ) +
  
  # Policy labels
  geom_label(
    data = policy_milestones,
    aes(
      x = year,
      y = y_pos,
      label = policy,
      hjust = hjust_val
    ),
    inherit.aes = FALSE,
    size = 3,
    label.padding = unit(0.25, "lines"),
    fill = "white",
    color = "black"
  ) +
  
  # Axis and legend formatting
  scale_x_continuous(
    breaks = seq(1960, 2030, by = 10),
    limits = c(1958, 2048),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  coord_cartesian(clip = "off") +
  
  scale_y_continuous(
    breaks = seq(300, 450, by = 25),
    labels = label_number(accuracy = 1),
    limits = c(300, 450),
    expand = expansion(mult = c(0, 0))
  ) +
  
  scale_color_manual(
    name = "CO2 measurements",
    values = c(
      "Annual mean CO2" = "darkblue"
    )
  ) +
  
  scale_fill_manual(
    name = "Uncertainty",
    values = c(
      "Uncertainty range" = "skyblue"
    )
  ) +
  
  scale_linetype_manual(
    name = "Reference markers",
    values = c(
      "Policy milestones" = "dashed"
    )
  ) +
  
  # Chart title and context
  labs(
    title = "CO2 Concentration Trend with Climate Policy Milestones",
    subtitle = "Annual Mean Atmospheric CO2 Levels (1959–2025)",
    
    x = "Year",
    
    y = expression(
      "Annual mean atmospheric CO"[2] *
        " concentration (ppm)"
    ),
    
    caption = "Dataset Source: NOAA Global Monitoring Laboratory (GML) – Mauna Loa Annual Mean Atmospheric CO2",
  ) +
  my_theme

# Display chart in RStudio
print(co2_chart)







