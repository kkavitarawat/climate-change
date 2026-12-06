# Install Required Packages


# Run required libraries

library(dplyr)
library(ggplot2)


# Custom Code


# Import your CSV file

temp_data <- read.csv("C:/Users/vinsi/Downloads/Dataset/Dataset1.csv", check.names = FALSE)
head(temp_data, 5)

#View(temp_data)

# Identify the latest year
latest_year <- max(temp_data$Year, na.rm = TRUE)

# Create line chart
ggplot(temp_data, aes(x = Year, y = Extent)) +
  
  # Line showing yearly trend
  geom_line(color = "steelblue", linewidth = 1) +
  
  # Points for all years
  geom_point(color = "steelblue", size = 2) +
  
  # Highlight latest year
  geom_point(
    data = temp_data %>% filter(Year == latest_year),
    aes(x = Year, y = Extent),
    color = "red",
    size = 4
  ) +
  
  # Label latest year
  geom_text(
    data = temp_data %>% filter(Year == latest_year),
    aes(label = paste("Latest:", Year)),
    color = "red",
    vjust = -1,
    hjust = 1
  ) +
  
  labs(
    title = "Yearly Trend in Sea Ice Extent (1979–2026)",
    subtitle = "Annual September Variations in Sea Ice Extent",
    x = "Year",
    y = "Extent",
    caption = "Figure 1: Annual Changes in Arctic Sea Ice Extent and Area (September )"
  ) +
    my_theme















