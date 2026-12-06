# Step 1: Install and load required packages
install.packages("ggplot2")
install.packages("dplyr")

library(ggplot2)
library(dplyr)

temp_data <- read.csv("C:/Users/vinsi/Downloads/Dataset/Dataset4.csv", check.names = FALSE)
head(temp_data, 5)

names(temp_data)

# Create policy milestone data
milestones <- data.frame(
  Year = c(1979, 1988, 1992, 1997, 2005, 2015, 2021),
  policy = c(
    "World Climate Conference",
    "IPCC Established",
    "UNFCCC Adopted",
    "Kyoto Protocol",
    "Kyoto Protocol in Force",
    "Paris Agreement",
    "Glasgow Climate Pact"
  ),
  label_y = rep(380, 7) 
)

# Create line chart with policy milestones
ggplot(temp_data, aes(x = Year, y = Mean)) +
  
  # Uncertainty band
  geom_ribbon(
    aes(ymin = Mean - UNC, ymax = Mean + UNC),
    fill = "lightblue",
    alpha = 0.4
  ) +
  
  # Main trend line
  geom_line(
    color = "steelblue",
    linewidth = 1.1
  ) +
  
  # Data points
  geom_point(
    color = "darkblue",
    size = 1.5
  ) +
  
  # Vertical policy milestone lines
  geom_vline(
    data = milestones,
    aes(xintercept = Year),
    color = "red",
    linetype = "dashed",
    linewidth = 0.6,
    inherit.aes = FALSE
  ) +
  
  # Policy milestone labels
  geom_text(
    data = milestones,
    aes(x = Year + 0.5, y = label_y, label = policy),
    angle = 90,
    hjust = 0,
    size = 3,
    vjust = 0.5,
    color = "black",
    fontface = "bold",
    inherit.aes = FALSE
  ) +
  # Chart title and axis labels
  labs(
    title = "CO2 Concentration Trend with Climate Policy Milestones",
    subtitle = "Annual Mean Atmospheric CO2 Levels (1959–2025)",
    x = "Year",
    y = "CO2 Concentration (ppm)",
    caption = "Figure 4: Line Chart with Policy Milestones"
  ) +
  
  # Axis formatting
  scale_x_continuous(breaks = seq(1959, 2025, by = 5)) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.25))) +
  my_theme