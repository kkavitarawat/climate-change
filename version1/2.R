# Install packages (run only if not already installed)
install.packages("ggplot2")
install.packages("dplyr")

# Load libraries
library(ggplot2)
library(dplyr)

temp_data <- read.csv("C:/Users/vinsi/Downloads/Dataset/Dataset2.csv", check.names = FALSE)
head(temp_data, 5)

#names(temp_data)

# Rename the 2nd column to avoid special-character (°) encoding issues in R
colnames(temp_data)[2] <- "Anomaly_C"


# Group by decade (1880s–2010s) and calculate average anomalies
decade_summary <- temp_data %>%
  filter(!is.na(Year), !is.na(Anomaly_C)) %>%
  mutate(
    Decade = paste0(floor(Year / 10) * 10, "s"),
    Direction = ifelse(Anomaly_C >= 0, "Above Baseline", "Below Baseline")
  ) %>%
  group_by(Decade) %>%
  summarise(
    Avg_Anomaly_C = mean(Anomaly_C),
    .groups = "drop"
  ) %>%
  mutate(Status = ifelse(Avg_Anomaly_C >= 0, "Warmer", "Cooler"))


# Create the bar chart
ggplot(decade_summary, aes(x = Decade, y = Avg_Anomaly_C, fill = Status)) +
  geom_col(color = "black", width = 0.65) +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.8) +
  geom_text(
    aes(
      label = sprintf("%.2f", Avg_Anomaly_C),
      vjust = ifelse(Avg_Anomaly_C >= 0, -0.5, 1.4)
    ),
    fontface = "bold",
    size = 3.3
  ) +
  scale_fill_manual(values = c("Cooler" = "#4a90e2", "Warmer" = "#e05a47")) +
  scale_y_continuous(
    limits = c(-0.40, 0.92),
    breaks = seq(-0.4, 0.8, by = 0.2),
    labels = function(x) paste0(x, " °C")
  ) +
  labs(
    title = "Global Temperature Anomaly: Decade Averages (1850–2020)",
    subtitle = "Mean annual temperature anomaly (°C) across 14 complete decades",
    caption = "Figure 2: Decadal Trends in Temperature Departures from Average (1850–2020)",
    x = "Decade",
    y = "Average Temperature Anomaly (°C)",
    fill = "Decade Average"
  ) +
  my_theme












