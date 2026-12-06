install.packages(c("ggplot2", "dplyr", "lubridate", "tibble"))

library(ggplot2)
library(dplyr)
library(lubridate)
library(tibble)

temp_data <- read.csv("C:/Users/vinsi/Downloads/Dataset/Dataset6.csv", check.names = FALSE)
head(temp_data, 5)


# Extract year from Begin Date
temp_data$Year <- as.numeric(
  substr(as.character(temp_data$`Begin Date`), 1, 4)
)

# Create decade variable
temp_data$Decade <- paste0(
  (temp_data$Year %/% 10) * 10,
  "s"
)

# Count disasters by decade
decade_frequency <- aggregate(
  Year ~ Decade,
  data = temp_data,
  FUN = length
)

# Define number of years covered in each decade
decade_frequency$Years <- c(10, 10, 10, 10, 5)

# Calculate annualized frequency
decade_frequency$Annualized_Frequency <-
  decade_frequency$Year / decade_frequency$Years

# Display results
print(decade_frequency)

# Create column chart
ggplot(decade_frequency,
       aes(x = Decade, y = Annualized_Frequency)) +
  
  geom_col(fill = "steelblue", width = 0.65) +
  
  geom_text(
    aes(label = round(Annualized_Frequency, 1)),
    vjust = -0.5,
    size = 4
  ) +
  
  labs(
    title = "Annualized Disaster Frequency by Decade",
    subtitle = "Average number of disasters per year (1980–2024)",
    caption = "Figure 6: Bar Chart for Annualized Disaster Frequency by Decade",    x = "Decade",
    y = "Annualized Frequency (Disasters per Year)"
  ) +
  my_theme