

install.packages("tidyverse")
install.packages("gcookbook")
install.packages("corrplot")

library(ggplot2)
library(dplyr)
library(gcookbook)
library(corrplot)


# Built-in dataset
mtcars
# Calculate the correlation matrix AND save the rounded values
mcor <- round(cor(mtcars), digits = 2)
# Print to console
mcor

# View basic descriptive statistics (Min, 1st Qu., Median, Mean, 3rd Qu., Max)
summary(mcor)

# Number of observations (rows) 
n_obs <- nrow(mtcars)

# Number of variables (columns)
n_vars <- ncol(mtcars)

# Total number of data values
total_values <- n_obs * n_vars

# Quick built-in overview 
str(mtcars)

# Create the structural summary table
dim_table <- data.frame(
  Metric = c("Observations (Rows)", "Variables (Columns)", "Total Data Values"),
  Value  = c(nrow(mtcars), ncol(mtcars), prod(dim(mtcars)))
)

# Open as a clean table tab in RStudio
View(dim_table)
View(as.data.frame(mcor))

# Export the structural summary table (without row numbers)
write.csv(dim_table, file = "mtcars_summary.csv", row.names = FALSE)
# Export the correlation matrix (keeping variable names as row names)
write.csv(mcor, file = "mtcars_correlation.csv", row.names = TRUE)

getwd()
-------------
  

  

mcor <- cor(mtcars)
# Print mcor and round to 2 digits
round(mcor, digits = 2)


# If needed, first install with install.packages("corrplot")

install.packages("corrplot")

library(corrplot)

##1

corrplot(mcor)



##2

corrplot(mcor, method = "shade", shade.col = NA, tl.col = "black", tl.srt = 45)

---------------------
  


# Sample data 
cor_matrix <- cor(mtcars)

# 1. Generate the corrplot with expanded bottom and top margins
corrplot(
  cor_matrix,
  method = "circle",
  type = "full",
  order = "original",
  col = colorRampPalette(c("darkred", "white", "darkblue"))(200),
  tl.col = "red",
  tl.srt = 90,
  tl.cex = 1,
  addgrid.col = "gray",
  diag = TRUE,
  mar = c(4.5, 0, 4, 0) # c(bottom, left, top, right)
)

# 2. Add Title (side = 3 is top, line controls vertical height)
mtext(
  text = "Kavita Rawat",
  side = 3,
  line = 2.5,
  cex = 1.3,
  font = 2,   # Bold
  col = "blue",
  adj = 0   # 0 = left-aligned, 0.5 = centered, 1 = right-aligned
)

# 3. Add Subtitle just below the title
mtext(
  text = "2951023",
  side = 3,
  line = 1.2,
  cex = 0.95,
  font = 2,
  col = "black",
  adj = 0
)

# 4. Add Caption at the bottom (side = 1 is bottom)
mtext(
  text = "Figure 1. Correlation Matrix Using Circles",
  side = 1,
  line = 0.5,
  cex = 0.8,
  font = 2,   # Italic
  col = "black",
  adj = 0.5     # Right-aligned like ggplot2 captions
)
