# ggplot Theme

my_theme <- theme_minimal() +
  theme(
    # Chart title
    plot.title = element_text(
      size = 16,
      face = "bold",
      color = "blue",
      hjust = 0 # 0 = left-aligned, 0.5 = centered, 1 = right-aligned
    ),
    # Customizing the subtitle 
    plot.subtitle = element_text(
      size = 14,
      color = "black",
      face = "bold",
      hjust = 0 # 0 = left-aligned, 0.5 = centered, 1 = right-aligned
    ),
    # Customizing the caption line
    plot.caption = element_text(
      size = 10,
      color = "black",
      face = "bold",
      hjust = 1 # 0 = left-aligned, 0.5 = centered, 1 = right-aligned
    ),
    
    # Axis titles
    axis.title = element_text(
      size = 12,
      face = "bold",
      color = "#34495E"
    ),
    
    # Axis labels
    axis.text = element_text(
      size = 10,
      color = "#2C3E50"
    ),
    
    # Gridlines
    panel.grid.major = element_line(
      color = "#D9E1E8",
      linewidth = 0.4
    ),
    panel.grid.minor = element_blank(),
    
    # Legend
    legend.title = element_text(
      size = 11,
      face = "bold"
    ),
    legend.text = element_text(size = 10),
    legend.position = "bottom",
    
    # Background
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    panel.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    # Margins
    plot.margin = margin(15, 15, 15, 15)
  )

