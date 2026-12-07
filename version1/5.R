# Dataset 5: Arctic March sea ice, NSIDC Sea Ice Index v4
dir.create('report', showWarnings=FALSE)
raw_path <- '../dataset/5/N_03_extent_v4.0.csv'
stopifnot(file.exists(raw_path))
dir.create('clean', showWarnings=FALSE)
raw <- read.csv(raw_path, strip.white=TRUE, check.names=FALSE,
                na.strings=c('', 'NA', '-9999'))
names(raw) <- trimws(names(raw))
required <- c('year','mo','source_dataset','region','extent','area')
stopifnot(all(required %in% names(raw)))
stopifnot(all(vapply(raw[c('year','mo','extent','area')], is.numeric, logical(1))))
stopifnot(!anyNA(raw[required]), all(raw$mo == 3), all(raw$region == 'N'),
          !anyDuplicated(raw$year), all(raw$area >= 0),
          all(raw$extent >= raw$area), setequal(raw$year, 1979:2026))
raw <- raw[order(raw$year), ]
clean <- data.frame(year=raw$year, month=raw$mo, region=raw$region,
                    source_dataset=raw$source_dataset,
                    march_extent_million_km2=raw$extent,
                    march_area_million_km2=raw$area,
                    decade=10*floor(raw$year/10))
# Partial decades are retained and explicitly labelled with year coverage.
decades <- do.call(rbind, lapply(split(clean, clean$decade), function(d) {
  data.frame(decade=paste0(d$decade[1], 's'), first_year=min(d$year),
             last_year=max(d$year), years_covered=nrow(d),
             mean_march_extent_million_km2=mean(d$march_extent_million_km2),
             mean_march_area_million_km2=mean(d$march_area_million_km2),
             minimum_march_extent_million_km2=min(d$march_extent_million_km2))
}))
rownames(decades) <- NULL
extent_model <- lm(march_extent_million_km2 ~ year, data=clean)
area_model <- lm(march_area_million_km2 ~ year, data=clean)
first <- clean[1, ]; last <- tail(clean, 1)
metrics <- data.frame(metric=c('first_year','last_year','first_extent','last_extent',
 'extent_change','extent_percent_change','extent_trend_per_decade',
 'first_area','last_area','area_change','area_percent_change','area_trend_per_decade',
 'minimum_extent','minimum_extent_year'),
 value=c(first$year,last$year,first$march_extent_million_km2,last$march_extent_million_km2,
 last$march_extent_million_km2-first$march_extent_million_km2,
 100*(last$march_extent_million_km2/first$march_extent_million_km2-1),
 10*unname(coef(extent_model)[2]),first$march_area_million_km2,last$march_area_million_km2,
 last$march_area_million_km2-first$march_area_million_km2,
 100*(last$march_area_million_km2/first$march_area_million_km2-1),
 10*unname(coef(area_model)[2]),min(clean$march_extent_million_km2),
 clean$year[which.min(clean$march_extent_million_km2)]),
 unit=c('year','year','million km2','million km2','million km2','percent','million km2/decade',
 'million km2','million km2','million km2','percent','million km2/decade','million km2','year'))
qa <- data.frame(check=c('raw_rows','clean_rows','missing_cells','duplicate_years','first_year','last_year','source_transition_year'),
 value=c(nrow(raw),nrow(clean),sum(is.na(raw)),sum(duplicated(raw$year)),min(raw$year),max(raw$year),
 if(any(raw$source_dataset=='NSIDC-0803')) min(raw$year[raw$source_dataset=='NSIDC-0803']) else NA))
write.csv(clean,'clean/arctic_march_clean.csv',row.names=FALSE)
write.csv(decades,'clean/arctic_march_by_decade.csv',row.names=FALSE)
write.csv(metrics,'report/arctic_march_metrics.csv',row.names=FALSE)
write.csv(qa,'report/arctic_march_qa.csv',row.names=FALSE)
capture.output(summary(extent_model), summary(area_model), file='report/arctic_march_model_summary.txt')
print(decades); print(metrics); print(qa)
message('Outputs generated. Review before sharing with QA lead.')

# Visualization code suggestion: review and run in RStudio before submission.
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop('Install ggplot2 with install.packages("ggplot2"), then rerun.')
}
library(ggplot2)
dir.create("charts", showWarnings = FALSE)
accent <- "#245B78"
plot_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.title.position = "plot",
        plot.caption = element_text(hjust = 0, colour = "grey40"),
        plot.caption.position = "plot")

# Dataset 5: March mean extent (not daily maximum or disaster frequency).
extent_change <- 100 * (last$march_extent_million_km2 / first$march_extent_million_km2 - 1)
chart5_extent <- ggplot(clean, aes(year, march_extent_million_km2)) +
  geom_line(colour = "grey60", linewidth = 0.9) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = accent, linetype = "dashed", linewidth = 0.8) +
  geom_point(data = tail(clean, 1), colour = accent, size = 3) +
  scale_x_continuous(breaks = c(1979, 1990, 2000, 2010, 2020, 2026)) +
  labs(title = sprintf("March Arctic sea ice extent changed by %+.1f%% since %d", extent_change, first$year),
       subtitle = "Northern Hemisphere | March monthly means, 1979–2026",
       x = "Year", y = "Sea ice extent (million square km)",
       caption = "Source: NSIDC Sea Ice Index v4. Satellite data source changed in 2025.\nDashed line: descriptive linear fit. March mean is not the annual daily maximum.") +
  plot_theme
print(chart5_extent)
ggsave("charts/dataset5_march_extent.png", chart5_extent, width = 10, height = 5.5, dpi = 300, bg = "white")

# Supporting comparison: March mean area versus extent, same units and scale.
comparison <- rbind(data.frame(year = clean$year, measure = "Extent", value = clean$march_extent_million_km2),
                    data.frame(year = clean$year, measure = "Area", value = clean$march_area_million_km2))
chart5_comparison <- ggplot(comparison, aes(year, value, colour = measure)) +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c(Extent = accent, Area = "grey55")) +
  labs(title = "March Arctic sea ice extent and area", subtitle = "Northern Hemisphere monthly means, 1979–2026",
       x = "Year", y = "Million square km", colour = NULL,
       caption = "Source: NSIDC Sea Ice Index v4. Satellite data source changed in 2025.") +
  plot_theme + theme(legend.position = "top")
print(chart5_comparison)
ggsave("charts/dataset5_march_extent_area.png", chart5_comparison, width = 10, height = 5.5, dpi = 300, bg = "white")
