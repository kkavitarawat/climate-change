# Dataset 3: NOAA global mean sea level anomaly
# Requires ggplot2 for visualization.
options(stringsAsFactors = FALSE)
raw_path <- '../dataset/3/slr_sla_gbl_free_ref_90.csv'
if (!file.exists(raw_path)) stop('Set working directory to dataset3_sea_level first.')
dir.create('clean', showWarnings = FALSE)
dir.create('report', showWarnings = FALSE)
raw <- read.csv(raw_path, comment.char = '#', check.names = FALSE,
                na.strings = c('', 'NA'), strip.white = TRUE)
sat <- c('TOPEX/Poseidon', 'Jason-1', 'Jason-2', 'Jason-3', 'Sentinel-6MF')
stopifnot(identical(names(raw), c('year', sat)),
          all(vapply(raw, is.numeric, logical(1))),
          all(is.finite(raw$year)))
# Audit missing and overlapping observations. Missing satellite readings are not zero.
n_sat <- rowSums(!is.na(raw[sat]))
stopifnot(all(n_sat > 0), all(vapply(raw[sat], function(x) all(is.finite(x[!is.na(x)])), logical(1))))
# Combine all available readings at each distinct decimal-year observation date.
# The weighted sum/count approach also handles duplicate date rows if present.
by_date <- aggregate(cbind(sum_mm = rowSums(raw[sat], na.rm = TRUE),
                           satellite_count = n_sat) ~ year,
                     data = raw, FUN = sum)
by_date$sea_level_mm <- by_date$sum_mm / by_date$satellite_count
by_date$calendar_year <- floor(by_date$year)
clean <- subset(by_date, calendar_year >= 1993 & calendar_year <= 2024,
                select = c(year, calendar_year, sea_level_mm, satellite_count))
clean <- clean[order(clean$year), ]
stopifnot(!anyDuplicated(clean$year), all(is.finite(clean$sea_level_mm)),
          identical(as.integer(sort(unique(clean$calendar_year))), 1993:2024))
# Equal weight for each distinct observation date within a year.
annual <- do.call(rbind, lapply(split(clean$sea_level_mm, clean$calendar_year), function(x) {
  data.frame(mean_sea_level_mm = mean(x), min_sea_level_mm = min(x),
             max_sea_level_mm = max(x), observation_count = length(x))
}))
annual$calendar_year <- as.integer(rownames(annual))
rownames(annual) <- NULL
annual <- annual[c('calendar_year','mean_sea_level_mm','min_sea_level_mm',
                   'max_sea_level_mm','observation_count')]
annual <- annual[order(annual$calendar_year), ]
annual$change_since_1993_mm <- annual$mean_sea_level_mm - annual$mean_sea_level_mm[1]
stopifnot(nrow(annual) == 32, sum(annual$observation_count) == nrow(clean))
# Trend estimates: descriptive linear fits, not causal or forecast models.
fit <- lm(mean_sea_level_mm ~ calendar_year, data = annual)
early <- lm(mean_sea_level_mm ~ calendar_year, data = subset(annual, calendar_year <= 2008))
late <- lm(mean_sea_level_mm ~ calendar_year, data = subset(annual, calendar_year >= 2009))
# Equal-length halves are an exploratory comparison, not proof of acceleration.
metrics <- data.frame(metric = c('1993 annual mean','2024 annual mean','2024 minus 1993',
                                 '1993-2024 linear trend','1993-2008 linear trend','2009-2024 linear trend',
                                 'late minus early slope'),
                      value = c(annual$mean_sea_level_mm[1], tail(annual$mean_sea_level_mm,1),
                                tail(annual$change_since_1993_mm,1), coef(fit)[2], coef(early)[2],
                                coef(late)[2], coef(late)[2]-coef(early)[2]),
                      unit = c(rep('mm',3), rep('mm/year',4)))
qa <- data.frame(check = c('Raw rows','Raw columns','Raw rows with overlapping readings',
                            'Duplicate raw observation dates','Raw rows outside study years',
                            'Clean distinct observation dates','Annual rows', paste('Missing:',sat)),
                 value = c(nrow(raw),ncol(raw),sum(n_sat>1),sum(duplicated(raw$year)),
                           sum(floor(raw$year)<1993 | floor(raw$year)>2024),nrow(clean),nrow(annual),
                           colSums(is.na(raw[sat]))))
write.csv(clean,'clean/sea_level_clean.csv',row.names=FALSE)
write.csv(annual,'clean/sea_level_annual.csv',row.names=FALSE)
write.csv(metrics,'report/sea_level_metrics.csv',row.names=FALSE)
write.csv(qa,'report/sea_level_qa.csv',row.names=FALSE)
capture.output(summary(fit), summary(early), summary(late), file='report/sea_level_model_summary.txt')
print(qa); print(annual); print(metrics)
cat('\nChecks passed. Review annual observation counts and results before handoff.\n')
cat('Altimetry data are provided by NOAA Laboratory for Satellite Altimetry.\n')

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

# Chart 3: annual global sea level change relative to the 1993 annual mean.
change_mm <- tail(annual$change_since_1993_mm, 1)
chart3 <- ggplot(annual, aes(calendar_year, change_since_1993_mm)) +
  geom_line(colour = "grey60", linewidth = 0.9) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = accent, linewidth = 0.8, linetype = "dashed") +
  geom_point(data = tail(annual, 1), colour = accent, size = 3) +
  scale_x_continuous(breaks = c(1993, 2000, 2010, 2020, 2024)) +
  labs(title = sprintf("Global sea level changed by %+.1f mm since 1993", change_mm),
       subtitle = sprintf("1993–2024 | Linear trends: %.2f mm/year (1993–2008); %.2f (2009–2024)",
                          coef(early)[2], coef(late)[2]),
       x = "Year", y = "Change from 1993 annual mean (mm)",
       caption = "Altimetry data are provided by NOAA Laboratory for Satellite Altimetry.\nDashed line: descriptive linear fit; slope comparison does not prove acceleration.") +
  plot_theme
print(chart3)
ggsave("charts/chart3_sea_level.png", chart3, width = 10, height = 5.5, dpi = 300, bg = "white")
