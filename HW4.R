library(tidyverse)
library(dataRetrieval)
library(ggplot2)
library(zoo)

data <- readNWISuv(siteNumbers = '08165500',
                  parameterCd = '00045',
                  startDate = '2025-07-04',
                  endDate = '2025-07-05') |>
  renameNWISColumns()

min10 <- rollsum(data$Precip_Inst, 2)
hr1 <- rollsum(data$Precip_Inst, 12)
hr3 <- rollsum(data$Precip_Inst, 36)

min10 <- as.data.frame(min10)
hr1 <- as.data.frame(hr1)
hr3 <- as.data.frame(hr3)

max(min10, na.rm = T)
max(hr1, na.rm = T)
max(hr3, na.rm = T)

mrms_data <- read_csv('mrms.csv')
mrms_data <- mrms_data |>
  mutate(p_in = p_mm * 0.0393701)

mrms_min10 <- rollsum(mrms_data$p_in, 5)
mrms_hr1 <- rollsum(mrms_data$p_in, 30)
mrms_hr3 <- rollsum(mrms_data$p_in, 90)

mrms_min10 <- as.data.frame(mrms_min10)
mrms_hr1 <- as.data.frame(mrms_hr1)
mrms_hr3 <- as.data.frame(mrms_hr3)

max(mrms_min10, na.rm = T)
max(mrms_hr1, na.rm = T)
max(mrms_hr3, na.rm = T)

ann_max <- read_csv('hunt_max.csv')

ann_max$rank = rank(-ann_max$p_in)
ann_max$T_yr = 61/ann_max$rank

fit = lm(ann_max$p_in ~ log(ann_max$T_yr))

ggplot(ann_max, aes(x = T_yr, y = p_in)) +
  geom_point() +
  geom_point(shape = 1) +
  stat_smooth(method = "lm", formula = y ~ log(x), na.rm = TRUE) +
  xlab('T (yr)') +
  ylab('P (in)') +
  labs(title = paste("Adj R2 =", signif(summary(fit)$adj.r.squared, 2),
                     "Intercept =", signif(fit$coef[[1]], 3),
                     "Slope =", signif(fit$coef[[2]], 3)))

