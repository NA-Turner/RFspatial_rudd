#Rudd tag details

source("02_scripts/script00-01_load_packages.R")
#gathering a table of Rudd tagging details for Rudd used in final analysis 
#PA_rand_w_depthSAVfetch<-readRDS("01_data/02_processed_files/PArand_complete_final.rds")

#proccessed but larger telem detection dataframe 
#larger full Rudd dataframe not used in full for the Random Forest model
# rudd_dets<-readRDS("01_data/03_large_files_LFS/02_processed_files/Rudddets01062026.rds")
#library(tidyverse)


# 497  498  499  501  502  507  508  509  510  512  514  515  516 1366 1368 1370 1374 1386 1398 9149 9150 9157
#from final PA dataframe 
#22 fish in total are included in the PA dataframe 

#details about these individuals. 
# load in the tagging workbook to get fish details 

rudd_tagworkbook<-read_excel("01_data//02_processed_files/Rudd_tag_workbook.xlsx")
#filter out relevant tag ids 
tags <- c(497, 498, 499, 501, 502, 507, 508, 509, 510, 512, 514, 515, 516,
          1366, 1368, 1370, 1374, 1386, 1398, 9149, 9150, 9157)

# keep only these tags
tags_retain <- rudd_tagworkbook |> filter(TAG_ID_CODE %in% tags)

#also do that for larger telemetry dataset to get first/last detection date and number of days detected
tags_retain_rudddets <- rudd_dets |> filter(transmitter_id %in% tags)
unique(tags_retain_rudddets$transmitter_id)

tag_summary1 <- tags_retain_rudddets |>
  group_by(transmitter_id) |>
  summarise(first_detection = min(detection_timestamp_EST),
            last_detection  = max(detection_timestamp_EST),
            days_active     = as.numeric(as.Date(max(detection_timestamp_EST)) - as.Date(min(detection_timestamp_EST))) + 1,
            days_detected   = n_distinct(as.Date(detection_timestamp_EST)),
            n_detections    = n(),
            .groups = "drop") |>
  arrange(first_detection)


tag_summary1

tags_retain <- tags_retain %>% rename(transmitter_id = TAG_ID_CODE)

tag_summary_full <- tag_summary1 |>
  left_join(
    tags_retain |>
      select(transmitter_id, `Fork (mm)`, `Total (mm)`, `Mass (g)`,
             `Release Location`, `Capture Method`, Family),
    by = "transmitter_id"
  )


library(flextable)
library(officer)

ft <- tag_summary_full |>
  flextable() |>
  theme_booktabs() |>
  fontsize(size = 9, part = "all") |>
  autofit() |>
  fit_to_width(max_width = 9)   # inches; default slide is 10 in wide
save_as_docx(ft, path = "03_outputs/02_files/tag_summary.docx")

#######################
##Rudd prior to daily tagging subsampling for RF model
#code below from 1.1 building PA DR.R
#looking at monthly depth use and seasonal hourly depth use for paper
#based on filtered fish detections from fish used in random forest model (i.e., 22 fish)
#but before it gets filtered down to just a single PA locaiton per day .

#date range for the study when we have 4 or more fish avaliable at any given time period
# rudd_dets_updated<-readRDS("01_data/03_large_files_LFS/02_processed_files/Rudddets01062026.rds")


# rudd_dets_updated <- rudd_dets_updated %>%
#   filter(
#     (as.Date(detection_timestamp_EST) >= as.Date("2023-04-21") &
#      as.Date(detection_timestamp_EST) <= as.Date("2023-12-09")) |
#     (as.Date(detection_timestamp_EST) >= as.Date("2024-04-20") &
#      as.Date(detection_timestamp_EST) <= as.Date("2025-09-04"))
#   )

# #filter out some detections on LKO rec
# rudd_dets_updated<-rudd_dets_updated %>% filter(glatos_array=="HAM")


# rudd_dets_updated1<-rudd_dets_updated %>% filter(!(station_no %in% c("52", "55", "56", "54", "57"
#                 , "97", "92", "86", "8", "14", "22")))



# ###split by individual and remove dets_rudd less than the min lag (i.e., a ping that was detected on more than one receiver)
# #keeps the first detection from the ping tho
# ind<-unique(rudd_dets_updated1$animal_id)
# singleping<-data.frame()

# #loop to go through all individuals
# for (t in 1:length(ind)){
  
#   temp <- subset(rudd_dets_updated1, rudd_dets_updated1$animal_id == paste0(ind[t]))
#   temp <- temp[order(temp$detection_timestamp_EST, decreasing=F),]
#   lag<-min(temp$Min)
  
#   ###### calculate and remove values with min nominal delay (~<120 s) time gap
#   first_date <- temp$detection_timestamp_EST[1:(length(temp$detection_timestamp_EST)-1)]
#   second_date <- temp$detection_timestamp_EST[2:length(temp$detection_timestamp_EST)]
#   second_gap <- difftime(second_date, first_date, units="s")
  
#   dup_index <- second_gap>lag
#   dup_index <- c(TRUE, dup_index)
#   temp<-temp[dup_index, ]
  
#   ##################################################
#   singleping<-bind_rows(singleping,temp)
# }

# filtered_detections1<-singleping

# filtered_detections1$date <- as.Date(filtered_detections1$detection_timestamp_EST, format = "%m/%d/%Y")

# unique(filtered_detections1$transmitter_id)


pa_data <- filtered_detections1 %>%
  mutate(
    month_num = as.numeric(format(date, "%m")),
    day_num = as.numeric(format(date, "%d")),
    season = case_when(
      (month_num == 4 & day_num >= 1) | month_num == 5 | (month_num == 6 & day_num <= 15) ~ "Spring",
      (month_num == 6 & day_num >= 16) | month_num %in% c(7, 8, 9) | (month_num == 10 & day_num <= 3) ~ "Summer",
      (month_num == 10 & day_num >= 4) | (month_num == 11 & day_num <= 17) ~ "Fall",
      (month_num == 11 & day_num >= 18) | month_num %in% c(12, 1, 2, 3) ~ "Winter",
      TRUE ~ NA_character_
    )
  )
#make sure pressure tags only go forward from here
pa_data<-pa_data %>% filter (SensorType == "1")

##depth over time with season at top as rug plot

#add jsut a date column 
pa_data <- pa_data %>%
 mutate(
  date = format(detection_timestamp_EST, "%Y-%m-%d"))


# Calculate daily mean depth (if you have multiple observations per day)
dailydepth_means <- pa_data %>%
 group_by(date) %>%
 summarise(mean_depth = mean(Sensor.Val, na.rm = TRUE), .groups = 'drop')

# Calculate daily min/max for the gray ranges
daily_ranges <- pa_data %>%
 group_by(date) %>%
 summarise(
  min_depth = min(Sensor.Val, na.rm = TRUE),
  max_depth = max(Sensor.Val, na.rm = TRUE),
  mean_depth = mean(Sensor.Val, na.rm = TRUE),
  .groups = 'drop'
 )

unique(pa_data$animal_id)

#make sure all are in date format

pa_data <- pa_data %>%
 mutate(date = as.Date(date))

dailydepth_means <- dailydepth_means %>%
 mutate(date = as.Date(date))

daily_ranges <- daily_ranges %>%
 mutate(date = as.Date(date))


# Sample rugg data for performance (take every 10th or 100th detection)
rudd_dets_sampled <- pa_data %>%
 slice(seq(1, n(), by = 10))  # Take every 10th row



#this takes a while to run 

# Now plot with MUCH fewer lines
depthplot<-ggplot() +
 # Use daily ranges instead of individual detections
 geom_linerange(data = daily_ranges,
                aes(x = date, ymin = min_depth, ymax = max_depth),
                color = "gray80", alpha = 0.3) +
 geom_point(data = daily_ranges,
            aes(x = date, y = mean_depth),
            size = 2, alpha = 0.7) +
 geom_rug(data = rudd_dets_sampled,
          aes(x = date, color = season),
          sides = "t",
          length = unit(0.05, "npc"),
          alpha = 0.8)+
 scale_color_manual(values = c("Spring" = "#2ca25f", 
                              "Summer" = "#fee08b",
                              "Fall" = "#f46d43",
                              "Winter" = "skyblue2"),
                   name = "Thermal Season") +
 scale_y_reverse(breaks = seq(0, 30, 2)) +
 scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
 labs(x = "Date", y = "Mean Depth (m)") +
 theme_classic() +
 theme(legend.position = "right",
       axis.text = element_text(size = 10),
       axis.title = element_text(size = 12),
       plot.title = element_text(face = "bold", hjust = 0))

ggsave("depth_rugplot1.png", plot = depthplot, width = 12, height = 8, dpi = 300)


# Calculate mean and confidence intervals for each month
month_ci <- pa_data %>%
 group_by(month_num) %>%
 summarise(
  mean_depth = mean(Sensor.Val, na.rm = TRUE),
  se = sd(Sensor.Val, na.rm = TRUE) / sqrt(n()),
  ci_lower = mean_depth - 1.96 * se,
  ci_upper = mean_depth + 1.96 * se,
  .groups = 'drop'
 )
pa_data$month<-month.name[pa_data$month_num]
month_ci$month<-month.name[month_ci$month_num]

month_ci$month <- factor(month_ci$month, levels = month.name)

# Create plot with boxplot and confidence intervals
ggplot(pa_data, aes(x = month, y = Sensor.Val)) +
 geom_boxplot(fill = "steelblue", alpha = 0.6) +
 geom_pointrange(data = month_ci, 
                 aes(x = month, y = mean_depth, ymin = ci_lower, ymax = ci_upper),
                 color = "red", size = 0.5, linewidth = 1) +
 labs(
  x = "Month",
  y = "Depth (m)"
 ) +
 theme_minimal() +
 scale_y_reverse(breaks = seq(0, 30, 2)) +
 theme(
  panel.grid.major.x = element_blank()
 )


##see when we see any difference in may
ruddApril <- filter(rudd_dets_P, month_num == 4)

dailyapril <- ruddApril %>%
 group_by(day_num) %>%
 summarise(
  mean_depth = mean(Sensor.Val, na.rm = TRUE),
  se = sd(Sensor.Val, na.rm = TRUE) / sqrt(n()),
  ci_lower = mean_depth - 1.96 * se,
  ci_upper = mean_depth + 1.96 * se,
  .groups = 'drop'
 )
# Create plot with boxplot and confidence intervals
ggplot(dailyapril, aes(x = day_num, y = mean_depth)) +
 geom_pointrange(data = dailyapril, 
                 aes(x = day_num, y = mean_depth, ymin = ci_lower, ymax = ci_upper),
                 color = "red", size = 0.5, linewidth = 1) +
 labs(
  x = "Month",
  y = "Depth (m)"
 ) +
 theme_minimal() +
 scale_y_reverse(breaks = seq(0, 30, 2)) +
 theme(
  panel.grid.major.x = element_blank()
 )

 ###based on the grey min max values for minimum depths there is never a season where they seem different (except in winter 2023)
#could they be making diel movements during the winter???
dets_rudd<-dets_rudd %>%filter(glatos_array=="HAM")

#add jsut a date column 
dets_rudd_p <- dets_rudd %>%
 mutate(
  date = format(detection_timestamp_EST, "%Y-%m-%d"))

#make sure pressure tags only go forward from here
rudd_dets_P<-dets_rudd_p %>% filter (SensorType == "1")


# Calculate mean and confidence intervals for each month
month_ci <- rudd_dets_P %>%
 group_by(month) %>%
 summarise(
  mean_depth = mean(Sensor.Val, na.rm = TRUE),
  se = sd(Sensor.Val, na.rm = TRUE) / sqrt(n()),
  ci_lower = mean_depth - 1.96 * se,
  ci_upper = mean_depth + 1.96 * se,
  .groups = 'drop'
 )

# Make sure month is ordered
rudd_dets_P <- rudd_dets_P %>%
 mutate(month = factor(month, levels = month))

##seasonal hourly proabbilty at depth use for fish included in rf model 














library(lme4)
library(lmerTest)
library(emmeans)
library(multcomp)
library(multcompView)
library(ggplot2)
library(dplyr)

rudd_dets_P$month <- factor(rudd_dets_P$month, levels = month.abb)   # or your own level order
rudd_dets_P$year <- format(as.Date(rudd_dets_P$date), "%Y")

#summarize per month per individual
rudd_monthly <- rudd_dets_P %>%
 group_by(animal_id, month, year) %>%
 summarise(mean_sensor = mean(Sensor.Val, na.rm = TRUE),
           .groups = "drop")

unique(rudd_monthly$animal_id)

model <- lmer(mean_sensor ~ month + (1 | animal_id) + (1 | year),
              data = rudd_monthly,
              REML = TRUE)

#right skewed try logging data
hist(rudd_monthly$mean_sensor, breaks = 30)

#check fit 
# QQ plot of residuals
qqnorm(resid(model))
qqline(resid(model), col = "red")


# 2. Histogram of residuals
hist(resid(model), breaks = 30, main = "Residual Histogram", xlab = "Residuals")
#^ normal

# 3. Residuals vs Fitted (checks homoscedasticity too)
plot(fitted(model), resid(model),
     xlab = "Fitted Values", ylab = "Residuals",
     main = "Residuals vs Fitted")
abline(h = 0, col = "red")

# 4. Using the DHARMa package (highly recommended for mixed models)
library(DHARMa)
sim_res <- simulateResiduals(fittedModel = model)
plot(sim_res)

summary(model)
anova(model)   # F-tests for fixed effects (lmerTest provides p-values)

emm <- emmeans(model, ~ month)          # estimated marginal means per month
tukey <- contrast(emm, method = "pairwise", adjust = "tukey")
summary(tukey)

cld_results <- cld(emm,
                   adjust   = "tukey",
                   Letters  = letters,
                   reversed = FALSE)   # set TRUE if you want 'a' on highest mean
cld_df <- as.data.frame(cld_results)
cld_df$.group <- trimws(cld_df$.group)   # strip whitespace from letters


whisker_tops <- rudd_monthly %>%
 group_by(month) %>%
 summarise(whisker_top = quantile(mean_sensor, 0.75) +
            1.5 * IQR(mean_sensor),
           .groups = "drop")

label_df <- left_join(cld_df, whisker_tops, by = "month")

letter_y_top <- min(whisker_tops$whisker_top) - 2  # adjust 0.2 to your scale

depth_month<-ggplot(rudd_monthly, aes(x = month, y = mean_sensor)) +
 geom_boxplot(fill = "white", colour = "black",
              outlier.shape = NA,
              coef = Inf,
              width = 0.6) +
 geom_text(data = label_df,
           aes(x = month, y = letter_y_top, label = .group),
           size = 5, fontface = "bold", vjust = 0) +
 scale_y_reverse() +
 labs(
  x = "Month",
  y = "Depth"
 ) +
 theme_minimal(base_size = 12) +
 theme(
  panel.background = element_rect(fill = "grey95", colour = NA),
  panel.grid.major = element_line(colour = "white"),
  panel.grid.minor = element_blank(),
  axis.text        = element_text(colour = "black", size=12),
  axis.title.x = element_text(colour = "black", size = 16),
  axis.title.y = element_text(colour = "black", size = 14),
  axis.title       = element_text(colour = "black"),
  plot.margin      = margin(t = 20, r = 10, b = 10, l = 10)
 ) +
 coord_cartesian(clip = "off")

#this plot needs to be made into panel figure with the depth rug plot
#grap 
ggsave("depth_month.png", plot = depth_month, width = 12, height = 8, dpi = 300)

library(patchwork)


library(lmerTest)

# Refit the model with lmerTest (same syntax)
model <- lmer(Sensor.Val ~ month + (1 | animal_id) + (1 | year),
              data = rudd_dets_P,
              REML = TRUE)

# Then rerun emmeans with Satterthwaite df
emm <- emmeans(model, ~ month, lmer.df = "satterthwaite")
cld_results <- cld(emm, adjust = "tukey", Letters = letters)

