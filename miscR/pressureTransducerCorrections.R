###Pressure Transducer Corrections
##note: usgs data and all events data in utc
#  lubridate::tz(ptdDataWide$dateTime)
#usgs15Min <- USGSData$USGS15Min
source("functions/pressureTransducerQAQCFunction.R")
source("functions/calibrationChunksDateFiltered.R")
source("functions/modelListData.R")

library(tidyverse)
library(plotly)
library(readxl)

## read in reconstructed upper c, lower c, and fraser flow
reconstructedWGFPDailyFlow <- read_excel("data/PressureTransducer/PressureTransducerCorrections/reconstructedWGFPDailyFlow_2026-07-14.xlsx", 
                                         sheet = "Assumed and Actual Flow Data")
reconFlow1 <- reconstructedWGFPDailyFlow %>%
  mutate(CFFlow = `Assumed/Actual UpperC Flow` + `Assumed/Actual Fraser Flow`)
#bring in PT data already sourced from app page
PTData <- readRDS("data/flatFilesforApp/PTData.rds")
ptdDataWide <- PTData$PTDataWide
#check gage difference
ptdDataWide_1 <- ptdDataWide %>%
  mutate(gageDif = USGSGageHeightFt - Water_Level_NoIce_ft)
#get red barn only data
rbOnly <- ptdDataWide_1 %>%
  filter(Site == "Red Barn") %>%
  select(dateTime, USGSDischarge, USGSGageHeightFt, Water_Level_NoIce_ft, gageDif)
#plot to see what difs look like
plot <- rbOnly %>%
  ggplot(aes(x = gageDif, text = as.character(gageDif))) +
  geom_histogram()  +
  ggtitle("RB Only Difs") +
  theme_classic()
ggplotly(plot)

#rite_xlsx(rbOnly, "RedBarnUSGSandPTData.xlsx")
#make reverse rating curves for each year
##divide data into chunks based on calibration dates
#from "U:\Projects\Colorado_River\Windy_Gap_FishMovementStudy\Data\Pressure_Transducer\WGFP_PressureTransducer_AllData.xlsx", sheet calibration dates but saved as csv
calibrationDates <- read_csv("data/PressureTransducer/PressureTransducerCorrections/calibrationDates.csv", 
                             col_types = cols(DataCalStart = col_datetime(format = "%m/%d/%Y %H:%M"), 
                                              DataCalEnd = col_datetime(format = "%m/%d/%Y %H:%M")))

calibrationDates <- calibrationDates %>%
  arrange(Site, DataCalStart)




#get just for red barn 
rbCalibatraioDates <- calibrationDates %>%
  filter(Site == "Red Barn")
#get list of red barn DFs that align with each calbration chunk
redBarn_list <- calibrationChunksDateFiltered(calibrationDates = rbCalibatraioDates, siteOnlyData = rbOnly)

#allRBTransducerQAQC <- lapply(redBarn_list, pressureTransducerQAQCFunction)
#apply pressureTransducerQAQCFunction() to all Dfs in the red barn list
allRBTransducerQAQC <- lapply(redBarn_list, function(x) {
  pressureTransducerQAQCFunction(
    subsetData = x, 
    controlVariable = "USGSGageHeightFt", 
    SiteName = "Red Barn"
  )
})

# RED BARN just Looking at resulting data ---------------------------------


# RED BARN 2020 -----------------------------------------------------------
# 
# allRBTransducerQAQC$`Red Barn_1`$USGSGageHeightList$plotIwthModels
# intercept <- allRBTransducerQAQC$`Red Barn_1`$USGSGageHeightList$baseModelList$intercept_val
# slope <- allRBTransducerQAQC$`Red Barn_1`$USGSGageHeightList$baseModelList$slope_val
# 
# summary <- allRBTransducerQAQC$`Red Barn_1`$USGSGageHeightList$baseModelList$summary
# ### Red bArn 2021 -----------------------------------------------------------
# allRBTransducerQAQC$`Red Barn_2`$USGSGageHeightList$plotIwthModels
# intercept <- allRBTransducerQAQC$`Red Barn_2`$USGSGageHeightList$baseModelList$intercept_val
# slope <- allRBTransducerQAQC$`Red Barn_2`$USGSGageHeightList$baseModelList$slope_val

# red barn 2022 -----------------------------------------------------------
# allRBTransducerQAQC$`Red Barn_3`$USGSGageHeightList$plotIwthModels
# intercept <- allRBTransducerQAQC$`Red Barn_3`$USGSGageHeightList$noOutliersModelList$intercept_val
# 
# allRBTransducerQAQC$`Red Barn_3`$USGSGageHeightList$noOutliersModelList$summary
# allRBTransducerQAQC$`Red Barn_3`$USGSGageHeightList$baseModelList$summary
# 
# slopeNoOutliers <- coef(allRBTransducerQAQC$`Red Barn_3`$USGSGageHeightList$noOutliersModelList$noOutliersModel)[2]
# slopeWithOutliers <- coef(allRBTransducerQAQC$`Red Barn_3`$USGSGageHeightList$baseModelList$baseModel)[2]
# 
# ### oart 2
# allRBTransducerQAQC$`Red Barn_4`$USGSGageHeightList$plotIwthModels
# intercept <- allRBTransducerQAQC$`Red Barn_4`$USGSGageHeightList$baseModelList$intercept_val
# slope <- allRBTransducerQAQC$`Red Barn_4`$USGSGageHeightList$baseModelList$slope_val
# 
# intercept <- allRBTransducerQAQC$`Red Barn_4`$USGSGageHeightList$noOutliersModelList$intercept_val
# slope <- coef(allRBTransducerQAQC$`Red Barn_4`$USGSGageHeightList$noOutliersModelList$noOutliersModel)[2]
# 
# # november 2022
# allRBTransducerQAQC$`Red Barn_5`$USGSGageHeightList$plotIwthModels
# intercept <- allRBTransducerQAQC$`Red Barn_5`$USGSGageHeightList$baseModelList$intercept_val
# slope <- allRBTransducerQAQC$`Red Barn_5`$USGSGageHeightList$baseModelList$slope_val
# 
# intercept <- allRBTransducerQAQC$`Red Barn_5`$USGSGageHeightList$noOutliersModelList$intercept_val
# slope <- coef(allRBTransducerQAQC$`Red Barn_5`$USGSGageHeightList$noOutliersModelList$noOutliersModel)[2]
# library(purrr)


#gets results of the modeled data into a neat table for easy viewing
redBarnModelTableResults <- modelListData(allRBTransducerQAQC)

#### correcting the RB  data so that each gage reading can be compared to itself 1:1
redBarnModelTableResultsBaseModelOnly <- redBarnModelTableResults %>%
  filter(model_type == "baseModelList")
#baseline to calibrate the rest of th edata to
baseline_slope <- redBarnModelTableResultsBaseModelOnly$slope_val[redBarnModelTableResultsBaseModelOnly$site_name == "Red Barn_1"]
baseline_intercept <- redBarnModelTableResultsBaseModelOnly$intercept_val[redBarnModelTableResultsBaseModelOnly$site_name == "Red Barn_1"]


rbOnlyWithChunksInfo <- rbOnly %>%
  # Join based on matching site AND the datetime falling within the date range
  left_join(
    redBarnModelTableResultsBaseModelOnly, 
    by = join_by(
      #site_name == site_name,
      dateTime >= DataCalStart,
      dateTime <= DataCalEnd
    )
  ) 
#make new columns with 2 dif normalization methods based on "Guidelines and Standard Procedures for Continuous Water-Quality Monitors: Station Operation, Record Computation, and Data Reporting" from USGS pg 24 
rbOnlyCorrected <- rbOnlyWithChunksInfo %>%
  mutate(
    #slope and offset correction (aka '2 point' correction).
    #applied when a sensor's error is proportional to the measured value, meaning the sensitivity (slope) has drifted alongside the baseline (intercept). It corrects both the "zero" (the intercept) and the "span" (the slope) to bring the data back into alignment with reference gage
    normalizedWaterLevelBySlopeNormalized = baseline_slope * ((Water_Level_NoIce_ft - intercept_val) / slope_val) + baseline_intercept, 
    #"constant shift" or "zero-point correction": the entire dataset is moved up or down by a static value (baseline_intercept)
    normalizedWaterLevelByOffset = Water_Level_NoIce_ft - intercept_val + baseline_intercept
  )
#plot
plotReady <- rbOnlyCorrected %>%
  #mutate(normalizedWaterLevelBySlopeNormalized = ifelse(Water_Level_NoIce_ft == 0, 0, normalizedWaterLevelBySlopeNormalized)) %>%
  select(dateTime, 
         USGSGageHeightFt,
         Water_Level_NoIce_ft, 
         normalizedWaterLevelBySlopeNormalized, 
         normalizedWaterLevelByOffset) %>%
  pivot_longer(
    cols = -dateTime, # Pivot everything EXCEPT the datetime column
    names_to = "Normalization_Method",
    values_to = "Water_Level"
  )

# 2. Build the Scatterplot
plot <- plotReady %>%
  ggplot(aes(x = dateTime, y = Water_Level, color = Normalization_Method)) +
  geom_point(alpha = 0.5, size = 1) + # alpha = 0.5 makes points slightly transparent so you can see overlap
  theme_minimal() +
  scale_color_manual(
    values = c(
      "Water_Level_NoIce_ft" = "gray60",                     # Raw data in gray
      "USGSGageHeightFt" = "cyan",
      "normalizedWaterLevelBySlopeNormalized" = "blue",      # Option B in blue
      "normalizedWaterLevelByOffset" = "red"                 # Option A in red
    ),
    labels = c(
      "Water_Level_NoIce_ft" = "Raw Data (NoIce)",                     # Raw data in gray
      "USGSGageHeightFt" = "USGS Hitching Post Gage",
      "normalizedWaterLevelBySlopeNormalized" = "Slope & Offset Correction",      # Option B in blue
      "normalizedWaterLevelByOffset" = "Offset Correction Only" 
    )
  ) +
  labs(
    title = "Comparison of Normalization Methods Over Time",
    x = "Date",
    y = "Water Level (ft)",
    color = "Legend"
  ) +
  theme(legend.position = "bottom", legend.direction = "vertical")

plot
x <- ggplotly(plot)
saveWidget(x, file = "allData_RBCorrections.html", selfcontained = TRUE)
#subset because that one plot is huge
plotReady2020 <- plotReady %>%
  filter(year(dateTime) == 2020)

plot <- plotReady2020 %>%
  ggplot(aes(x = dateTime, y = Water_Level, color = Normalization_Method)) +
  geom_point(alpha = 0.5, size = 1) + # alpha = 0.5 makes points slightly transparent so you can see overlap
  theme_minimal() +
  scale_color_manual(
    values = c(
      "Water_Level_NoIce_ft" = "gray60",                     # Raw data in gray
      "USGSGageHeightFt" = "cyan",
      "normalizedWaterLevelBySlopeNormalized" = "blue",      # Option B in blue
      "normalizedWaterLevelByOffset" = "red"                 # Option A in red
    ),
    labels = c(
      "Raw Data (NoIce)", 
      "USGS Hitching Post Gage",
      "Slope & Offset Correction",
      "Offset Correction Only"
    )
  ) +
  labs(
    title = "Comparison of Normalization Methods Over Time",
    x = "Date",
    y = "Water Level (ft)",
    color = "Legend"
  ) +
  theme(legend.position = "bottom", legend.direction = "vertical")

ggplotly(plot)

plotReady2021 <- plotReady %>%
  filter(year(dateTime) == 2021)

plot <- plotReady2021 %>%
  ggplot(aes(x = dateTime, y = Water_Level, color = Normalization_Method)) +
  geom_point(alpha = 0.5, size = 1) + # alpha = 0.5 makes points slightly transparent so you can see overlap
  theme_minimal() +
  scale_color_manual(
    values = c(
      "Water_Level_NoIce_ft" = "gray60",                     # Raw data in gray
      "USGSGageHeightFt" = "cyan",
      "normalizedWaterLevelBySlopeNormalized" = "blue",      # Option B in blue
      "normalizedWaterLevelByOffset" = "red"                 # Option A in red
    ),
    labels = c(
      "Raw Data (NoIce)", 
      "USGS Hitching Post Gage",
      "Slope & Offset Correction",
      "Offset Correction Only"
    )
  ) +
  labs(
    title = "Comparison of Normalization Methods: 2021",
    x = "Date",
    y = "Water Level (ft)",
    color = "Legend"
  ) +
  theme(legend.position = "bottom", legend.direction = "vertical")

ggplotly(plot)
#######2022

plotReady2022 <- plotReady %>%
  filter(year(dateTime) == 2022)
plot <- plotReady2022 %>%
  ggplot(aes(x = dateTime, y = Water_Level, color = Normalization_Method)) +
  geom_point(alpha = 0.5, size = 1) + # alpha = 0.5 makes points slightly transparent so you can see overlap
  theme_minimal() +
  scale_color_manual(
    values = c(
      "Water_Level_NoIce_ft" = "gray60",                     # Raw data in gray
      "USGSGageHeightFt" = "cyan",
      "normalizedWaterLevelBySlopeNormalized" = "blue",      # Option B in blue
      "normalizedWaterLevelByOffset" = "red"                 # Option A in red
    ),
    labels = c(
      "Raw Data (NoIce)", 
      "USGS Hitching Post Gage",
      "Slope & Offset Correction",
      "Offset Correction Only"
    )
  ) +
  labs(
    title = "Comparison of Normalization Methods Over Time",
    x = "Date",
    y = "Water Level (ft)",
    color = "Legend"
  ) +
  theme(legend.position = "bottom", legend.direction = "vertical")

ggplotly(plot)
#######2023
plotReady2023 <- plotReady %>%
  filter(year(dateTime) == 2023)

plot <- plotReady2023 %>%
  ggplot(aes(x = dateTime, y = Water_Level, color = Normalization_Method)) +
  geom_point(alpha = 0.5, size = 1) + # alpha = 0.5 makes points slightly transparent so you can see overlap
  theme_minimal() +
  scale_color_manual(
    values = c(
      "Water_Level_NoIce_ft" = "gray60",                     # Raw data in gray
      "USGSGageHeightFt" = "cyan",
      "normalizedWaterLevelBySlopeNormalized" = "blue",      # Option B in blue
      "normalizedWaterLevelByOffset" = "red"                 # Option A in red
    ),
    labels = c(
      "Raw Data (NoIce)", 
      "USGS Hitching Post Gage",
      "Slope & Offset Correction",
      "Offset Correction Only"
    )
  ) +
  labs(
    title = "Comparison of Normalization Methods Over Time",
    x = "Date",
    y = "Water Level (ft)",
    color = "Legend"
  ) +
  theme(legend.position = "bottom", legend.direction = "vertical")

ggplotly(plot)
####### 2024
plotReady2024 <- plotReady %>%
  filter(year(dateTime) == 2024)

plot <- plotReady2024 %>%
  ggplot(aes(x = dateTime, y = Water_Level, color = Normalization_Method)) +
  geom_point(alpha = 0.5, size = 1) + # alpha = 0.5 makes points slightly transparent so you can see overlap
  theme_minimal() +
  scale_color_manual(
    values = c(
      "Water_Level_NoIce_ft" = "gray60",                     # Raw data in gray
      "USGSGageHeightFt" = "cyan",
      "normalizedWaterLevelBySlopeNormalized" = "blue",      # Option B in blue
      "normalizedWaterLevelByOffset" = "red"                 # Option A in red
    ),
    labels = c(
      "Raw Data (NoIce)", 
      "USGS Hitching Post Gage",
      "Slope & Offset Correction",
      "Offset Correction Only"
    )
  ) +
  labs(
    title = "Comparison of Normalization Methods Over Time",
    x = "Date",
    y = "Water Level (ft)",
    color = "Legend"
  ) +
  theme(legend.position = "bottom", legend.direction = "vertical")

ggplotly(plot)

plotReady2025 <- plotReady %>%
  filter(year(dateTime) == 2025)

plot <- plotReady2025 %>%
  ggplot(aes(x = dateTime, y = Water_Level, color = Normalization_Method)) +
  geom_point(alpha = 0.5, size = 1) + # alpha = 0.5 makes points slightly transparent so you can see overlap
  theme_minimal() +
  scale_color_manual(
    values = c(
      "Water_Level_NoIce_ft" = "gray60",                     # Raw data in gray
      "USGSGageHeightFt" = "cyan",
      "normalizedWaterLevelBySlopeNormalized" = "blue",      # Option B in blue
      "normalizedWaterLevelByOffset" = "red"                 # Option A in red
    ),
    labels = c(
      "Raw Data (NoIce)", 
      "USGS Hitching Post Gage",
      "Slope & Offset Correction",
      "Offset Correction Only"
    )
  ) +
  labs(
    title = "Comparison of Normalization Methods Over Time",
    x = "Date",
    y = "Water Level (ft)",
    color = "Legend"
  ) +
  theme(legend.position = "bottom", legend.direction = "vertical")

ggplotly(plot)

plotReady2026 <- plotReady %>%
  filter(year(dateTime) == 2026)

plot <- plotReady2026 %>%
  ggplot(aes(x = dateTime, y = Water_Level, color = Normalization_Method)) +
  geom_point(alpha = 0.5, size = 1) + # alpha = 0.5 makes points slightly transparent so you can see overlap
  theme_minimal() +
  scale_color_manual(
    values = c(
      "Water_Level_NoIce_ft" = "gray60",                     # Raw data in gray
      "USGSGageHeightFt" = "cyan",
      "normalizedWaterLevelBySlopeNormalized" = "blue",      # Option B in blue
      "normalizedWaterLevelByOffset" = "red"                 # Option A in red
    ),
    labels = c(
      "Raw Data (NoIce)", 
      "USGS Hitching Post Gage",
      "Slope & Offset Correction",
      "Offset Correction Only"
    )
  ) +
  labs(
    title = "Comparison of Normalization Methods Over Time",
    x = "Date",
    y = "Water Level (ft)",
    color = "Legend"
  ) +
  theme(legend.position = "bottom", legend.direction = "vertical")

ggplotly(plot)


# 2026 red barn scratch ---------------------------------------------------

library(dplyr)
#rbOnly from line 120 ish above
rbCalsOnly <- calibrationDates %>%
  filter(Site == "Red Barn")
rbOnlyWithChunks <- rbOnly %>%
  left_join(
    rbCalsOnly, 
    by = join_by(
      #site_name == site_name,
      dateTime >= DataCalStart,
      dateTime <= DataCalEnd
    )
  ) 
# 1. Flag stable baseflow hours (low rate of change at both gages)
df_flagged <- rbOnlyWithChunks %>%
  arrange(dateTime) %>%
  mutate(
    chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_"),
    usgs_change = abs(USGSGageHeightFt - lag(USGSGageHeightFt)),
    site_change = abs(Water_Level_NoIce_ft - lag(Water_Level_NoIce_ft)),
    # Adjust 0.02 ft/hr threshold if your stream is very flashy or very large
    is_baseflow = !is.na(usgs_change) & usgs_change <= 0.02 & site_change <= 0.02
  ) %>%
  relocate(is_baseflow, site_change, usgs_change, .after = gageDif)
# good baseflow: like 9/15/201 to 11/9/2021

# 2. Compute the median datum difference (USGS - Site) during baseflow per chunk
chunk_offsets <- df_flagged %>%
  filter(is_baseflow) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd) %>%
  summarise(
    n_baseflow_hrs = n(),
    median_gageDif = median(gageDif, na.rm = TRUE),
    iqr_gageDif = IQR(gageDif, na.rm = TRUE), # Spread check: > 0.15 ft suggests drift or storm noise
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)

# Plot all baseflow gageDif across the 6 years to inspect step jumps and within-chunk drift
# x <- ggplot(df_flagged %>% filter(is_baseflow), aes(x = dateTime, y = gageDif, color = chunk_id)) +
#   geom_point(alpha = 0.3, size = 0.8) +
#   geom_hline(
#     data = chunk_offsets,
#     aes(yintercept = median_gageDif, color = chunk_id),
#     linewidth = 1
#   ) +
#   labs(
#     title = "Baseflow Datum Offset (USGS - Site) by Calibration Chunk",
#     y = "gageDif (ft)",
#     x = NULL
#   ) +
#   theme_minimal() +
#   theme(legend.position = "none")
# ggplotly(x)

mid_iqr_chunks <- chunk_offsets %>%
  filter(iqr_gageDif >= 0.10 & iqr_gageDif <= 0.20) %>%
  pull(chunk_id)

x <- df_flagged %>%
  filter(is_baseflow, chunk_id %in% mid_iqr_chunks) %>%
  ggplot(aes(x = dateTime, y = gageDif)) +
  geom_point(alpha = 0.4, size = 0.8) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  facet_wrap(~ chunk_id, scales = "free_x") +
  labs(title = "Checking 0.10 - 0.20 ft IQR Chunks for Drift vs. Seasonal Wave", y = "gageDif (ft)", x = NULL) +
  theme_minimal()
ggplotly(x)
#### chunk ID
anchor_offset <- chunk_offsets %>%
  filter(chunk_id == "2022-11-02 11:00:00_to_2022-11-15 23:00:00") %>% # or use slice(1) for the first chunk
  pull(median_gageDif)

df_corrected <- df_flagged %>%
  left_join(chunk_offsets %>% select(chunk_id, median_gageDif, iqr_gageDif), by = "chunk_id") %>%
  mutate(
    # Shift moves each chunk's median baseflow offset to match anchor_offset
    constant_shift_ft = median_gageDif - anchor_offset,
    
    # Apply to flat chunks (IQR <= 0.14)
    Water_level_corrected_ft = if_else(
      iqr_gageDif <= 0.05,
      Water_Level_NoIce_ft + constant_shift_ft,
      NA_real_ # Leaves higher-IQR/drifting chunks flagged for separate handling
    )
  )

library(dplyr)
library(ggplot2)

anchor_id <- "2022-11-02 11:00:00_to_2022-11-15 23:00:00"

anchor_val <- chunk_offsets %>%
  filter(chunk_id == anchor_id) %>%
  pull(median_gageDif)

df_corrected %>%
  filter(is_baseflow, !is.na(Water_level_corrected_ft)) %>%
  mutate(corrected_gageDif = USGSGageHeightFt - Water_level_corrected_ft) %>%
  ggplot(aes(x = dateTime, y = corrected_gageDif, color = chunk_id)) +
  geom_point(alpha = 0.35, size = 0.8) +
  geom_hline(yintercept = anchor_val, linetype = "dashed", color = "black", linewidth = 0.8) +
  labs(
    title = "Post-Correction Baseflow Offset (Should Align on Dashed Anchor Line)",
    subtitle = paste("Anchored to:", anchor_id),
    y = "USGS - Corrected Site Level (ft)",
    x = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggplot(df_corrected, aes(x = dateTime)) +
  geom_line(aes(y = USGSGageHeightFt, color = "USGS Upstream Gage"), alpha = 0.6, linewidth = 0.4) +
  geom_line(aes(y = Water_level_corrected_ft, color = "Corrected Site Level (IQR <= 0.14)"), linewidth = 0.5) +
  scale_color_manual(values = c("USGS Upstream Gage" = "gray55", "Corrected Site Level (IQR <= 0.14)" = "#0072B2")) +
  labs(
    title = "6-Year Hydrograph: Corrected Flat Chunks vs. USGS Gage",
    y = "Water Level (ft)",
    x = NULL,
    color = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "top")

# Replace with the DataCalStart timestamp of a boundary between two flat chunks
boundary_date <- as.POSIXct("2022-11-02 11:00:00", tz = attr(df_corrected$dateTime, "tzone"))
#check boundary chunks around 7 days of dates to see if there's still any "jumps" in the data around chunk boundaries. we want tnone
df_corrected %>%
  filter(dateTime >= boundary_date - as.difftime(7, units = "days"),
         dateTime <= boundary_date + as.difftime(7, units = "days")) %>%
  ggplot(aes(x = dateTime)) +
  geom_line(aes(y = Water_Level_NoIce_ft, color = "Raw (HOBOware)"), linetype = "dashed") +
  geom_line(aes(y = Water_level_corrected_ft, color = "Corrected"), linewidth = 0.8) +
  geom_vline(xintercept = boundary_date, color = "red", linetype = "dotted") +
  labs(
    title = "Chunk Boundary Check (+/- 7 Days)",
    y = "Water Level (ft)",
    x = NULL,
    color = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "top")
####### rest of chunks
library(dplyr)
library(ggplot2)

high_iqr_chunks <- chunk_offsets %>%
  filter(iqr_gageDif > 0.14) %>%
  pull(chunk_id)

x <- df_flagged %>%
  filter(is_baseflow, chunk_id %in% high_iqr_chunks) %>%
  ggplot(aes(x = dateTime, y = gageDif)) +
  geom_point(alpha = 0.4, size = 0.8, color = "#D55E00") +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 0.7) +
  facet_wrap(~ chunk_id, scales = "free_x") +
  labs(
    title = "Diagnosing Chunks with IQR > 0.05 ft (Baseflow Only)",
    subtitle = "Diagonal ramp = linear drift | Sudden step = mid-chunk bump | Gentle wave = seasonal stage shift",
    y = "gageDif (USGS - Site, ft)",
    x = NULL
  ) +
  theme_minimal()

x

#chunks good to go with just offset:
c("2023-06-01_to_2023-07-14 23:00:00", "2024-04-02 14:00:00_to_2024-08-06 10:00:00")
# List the chunk_ids that show a clear diagonal drift ramp
drift_chunks <- c("2021-11-18_to_2022-03-27 12:00:00", "2025-04-01 12:00:00_to_2025-11-03 11:00:00", 
                  "2026-04-08 12:00:00_to_2026-11-03 11:00:0")

# Fit linear time-drift models on baseflow points for each drifting chunk
drift_models <- df_flagged %>%
  filter(is_baseflow, chunk_id %in% drift_chunks) %>%
  group_by(chunk_id) %>%
  summarise(
    # Convert POSIXct to numeric hours from chunk start to avoid huge slope numbers
    t0 = min(dateTime),
    drift_slope = coef(lm(gageDif ~ as.numeric(difftime(dateTime, min(dateTime), units = "hours"))))[2],
    drift_intercept = coef(lm(gageDif ~ as.numeric(difftime(dateTime, min(dateTime), units = "hours"))))[1],
    .groups = "drop"
  )
###

anchor_id <- "2022-11-02 11:00:00_to_2022-11-15 23:00:00"
anchor_offset <- chunk_offsets %>%
  filter(chunk_id == anchor_id) %>%
  pull(median_gageDif)

# Chunks with IQR > 0.14 that showed a seasonal wave (flat trendline) rather than drift
seasonal_constant_chunks <- setdiff(high_iqr_chunks, drift_chunks)

df_final <- df_flagged %>%
  left_join(chunk_offsets %>% select(chunk_id, median_gageDif, iqr_gageDif), by = "chunk_id") %>%
  left_join(drift_models, by = "chunk_id") %>%
  mutate(
    # Calculate time-varying offset for drifting chunks, or constant offset for flat/seasonal chunks
    estimated_gageDif = case_when(
      chunk_id %in% drift_chunks ~ drift_intercept + drift_slope * as.numeric(difftime(dateTime, t0, units = "hours")),
      TRUE ~ median_gageDif
    ),
    applied_shift_ft = estimated_gageDif - anchor_offset,
    Water_level_corrected_ft = Water_Level_NoIce_ft + applied_shift_ft,
    correction_method = case_when(
      chunk_id %in% drift_chunks ~ "linear_drift",
      iqr_gageDif <= 0.14 ~ "constant_flat",
      TRUE ~ "constant_seasonal"
    )
  )
######### final plot
anchor_id <- "2022-11-02 11:00:00_to_2022-11-15 23:00:00"

anchor_offset <- chunk_offsets %>%
  filter(chunk_id == anchor_id) %>%
  pull(median_gageDif)

df_final %>%
  filter(is_baseflow) %>%
  mutate(corrected_gageDif = USGSGageHeightFt - Water_level_corrected_ft) %>%
  ggplot(aes(x = dateTime, y = corrected_gageDif, color = chunk_id)) +
  geom_point(alpha = 0.35, size = 0.8) +
  geom_hline(yintercept = anchor_offset, linetype = "dashed", color = "black", linewidth = 0.8) +
  labs(
    title = "Final 6-Year Baseflow Offset Alignment (All Chunks)",
    subtitle = paste("All chunks centered on anchor:", anchor_id),
    y = "USGS - Corrected Site Level (ft)",
    x = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "none")
###suammry tablke
library(dplyr)

chunk_summary_table <- df_final %>%
  group_by(chunk_id, DataCalStart, DataCalEnd, correction_method) %>%
  summarise(
    total_hrs = n(),
    baseflow_hrs = sum(is_baseflow, na.rm = TRUE),
    
    # Pre-correction median baseflow offset
    raw_median_gageDif_ft = round(median(gageDif[is_baseflow], na.rm = TRUE), 3),
    
    # Shift applied (constant chunks have a single number; linear_drift shows start -> end)
    shift_start_ft = round(first(applied_shift_ft), 3),
    shift_end_ft   = round(last(applied_shift_ft), 3),
    median_shift_ft = round(median(applied_shift_ft, na.rm = TRUE), 3),
    
    # Post-correction median baseflow offset (should equal anchor_offset across all chunks)
    corrected_median_gageDif_ft = round(
      median((USGSGageHeightFt - Water_level_corrected_ft)[is_baseflow], na.rm = TRUE),
      3
    ),
    .groups = "drop"
  ) %>%
  arrange(DataCalStart) %>%
  mutate(
    # Readable summary string showing single shift vs. drift range
    shift_summary_ft = if_else(
      correction_method == "linear_drift",
      paste0(shift_start_ft, " to ", shift_end_ft),
      as.character(median_shift_ft)
    )
  ) %>%
  select(
    chunk_id,
    correction_method,
    baseflow_hrs,
    raw_median_gageDif_ft,
    shift_summary_ft,
    corrected_median_gageDif_ft
  )

library(ggplot2)
x <- df_final %>%
  filter(Water_Level_NoIce_ft)
library(ggplot2)

library(ggplot2)

x <- df_final %>%
  #filter(dateTime > as.POSIXct("2026-01-01 00:00:00")) %>%
  ggplot(aes(x = dateTime)) +
  # 1. Upstream USGS gage in the background
  geom_line(
    aes(y = USGSGageHeightFt, color = "USGS Upstream Gage"),
    linewidth = 0.35,
    alpha = 0.55,
    na.rm = TRUE
  ) +
  # 2. Original uncorrected site water level (Before)
  geom_line(
    aes(y = Water_Level_NoIce_ft, color = "Original (Before)"),
    linewidth = 0.35,
    alpha = 0.55,
    na.rm = TRUE
  ) +
  # 3. Corrected site water level colored by method (After)
  geom_line(
    aes(y = Water_level_corrected_ft, color = correction_method, group = 1),
    linewidth = 0.5,
    na.rm = TRUE
  ) +
  scale_x_datetime(date_breaks = "6 months", date_labels = "%b %Y") +
  scale_color_manual(
    values = c(
      "USGS Upstream Gage" = "gray70",
      "Original (Before)"  = "#CC79A7",
      "constant_flat"      = "#0072B2",
      "constant_seasonal"  = "#009E73",
      "linear_drift"       = "#D55E00"
    ),
    labels = c(
      "USGS Upstream Gage" = "USGS Upstream Gage",
      "Original (Before)"  = "Original (Before)",
      "constant_flat"      = "After: Constant (Flat)",
      "constant_seasonal"  = "After: Constant (Seasonal)",
      "linear_drift"       = "After: Linear Drift"
    )
  ) +
  labs(
    title = "6-Year Water Level: Before vs. After Correction & USGS Gage",
    subtitle = "Datum-aligned to 2022-11-02 – 2022-11-15 reference period",
    x = NULL,
    y = "Water Level (ft)",
    color = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  )
x
ggplotly(x)
####### same thing just consolidated
library(dplyr)
library(ggplot2)

# ==============================================================================
# STEP 1: Isolate Baseflow & Build Calibration Chunk Summary Spreadsheet
# ==============================================================================
df_flagged <- rbOnlyWithChunks %>%
  arrange(dateTime) %>%
  mutate(
    chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_"),
    usgs_change = abs(USGSGageHeightFt - lag(USGSGageHeightFt)),
    site_change = abs(Water_Level_NoIce_ft - lag(Water_Level_NoIce_ft)),
    is_baseflow = !is.na(usgs_change) & usgs_change <= 0.02 & site_change <= 0.02
  )

chunk_spreadsheet <- df_flagged %>%
  filter(is_baseflow) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd) %>%
  summarise(
    baseflow_hrs = n(),
    median_gageDif = median(gageDif, na.rm = TRUE),
    iqr_gageDif = IQR(gageDif, na.rm = TRUE),
    needs_visual_review = iqr_gageDif > 0.10,
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)

# Export initial chunk spreadsheet for review
write.csv(chunk_spreadsheet, "calibration_chunks_iqr_review.csv", row.names = FALSE)

# ==============================================================================
# STEP 2: Visually Inspect Suspect Chunks (IQR > 0.10 ft)
# ==============================================================================
suspect_chunks <- chunk_spreadsheet %>%
  filter(needs_visual_review) %>%
  pull(chunk_id)

ggplot(df_flagged %>% filter(is_baseflow, chunk_id %in% suspect_chunks),
       aes(x = dateTime, y = gageDif)) +
  geom_point(alpha = 0.4, size = 0.8, color = "#D55E00") +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 0.7) +
  facet_wrap(~ chunk_id, scales = "free_x") +
  labs(
    title = "Suspect Chunks (IQR > 0.10 ft): Seasonal Wave vs. Linear Drift",
    y = "gageDif (USGS - Site, ft)",
    x = NULL
  ) +
  theme_minimal()

# ==============================================================================
# STEP 3: Fit Linear Drift Models & Apply Anchor-Based Corrections
# ==============================================================================
# Specify your verified anchor chunk and any chunks confirmed to have linear drift
anchor_id <- "2022-11-02 11:00:00_to_2022-11-15 23:00:00"
drift_chunks <- c("2021-11-18_to_2022-03-27 12:00:00", "2025-04-01 12:00:00_to_2025-11-03 11:00:00", 
                  "2026-04-08 12:00:00_to_2026-11-03 11:00:0")
anchor_offset <- chunk_spreadsheet %>%
  filter(chunk_id == anchor_id) %>%
  pull(median_gageDif)

drift_models <- df_flagged %>%
  filter(is_baseflow, chunk_id %in% drift_chunks) %>%
  group_by(chunk_id) %>%
  summarise(
    t0 = min(dateTime),
    drift_intercept = coef(lm(gageDif ~ as.numeric(difftime(dateTime, min(dateTime), units = "hours"))))[1],
    drift_slope = coef(lm(gageDif ~ as.numeric(difftime(dateTime, min(dateTime), units = "hours"))))[2],
    .groups = "drop"
  )

df_final <- df_flagged %>%
  left_join(chunk_spreadsheet %>% select(chunk_id, median_gageDif, iqr_gageDif), by = "chunk_id") %>%
  left_join(drift_models, by = "chunk_id") %>%
  mutate(
    estimated_gageDif = case_when(
      chunk_id %in% drift_chunks ~ drift_intercept + drift_slope * as.numeric(difftime(dateTime, t0, units = "hours")),
      TRUE ~ median_gageDif
    ),
    applied_shift_ft = estimated_gageDif - anchor_offset,
    Water_level_corrected_ft = Water_Level_NoIce_ft + applied_shift_ft,
    correction_method = case_when(
      chunk_id %in% drift_chunks ~ "linear_drift",
      iqr_gageDif <= 0.10 ~ "constant_flat",
      TRUE ~ "constant_seasonal"
    )
  )

x <- df_final %>%
  #filter(dateTime > as.POSIXct("2025-01-01 00:00:00") & dateTime < as.POSIXct("2026-01-01 00:00:00")) %>%
  ggplot(aes(x = dateTime)) +
  # 1. Upstream USGS gage in the background
  geom_line(
    aes(y = USGSGageHeightFt, color = "USGS Upstream Gage"),
    linewidth = 0.35,
    alpha = 0.55,
    na.rm = TRUE
  ) +
  # 2. Original uncorrected site water level (Before)
  geom_line(
    aes(y = Water_Level_NoIce_ft, color = "Original (Before)"),
    linewidth = 0.35,
    alpha = 0.55,
    na.rm = TRUE
  ) +
  # 3. Corrected site water level colored by method (After)
  geom_line(
    aes(y = Water_level_corrected_ft, color = correction_method, group = 1),
    linewidth = 0.5,
    na.rm = TRUE
  ) +
  scale_x_datetime(date_breaks = "6 months", date_labels = "%b %Y") +
  scale_color_manual(
    values = c(
      "USGS Upstream Gage" = "gray70",
      "Original (Before)"  = "#CC79A7",
      "constant_flat"      = "#0072B2",
      "constant_seasonal"  = "#009E73",
      "linear_drift"       = "#D55E00"
    ),
    labels = c(
      "USGS Upstream Gage" = "USGS Upstream Gage",
      "Original (Before)"  = "Original (Before)",
      "constant_flat"      = "After: Constant (Flat)",
      "constant_seasonal"  = "After: Constant (Seasonal)",
      "linear_drift"       = "After: Linear Drift"
    )
  ) +
  labs(
    title = "6-Year Water Level: Before vs. After Correction & USGS Gage",
    subtitle = "Datum-aligned to 2022-11-02 – 2022-11-15 reference period",
    x = NULL,
    y = "Water Level (ft)",
    color = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  )
x
ggplotly(x)

# ==============================================================================
# STEP 4: Export Final Audit Log & Corrected Time Series
# ==============================================================================
final_audit_table <- df_final %>%
  group_by(chunk_id, DataCalStart, DataCalEnd, correction_method) %>%
  summarise(
    baseflow_hrs = sum(is_baseflow, na.rm = TRUE),
    raw_median_gageDif_ft = round(median(gageDif[is_baseflow], na.rm = TRUE), 3),
    shift_start_ft = round(first(applied_shift_ft), 3),
    shift_end_ft = round(last(applied_shift_ft), 3),
    corrected_median_gageDif_ft = round(
      median((USGSGageHeightFt - Water_level_corrected_ft)[is_baseflow], na.rm = TRUE), 3
    ),
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)

write.csv(final_audit_table, "final_chunk_correction_log.csv", row.names = FALSE)
write.csv(df_final, "water_level_6yr_corrected.csv", row.names = FALSE)
# chunk_offsets <- df_flagged %>%
#   group_by(chunk_id, DataCalStart, DataCalEnd) %>%
#   summarise(
#     n_baseflow_hrs = sum(is_baseflow, na.rm = TRUE),
#     # Fall back to all points in chunk if a short chunk has < 24 baseflow hours
#     median_gageDif = if (n_baseflow_hrs >= 24) {
#       median(gageDif[is_baseflow], na.rm = TRUE)
#     } else {
#       median(gageDif, na.rm = TRUE)
#     },
#     sdGageDif = sd(gageDif),
#     .groups = "drop"
#   ) %>%
#   arrange(DataCalStart)
# 
# # 3. Pick your master anchor datum (e.g., Chunk 1, or change row index to your best-surveyed chunk)
# anchor_offset <- chunk_offsets$median_gageDif[1]
# 
# # 4. Shift all chunks to align with the anchor datum
# df_corrected <- df_flagged %>%
#   left_join(chunk_offsets %>% select(chunk_id, median_gageDif, n_baseflow_hrs), by = "chunk_id") %>%
#   mutate(
#     # How much this chunk's datum drifted from the anchor chunk's datum
#     datum_shift_ft = median_gageDif - anchor_offset,
#     Water_level_corrected_ft = Water_Level_NoIce_ft + datum_shift_ft
#   )

# print(final_table)
# write_csv(final_table, "firstModelResultsNoOutliersRedBarn.csv")
# rbOnly2022 <- rbOnly %>%
#   filter(year(dateTime) == 2022, 
#          Water_Level_NoIce_ft > 0,
#          !is.na(gageDif))
# 
# rb2022Analyized <- pressureTransducerQAQCFunction(rbOnly2022)
# 
# rb2022Analyized$plotIwthModels
# rb2022WithOutliers <- rb2022Analyized$subsetDataWithOutliers
# 
# aprilGrouping <- rb2022WithOutliers %>%
#   filter(predictedValueDif < -.15)
# #date range of april correction
# # 2022-04-02 00:00:00
# # 2022-04-21 08:00:00
# #specify as UTC since that's what the data is in
# start_date <- as.POSIXct("2022-04-02 00:00:00", tz = "UTC")
# end_date   <- as.POSIXct("2022-04-21 08:00:00", tz = "UTC")
# aprilGrouping2 <- rb2022WithOutliers %>%
#   filter(dateTime >= start_date & dateTime <= end_date) 
# 
# #avg predicted - actual difference 
# #this is our constant to correct for in our date range
# april2022Rbconstant <- mean(aprilGrouping2$predictedValueDif)
# 
# aprilGroupingCorrected <- aprilGrouping2 %>%
#   mutate(AprilcorrectedPtgageValue = Water_Level_NoIce_ft + april2022Rbconstant)
# 
# rb2022WithOutliersAprilGroupCorrected <- rb2022WithOutliers %>%
#   #remove old aril data
#   anti_join(aprilGroupingCorrected, by = "dateTime") %>%
#   #make new column for "corrected" data
#   mutate(AprilcorrectedPtgageValue = Water_Level_NoIce_ft) %>%
#   #add back new april data with corrected valyues
#   bind_rows(aprilGroupingCorrected)
# 
# rb2022WithOutliersAprilGroupCorrected2 <- rb2022WithOutliersAprilGroupCorrected %>%
#   rename(Water_Level_NoIce_ftBeforeCorection = Water_Level_NoIce_ft, 
#          Water_Level_NoIce_ft = AprilcorrectedPtgageValue)
# #runfunction agaon on new april corrected data
# rb2022AprilCorrectedGroup <- pressureTransducerQAQCFunction(rb2022WithOutliersAprilGroupCorrected2)
# 
# rb2022AprilCorrectedGroup$plotIwthModels

#### finding calibartion dates 2024; may or aug calibrateion?
#findings: april 2 - aug 6 was may calibration; aug 6- nov 8 was aug clibration

CR_RB_Water_20241108_Aug6Cal <- read_csv("CR_RB_Water_20241108_Aug6Cal.csv", 
                                         col_types = cols(Datetime = col_datetime(format = "%m/%d/%Y %H:%M")))
CR_RB_Water_20241108_May14Cal <- read_csv("CR_RB_Water_20241108_May14Cal.csv", 
                                          col_types = cols(dateTime = col_datetime(format = "%m/%d/%Y %H:%M")))

rbOnly2024 <- rbOnly %>%
  filter(year(dateTime) == 2024)
augcal <- rbOnly2024 %>%
  left_join(CR_RB_Water_20241108_Aug6Cal, by = c("dateTime" = "Datetime")) %>%
  mutate(equal = Water_Level_NoIce_ft.x == round(Water_Level_NoIce_ft.y, 2)) %>%
  filter(Water_Level_NoIce_ft.x > 0)

mayCal <- rbOnly2024 %>%
  left_join(CR_RB_Water_20241108_May14Cal, by = c("dateTime")) %>%
  mutate(equal = Water_Level_NoIce_ft.x == round(Water_Level_NoIce_ft.y, 2)) %>%
  filter(Water_Level_NoIce_ft.x > 0)

#same for apr 2 data


CR_RB_Water_20240402_Apr2Cal <- read_csv("CR_RB_Water_20240402_Apr2Cal.csv", 
                                         col_types = cols(`dateTime` = col_datetime(format = "%m/%d/%Y %H:%M")))
CR_RB_Water_20240402_Oct18Cal <- read_csv("CR_RB_Water_20240402_Oct18Cal.csv", 
                                         col_types = cols(`dateTime` = col_datetime(format = "%m/%d/%Y %H:%M")))

aprcal <- rbOnly %>%
  inner_join(CR_RB_Water_20240402_Apr2Cal, by = c("dateTime")) %>%
  mutate(equal = Water_Level_NoIce_ft == round(Water_Level_NoIce_ft_apr2Cal, 2)) %>%
  filter(Water_Level_NoIce_ft > 0)

octCal <- rbOnly %>%
  right_join(CR_RB_Water_20240402_Oct18Cal, by = c("dateTime")) %>%
  mutate(equal = Water_Level_NoIce_ft == round(Water_Level_NoIce_ft_oct18Cal, 2)) %>%
  filter(Water_Level_NoIce_ft > 0)

#same for 2023 data
CR_RB_Water_20230725_Jun6Cal <- read_csv("CR_RB_Water_20230725_Jun6Cal.csv", 
                                         col_types = cols(`dateTime` = col_datetime(format = "%m/%d/%Y %H:%M")))
CR_RB_Water_20230725_May18Cal <- read_csv("CR_RB_Water_20230725_May18Cal.csv", 
                                         col_types = cols(`dateTime` = col_datetime(format = "%m/%d/%Y %H:%M")))

CR_RB_Water_20230725_Nov2Cal <- read_csv("CR_RB_Water_20230725_Nov2Cal.csv", 
                                          col_types = cols(`dateTime` = col_datetime(format = "%m/%d/%Y %H:%M")))

novcal <- rbOnly %>%
  inner_join(CR_RB_Water_20230725_Nov2Cal, by = c("dateTime")) %>%
  mutate(equal = Water_Level_NoIce_ft.x == round(Water_Level_NoIce_ft.y, 2)) %>%
  filter(Water_Level_NoIce_ft.x > 0)

mayCal <- rbOnly %>%
  inner_join(CR_RB_Water_20230725_May18Cal, by = c("dateTime")) %>%
  mutate(equal = Water_Level_NoIce_ft.x == round(Water_Level_NoIce_ft.y, 2)) %>%
  filter(Water_Level_NoIce_ft.x > 0)

junCal <- rbOnly %>%
  inner_join(CR_RB_Water_20230725_Jun6Cal, by = c("dateTime")) %>%
  mutate(equal = Water_Level_NoIce_ft.x == round(Water_Level_NoIce_ft.y, 2)) %>%
  filter(Water_Level_NoIce_ft.x > 0)


# Hitching Post -----------------------------------------------------------

hpOnly <- ptdDataWide_1 %>%
  filter(Site == "Hitching Post") %>%
  select(dateTime, USGSDischarge, USGSGageHeightFt, Water_Level_NoIce_ft, gageDif)


##finding calibration dates starting with 2025
#doubel checking work in archive, to database file worksheet 2025 with clkibration dates

#april
start_date <- as.POSIXct("2025-04-01 10:00:00", tz = "UTC")
end_date   <- as.POSIXct("2025-04-14 14:00:00", tz = "UTC")
hp2025_april <- hpOnly %>%
  filter(dateTime >= start_date & dateTime <= end_date)
x <- pressureTransducerQAQCFunction(hp2025_april) #hpOnly 
x$plotIwthModels

#may 

start_date <- as.POSIXct("2025-04-14 15:00:00", tz = "UTC")
end_date   <- as.POSIXct("2025-08-19 11:00:00", tz = "UTC")
hp2025_mayCal <- hpOnly %>%
  filter(dateTime >= start_date & dateTime <= end_date)
x <- pressureTransducerQAQCFunction(hp2025_mayCal) #hpOnly 
x$plotIwthModels

#sep cal

start_date <- as.POSIXct("2025-08-19 12:00:00", tz = "UTC")
end_date   <- as.POSIXct("2025-11-03 14:00:00", tz = "UTC")
hp2025_SepCal <- hpOnly %>%
  filter(dateTime >= start_date & dateTime <= end_date)
x <- pressureTransducerQAQCFunction(hp2025_SepCal) #hpOnly 
x$plotIwthModels

##quick qaqc to see if the calibration dates line up with what's in the data
start_date <- as.POSIXct("2023-07-27 12:00:00", tz = "UTC")
end_date   <- as.POSIXct("2023-08-29 13:00:00", tz = "UTC")

CR_HP_Water_20231018_Jul27Cal <- read_csv("hpwaterLevels/CR_HP_Water_20231018_Jul27Cal.csv", 
                                          col_types = cols(`#` = col_skip(), `Date Time, GMT-06:00` = col_datetime(format = "%m/%d/%y %I:%M:%S %p")), 
                                          skip = 1)
x <- CR_HP_Water_20231018_Jul27Cal %>%
  filter(`Date Time, GMT-06:00` >= start_date & `Date Time, GMT-06:00` <= end_date) %>%
  rename(dateTime = `Date Time, GMT-06:00`)

# CR_HP_Water_20230727_Apr4Cal <- read_csv("hpwaterLevels/CR_HP_Water_20230727_Apr4Cal.csv", 
#                                          col_types = cols(`Date Time, GMT-06:00` = col_datetime(format = "%m/%d/%y %I:%M:%S %p")), 
#                                          skip = 1)
#checking 2023 dates etc if i need to break them up
start_date <- as.POSIXct("2022-11-02 11:00:00", tz = "UTC")
end_date   <- as.POSIXct("2023-07-27 11:00:00", tz = "UTC")
hp2023 <- hpOnly %>%
  filter(dateTime >= start_date & dateTime <= end_date)
x <- pressureTransducerQAQCFunction(hp2023) #hpOnly 
x$plotIwthModels

#checking 2022 now
start_date <- as.POSIXct("2022-04-21 12:00:00", tz = "UTC")
end_date   <- as.POSIXct("2022-11-02 10:00:00", tz = "UTC")
hp2022 <- hpOnly %>%
  filter(dateTime >= start_date & dateTime <= end_date)
x <- pressureTransducerQAQCFunction(hp2022) #hpOnly 
x$plotIwthModels

###analyzing and getting models

hpCalibrationDates <- calibrationDates %>%
  filter(Site == "Hitching Post")

HP_list <- calibrationChunksDateFiltered(calibrationDates = hpCalibrationDates, siteOnlyData = hpOnly)

#can pass named arguemnts after the function or use an anonymous function to be explicit like i did in red barn above
allHPTransducerQAQC <- lapply(HP_list, pressureTransducerQAQCFunction, SiteName = "Hitching Post", flowModel = TRUE, flowVariable = "USGSDischarge")

hitchingPostModelTableResults <- modelListData(allHPTransducerQAQC)

allHPTransducerQAQC$`Hitching Post_4`$flowModelList$dailyFlowModelList$ggplotly
allHPTransducerQAQC$`Hitching Post_4`$USGSGageHeightList$plotIwthModels
allHPTransducerQAQC$`Hitching Post_20`
# Confluence --------------------------------------------------------------

#correlated to hydrology


cfOnly <- ptdDataWide_1 %>%
  filter(Site == "Confluence") %>%
  select(dateTime, USGSDischarge, USGSGageHeightFt, Water_Level_NoIce_ft, gageDif) %>%
  mutate(Date = date(dateTime)) %>%
  left_join(reconFlow1, by = "Date")


start_date <- as.POSIXct("2023-03-05 12:00:00", tz = "UTC")
end_date   <- as.POSIXct("2023-11-05 10:00:00", tz = "UTC")
###what's the correlation when water_level_no_ice is averaged on daily?
cf2025Filtered <- cfOnly %>%
  filter(dateTime >= start_date & dateTime <= end_date, 
         Water_Level_NoIce_ft > 0) %>%
  group_by(date1 = date(dateTime)) %>%
  summarise(dailyGageHegith = mean(Water_Level_NoIce_ft))

together <- cf2025Filtered %>%
  left_join(reconFlow1, by = c("date1" = "Date")) %>%
  ggplot(aes(x = CFFlow, y = dailyGageHegith)) +
  geom_point()  +
  labs(
    title = paste(start_date, "to", end_date)
  )

### correlation when not averaged at all?
cf2025Filtered <- cfOnly %>%
  filter(dateTime >= start_date & dateTime <= end_date, 
         Water_Level_NoIce_ft > 0) %>%
  mutate(Date = date(dateTime))

together <- cf2025Filtered %>%
  left_join(reconFlow1, by = "Date") %>%
  ggplot(aes(x = CFFlow, y = Water_Level_NoIce_ft)) +
  geom_point() +
  labs(
    title = paste(start_date, "to", end_date)
  )

###testing function on comfulence data
start_date <- as.POSIXct("2023-03-05 12:00:00", tz = "UTC")
end_date   <- as.POSIXct("2023-11-05 10:00:00", tz = "UTC")

cfFiltered <- cfOnly %>%
  filter(dateTime >= start_date & dateTime <= end_date, 
         Water_Level_NoIce_ft > 0) #%>%
  # ggplot(aes(x = USGSGageHeightFt, y = Water_Level_NoIce_ft)) +
  # geom_point()
cfFiltered
x <- pressureTransducerQAQCFunction(cfFiltered, SiteName = "Confluence", flowModel = TRUE)

#x$
## have funciotn 
# x <- pressureTransducerQAQCFunction(cf2025) #hpOnly 
x$flowModelList$dailyFlowModelList$ggplotly

#4/21/2022  1:00:00 PM
#2022 data
start_date <- as.POSIXct("2022-04-21 13:00:00", tz = "UTC")
end_date   <- as.POSIXct("2022-11-02 12:00:00", tz = "UTC")

cfFiltered <- cfOnly %>%
  filter(dateTime >= start_date & dateTime <= end_date, 
         Water_Level_NoIce_ft > 0)
x <- pressureTransducerQAQCFunction(cfFiltered, SiteName = "Confluence", flowModel = TRUE)
x$flowModelList$dailyFlowModelList$intercept_val
x$flowModelList$allDataFlowModelList$ggplotly
CR_CF_Water_20221102 <- read_csv("CR_CF_Water_20221102.csv", 
                                 col_types = cols(`Date Time, GMT-06:00` = col_character())) %>%
  mutate(dateTime = lubridate::mdy_hm(`Date Time, GMT-06:00`))
together <- cfFiltered %>%
  left_join(CR_CF_Water_20221102, by = c("dateTime")) %>%
  mutate(euqlas = round(Water_Level_NoIce_ft, 2) == round(waterLevel, 2))
## winter 2022 data
CR_CF_WaterLevel_20220421 <- read_csv("CR_CF_WaterLevel_20220421.csv") %>%
  mutate(dateTime = lubridate::mdy_hm(dateTime))

start_date <- as.POSIXct(min(CR_CF_WaterLevel_20220421$dateTime), tz = "UTC")
end_date   <- as.POSIXct(max(CR_CF_WaterLevel_20220421$dateTime), tz = "UTC")

cfFiltered <- cfOnly %>%
  filter(dateTime >= start_date & dateTime <= end_date, 
         Water_Level_NoIce_ft > 0)
x <- pressureTransducerQAQCFunction(cfFiltered, SiteName = "Confluence", flowModel = TRUE, showDiagnosticPlots = TRUE)
x$flowModelList$dailyFlowModelList$intercept_val
x$flowModelList$allDataFlowModelList$ggplotly
x$USGSGageHeightList$plotIwthModels
together <- cfFiltered %>%
  left_join(CR_CF_WaterLevel_20220421, by = c("dateTime")) %>%
  mutate(euqlas = round(Water_Level_NoIce_ft, 2) == round(waterLevel, 2))
####2021 data
start_date <- as.POSIXct("2021-04-06 15:00:00", tz = "UTC")
end_date   <- as.POSIXct("2021-11-09 14:00:00", tz = "UTC")

cfFiltered <- cfOnly %>%
  filter(dateTime >= start_date & dateTime <= end_date, 
         Water_Level_NoIce_ft > 0)
x <- pressureTransducerQAQCFunction(cfFiltered, SiteName = "Confluence", flowModel = TRUE, showDiagnosticPlots = TRUE)
x$flowModelList$allDataFlowModelList$ggplotly
x$flowModelList$dailyFlowModelList$ggplotly
x$USGSGageHeightList$plotIwthModels
x1 <- x$flowModelList$dailyFlowModelList$dataWithDailyPredictionsBasedonFlow

##running off all calibration dates
CFCalibrationDates <- calibrationDates %>%
  filter(Site == "Confluence")

CF_list <- calibrationChunksDateFiltered(calibrationDates = CFCalibrationDates, siteOnlyData = cfOnly)

#can pass named arguemnts after the function or use an anonymous function to be explicit like i did in red barn above
allCFTransducerQAQC <- lapply(CF_list, pressureTransducerQAQCFunction, SiteName = "Confluence", flowModel = TRUE)
#allCFTransducerQAQC$Confluence_18$flowModelList$dailyFlowModelList$ggplotly
conlfuenceModelTableResults <- modelListData(allCFTransducerQAQC, flowModel = TRUE)

x <- conlfuenceModelTableResults %>%
  filter(model_type %in% c("dailyFlowModelList", "allDataFlowModelList")) %>%
  pivot_wider(id_cols = site_name, names_from = model_type, values_from = c("slope_val", "intercept_val"))

# CS ----------------------------------------------------------------------

CSOnly <- ptdDataWide_1 %>%
  filter(Site == "Connectivity Side Channel") %>%
  select(dateTime, USGSDischarge, USGSGageHeightFt, Water_Level_NoIce_ft, gageDif) %>%
  mutate(Date = date(dateTime)) %>%
  left_join(reconFlow1, by = "Date")
##running off all calibration dates
CSCalibrationDates <- calibrationDates %>%
  filter(Site == "Connectivity Side Channel")

CS_list <- calibrationChunksDateFiltered(calibrationDates = CSCalibrationDates, siteOnlyData = CSOnly)

#can pass named arguemnts after the function or use an anonymous function to be explicit like i did in red barn above
allCSTransducerQAQC <- lapply(CS_list, pressureTransducerQAQCFunction, SiteName = "Connectivity Side Channel", flowModel = TRUE)
#allCSTransducerQAQC$Confluence_18$flowModelList$dailyFlowModelList$ggplotly
#siteQAQCList <- allCSTransducerQAQC
CSModelTableResults <- modelListData(allCSTransducerQAQC, flowModel = TRUE)

CSModelTableResults2 <- CSModelTableResults %>%
  filter(model_type %in% c("dailyFlowModelList", "allDataFlowModelList")) %>%
  pivot_wider(id_cols = site_name, names_from = model_type, values_from = c("slope_val", "intercept_val"))
#allCSTransducerQAQC$`Connectivity Side Channel_13`$flowModelList$dailyFlowModelList$ggplotly

# CD ----------------------------------------------------------------------


CDOnly <- ptdDataWide_1 %>%
  filter(Site == "Connectivity Downstream") %>%
  select(dateTime, USGSDischarge, USGSGageHeightFt, Water_Level_NoIce_ft, gageDif) %>%
  mutate(Date = date(dateTime)) %>%
  left_join(reconFlow1, by = "Date")
##running off all calibration dates
CDCalibrationDates <- calibrationDates %>%
  filter(Site == "Connectivity Downstream")

CD_list <- calibrationChunksDateFiltered(calibrationDates = CDCalibrationDates, siteOnlyData = CDOnly)

#can pass named arguemnts after the function or use an anonymous function to be explicit like i did in red barn above
allCDTransducerQAQC <- lapply(CD_list, pressureTransducerQAQCFunction, SiteName = "Connectivity Downstream", flowModel = TRUE)
#allCDTransducerQAQC$Confluence_18$flowModelList$dailyFlowModelList$ggplotly
#siteQAQCList <- allCDTransducerQAQC
CDModelTableResults <- modelListData(allCDTransducerQAQC, flowModel = TRUE)

CDModelTableResults2 <- CDModelTableResults %>%
  filter(model_type %in% c("dailyFlowModelList", "allDataFlowModelList")) %>%
  pivot_wider(id_cols = site_name, names_from = model_type, values_from = c("slope_val", "intercept_val"))

# CU ----------------------------------------------------------------------


CUOnly <- ptdDataWide_1 %>%
  filter(Site == "Connectivity Upstream") %>%
  select(dateTime, USGSDischarge, USGSGageHeightFt, Water_Level_NoIce_ft, gageDif) %>%
  mutate(Date = date(dateTime)) %>%
  left_join(reconFlow1, by = "Date")
##running off all calibration dates
CUCalibrationDates <- calibrationDates %>%
  filter(Site == "Connectivity Upstream")

CU_list <- calibrationChunksDateFiltered(calibrationDates = CUCalibrationDates, siteOnlyData = CUOnly)

#can pass named arguemnts after the function or use an anonymous function to be explicit like i did in red barn above
allCUTransducerQAQC <- lapply(CU_list, pressureTransducerQAQCFunction, SiteName = "Connectivity Upstream", flowModel = TRUE)
#allCUTransducerQAQC$Confluence_18$flowModelList$dailyFlowModelList$ggplotly
#siteQAQCList <- allCUTransducerQAQC
CUModelTableResults <- modelListData(allCUTransducerQAQC, flowModel = TRUE)

CUModelTableResults2 <- CUModelTableResults %>%
  filter(model_type %in% c("dailyFlowModelList", "allDataFlowModelList")) %>%
  pivot_wider(id_cols = site_name, names_from = model_type, values_from = c("slope_val", "intercept_val"))
#### putting them together with relevant columns after saving

# Aggregating -------------------------------------------------------------


base_dir <- if (dir.exists("../data/PressureTransducer/PressureTransducerCorrections/Outputs")) {
  "../data/PressureTransducer/PressureTransducerCorrections/Outputs"
} else {
  "data/PressureTransducer/PressureTransducerCorrections/Outputs"
}

if (!dir.exists(base_dir)) {
  stop(paste("Cannot find directory:", normalizePath(base_dir, mustWork = FALSE),
             "\nCurrent working directory is:", getwd()))
}
sites <- c("RB", "HP", "CF", "CS", "CD", "CU")

site_labels <- c(
  "RB" = "Red Barn (RB)",
  "HP" = "Hitching Post (HP)",
  "CF" = "Confluence (CF)",
  "CS" = "Connectivity Side Channel (CS)",
  "CD" = "Connectivity Downstream (CD)",
  "CU" = "Connectivity Upstream (CU)"
)

target_cols <- c(
  "Site", "dateTime", "USGSDischarge", "USGSGageHeightFt",
  "Water_Level_NoIce_ft", "gageDif", "DataCalStart", "DataCalEnd",
  "ref_flow", "RefStage_ft", "applied_shift_ft",
  "Water_level_corrected_ft", "correction_method"
)

load_site_data <- function(site_code) {
  file_path <- file.path(
    base_dir,
    site_code,
    paste0(site_code, "_water_level_6yr_corrected.csv")
  )
  
  if (!file.exists(file_path)) {
    warning(paste("File not found:", file_path))
    return(NULL)
  }
  
  df <- read_csv(file_path, show_col_types = FALSE)
  
  # Ensure Site column exists and matches folder code
  df$Site <- site_code
  
  # Standardize any `ref_flow_*` column (e.g., ref_flow_cfs, ref_flow_CUs) -> `ref_flow`
  ref_flow_col <- grep("^ref_flow", names(df), value = TRUE)
  if (length(ref_flow_col) > 0) {
    df <- df %>% rename(ref_flow = all_of(ref_flow_col[1]))
  }
  
  # Calculate raw gageDif if not already saved in the CSV
  if (!"gageDif" %in% names(df)) {
    if ("RefStage_ft" %in% names(df) && any(!is.na(df$RefStage_ft))) {
      df$gageDif <- df$RefStage_ft - df$Water_Level_NoIce_ft
    } else if ("USGSGageHeightFt" %in% names(df)) {
      df$gageDif <- df$USGSGageHeightFt - df$Water_Level_NoIce_ft
    }
  }
  
  # Add any missing expected columns as NA so all 6 sites bind cleanly
  missing_cols <- setdiff(target_cols, names(df))
  for (col in missing_cols) {
    df[[col]] <- NA
  }
  
  df %>%
    select(all_of(target_cols)) %>%
    mutate(
      dateTime = as.POSIXct(dateTime, tz = "UTC"),
      across(
        c(USGSDischarge, USGSGageHeightFt, Water_Level_NoIce_ft, gageDif,
          ref_flow, RefStage_ft, applied_shift_ft, Water_level_corrected_ft),
        as.numeric
      ),
      across(c(Site, DataCalStart, DataCalEnd, correction_method), as.character)
    )
}

all_sites_df <- map_dfr(sites, load_site_data)