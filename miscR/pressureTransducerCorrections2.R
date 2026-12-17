library(tidyverse)
library(readxl)
library(plotly)


#from "U:\Projects\Colorado_River\Windy_Gap_FishMovementStudy\Data\Pressure_Transducer\WGFP_PressureTransducer_AllData.xlsx", sheet calibration dates but saved as csv
calibrationDates <- read_csv("data/PressureTransducer/PressureTransducerCorrections/calibrationDates.csv", 
                             col_types = cols(DataCalStart = col_datetime(format = "%m/%d/%Y %H:%M"), 
                                              DataCalEnd = col_datetime(format = "%m/%d/%Y %H:%M")))

calibrationDates <- calibrationDates %>%
  arrange(Site, DataCalStart)
# from u dirve hydrology
reconstructedWGFPDailyFlow_2026_12_15 <- read_excel("data/PressureTransducer/PressureTransducerCorrections/reconstructedWGFPDailyFlow_2026-12-15.xlsx", 
                                                    sheet = "Assumed and Actual Flow Data")

PTData <- readRDS("data/flatFilesforApp/PTData.rds")
ptdDataWide <- PTData$PTDataWide
#check gage difference
ptdDataWide_1 <- ptdDataWide %>%
  mutate(gageDif = USGSGageHeightFt - Water_Level_NoIce_ft) %>%
  select(dateTime, Site, USGSDischarge, USGSGageHeightFt, Water_Level_NoIce_ft, gageDif)

rbOnly <- ptdDataWide_1 %>%
  filter(Site == "Red Barn") 

hpOnly <- ptdDataWide_1 %>%
  filter(Site == "Hitching Post") %>%
  select(dateTime, USGSDischarge, USGSGageHeightFt, Water_Level_NoIce_ft, gageDif)

CFOnly <- ptdDataWide_1 %>%
  filter(Site == "Confluence") 

CUOnly <- ptdDataWide_1 %>%
  filter(Site == "Connectivity Upstream") 
CDOnly <- ptdDataWide_1 %>%
  filter(Site == "Connectivity Downstream") 
CSOnly <- ptdDataWide_1 %>%
  filter(Site == "Connectivity Side Channel") 

# Red barn ----------------------------------------------------------------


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
# STEP 1: Isolate Baseflow & Build Calibration Chunk Summary Spreadsheet
df_flagged <- rbOnlyWithChunks %>%
  #filter out ice readings
  filter(Water_Level_NoIce_ft > 0) %>%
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
#write.csv(chunk_spreadsheet, "calibration_chunks_iqr_review.csv", row.names = FALSE)

# STEP 2: Visually Inspect Suspect Chunks (IQR > 0.10 ft)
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

# df to help see if it's seasonal cosntant or linear drift: When there are multipls usgs gage dif readings for the same usgs gage height AND needs to follow monotonic timeline; aka it needs to go from purple to yellow or vice versa. Mixing isn;t good enough.
#that means there's lijnhear drift
#the ones that follow a tight diagopnal line is seasonal stage dif
p <- df_flagged %>%
  filter(is_baseflow, chunk_id %in% suspect_chunks) %>%
  group_by(chunk_id) %>%
  mutate(
    # Normalize time from 0 (chunk start) to 1 (chunk end) within each chunk
    chunk_progress = as.numeric(difftime(dateTime, min(dateTime), units = "secs")) /
      as.numeric(difftime(max(dateTime), min(dateTime), units = "secs"))
  ) %>%
  ungroup() %>%
  ggplot(aes(
    x = USGSGageHeightFt,
    y = gageDif,
    color = chunk_progress,
    text = paste0(
      "Date/Time: ", format(dateTime, "%Y-%m-%d %H:%M"), "<br>",
      "Progress: ", round(chunk_progress * 100), "% through chunk<br>",
      "USGS Gage: ", round(USGSGageHeightFt, 2), " ft<br>",
      "gageDif: ", round(gageDif, 3), " ft"
    )
  )) +
  geom_point(alpha = 0.65, size = 1.2) +
  scale_color_viridis_c(
    name = "Chunk Timeline",
    breaks = c(0, 0.5, 1),
    labels = c("Start (0%)", "Mid (50%)", "End (100%)")
  ) +
  facet_wrap(~ chunk_id, scales = "free") +
  labs(
    title = "Seasonal Stage Effect vs. True Sensor Drift (Per-Chunk Time Gradient)",
    subtitle = "Tight diagonal line = Seasonal stage difference (Keep Constant) | Vertical offset between colors = Drift",
    x = "USGS Gage Height (ft)",
    y = "gageDif (USGS - Site, ft)"
  ) +
  theme_minimal()
p
# Pass tooltip = "text" so plotly uses your custom formatted string
ggplotly(p, tooltip = "text")

# STEP 3: Fit Linear Drift Models & Apply Anchor-Based Corrections

# Specify your verified anchor chunk and any chunks confirmed to have linear drift
anchor_id <- "2022-11-02 11:00:00_to_2022-11-15 23:00:00"
drift_chunks <- c("2025-04-01 12:00:00_to_2025-11-03 11:00:00", 
                  "2026-04-08 12:00:00_to_2026-11-03 11:00:00")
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
    title = "Red Barn 6-Year Water Level: Before vs. After Correction & USGS Gage",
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
#ggplotly(x)


# STEP 4: Export Final Audit Log & Corrected Time Series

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
#cosntant flat: (iqr <= .10) chunks where the baseflow difference between the site datra and usgs data stayed tightly locked within a narrow band. pass automated screening with no verification needed
#constant seasonal: iqr > .10. verifed non-drifint. THey were visually isnpected and confirmeed as having a flat overall trendline (no sensor drift)
# where the wider spread came from natural seasonal hydrology. confirms that they were visually checked
#iqr only confirms vertical spread, not aawreness of time order. a chunk can have a wider spread in gage difference (usgs gage - gage at our site) for 3 reasonds
#1 seasonal trib a cross section diffferences ( most common in long chunks). 
# 2: mid chunk step chunks where the chunk needs to be divided, either the station got knocked or it was a new calibration date
#3: linear drift


out_dir <- "data/PressureTransducer/PressureTransducerCorrections/Outputs/RB"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Save high-resolution static PNG (bg = "white" prevents transparent background)
ggsave(
  filename = file.path(out_dir, "RB_water_level_6yr_alignment.png"),
  plot     = x,
  width    = 14,
  height   = 7,
  dpi      = 300,
  bg       = "white"
)

# 2. Save interactive ggplotly HTML (selfcontained = TRUE bundles JS/CSS into one portable file)
p_interactive <- ggplotly(x, dynamicTicks = TRUE) %>%
  layout(
    legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12),
    margin = list(t = 90)
  )

saveWidget(
  widget        = p_interactive,
  file          = file.path(out_dir, "RB_water_level_6yr_alignment.html"),
  selfcontained = TRUE
)# #  
# # Creates all missing subfolders automatically without throwing an error if they already exist
# dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(final_audit_table, "data/PressureTransducer/PressureTransducerCorrections/Outputs/RB/RB_final_chunk_correction_log.csv", row.names = FALSE)
write.csv(df_final, "data/PressureTransducer/PressureTransducerCorrections/Outputs/RB/RB_water_level_6yr_corrected.csv", row.names = FALSE)



# Hitching Post -----------------------------------------------------------
# for hitching post becasue the senor is so close, have stricter thresholds for linear drift
hpCalsOnly <- calibrationDates %>%
  filter(Site == "Hitching Post")
hpOnlyWithChunks <- hpOnly %>%
  left_join(
    hpCalsOnly, 
    by = join_by(
      #site_name == site_name,
      dateTime >= DataCalStart,
      dateTime <= DataCalEnd
    )
  ) 

# STEP 1: Isolate Baseflow & Build Calibration Chunk Summary Spreadsheet

df_flagged <- hpOnlyWithChunks %>%
  #filter out ice readings
  filter(Water_Level_NoIce_ft > 0) %>%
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
    needs_visual_review = iqr_gageDif > 0.08,
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)

# Export initial chunk spreadsheet for review
#write.csv(chunk_spreadsheet, "calibration_chunks_iqr_review.csv", row.names = FALSE)


# STEP 2: Visually Inspect Suspect Chunks (IQR > 0.10 ft)

suspect_chunks <- chunk_spreadsheet %>%
  filter(needs_visual_review) %>%
  pull(chunk_id)

x <- ggplot(df_flagged %>% filter(is_baseflow, chunk_id %in% suspect_chunks),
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

x 
### use to refine chunks/calibration dates in data
ggplotly(x)

# df to help see if it's seasonal cosntant or linear drift: When there are multipls usgs gage dif readings for the same usgs gage height AND needs to follow monotonic timeline; aka it needs to go from purple to yellow or vice versa. Mixing isn;t good enough.
#that means there's lijnhear drift
#the ones that follow a tight diagopnal line is seasonal stage dif
p <- df_flagged %>%
  filter(is_baseflow, chunk_id %in% suspect_chunks) %>%
  group_by(chunk_id) %>%
  mutate(
    # Normalize time from 0 (chunk start) to 1 (chunk end) within each chunk
    chunk_progress = as.numeric(difftime(dateTime, min(dateTime), units = "secs")) /
      as.numeric(difftime(max(dateTime), min(dateTime), units = "secs"))
  ) %>%
  ungroup() %>%
  ggplot(aes(
    x = USGSGageHeightFt,
    y = gageDif,
    color = chunk_progress,
    text = paste0(
      "Date/Time: ", format(dateTime, "%Y-%m-%d %H:%M"), "<br>",
      "Progress: ", round(chunk_progress * 100), "% through chunk<br>",
      "USGS Gage: ", round(USGSGageHeightFt, 2), " ft<br>",
      "gageDif: ", round(gageDif, 3), " ft"
    )
  )) +
  geom_point(alpha = 0.65, size = 1.2) +
  scale_color_viridis_c(
    name = "Chunk Timeline",
    breaks = c(0, 0.5, 1),
    labels = c("Start (0%)", "Mid (50%)", "End (100%)")
  ) +
  facet_wrap(~ chunk_id, scales = "free") +
  labs(
    title = "Seasonal Stage Effect vs. True Sensor Drift (Per-Chunk Time Gradient)",
    subtitle = "Tight diagonal line = Seasonal stage difference (Keep Constant) | Vertical offset between colors = Drift",
    x = "USGS Gage Height (ft)",
    y = "gageDif (USGS - Site, ft)"
  ) +
  theme_minimal()
p
# Pass tooltip = "text" so plotly uses your custom formatted string
ggplotly(p, tooltip = "text")


# STEP 3: Fit Linear Drift Models & Apply Anchor-Based Corrections

# Specify your verified anchor chunk and any chunks confirmed to have linear drift
#low iqr and lots of data here
anchor_id <- "2025-08-19 13:00:00_to_2025-11-03 14:00:00"
#no drift chunks identified, there was vertical offset in some facets/chunks but didn't follow a monotonic scale/chronologiucal
drift_chunks <- c()
anchor_offset <- chunk_spreadsheet %>%
  filter(chunk_id == anchor_id) %>%
  pull(median_gageDif)

if (length(drift_chunks) > 0) {
  drift_models <- df_flagged %>%
    filter(is_baseflow, chunk_id %in% drift_chunks) %>%
    group_by(chunk_id) %>%
    summarise(
      t0 = min(dateTime),
      drift_intercept = coef(lm(gageDif ~ as.numeric(difftime(dateTime, min(dateTime), units = "hours"))))[1],
      drift_slope = coef(lm(gageDif ~ as.numeric(difftime(dateTime, min(dateTime), units = "hours"))))[2],
      .groups = "drop"
    )
} else {
  # Create an empty placeholder tibble with the expected column types so left_join() works
  drift_models <- tibble(
    chunk_id = character(),
    t0 = as.POSIXct(character()),
    drift_intercept = numeric(),
    drift_slope = numeric()
  )
}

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
    title = "hitching Post 6-Year Water Level: Before vs. After Correction & USGS Gage",
    subtitle = "Datum-aligned to 2025-08-19 – 2025-11-03 reference period",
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
#ggplotly(x)


# STEP 4: Export Final Audit Log & Corrected Time Series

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
#cosntant flat: (iqr <= .10) chunks where the baseflow difference between the site datra and usgs data stayed tightly locked within a narrow band. pass automated screening with no verification needed
#constant seasonal: iqr > .10. verifed non-drifint. THey were visually isnpected and confirmeed as having a flat overall trendline (no sensor drift)
# where the wider spread came from natural seasonal hydrology. confirms that they were visually checked
#iqr only confirms vertical spread, not aawreness of time order. a chunk can have a wider spread in gage difference (usgs gage - gage at our site) for 3 reasonds
#1 seasonal trib a cross section diffferences ( most common in long chunks). 
# 2: mid chunk step chunks where the chunk needs to be divided, either the station got knocked or it was a new calibration date
#3: linear drift

out_dir <- "data/PressureTransducer/PressureTransducerCorrections/Outputs/HP"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Save high-resolution static PNG (bg = "white" prevents transparent background)
ggsave(
  filename = file.path(out_dir, "HP_water_level_6yr_alignment.png"),
  plot     = x,
  width    = 14,
  height   = 7,
  dpi      = 300,
  bg       = "white"
)

# 2. Save interactive ggplotly HTML (selfcontained = TRUE bundles JS/CSS into one portable file)
p_interactive <- ggplotly(x, dynamicTicks = TRUE) %>%
  layout(
    legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12),
    margin = list(t = 90)
  )

saveWidget(
  widget        = p_interactive,
  file          = file.path(out_dir, "HP_water_level_6yr_alignment.html"),
  selfcontained = TRUE
)# #  
# # Creates all missing subfolders automatically without throwing an error if they already exist
# dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(final_audit_table, "data/PressureTransducer/PressureTransducerCorrections/Outputs/HP/hp_final_chunk_correction_log.csv", row.names = FALSE)
write.csv(df_final, "data/PressureTransducer/PressureTransducerCorrections/Outputs/HP/HP_water_level_6yr_corrected.csv", row.names = FALSE)



# Confluence --------------------------------------------------------------
CFCalsOnly <- calibrationDates %>%
  filter(Site == "Confluence")
CFOnlyWithChunks <- CFOnly %>%
  left_join(
    CFCalsOnly, 
    by = join_by(
      #site_name == site_name,
      dateTime >= DataCalStart,
      dateTime <= DataCalEnd
    )
  ) 
#need to have reconstructed hydrology
#reconstructedWGFPDailyFlow_2026_12_15
# 1. Aggregate high-res site data to daily medians (requiring mostly complete days)
site_daily <- CFOnlyWithChunks %>%
  filter(Water_Level_NoIce_ft > 0) %>%
  mutate(date = as.Date(dateTime)) %>%
  group_by(date, DataCalStart, DataCalEnd) %>%
  summarise(
    n_obs = sum(!is.na(Water_Level_NoIce_ft)),
    daily_wl_ft = median(Water_Level_NoIce_ft, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n_obs >= 20)

# 2. Join with daily UpperC Flow & flag stable baseflow days
site_daily <- site_daily %>%
  left_join(reconstructedWGFPDailyFlow_2026_12_15 %>% rename(ref_flow_cfs = `Assumed/Actual UpperC Flow`),
            by = c("date" = "Date")) %>% # Assumes ref_flow_df has `date` and `Assumed/Actual UpperC Flow`
  arrange(date) %>%
  filter(!is.na(ref_flow_cfs), ref_flow_cfs > 0)


#filters applied so we can get good data fo the calibration calculation
df_daily_flagged <- site_daily %>%
  arrange(date) %>%
  mutate(
    chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_"),
    wl_change = abs(daily_wl_ft - lag(daily_wl_ft)),
    flow_pct_change = abs(ref_flow_cfs - lag(ref_flow_cfs)) / lag(ref_flow_cfs),
    # Cap baseflow at <= 150 cfs so spring snowmelt runoff isn't treated as baseflow
    is_baseflow = !is.na(wl_change) &
      wl_change <= 0.04 &
      flow_pct_change <= 0.05 &
      ref_flow_cfs <= 150
  )

### finding ancohr id for model
anchor_candidates <- df_daily_flagged %>%
  filter(is_baseflow) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd) %>%
  filter(n() >= 10) %>% # Require at least 10 baseflow days
  summarise(
    baseflow_days = n(),
    min_flow_cfs  = round(min(ref_flow_cfs, na.rm = TRUE), 1),
    max_flow_cfs  = round(max(ref_flow_cfs, na.rm = TRUE), 1),
    flow_span_cfs = round(max_flow_cfs - min_flow_cfs, 1),
    # Check how tightly daily_wl_ft tracks log(ref_flow_cfs) within this chunk
    r_squared     = round(summary(lm(log(daily_wl_ft) ~ log(ref_flow_cfs)))$r.squared, 3),
    resid_iqr_ft  = round(IQR(exp(fitted(lm(log(daily_wl_ft) ~ log(ref_flow_cfs)))) - daily_wl_ft), 3),
    .groups = "drop"
  ) %>%
  arrange(desc(r_squared), resid_iqr_ft)
# this has the highest r sqaured and lowest resid_iqr_ft, in a timeframe that makes sense
anchor_id <- "2023-10-18 15:00:00_to_2023-11-28 12:00:00"

# need to caluclate expected stage to be able to compare gage heights
# Fit a log-log stage-discharge rating curve on the verified anchor chunk
# This translates cfs into expected site stage (ft) anchored to your master datum
anchor_rating_model <- lm(
  log(daily_wl_ft) ~ log(ref_flow_cfs),
  data = df_daily_flagged %>% filter(chunk_id == anchor_id, is_baseflow)
)

df_daily_flagged <- df_daily_flagged %>%
  mutate(
    RefStage_ft = exp(predict(anchor_rating_model, newdata = pick(ref_flow_cfs))),
    gageDif = RefStage_ft - daily_wl_ft
  )

# STEP 1: Isolate Baseflow & Build Calibration Chunk Summary Spreadsheet

# df_flagged <- CFOnlyWithChunks %>%
#   #filter out ice readings
#   filter(Water_Level_NoIce_ft > 0) %>%
#   arrange(dateTime) %>%
#   mutate(
#     chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_"),
#     usgs_change = abs(USGSGageHeightFt - lag(USGSGageHeightFt)),
#     site_change = abs(Water_Level_NoIce_ft - lag(Water_Level_NoIce_ft)),
#     is_baseflow = !is.na(usgs_change) & usgs_change <= 0.02 & site_change <= 0.02
#   )

chunk_spreadsheet <- df_daily_flagged %>%
  filter(is_baseflow, 
         gageDif > -3 & gageDif < 5) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd) %>%
  summarise(
    baseflow_days = n(),
    median_gageDif = median(gageDif, na.rm = TRUE),
    iqr_gageDif = IQR(gageDif, na.rm = TRUE),
    needs_visual_review = iqr_gageDif > 0.08,
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)

# Export initial chunk spreadsheet for review
#write.csv(chunk_spreadsheet, "calibration_chunks_iqr_review.csv", row.names = FALSE)


# STEP 2: Visually Inspect Suspect Chunks (IQR > 0.10 ft)

suspect_chunks <- chunk_spreadsheet %>%
  filter(needs_visual_review) %>%
  pull(chunk_id)

x <- ggplot(df_daily_flagged %>% filter(is_baseflow, chunk_id %in% suspect_chunks),
            aes(x = date, y = gageDif)) +
  geom_point(alpha = 0.6, size = 1.2, color = "#D55E00") +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 0.7) +
  facet_wrap(~ chunk_id, scales = "free") +
  labs(
    title = "Suspect Chunks (IQR > 0.08 ft): Seasonal Wave vs. Linear Drift",
    y = "gageDif (Expected Ref Stage - Site, ft)",
    x = NULL
  ) +
  theme_minimal()
x
ggplotly(x)

# Per-chunk time gradient plot (now plotted against Reference Flow in cfs)
p <- df_daily_flagged %>%
  filter(is_baseflow, chunk_id %in% suspect_chunks) %>%
  group_by(chunk_id) %>%
  mutate(
    chunk_progress = as.numeric(difftime(date, min(date), units = "days")) /
      pmax(as.numeric(difftime(max(date), min(date), units = "days")), 1)
  ) %>%
  ungroup() %>%
  ggplot(aes(
    x = ref_flow_cfs,
    y = gageDif,
    color = chunk_progress,
    text = paste0(
      "Date: ", format(date, "%Y-%m-%d"), "<br>",
      "Progress: ", round(chunk_progress * 100), "% through chunk<br>",
      "Ref Flow: ", round(ref_flow_cfs, 2), " cfs<br>",
      "Expected Stage: ", round(RefStage_ft, 2), " ft<br>",
      "gageDif: ", round(gageDif, 3), " ft"
    )
  )) +
  geom_point(alpha = 0.75, size = 1.5) +
  scale_color_viridis_c(
    name = "Chunk Timeline",
    breaks = c(0, 0.5, 1),
    labels = c("Start (0%)", "Mid (50%)", "End (100%)")
  ) +
  facet_wrap(~ chunk_id, scales = "free") +
  labs(
    title = "Flow Relationship vs. True Sensor Drift (Per-Chunk Time Gradient)",
    subtitle = "Horizontal/flat band = Rating curve matches (Keep Constant) | Vertical separation by color = Drift",
    x = "Reference Flow (cfs)",
    y = "gageDif (Expected Ref Stage - Site, ft)"
  ) +
  theme_minimal()
p
ggplotly(p, tooltip = "text")



# STEP 3: Fit Linear Drift Models & Apply Anchor-Based Corrections

# Specify your verified anchor chunk and any chunks confirmed to have linear drift
#low iqr and lots of data here
#no drift chunks identified, there was vertical offset in some facets/chunks but didn't follow a monotonic scale/chronologiucal
drift_chunks <- c()

anchor_offset <- chunk_spreadsheet %>%
  filter(chunk_id == anchor_id) %>%
  pull(median_gageDif)

if (length(drift_chunks) > 0) {
  drift_models <- df_daily_flagged %>%
    filter(is_baseflow, chunk_id %in% drift_chunks) %>%
    group_by(chunk_id) %>%
    summarise(
      t0 = min(as.POSIXct(date)),
      drift_intercept = coef(lm(gageDif ~ as.numeric(difftime(as.POSIXct(date), min(as.POSIXct(date)), units = "hours"))))[1],
      drift_slope = coef(lm(gageDif ~ as.numeric(difftime(as.POSIXct(date), min(as.POSIXct(date)), units = "hours"))))[2],
      .groups = "drop"
    )
} else {
  drift_models <- tibble(
    chunk_id = character(),
    t0 = as.POSIXct(character()),
    drift_intercept = numeric(),
    drift_slope = numeric()
  )
}

# Apply the daily-derived shifts back onto your full high-resolution dataframe!
df_final <- CFOnlyWithChunks %>%
  filter(Water_Level_NoIce_ft > 0, !is.na(DataCalStart), !is.na(DataCalEnd)) %>%
  mutate(
    date = as.Date(dateTime),
    chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_")
  ) %>%
  # 1. Join daily reference flow and compute expected stage (ft) for every day
  left_join(
    reconstructedWGFPDailyFlow_2026_12_15 %>%
      select(Date, ref_flow_cfs = `Assumed/Actual UpperC Flow`) %>%
      distinct(Date, .keep_all = TRUE),
    by = c("date" = "Date")
  ) %>%
  mutate(
    RefStage_ft = if_else(
      !is.na(ref_flow_cfs) & ref_flow_cfs > 0,
      exp(predict(anchor_rating_model, newdata = pick(ref_flow_cfs))),
      NA_real_
    )
  ) %>%
  # 2. Join chunk medians/IQR and apply datum corrections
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
      iqr_gageDif <= 0.08 ~ "constant_flat",
      TRUE ~ "constant_seasonal"
    )
  )

# 1. Calculate a clean scaling ratio so max flow aligns with ~6.5 ft on the left axis
max_stage <- 6.5
max_flow  <- max(df_final$ref_flow_cfs, na.rm = TRUE)
cfs_scale <- max_flow / max_stage  # e.g., if max flow is 1300 cfs, cfs_scale = 200

x <- df_final %>%
  filter(Water_Level_NoIce_ft < 7) %>%
  #filter(dateTime > as.POSIXct("2025-01-01 00:00:00") & dateTime < as.POSIXct("2026-01-01 00:00:00")) %>%
  ggplot(aes(x = dateTime)) +
  # --- Background Reference Layers (muted, thinner) ---
  geom_line(
    aes(y = RefStage_ft, color = "Reconstructed Reference (from Flow)"),
    linewidth = 0.35,
    alpha = 0.65,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = ref_flow_cfs / cfs_scale, color = "Reference Flow (cfs)"),
    linewidth = 0.35,
    alpha = 0.50,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = USGSGageHeightFt, color = "USGS Hitching Post Gage"),
    linewidth = 0.35,
    alpha = 0.60,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = Water_Level_NoIce_ft, color = "Original (Before)"),
    linewidth = 0.35,
    alpha = 0.55,
    na.rm = TRUE
  ) +
  # --- Foreground Corrected Site Data (bold, crisp) ---
  geom_line(
    aes(y = Water_level_corrected_ft, color = correction_method, group = 1),
    linewidth = 0.55,
    na.rm = TRUE
  ) +
  # --- Primary Left Axis (ft) + Secondary Right Axis (cfs) ---
  scale_y_continuous(
    name = "Water Level (ft)",
    sec.axis = sec_axis(~ . * cfs_scale, name = "Reference Flow (cfs)")
  ) +
  scale_x_datetime(date_breaks = "6 months", date_labels = "%b %Y") +
  scale_color_manual(
    values = c(
      "Reconstructed Reference (from Flow)" = "gray70",
      "Reference Flow (cfs)"                = "#56B4E9", # Soft sky blue
      "USGS Hitching Post Gage"             = "#7570B3", # Muted slate purple
      "Original (Before)"                   = "#E69F00", # Warm amber/gold
      "constant_flat"                       = "#0072B2", # Deep royal blue
      "constant_seasonal"                   = "#009E73", # Emerald teal
      "linear_drift"                        = "#D55E00"  # Vermilion orange
    ),
    labels = c(
      "Reconstructed Reference (from Flow)" = "Reconstructed Reference (from Flow)",
      "Reference Flow (cfs)"                = "Reference Flow (cfs, Right Axis)",
      "USGS Hitching Post Gage"             = "USGS Hitching Post Gage",
      "Original (Before)"                   = "Original (Before)",
      "constant_flat"                       = "After: Constant (Flat)",
      "constant_seasonal"                   = "After: Constant (Seasonal)",
      "linear_drift"                        = "After: Linear Drift"
    )
  ) +
  labs(
    title = "Confluence 6-Year Water Level: Before vs. After Correction & Reference Hydrology",
    subtitle = "Datum-aligned to 2023-10-18 – 2023-11-28 reference period (flow converted via anchor rating curve)",
    x = NULL,
    color = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.y.right = element_text(color = "#2b7bba", margin = margin(l = 8)),
    axis.text.y.right  = element_text(color = "#2b7bba"),
    panel.grid.minor = element_blank()
  )
x
#ggplotly(x)


# STEP 4: Export Final Audit Log & Corrected Time Series

final_audit_table <- df_daily_flagged %>%
  left_join(chunk_spreadsheet %>% select(chunk_id, median_gageDif, iqr_gageDif), by = "chunk_id") %>%
  left_join(drift_models, by = "chunk_id") %>%
  mutate(
    estimated_gageDif = case_when(
      chunk_id %in% drift_chunks ~ drift_intercept + drift_slope * as.numeric(difftime(as.POSIXct(date), t0, units = "hours")),
      TRUE ~ median_gageDif
    ),
    applied_shift_ft = estimated_gageDif - anchor_offset,
    daily_wl_corrected_ft = daily_wl_ft + applied_shift_ft,
    correction_method = case_when(
      chunk_id %in% drift_chunks ~ "linear_drift",
      iqr_gageDif <= 0.08 ~ "constant_flat",
      TRUE ~ "constant_seasonal"
    )
  ) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd, correction_method) %>%
  summarise(
    baseflow_days = sum(is_baseflow, na.rm = TRUE),
    raw_median_gageDif_ft = round(median(gageDif[is_baseflow], na.rm = TRUE), 3),
    shift_start_ft = round(first(applied_shift_ft), 3),
    shift_end_ft = round(last(applied_shift_ft), 3),
    corrected_median_gageDif_ft = round(
      median((RefStage_ft - daily_wl_corrected_ft)[is_baseflow], na.rm = TRUE), 3
    ),
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)
#cosntant flat: (iqr <= .10) chunks where the baseflow difference between the site datra and usgs data stayed tightly locked within a narrow band. pass automated screening with no verification needed
#constant seasonal: iqr > .10. verifed non-drifint. THey were visually isnpected and confirmeed as having a flat overall trendline (no sensor drift)
# where the wider spread came from natural seasonal hydrology. confirms that they were visually checked
#iqr only confirms vertical spread, not aawreness of time order. a chunk can have a wider spread in gage difference (usgs gage - gage at our site) for 3 reasonds
#1 seasonal trib a cross section diffferences ( most common in long chunks). 
# 2: mid chunk step chunks where the chunk needs to be divided, either the station got knocked or it was a new calibration date
#3: linear drift

out_dir <- "data/PressureTransducer/PressureTransducerCorrections/Outputs/CF"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Save high-resolution static PNG (bg = "white" prevents transparent background)
ggsave(
  filename = file.path(out_dir, "CF_water_level_6yr_alignment.png"),
  plot     = x,
  width    = 14,
  height   = 7,
  dpi      = 300,
  bg       = "white"
)

# 2. Save interactive ggplotly HTML (selfcontained = TRUE bundles JS/CSS into one portable file)
p_interactive <- ggplotly(x, dynamicTicks = TRUE) %>%
  layout(
    legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12),
    margin = list(t = 90)
  )

saveWidget(
  widget        = p_interactive,
  file          = file.path(out_dir, "CF_water_level_6yr_alignment.html"),
  selfcontained = TRUE
)# # 
# # Creates all missing subfolders automatically without throwing an error if they already exist
# dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(final_audit_table, "data/PressureTransducer/PressureTransducerCorrections/Outputs/CF/CF_final_chunk_correction_log.csv", row.names = FALSE)
write.csv(df_final, "data/PressureTransducer/PressureTransducerCorrections/Outputs/CF/CF_water_level_6yr_corrected.csv", row.names = FALSE)


# CU ----------------------------------------------------------------------

CUCalsOnly <- calibrationDates %>%
  filter(Site == "Connectivity Upstream")
CUOnlyWithChunks <- CUOnly %>%
  left_join(
    CUCalsOnly, 
    by = join_by(
      #site_name == site_name,
      dateTime >= DataCalStart,
      dateTime <= DataCalEnd
    )
  ) 
#need to have reconstructed hydrology
#reconstructedWGFPDailyFlow_2026_12_15
# 1. Aggregate high-res site data to daily medians (requiring mostly complete days)
site_daily <- CUOnlyWithChunks %>%
  filter(Water_Level_NoIce_ft > 0) %>%
  mutate(date = as.Date(dateTime)) %>%
  group_by(date, DataCalStart, DataCalEnd) %>%
  summarise(
    n_obs = sum(!is.na(Water_Level_NoIce_ft)),
    daily_wl_ft = median(Water_Level_NoIce_ft, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n_obs >= 20)

# 2. Join with daily UpperC Flow & flag stable baseflow days
site_daily <- site_daily %>%
  left_join(reconstructedWGFPDailyFlow_2026_12_15 %>% rename(ref_flow_CUs = `Assumed/Actual UpperC Flow`),
            by = c("date" = "Date")) %>% # Assumes ref_flow_df has `date` and `Assumed/Actual UpperC Flow`
  arrange(date) %>%
  filter(!is.na(ref_flow_CUs), ref_flow_CUs > 0)


#filters applied so we can get good data fo the calibration calculation
df_daily_flagged <- site_daily %>%
  arrange(date) %>%
  mutate(
    chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_"),
    wl_change = abs(daily_wl_ft - lag(daily_wl_ft)),
    flow_pct_change = abs(ref_flow_CUs - lag(ref_flow_CUs)) / lag(ref_flow_CUs),
    # Cap baseflow at <= 150 CUs so spring snowmelt runoff isn't treated as baseflow
    is_baseflow = !is.na(wl_change) &
      wl_change <= 0.04 &
      flow_pct_change <= 0.05 &
      ref_flow_CUs <= 150
  )

### finding ancohr id for model
anchor_candidates <- df_daily_flagged %>%
  filter(is_baseflow) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd) %>%
  filter(n() >= 10) %>% # Require at least 10 baseflow days
  summarise(
    baseflow_days = n(),
    min_flow_CUs  = round(min(ref_flow_CUs, na.rm = TRUE), 1),
    max_flow_CUs  = round(max(ref_flow_CUs, na.rm = TRUE), 1),
    flow_span_CUs = round(max_flow_CUs - min_flow_CUs, 1),
    # Check how tightly daily_wl_ft tracks log(ref_flow_CUs) within this chunk
    r_squared     = round(summary(lm(log(daily_wl_ft) ~ log(ref_flow_CUs)))$r.squared, 3),
    resid_iqr_ft  = round(IQR(exp(fitted(lm(log(daily_wl_ft) ~ log(ref_flow_CUs)))) - daily_wl_ft), 3),
    .groups = "drop"
  ) %>%
  arrange(desc(r_squared), resid_iqr_ft)
# this has the highest r sqaured and lowest resid_iqr_ft, in a timeframe that makes sense
anchor_id <- "2026-04-07 17:00:00_to_2026-11-03 14:00:00"

# need to caluclate expected stage to be able to compare gage heights
# Fit a log-log stage-discharge rating curve on the verified anchor chunk
# This translates CUs into expected site stage (ft) anchored to your master datum
anchor_rating_model <- lm(
  log(daily_wl_ft) ~ log(ref_flow_CUs),
  data = df_daily_flagged %>% filter(chunk_id == anchor_id, is_baseflow)
)

df_daily_flagged <- df_daily_flagged %>%
  mutate(
    RefStage_ft = exp(predict(anchor_rating_model, newdata = pick(ref_flow_CUs))),
    gageDif = RefStage_ft - daily_wl_ft
  )

# STEP 1: Isolate Baseflow & Build Calibration Chunk Summary Spreadsheet

# df_flagged <- CUOnlyWithChunks %>%
#   #filter out ice readings
#   filter(Water_Level_NoIce_ft > 0) %>%
#   arrange(dateTime) %>%
#   mutate(
#     chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_"),
#     usgs_change = abs(USGSGageHeightFt - lag(USGSGageHeightFt)),
#     site_change = abs(Water_Level_NoIce_ft - lag(Water_Level_NoIce_ft)),
#     is_baseflow = !is.na(usgs_change) & usgs_change <= 0.02 & site_change <= 0.02
#   )

chunk_spreadsheet <- df_daily_flagged %>%
  filter(is_baseflow
         #gageDif > -3 & gageDif < 5
         ) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd) %>%
  summarise(
    baseflow_days = n(),
    median_gageDif = median(gageDif, na.rm = TRUE),
    iqr_gageDif = IQR(gageDif, na.rm = TRUE),
    needs_visual_review = iqr_gageDif > 0.08,
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)

# Export initial chunk spreadsheet for review
#write.csv(chunk_spreadsheet, "calibration_chunks_iqr_review.csv", row.names = FALSE)


# STEP 2: Visually Inspect Suspect Chunks (IQR > 0.10 ft)

suspect_chunks <- chunk_spreadsheet %>%
  filter(needs_visual_review) %>%
  pull(chunk_id)

x <- ggplot(df_daily_flagged %>% filter(is_baseflow, chunk_id %in% suspect_chunks),
            aes(x = date, y = gageDif)) +
  geom_point(alpha = 0.6, size = 1.2, color = "#D55E00") +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 0.7) +
  facet_wrap(~ chunk_id, scales = "free") +
  labs(
    title = "Suspect Chunks (IQR > 0.08 ft): Seasonal Wave vs. Linear Drift",
    y = "gageDif (Expected Ref Stage - Site, ft)",
    x = NULL
  ) +
  theme_minimal()
x
ggplotly(x)

# Per-chunk time gradient plot (now plotted against Reference Flow in CUs)
p <- df_daily_flagged %>%
  filter(is_baseflow, chunk_id %in% suspect_chunks) %>%
  group_by(chunk_id) %>%
  mutate(
    chunk_progress = as.numeric(difftime(date, min(date), units = "days")) /
      pmax(as.numeric(difftime(max(date), min(date), units = "days")), 1)
  ) %>%
  ungroup() %>%
  ggplot(aes(
    x = ref_flow_CUs,
    y = gageDif,
    color = chunk_progress,
    text = paste0(
      "Date: ", format(date, "%Y-%m-%d"), "<br>",
      "Progress: ", round(chunk_progress * 100), "% through chunk<br>",
      "Ref Flow: ", round(ref_flow_CUs, 2), " CUs<br>",
      "Expected Stage: ", round(RefStage_ft, 2), " ft<br>",
      "gageDif: ", round(gageDif, 3), " ft"
    )
  )) +
  geom_point(alpha = 0.75, size = 1.5) +
  scale_color_viridis_c(
    name = "Chunk Timeline",
    breaks = c(0, 0.5, 1),
    labels = c("Start (0%)", "Mid (50%)", "End (100%)")
  ) +
  facet_wrap(~ chunk_id, scales = "free") +
  labs(
    title = "Flow Relationship vs. True Sensor Drift (Per-Chunk Time Gradient)",
    subtitle = "Horizontal/flat band = Rating curve matches (Keep Constant) | Vertical separation by color = Drift",
    x = "Reference Flow (CUs)",
    y = "gageDif (Expected Ref Stage - Site, ft)"
  ) +
  theme_minimal()
p
ggplotly(p, tooltip = "text")



# STEP 3: Fit Linear Drift Models & Apply Anchor-Based Corrections

# Specify your verified anchor chunk and any chunks confirmed to have linear drift
#low iqr and lots of data here
# this identified as drift because the chunk fololows chronoligcal trend
drift_chunks <- c("2024-01-01_to_2024-04-03 14:00:00")

anchor_offset <- chunk_spreadsheet %>%
  filter(chunk_id == anchor_id) %>%
  pull(median_gageDif)

if (length(drift_chunks) > 0) {
  drift_models <- df_daily_flagged %>%
    filter(is_baseflow, chunk_id %in% drift_chunks) %>%
    group_by(chunk_id) %>%
    summarise(
      t0 = min(as.POSIXct(date)),
      drift_intercept = coef(lm(gageDif ~ as.numeric(difftime(as.POSIXct(date), min(as.POSIXct(date)), units = "hours"))))[1],
      drift_slope = coef(lm(gageDif ~ as.numeric(difftime(as.POSIXct(date), min(as.POSIXct(date)), units = "hours"))))[2],
      .groups = "drop"
    )
} else {
  drift_models <- tibble(
    chunk_id = character(),
    t0 = as.POSIXct(character()),
    drift_intercept = numeric(),
    drift_slope = numeric()
  )
}

# Apply the daily-derived shifts back onto your full high-resolution dataframe!
df_final <- CUOnlyWithChunks %>%
  filter(Water_Level_NoIce_ft > 0, !is.na(DataCalStart), !is.na(DataCalEnd)) %>%
  mutate(
    date = as.Date(dateTime),
    chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_")
  ) %>%
  # 1. Join daily reference flow and compute expected stage (ft) for every day
  left_join(
    reconstructedWGFPDailyFlow_2026_12_15 %>%
      select(Date, ref_flow_CUs = `Assumed/Actual UpperC Flow`) %>%
      distinct(Date, .keep_all = TRUE),
    by = c("date" = "Date")
  ) %>%
  mutate(
    RefStage_ft = if_else(
      !is.na(ref_flow_CUs) & ref_flow_CUs > 0,
      exp(predict(anchor_rating_model, newdata = pick(ref_flow_CUs))),
      NA_real_
    )
  ) %>%
  # 2. Join chunk medians/IQR and apply datum corrections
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
      iqr_gageDif <= 0.08 ~ "constant_flat",
      TRUE ~ "constant_seasonal"
    )
  )

# 1. Calculate a clean scaling ratio so max flow aligns with ~6.5 ft on the left axis
max_stage <- 6.5
max_flow  <- max(df_final$ref_flow_CUs, na.rm = TRUE)
CUs_scale <- max_flow / max_stage  # e.g., if max flow is 1300 CUs, CUs_scale = 200

x <- df_final %>%
  filter(Water_Level_NoIce_ft < 7) %>%
  #filter(dateTime > as.POSIXct("2025-01-01 00:00:00") & dateTime < as.POSIXct("2026-01-01 00:00:00")) %>%
  ggplot(aes(x = dateTime)) +
  # --- Background Reference Layers (muted, thinner) ---
  geom_line(
    aes(y = RefStage_ft, color = "Reconstructed Reference (from Flow)"),
    linewidth = 0.35,
    alpha = 0.65,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = ref_flow_CUs / CUs_scale, color = "Reference Flow (CUs)"),
    linewidth = 0.35,
    alpha = 0.50,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = USGSGageHeightFt, color = "USGS Hitching Post Gage"),
    linewidth = 0.35,
    alpha = 0.60,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = Water_Level_NoIce_ft, color = "Original (Before)"),
    linewidth = 0.35,
    alpha = 0.55,
    na.rm = TRUE
  ) +
  # --- Foreground Corrected Site Data (bold, crisp) ---
  geom_line(
    aes(y = Water_level_corrected_ft, color = correction_method, group = 1),
    linewidth = 0.55,
    na.rm = TRUE
  ) +
  # --- Primary Left Axis (ft) + Secondary Right Axis (CUs) ---
  scale_y_continuous(
    name = "Water Level (ft)",
    sec.axis = sec_axis(~ . * CUs_scale, name = "Reference Flow (CUs)")
  ) +
  scale_x_datetime(date_breaks = "6 months", date_labels = "%b %Y") +
  scale_color_manual(
    values = c(
      "Reconstructed Reference (from Flow)" = "gray70",
      "Reference Flow (CUs)"                = "#56B4E9", # Soft sky blue
      "USGS Hitching Post Gage"             = "#7570B3", # Muted slate purple
      "Original (Before)"                   = "#E69F00", # Warm amber/gold
      "constant_flat"                       = "#0072B2", # Deep royal blue
      "constant_seasonal"                   = "#009E73", # Emerald teal
      "linear_drift"                        = "#D55E00"  # Vermilion orange
    ),
    labels = c(
      "Reconstructed Reference (from Flow)" = "Reconstructed Reference (from Flow)",
      "Reference Flow (CUs)"                = "Reference Flow (CUs, Right Axis)",
      "USGS Hitching Post Gage"             = "USGS Hitching Post Gage",
      "Original (Before)"                   = "Original (Before)",
      "constant_flat"                       = "After: Constant (Flat)",
      "constant_seasonal"                   = "After: Constant (Seasonal)",
      "linear_drift"                        = "After: Linear Drift"
    )
  ) +
  labs(
    title = "Connectivity Upstream 6-Year Water Level: Before vs. After Correction & Reference Hydrology",
    subtitle = paste("Datum-aligned to", anchor_id, " reference period (flow converted via anchor rating curve)") ,
    x = NULL,
    color = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.y.right = element_text(color = "#2b7bba", margin = margin(l = 8)),
    axis.text.y.right  = element_text(color = "#2b7bba"),
    panel.grid.minor = element_blank()
  )
x
#ggplotly(x)


# STEP 4: Export Final Audit Log & Corrected Time Series

final_audit_table <- df_daily_flagged %>%
  left_join(chunk_spreadsheet %>% select(chunk_id, median_gageDif, iqr_gageDif), by = "chunk_id") %>%
  left_join(drift_models, by = "chunk_id") %>%
  mutate(
    estimated_gageDif = case_when(
      chunk_id %in% drift_chunks ~ drift_intercept + drift_slope * as.numeric(difftime(as.POSIXct(date), t0, units = "hours")),
      TRUE ~ median_gageDif
    ),
    applied_shift_ft = estimated_gageDif - anchor_offset,
    daily_wl_corrected_ft = daily_wl_ft + applied_shift_ft,
    correction_method = case_when(
      chunk_id %in% drift_chunks ~ "linear_drift",
      iqr_gageDif <= 0.08 ~ "constant_flat",
      TRUE ~ "constant_seasonal"
    )
  ) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd, correction_method) %>%
  summarise(
    baseflow_days = sum(is_baseflow, na.rm = TRUE),
    raw_median_gageDif_ft = round(median(gageDif[is_baseflow], na.rm = TRUE), 3),
    shift_start_ft = round(first(applied_shift_ft), 3),
    shift_end_ft = round(last(applied_shift_ft), 3),
    corrected_median_gageDif_ft = round(
      median((RefStage_ft - daily_wl_corrected_ft)[is_baseflow], na.rm = TRUE), 3
    ),
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)
#cosntant flat: (iqr <= .10) chunks where the baseflow difference between the site datra and usgs data stayed tightly locked within a narrow band. pass automated screening with no verification needed
#constant seasonal: iqr > .10. verifed non-drifint. THey were visually isnpected and confirmeed as having a flat overall trendline (no sensor drift)
# where the wider spread came from natural seasonal hydrology. confirms that they were visually checked
#iqr only confirms vertical spread, not aawreness of time order. a chunk can have a wider spread in gage difference (usgs gage - gage at our site) for 3 reasonds
#1 seasonal trib a cross section diffferences ( most common in long chunks). 
# 2: mid chunk step chunks where the chunk needs to be divided, either the station got knocked or it was a new calibration date
#3: linear drift

## saving plots
out_dir <- "data/PressureTransducer/PressureTransducerCorrections/Outputs/CU"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Save high-resolution static PNG (bg = "white" prevents transparent background)
ggsave(
  filename = file.path(out_dir, "CU_water_level_6yr_alignment.png"),
  plot     = x,
  width    = 14,
  height   = 7,
  dpi      = 300,
  bg       = "white"
)

# 2. Save interactive ggplotly HTML (selfcontained = TRUE bundles JS/CSS into one portable file)
p_interactive <- ggplotly(x, dynamicTicks = TRUE) %>%
  layout(
    legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12),
    margin = list(t = 90)
  )

saveWidget(
  widget        = p_interactive,
  file          = file.path(out_dir, "CU_water_level_6yr_alignment.html"),
  selfcontained = TRUE
)# 
# # Creates all missing subfolders automatically without throwing an error if they already exist
# dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(final_audit_table, "data/PressureTransducer/PressureTransducerCorrections/Outputs/CU/CU_final_chunk_correction_log.csv", row.names = FALSE)
write.csv(df_final, "data/PressureTransducer/PressureTransducerCorrections/Outputs/CU/CU_water_level_6yr_corrected.csv", row.names = FALSE)


# CD ----------------------------------------------------------------------

CDCalsOnly <- calibrationDates %>%
  filter(Site == "Connectivity Downstream")
CDOnlyWithChunks <- CDOnly %>%
  left_join(
    CDCalsOnly, 
    by = join_by(
      #site_name == site_name,
      dateTime >= DataCalStart,
      dateTime <= DataCalEnd
    )
  ) 
#need to have reconstructed hydrology
#reconstructedWGFPDailyFlow_2026_12_15
# 1. Aggregate high-res site data to daily medians (requiring mostly complete days)
site_daily <- CDOnlyWithChunks %>%
  filter(Water_Level_NoIce_ft > 0) %>%
  mutate(date = as.Date(dateTime)) %>%
  group_by(date, DataCalStart, DataCalEnd) %>%
  summarise(
    n_obs = sum(!is.na(Water_Level_NoIce_ft)),
    daily_wl_ft = median(Water_Level_NoIce_ft, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n_obs >= 20)

# 2. Join with daily UpperC Flow & flag stable baseflow days
site_daily <- site_daily %>%
  left_join(reconstructedWGFPDailyFlow_2026_12_15 %>% rename(ref_flow_CDs = `Assumed/Actual UpperC Flow`),
            by = c("date" = "Date")) %>% # Assumes ref_flow_df has `date` and `Assumed/Actual UpperC Flow`
  arrange(date) %>%
  filter(!is.na(ref_flow_CDs), ref_flow_CDs > 0)


#filters applied so we can get good data fo the calibration calCDlation
df_daily_flagged <- site_daily %>%
  arrange(date) %>%
  mutate(
    chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_"),
    wl_change = abs(daily_wl_ft - lag(daily_wl_ft)),
    flow_pct_change = abs(ref_flow_CDs - lag(ref_flow_CDs)) / lag(ref_flow_CDs),
    # Cap baseflow at <= 150 CDs so spring snowmelt runoff isn't treated as baseflow
    is_baseflow = !is.na(wl_change) &
      wl_change <= 0.04 &
      flow_pct_change <= 0.05 &
      ref_flow_CDs <= 150
  )

### finding ancohr id for model
anchor_candidates <- df_daily_flagged %>%
  filter(is_baseflow) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd) %>%
  filter(n() >= 10) %>% # Require at least 10 baseflow days
  summarise(
    baseflow_days = n(),
    min_flow_CDs  = round(min(ref_flow_CDs, na.rm = TRUE), 1),
    max_flow_CDs  = round(max(ref_flow_CDs, na.rm = TRUE), 1),
    flow_span_CDs = round(max_flow_CDs - min_flow_CDs, 1),
    # Check how tightly daily_wl_ft tracks log(ref_flow_CDs) within this chunk
    r_squared     = round(summary(lm(log(daily_wl_ft) ~ log(ref_flow_CDs)))$r.squared, 3),
    resid_iqr_ft  = round(IQR(exp(fitted(lm(log(daily_wl_ft) ~ log(ref_flow_CDs)))) - daily_wl_ft), 3),
    .groups = "drop"
  ) %>%
  arrange(desc(r_squared), resid_iqr_ft)
# this has the highest r sqaured and lowest resid_iqr_ft, in a timeframe that makes sense
anchor_id <- "2026-04-07 16:00:00_to_2026-11-03 14:00:00"

# need to caluclate expected stage to be able to compare gage heights
# Fit a log-log stage-discharge rating CDrve on the verified anchor chunk
# This translates CDs into expected site stage (ft) anchored to your master datum
anchor_rating_model <- lm(
  log(daily_wl_ft) ~ log(ref_flow_CDs),
  data = df_daily_flagged %>% filter(chunk_id == anchor_id, is_baseflow)
)

df_daily_flagged <- df_daily_flagged %>%
  mutate(
    RefStage_ft = exp(predict(anchor_rating_model, newdata = pick(ref_flow_CDs))),
    gageDif = RefStage_ft - daily_wl_ft
  )

# STEP 1: Isolate Baseflow & Build Calibration Chunk Summary Spreadsheet

# df_flagged <- CDOnlyWithChunks %>%
#   #filter out ice readings
#   filter(Water_Level_NoIce_ft > 0) %>%
#   arrange(dateTime) %>%
#   mutate(
#     chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_"),
#     usgs_change = abs(USGSGageHeightFt - lag(USGSGageHeightFt)),
#     site_change = abs(Water_Level_NoIce_ft - lag(Water_Level_NoIce_ft)),
#     is_baseflow = !is.na(usgs_change) & usgs_change <= 0.02 & site_change <= 0.02
#   )

chunk_spreadsheet <- df_daily_flagged %>%
  filter(is_baseflow
         #gageDif > -3 & gageDif < 5
  ) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd) %>%
  summarise(
    baseflow_days = n(),
    median_gageDif = median(gageDif, na.rm = TRUE),
    iqr_gageDif = IQR(gageDif, na.rm = TRUE),
    needs_visual_review = iqr_gageDif > 0.08,
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)

# Export initial chunk spreadsheet for review
#write.csv(chunk_spreadsheet, "calibration_chunks_iqr_review.csv", row.names = FALSE)


# STEP 2: Visually Inspect Suspect Chunks (IQR > 0.10 ft)

suspect_chunks <- chunk_spreadsheet %>%
  filter(needs_visual_review) %>%
  pull(chunk_id)

x <- ggplot(df_daily_flagged %>% filter(is_baseflow, chunk_id %in% suspect_chunks),
            aes(x = date, y = gageDif)) +
  geom_point(alpha = 0.6, size = 1.2, color = "#D55E00") +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 0.7) +
  facet_wrap(~ chunk_id, scales = "free") +
  labs(
    title = "Suspect Chunks (IQR > 0.08 ft): Seasonal Wave vs. Linear Drift",
    y = "gageDif (Expected Ref Stage - Site, ft)",
    x = NULL
  ) +
  theme_minimal()
x
ggplotly(x)

# Per-chunk time gradient plot (now plotted against Reference Flow in CDs)
p <- df_daily_flagged %>%
  filter(is_baseflow, chunk_id %in% suspect_chunks) %>%
  group_by(chunk_id) %>%
  mutate(
    chunk_progress = as.numeric(difftime(date, min(date), units = "days")) /
      pmax(as.numeric(difftime(max(date), min(date), units = "days")), 1)
  ) %>%
  ungroup() %>%
  ggplot(aes(
    x = ref_flow_CDs,
    y = gageDif,
    color = chunk_progress,
    text = paste0(
      "Date: ", format(date, "%Y-%m-%d"), "<br>",
      "Progress: ", round(chunk_progress * 100), "% through chunk<br>",
      "Ref Flow: ", round(ref_flow_CDs, 2), " CDs<br>",
      "Expected Stage: ", round(RefStage_ft, 2), " ft<br>",
      "gageDif: ", round(gageDif, 3), " ft"
    )
  )) +
  geom_point(alpha = 0.75, size = 1.5) +
  scale_color_viridis_c(
    name = "Chunk Timeline",
    breaks = c(0, 0.5, 1),
    labels = c("Start (0%)", "Mid (50%)", "End (100%)")
  ) +
  facet_wrap(~ chunk_id, scales = "free") +
  labs(
    title = "Flow Relationship vs. True Sensor Drift (Per-Chunk Time Gradient)",
    subtitle = "Horizontal/flat band = Rating CDrve matches (Keep Constant) | Vertical separation by color = Drift",
    x = "Reference Flow (CDs)",
    y = "gageDif (Expected Ref Stage - Site, ft)"
  ) +
  theme_minimal()
p
ggplotly(p, tooltip = "text")



# STEP 3: Fit Linear Drift Models & Apply Anchor-Based Corrections

# Specify your verified anchor chunk and any chunks confirmed to have linear drift
#low iqr and lots of data here
#no drift chunks identified, there was vertical offset in some facets/chunks but didn't follow a monotonic scale/chronologiucal
drift_chunks <- c()

anchor_offset <- chunk_spreadsheet %>%
  filter(chunk_id == anchor_id) %>%
  pull(median_gageDif)

if (length(drift_chunks) > 0) {
  drift_models <- df_daily_flagged %>%
    filter(is_baseflow, chunk_id %in% drift_chunks) %>%
    group_by(chunk_id) %>%
    summarise(
      t0 = min(as.POSIXct(date)),
      drift_intercept = coef(lm(gageDif ~ as.numeric(difftime(as.POSIXct(date), min(as.POSIXct(date)), units = "hours"))))[1],
      drift_slope = coef(lm(gageDif ~ as.numeric(difftime(as.POSIXct(date), min(as.POSIXct(date)), units = "hours"))))[2],
      .groups = "drop"
    )
} else {
  drift_models <- tibble(
    chunk_id = character(),
    t0 = as.POSIXct(character()),
    drift_intercept = numeric(),
    drift_slope = numeric()
  )
}

# Apply the daily-derived shifts back onto your full high-resolution dataframe!
df_final <- CDOnlyWithChunks %>%
  filter(Water_Level_NoIce_ft > 0, !is.na(DataCalStart), !is.na(DataCalEnd)) %>%
  mutate(
    date = as.Date(dateTime),
    chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_")
  ) %>%
  # 1. Join daily reference flow and compute expected stage (ft) for every day
  left_join(
    reconstructedWGFPDailyFlow_2026_12_15 %>%
      select(Date, ref_flow_CDs = `Assumed/Actual UpperC Flow`) %>%
      distinct(Date, .keep_all = TRUE),
    by = c("date" = "Date")
  ) %>%
  mutate(
    RefStage_ft = if_else(
      !is.na(ref_flow_CDs) & ref_flow_CDs > 0,
      exp(predict(anchor_rating_model, newdata = pick(ref_flow_CDs))),
      NA_real_
    )
  ) %>%
  # 2. Join chunk medians/IQR and apply datum corrections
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
      iqr_gageDif <= 0.08 ~ "constant_flat",
      TRUE ~ "constant_seasonal"
    )
  )

# 1. CalCDlate a clean scaling ratio so max flow aligns with ~6.5 ft on the left axis
max_stage <- 6.5
max_flow  <- max(df_final$ref_flow_CDs, na.rm = TRUE)
CDs_scale <- max_flow / max_stage  # e.g., if max flow is 1300 CDs, CDs_scale = 200

x <- df_final %>%
  filter(Water_Level_NoIce_ft < 7) %>%
  #filter(dateTime > as.POSIXct("2025-01-01 00:00:00") & dateTime < as.POSIXct("2026-01-01 00:00:00")) %>%
  ggplot(aes(x = dateTime)) +
  # --- Background Reference Layers (muted, thinner) ---
  geom_line(
    aes(y = RefStage_ft, color = "Reconstructed Reference (from Flow)"),
    linewidth = 0.35,
    alpha = 0.65,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = ref_flow_CDs / CDs_scale, color = "Reference Flow (CDs)"),
    linewidth = 0.35,
    alpha = 0.50,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = USGSGageHeightFt, color = "USGS Hitching Post Gage"),
    linewidth = 0.35,
    alpha = 0.60,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = Water_Level_NoIce_ft, color = "Original (Before)"),
    linewidth = 0.35,
    alpha = 0.55,
    na.rm = TRUE
  ) +
  # --- Foreground Corrected Site Data (bold, crisp) ---
  geom_line(
    aes(y = Water_level_corrected_ft, color = correction_method, group = 1),
    linewidth = 0.55,
    na.rm = TRUE
  ) +
  # --- Primary Left Axis (ft) + Secondary Right Axis (CDs) ---
  scale_y_continuous(
    name = "Water Level (ft)",
    sec.axis = sec_axis(~ . * CDs_scale, name = "Reference Flow (CDs)")
  ) +
  scale_x_datetime(date_breaks = "6 months", date_labels = "%b %Y") +
  scale_color_manual(
    values = c(
      "Reconstructed Reference (from Flow)" = "gray70",
      "Reference Flow (CDs)"                = "#56B4E9", # Soft sky blue
      "USGS Hitching Post Gage"             = "#7570B3", # Muted slate purple
      "Original (Before)"                   = "#E69F00", # Warm amber/gold
      "constant_flat"                       = "#0072B2", # Deep royal blue
      "constant_seasonal"                   = "#009E73", # Emerald teal
      "linear_drift"                        = "#D55E00"  # Vermilion orange
    ),
    labels = c(
      "Reconstructed Reference (from Flow)" = "Reconstructed Reference (from Flow)",
      "Reference Flow (CDs)"                = "Reference Flow (CDs, Right Axis)",
      "USGS Hitching Post Gage"             = "USGS Hitching Post Gage",
      "Original (Before)"                   = "Original (Before)",
      "constant_flat"                       = "After: Constant (Flat)",
      "constant_seasonal"                   = "After: Constant (Seasonal)",
      "linear_drift"                        = "After: Linear Drift"
    )
  ) +
  labs(
    title = "Connectivity Downstream 6-Year Water Level: Before vs. After Correction & Reference Hydrology",
    subtitle = paste("Datum-aligned to", anchor_id, " reference period (flow converted via anchor rating CDrve)") ,
    x = NULL,
    color = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.y.right = element_text(color = "#2b7bba", margin = margin(l = 8)),
    axis.text.y.right  = element_text(color = "#2b7bba"),
    panel.grid.minor = element_blank()
  )
x
#ggplotly(x)


# STEP 4: Export Final Audit Log & Corrected Time Series

final_audit_table <- df_daily_flagged %>%
  left_join(chunk_spreadsheet %>% select(chunk_id, median_gageDif, iqr_gageDif), by = "chunk_id") %>%
  left_join(drift_models, by = "chunk_id") %>%
  mutate(
    estimated_gageDif = case_when(
      chunk_id %in% drift_chunks ~ drift_intercept + drift_slope * as.numeric(difftime(as.POSIXct(date), t0, units = "hours")),
      TRUE ~ median_gageDif
    ),
    applied_shift_ft = estimated_gageDif - anchor_offset,
    daily_wl_corrected_ft = daily_wl_ft + applied_shift_ft,
    correction_method = case_when(
      chunk_id %in% drift_chunks ~ "linear_drift",
      iqr_gageDif <= 0.08 ~ "constant_flat",
      TRUE ~ "constant_seasonal"
    )
  ) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd, correction_method) %>%
  summarise(
    baseflow_days = sum(is_baseflow, na.rm = TRUE),
    raw_median_gageDif_ft = round(median(gageDif[is_baseflow], na.rm = TRUE), 3),
    shift_start_ft = round(first(applied_shift_ft), 3),
    shift_end_ft = round(last(applied_shift_ft), 3),
    corrected_median_gageDif_ft = round(
      median((RefStage_ft - daily_wl_corrected_ft)[is_baseflow], na.rm = TRUE), 3
    ),
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)
#cosntant flat: (iqr <= .10) chunks where the baseflow difference between the site datra and usgs data stayed tightly locked within a narrow band. pass automated screening with no verification needed
#constant seasonal: iqr > .10. verifed non-drifint. THey were visually isnpected and confirmeed as having a flat overall trendline (no sensor drift)
# where the wider spread came from natural seasonal hydrology. confirms that they were visually checked
#iqr only confirms vertical spread, not aawreness of time order. a chunk can have a wider spread in gage difference (usgs gage - gage at our site) for 3 reasonds
#1 seasonal trib a cross section diffferences ( most common in long chunks). 
# 2: mid chunk step chunks where the chunk needs to be divided, either the station got knocked or it was a new calibration date
#3: linear drift
## saving plots
out_dir <- "data/PressureTransducer/PressureTransducerCorrections/Outputs/CD"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Save high-resolution static PNG (bg = "white" prevents transparent background)
ggsave(
  filename = file.path(out_dir, "CD_water_level_6yr_alignment.png"),
  plot     = x,
  width    = 14,
  height   = 7,
  dpi      = 300,
  bg       = "white"
)

# 2. Save interactive ggplotly HTML (selfcontained = TRUE bundles JS/CSS into one portable file)
p_interactive <- ggplotly(x, dynamicTicks = TRUE) %>%
  layout(
    legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12),
    margin = list(t = 90)
  )

saveWidget(
  widget        = p_interactive,
  file          = file.path(out_dir, "CD_water_level_6yr_alignment.html"),
  selfcontained = TRUE
)# # 
# # Creates all missing subfolders automatically without throwing an error if they already exist
# dir.create(out_dir, reCDrsive = TRUE, showWarnings = FALSE)
write.csv(final_audit_table, "data/PressureTransducer/PressureTransducerCorrections/Outputs/CD/CD_final_chunk_correction_log.csv", row.names = FALSE)
write.csv(df_final, "data/PressureTransducer/PressureTransducerCorrections/Outputs/CD/CD_water_level_6yr_corrected.csv", row.names = FALSE)



# CS ----------------------------------------------------------------------

CSCalsOnly <- calibrationDates %>%
  filter(Site == "Connectivity Side Channel")
CSOnlyWithChunks <- CSOnly %>%
  left_join(
    CSCalsOnly, 
    by = join_by(
      #site_name == site_name,
      dateTime >= DataCalStart,
      dateTime <= DataCalEnd
    )
  ) 
#need to have reconstructed hydrology
#reconstructedWGFPDailyFlow_2026_12_15
# 1. Aggregate high-res site data to daily medians (requiring mostly complete days)
site_daily <- CSOnlyWithChunks %>%
  filter(Water_Level_NoIce_ft > 0) %>%
  mutate(date = as.Date(dateTime)) %>%
  group_by(date, DataCalStart, DataCalEnd) %>%
  summarise(
    n_obs = sum(!is.na(Water_Level_NoIce_ft)),
    daily_wl_ft = median(Water_Level_NoIce_ft, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n_obs >= 20)

# 2. Join with daily UpperC Flow & flag stable baseflow days
site_daily <- site_daily %>%
  left_join(reconstructedWGFPDailyFlow_2026_12_15 %>% rename(ref_flow_CSs = `Assumed/Actual UpperC Flow`),
            by = c("date" = "Date")) %>% # Assumes ref_flow_df has `date` and `Assumed/Actual UpperC Flow`
  arrange(date) %>%
  filter(!is.na(ref_flow_CSs), ref_flow_CSs > 0)


#filters applied so we can get good data fo the calibration calCSlation
df_daily_flagged <- site_daily %>%
  arrange(date) %>%
  mutate(
    chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_"),
    wl_change = abs(daily_wl_ft - lag(daily_wl_ft)),
    flow_pct_change = abs(ref_flow_CSs - lag(ref_flow_CSs)) / lag(ref_flow_CSs),
    # Cap baseflow at <= 150 CSs so spring snowmelt runoff isn't treated as baseflow
    is_baseflow = !is.na(wl_change) &
      wl_change <= 0.04 &
      flow_pct_change <= 0.05 &
      ref_flow_CSs <= 150
  )

### finding ancohr id for model
anchor_candidates <- df_daily_flagged %>%
  filter(is_baseflow) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd) %>%
  filter(n() >= 10) %>% # Require at least 10 baseflow days
  summarise(
    baseflow_days = n(),
    min_flow_CSs  = round(min(ref_flow_CSs, na.rm = TRUE), 1),
    max_flow_CSs  = round(max(ref_flow_CSs, na.rm = TRUE), 1),
    flow_span_CSs = round(max_flow_CSs - min_flow_CSs, 1),
    # Check how tightly daily_wl_ft tracks log(ref_flow_CSs) within this chunk
    r_squared     = round(summary(lm(log(daily_wl_ft) ~ log(ref_flow_CSs)))$r.squared, 3),
    resid_iqr_ft  = round(IQR(exp(fitted(lm(log(daily_wl_ft) ~ log(ref_flow_CSs)))) - daily_wl_ft), 3),
    .groups = "drop"
  ) %>%
  arrange(desc(r_squared), resid_iqr_ft)
# this has the highest r sqaured and lowest resid_iqr_ft, in a timeframe that makes sense
anchor_id <- "2026-04-07 16:00:00_to_2026-11-03 14:00:00"

# need to caluclate expected stage to be able to compare gage heights
# Fit a log-log stage-discharge rating CSrve on the verified anchor chunk
# This translates CSs into expected site stage (ft) anchored to your master datum
anchor_rating_model <- lm(
  log(daily_wl_ft) ~ log(ref_flow_CSs),
  data = df_daily_flagged %>% filter(chunk_id == anchor_id, is_baseflow)
)

df_daily_flagged <- df_daily_flagged %>%
  mutate(
    RefStage_ft = exp(predict(anchor_rating_model, newdata = pick(ref_flow_CSs))),
    gageDif = RefStage_ft - daily_wl_ft
  )

# STEP 1: Isolate Baseflow & Build Calibration Chunk Summary Spreadsheet

# df_flagged <- CSOnlyWithChunks %>%
#   #filter out ice readings
#   filter(Water_Level_NoIce_ft > 0) %>%
#   arrange(dateTime) %>%
#   mutate(
#     chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_"),
#     usgs_change = abs(USGSGageHeightFt - lag(USGSGageHeightFt)),
#     site_change = abs(Water_Level_NoIce_ft - lag(Water_Level_NoIce_ft)),
#     is_baseflow = !is.na(usgs_change) & usgs_change <= 0.02 & site_change <= 0.02
#   )

chunk_spreadsheet <- df_daily_flagged %>%
  filter(is_baseflow
         #gageDif > -3 & gageDif < 5
  ) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd) %>%
  summarise(
    baseflow_days = n(),
    median_gageDif = median(gageDif, na.rm = TRUE),
    iqr_gageDif = IQR(gageDif, na.rm = TRUE),
    needs_visual_review = iqr_gageDif > 0.08,
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)

# Export initial chunk spreadsheet for review
#write.csv(chunk_spreadsheet, "calibration_chunks_iqr_review.csv", row.names = FALSE)


# STEP 2: Visually Inspect Suspect Chunks (IQR > 0.10 ft)

suspect_chunks <- chunk_spreadsheet %>%
  filter(needs_visual_review) %>%
  pull(chunk_id)

x <- ggplot(df_daily_flagged %>% filter(is_baseflow, chunk_id %in% suspect_chunks),
            aes(x = date, y = gageDif)) +
  geom_point(alpha = 0.6, size = 1.2, color = "#D55E00") +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 0.7) +
  facet_wrap(~ chunk_id, scales = "free") +
  labs(
    title = "Suspect Chunks (IQR > 0.08 ft): Seasonal Wave vs. Linear Drift",
    y = "gageDif (Expected Ref Stage - Site, ft)",
    x = NULL
  ) +
  theme_minimal()
x
ggplotly(x)

# Per-chunk time gradient plot (now plotted against Reference Flow in CSs)
p <- df_daily_flagged %>%
  filter(is_baseflow, chunk_id %in% suspect_chunks) %>%
  group_by(chunk_id) %>%
  mutate(
    chunk_progress = as.numeric(difftime(date, min(date), units = "days")) /
      pmax(as.numeric(difftime(max(date), min(date), units = "days")), 1)
  ) %>%
  ungroup() %>%
  ggplot(aes(
    x = ref_flow_CSs,
    y = gageDif,
    color = chunk_progress,
    text = paste0(
      "Date: ", format(date, "%Y-%m-%d"), "<br>",
      "Progress: ", round(chunk_progress * 100), "% through chunk<br>",
      "Ref Flow: ", round(ref_flow_CSs, 2), " CSs<br>",
      "Expected Stage: ", round(RefStage_ft, 2), " ft<br>",
      "gageDif: ", round(gageDif, 3), " ft"
    )
  )) +
  geom_point(alpha = 0.75, size = 1.5) +
  scale_color_viridis_c(
    name = "Chunk Timeline",
    breaks = c(0, 0.5, 1),
    labels = c("Start (0%)", "Mid (50%)", "End (100%)")
  ) +
  facet_wrap(~ chunk_id, scales = "free") +
  labs(
    title = "Flow Relationship vs. True Sensor Drift (Per-Chunk Time Gradient)",
    subtitle = "Horizontal/flat band = Rating CSrve matches (Keep Constant) | Vertical separation by color = Drift",
    x = "Reference Flow (CSs)",
    y = "gageDif (Expected Ref Stage - Site, ft)"
  ) +
  theme_minimal()
p
ggplotly(p, tooltip = "text")



# STEP 3: Fit Linear Drift Models & Apply Anchor-Based Corrections

# Specify your verified anchor chunk and any chunks confirmed to have linear drift
#low iqr and lots of data here
drift_chunks <- c("2024-01-01_to_2024-04-03 10:00:00", "2024-04-03 11:00:00_to_2024-05-14 12:00:00")

anchor_offset <- chunk_spreadsheet %>%
  filter(chunk_id == anchor_id) %>%
  pull(median_gageDif)

if (length(drift_chunks) > 0) {
  drift_models <- df_daily_flagged %>%
    filter(is_baseflow, chunk_id %in% drift_chunks) %>%
    group_by(chunk_id) %>%
    summarise(
      t0 = min(as.POSIXct(date)),
      drift_intercept = coef(lm(gageDif ~ as.numeric(difftime(as.POSIXct(date), min(as.POSIXct(date)), units = "hours"))))[1],
      drift_slope = coef(lm(gageDif ~ as.numeric(difftime(as.POSIXct(date), min(as.POSIXct(date)), units = "hours"))))[2],
      .groups = "drop"
    )
} else {
  drift_models <- tibble(
    chunk_id = character(),
    t0 = as.POSIXct(character()),
    drift_intercept = numeric(),
    drift_slope = numeric()
  )
}

# Apply the daily-derived shifts back onto your full high-resolution dataframe!
df_final <- CSOnlyWithChunks %>%
  filter(Water_Level_NoIce_ft > 0, !is.na(DataCalStart), !is.na(DataCalEnd)) %>%
  mutate(
    date = as.Date(dateTime),
    chunk_id = paste(DataCalStart, DataCalEnd, sep = "_to_")
  ) %>%
  # 1. Join daily reference flow and compute expected stage (ft) for every day
  left_join(
    reconstructedWGFPDailyFlow_2026_12_15 %>%
      select(Date, ref_flow_CSs = `Assumed/Actual UpperC Flow`) %>%
      distinct(Date, .keep_all = TRUE),
    by = c("date" = "Date")
  ) %>%
  mutate(
    RefStage_ft = if_else(
      !is.na(ref_flow_CSs) & ref_flow_CSs > 0,
      exp(predict(anchor_rating_model, newdata = pick(ref_flow_CSs))),
      NA_real_
    )
  ) %>%
  # 2. Join chunk medians/IQR and apply datum corrections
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
      iqr_gageDif <= 0.08 ~ "constant_flat",
      TRUE ~ "constant_seasonal"
    )
  )

# 1. CalCSlate a clean scaling ratio so max flow aligns with ~6.5 ft on the left axis
max_stage <- 6.5
max_flow  <- max(df_final$ref_flow_CSs, na.rm = TRUE)
CSs_scale <- max_flow / max_stage  # e.g., if max flow is 1300 CSs, CSs_scale = 200

x <- df_final %>%
  filter(Water_Level_NoIce_ft < 7) %>%
  #filter(dateTime > as.POSIXct("2025-01-01 00:00:00") & dateTime < as.POSIXct("2026-01-01 00:00:00")) %>%
  ggplot(aes(x = dateTime)) +
  # --- Background Reference Layers (muted, thinner) ---
  geom_line(
    aes(y = RefStage_ft, color = "Reconstructed Reference (from Flow)"),
    linewidth = 0.35,
    alpha = 0.65,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = ref_flow_CSs / CSs_scale, color = "Reference Flow (CSs)"),
    linewidth = 0.35,
    alpha = 0.50,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = USGSGageHeightFt, color = "USGS Hitching Post Gage"),
    linewidth = 0.35,
    alpha = 0.60,
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = Water_Level_NoIce_ft, color = "Original (Before)"),
    linewidth = 0.35,
    alpha = 0.55,
    na.rm = TRUE
  ) +
  # --- Foreground Corrected Site Data (bold, crisp) ---
  geom_line(
    aes(y = Water_level_corrected_ft, color = correction_method, group = 1),
    linewidth = 0.55,
    na.rm = TRUE
  ) +
  # --- Primary Left Axis (ft) + Secondary Right Axis (CSs) ---
  scale_y_continuous(
    name = "Water Level (ft)",
    sec.axis = sec_axis(~ . * CSs_scale, name = "Reference Flow (CSs)")
  ) +
  scale_x_datetime(date_breaks = "6 months", date_labels = "%b %Y") +
  scale_color_manual(
    values = c(
      "Reconstructed Reference (from Flow)" = "gray70",
      "Reference Flow (CSs)"                = "#56B4E9", # Soft sky blue
      "USGS Hitching Post Gage"             = "#7570B3", # Muted slate purple
      "Original (Before)"                   = "#E69F00", # Warm amber/gold
      "constant_flat"                       = "#0072B2", # Deep royal blue
      "constant_seasonal"                   = "#009E73", # Emerald teal
      "linear_drift"                        = "#D55E00"  # Vermilion orange
    ),
    labels = c(
      "Reconstructed Reference (from Flow)" = "Reconstructed Reference (from Flow)",
      "Reference Flow (CSs)"                = "Reference Flow (CSs, Right Axis)",
      "USGS Hitching Post Gage"             = "USGS Hitching Post Gage",
      "Original (Before)"                   = "Original (Before)",
      "constant_flat"                       = "After: Constant (Flat)",
      "constant_seasonal"                   = "After: Constant (Seasonal)",
      "linear_drift"                        = "After: Linear Drift"
    )
  ) +
  labs(
    title = "Connectivity Side Channel 6-Year Water Level: Before vs. After Correction & Reference Hydrology",
    subtitle = paste("Datum-aligned to", anchor_id, " reference period (flow converted via anchor rating CSrve)") ,
    x = NULL,
    color = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.y.right = element_text(color = "#2b7bba", margin = margin(l = 8)),
    axis.text.y.right  = element_text(color = "#2b7bba"),
    panel.grid.minor = element_blank()
  )
x
#ggplotly(x)


# STEP 4: Export Final Audit Log & Corrected Time Series

final_audit_table <- df_daily_flagged %>%
  left_join(chunk_spreadsheet %>% select(chunk_id, median_gageDif, iqr_gageDif), by = "chunk_id") %>%
  left_join(drift_models, by = "chunk_id") %>%
  mutate(
    estimated_gageDif = case_when(
      chunk_id %in% drift_chunks ~ drift_intercept + drift_slope * as.numeric(difftime(as.POSIXct(date), t0, units = "hours")),
      TRUE ~ median_gageDif
    ),
    applied_shift_ft = estimated_gageDif - anchor_offset,
    daily_wl_corrected_ft = daily_wl_ft + applied_shift_ft,
    correction_method = case_when(
      chunk_id %in% drift_chunks ~ "linear_drift",
      iqr_gageDif <= 0.08 ~ "constant_flat",
      TRUE ~ "constant_seasonal"
    )
  ) %>%
  group_by(chunk_id, DataCalStart, DataCalEnd, correction_method) %>%
  summarise(
    baseflow_days = sum(is_baseflow, na.rm = TRUE),
    raw_median_gageDif_ft = round(median(gageDif[is_baseflow], na.rm = TRUE), 3),
    shift_start_ft = round(first(applied_shift_ft), 3),
    shift_end_ft = round(last(applied_shift_ft), 3),
    corrected_median_gageDif_ft = round(
      median((RefStage_ft - daily_wl_corrected_ft)[is_baseflow], na.rm = TRUE), 3
    ),
    .groups = "drop"
  ) %>%
  arrange(DataCalStart)
#cosntant flat: (iqr <= .10) chunks where the baseflow difference between the site datra and usgs data stayed tightly locked within a narrow band. pass automated screening with no verification needed
#constant seasonal: iqr > .10. verifed non-drifint. THey were visually isnpected and confirmeed as having a flat overall trendline (no sensor drift)
# where the wider spread came from natural seasonal hydrology. confirms that they were visually checked
#iqr only confirms vertical spread, not aawreness of time order. a chunk can have a wider spread in gage difference (usgs gage - gage at our site) for 3 reasonds
#1 seasonal trib a cross section diffferences ( most common in long chunks). 
# 2: mid chunk step chunks where the chunk needs to be divided, either the station got knocked or it was a new calibration date
#3: linear drift
## saving plots
out_dir <- "data/PressureTransducer/PressureTransducerCorrections/Outputs/CS"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Save high-resolution static PNG (bg = "white" prevents transparent background)
ggsave(
  filename = file.path(out_dir, "CS_water_level_6yr_alignment.png"),
  plot     = x,
  width    = 14,
  height   = 7,
  dpi      = 300,
  bg       = "white"
)

# 2. Save interactive ggplotly HTML (selfcontained = TRUE bundles JS/CSS into one portable file)
p_interactive <- ggplotly(x, dynamicTicks = TRUE) %>%
  layout(
    legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12),
    margin = list(t = 90)
  )

saveWidget(
  widget        = p_interactive,
  file          = file.path(out_dir, "CS_water_level_6yr_alignment.html"),
  selfcontained = TRUE
)# # 
# # Creates all missing subfolders automatically without throwing an error if they already exist
# dir.create(out_dir, reCSrsive = TRUE, showWarnings = FALSE)
write.csv(final_audit_table, "data/PressureTransducer/PressureTransducerCorrections/Outputs/CS/CS_final_chunk_correction_log.csv", row.names = FALSE)
write.csv(df_final, "data/PressureTransducer/PressureTransducerCorrections/Outputs/CS/CS_water_level_6yr_corrected.csv", row.names = FALSE)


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

library(writexl)

# Split all_sites_df into a named list of dataframes (one per site)
sheets_list <- c(
  list("All_Sites" = all_sites_df),
  split(all_sites_df, all_sites_df$Site)
)

# Write to a single Excel workbook in your Outputs folder
write_xlsx(
  x    = sheets_list,
  path = file.path(base_dir, "All_Sites_Water_Level_6yr_Corrected.xlsx")
)



