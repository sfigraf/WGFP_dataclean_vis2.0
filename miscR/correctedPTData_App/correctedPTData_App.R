library(shiny)
library(dplyr)
library(readr)
library(purrr)
library(lubridate)
library(ggplot2)
library(plotly)

base_dir <- if (dir.exists("../../data/PressureTransducer/PressureTransducerCorrections/Outputs")) {
  "../../data/PressureTransducer/PressureTransducerCorrections/Outputs"
} else {
  "data/PressureTransducer/PressureTransducerCorrections/Outputs"
}

if (!dir.exists(base_dir)) {
  stop(paste("Cannot find directory:", normalizePath(base_dir, mustWork = FALSE),
             "\nCurrent working directory is:", getwd()))
}
# ==============================================================================
# 1. LOAD & STANDARDIZE DATA ACROSS ALL 6 SITES
# ==============================================================================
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
# ==============================================================================
# 2. SHINY USER INTERFACE
# ==============================================================================
ui <- fluidPage(
  titlePanel("Pressure Transducer Water Level QA/QC Explorer"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      # 1. Site selector
      selectInput(
        inputId = "selected_site",
        label = "Select Monitoring Site:",
        choices = setNames(sites, site_labels[sites]),
        selected = "RB"
      ),
      
      # 2. Dynamic Date Range selector (updates automatically when Site changes)
      dateRangeInput(
        inputId = "date_range",
        label = "Select Date Range:",
        start = min(as.Date(all_sites_df$dateTime), na.rm = TRUE),
        end   = max(as.Date(all_sites_df$dateTime), na.rm = TRUE)
      ),
      
      hr(),
      
      # 3. Water Level Display Mode
      radioButtons(
        inputId = "wl_mode",
        label = "Site Water Level Display:",
        choices = c(
          "Corrected Only"         = "corrected",
          "Original (Before) Only" = "original",
          "Overlay Both"           = "both"
        ),
        selected = "original"
      ),
      
      # 4. Reference Overlays
      checkboxGroupInput(
        inputId = "ref_overlays",
        label = "Reference Overlays:",
        choices = c(
          "USGS Gage Height (ft)"          = "USGSGageHeightFt",
          "Reconstructed Stage (ft)"       = "RefStage_ft",
          "USGS Discharge (cfs, Right)"    = "USGSDischarge",
          "Reference Flow (cfs, Right)"    = "ref_flow"
        ),
        selected = c("USGSGageHeightFt")
      ),
      
      # 5. Outlier Spike Filter
      checkboxInput(
        inputId = "filter_spikes",
        label = "Hide extreme dry/spike readings (> 10 ft)",
        value = TRUE
      ),
      
      hr(),
      
      # 6. Plot Engine Toggle
      radioButtons(
        inputId = "plot_engine",
        label = "Plot Display Mode:",
        choices = c(
          "Interactive (ggplotly with Hover)" = "plotly",
          "Static High-Res (ggplot)"          = "ggplot"
        ),
        selected = "ggplot"
      )
    ),
    
    mainPanel(
      width = 9,
      uiOutput("plot_container"),
      br(),
      h4("Selected Date Range Summary"),
      tableOutput("summary_table")
    )
  )
)

# ==============================================================================
# 3. SHINY SERVER LOGIC
# ==============================================================================
server <- function(input, output, session) {
  
  # Automatically update dateRangeInput bounds when the user switches sites
  observeEvent(input$selected_site, {
    site_dates <- all_sites_df %>%
      filter(Site == input$selected_site) %>%
      pull(dateTime) %>%
      as.Date()
    
    if (length(site_dates) > 0 && any(!is.na(site_dates))) {
      updateDateRangeInput(
        session,
        inputId = "date_range",
        start = min(site_dates, na.rm = TRUE),
        end   = max(site_dates, na.rm = TRUE),
        min   = min(site_dates, na.rm = TRUE),
        max   = max(site_dates, na.rm = TRUE)
      )
    }
  })
  
  # Reactive filtered dataset with custom hover text for EVERY trace
  filtered_data <- reactive({
    req(input$selected_site, input$date_range)
    
    df <- all_sites_df %>%
      filter(
        Site == input$selected_site,
        as.Date(dateTime) >= input$date_range[1],
        as.Date(dateTime) <= input$date_range[2]
      )
    
    if (input$filter_spikes) {
      df <- df %>%
        filter(
          is.na(Water_Level_NoIce_ft) | Water_Level_NoIce_ft < 10,
          is.na(Water_level_corrected_ft) | Water_level_corrected_ft < 10
        )
    }
    
    df %>%
      mutate(
        dt_fmt = format(dateTime, "%Y-%m-%d %H:%M"),
        hover_corrected = paste0(
          "<b>Site:</b> ", Site, " (Corrected)<br>",
          "<b>Date/Time:</b> ", dt_fmt, "<br>",
          "<b>Corrected WL:</b> ", round(Water_level_corrected_ft, 3), " ft<br>",
          "<b>Original WL:</b> ", round(Water_Level_NoIce_ft, 3), " ft<br>",
          "<b>Raw gageDif:</b> ", round(gageDif, 3), " ft<br>",
          "<b>Applied Shift:</b> ", round(applied_shift_ft, 3), " ft<br>",
          "<b>Method:</b> ", correction_method, "<br>",
          "<b>Cal Chunk:</b> ", DataCalStart, " to ", DataCalEnd
        ),
        hover_original = paste0(
          "<b>Original (Before)</b><br>",
          "<b>Date/Time:</b> ", dt_fmt, "<br>",
          "<b>Original WL:</b> ", round(Water_Level_NoIce_ft, 3), " ft<br>",
          "<b>Raw gageDif:</b> ", round(gageDif, 3), " ft"
        ),
        hover_usgs_stage = paste0(
          "<b>USGS Gage Height</b><br>",
          "<b>Date/Time:</b> ", dt_fmt, "<br>",
          "<b>Stage:</b> ", round(USGSGageHeightFt, 3), " ft"
        ),
        hover_ref_stage = paste0(
          "<b>Reconstructed Stage (from Flow)</b><br>",
          "<b>Date/Time:</b> ", dt_fmt, "<br>",
          "<b>Expected Stage (RefStage_ft):</b> ", round(RefStage_ft, 3), " ft<br>",
          "<b>Source Flow:</b> ", round(ref_flow, 1), " cfs"
        ),
        hover_usgs_flow = paste0(
          "<b>USGS Discharge</b><br>",
          "<b>Date/Time:</b> ", dt_fmt, "<br>",
          "<b>Discharge:</b> ", round(USGSDischarge, 1), " cfs"
        ),
        hover_ref_flow = paste0(
          "<b>Reference Flow</b><br>",
          "<b>Date/Time:</b> ", dt_fmt, "<br>",
          "<b>Flow:</b> ", round(ref_flow, 1), " cfs<br>",
          "<b>Converted Stage:</b> ", round(RefStage_ft, 3), " ft"
        )
      )
  })
  
  # Build the core ggplot object with hover points on all active layers
  build_plot <- reactive({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No data available for this site and date range."))
    
    max_stage <- max(
      c(df$Water_level_corrected_ft, df$Water_Level_NoIce_ft,
        df$USGSGageHeightFt, df$RefStage_ft),
      na.rm = TRUE
    )
    if (!is.finite(max_stage) || max_stage <= 0) max_stage <- 6.5
    
    flow_vals <- c(
      if ("USGSDischarge" %in% input$ref_overlays) df$USGSDischarge else NULL,
      if ("ref_flow" %in% input$ref_overlays) df$ref_flow else NULL
    )
    has_flow <- length(flow_vals) > 0 && any(!is.na(flow_vals))
    flow_scale <- if (has_flow) max(flow_vals, na.rm = TRUE) / max_stage else 1
    
    p <- ggplot(df, aes(x = dateTime))
    
    # --- 1. USGS Gage Height (ft) ---
    if ("USGSGageHeightFt" %in% input$ref_overlays && any(!is.na(df$USGSGageHeightFt))) {
      p <- p +
        geom_line(
          aes(y = USGSGageHeightFt, color = "USGS Gage Height (ft)"),
          linewidth = 0.4, alpha = 0.65, na.rm = TRUE
        ) +
        geom_point(
          aes(y = USGSGageHeightFt, color = "USGS Gage Height (ft)", text = hover_usgs_stage),
          size = 0.4, alpha = 0.01, na.rm = TRUE
        )
    }
    
    # --- 2. Reconstructed Reference Stage (ft) ---
    if ("RefStage_ft" %in% input$ref_overlays && any(!is.na(df$RefStage_ft))) {
      p <- p +
        geom_line(
          aes(y = RefStage_ft, color = "Reconstructed Stage (ft)"),
          linewidth = 0.4, alpha = 0.65, na.rm = TRUE
        ) +
        geom_point(
          aes(y = RefStage_ft, color = "Reconstructed Stage (ft)", text = hover_ref_stage),
          size = 0.4, alpha = 0.01, na.rm = TRUE
        )
    }
    
    # --- 3. USGS Discharge (cfs, scaled) ---
    if ("USGSDischarge" %in% input$ref_overlays && any(!is.na(df$USGSDischarge))) {
      p <- p +
        geom_line(
          aes(y = USGSDischarge / flow_scale, color = "USGS Discharge (cfs)"),
          linewidth = 0.35, alpha = 0.50, na.rm = TRUE
        ) +
        geom_point(
          aes(y = USGSDischarge / flow_scale, color = "USGS Discharge (cfs)", text = hover_usgs_flow),
          size = 0.4, alpha = 0.01, na.rm = TRUE
        )
    }
    
    # --- 4. Reference Flow (cfs, scaled) ---
    if ("ref_flow" %in% input$ref_overlays && any(!is.na(df$ref_flow))) {
      p <- p +
        geom_line(
          aes(y = ref_flow / flow_scale, color = "Reference Flow (cfs)"),
          linewidth = 0.35, alpha = 0.50, na.rm = TRUE
        ) +
        geom_point(
          aes(y = ref_flow / flow_scale, color = "Reference Flow (cfs)", text = hover_ref_flow),
          size = 0.4, alpha = 0.01, na.rm = TRUE
        )
    }
    
    # --- 5. Original Water Level (Before) ---
    if (input$wl_mode %in% c("original", "both")) {
      p <- p +
        geom_line(
          aes(y = Water_Level_NoIce_ft, color = "Original (Before)"),
          linewidth = 0.45, alpha = 0.65, na.rm = TRUE
        ) +
        geom_point(
          aes(y = Water_Level_NoIce_ft, color = "Original (Before)", text = hover_original),
          size = 0.4, alpha = 0.01, na.rm = TRUE
        )
    }
    
    # --- 6. Corrected Water Level (After, colored by correction_method) ---
    if (input$wl_mode %in% c("corrected", "both")) {
      p <- p +
        geom_line(
          aes(y = Water_level_corrected_ft, color = correction_method, group = 1),
          linewidth = 0.6, na.rm = TRUE
        ) +
        geom_point(
          aes(y = Water_level_corrected_ft, color = correction_method, text = hover_corrected),
          size = 0.4, alpha = 0.01, na.rm = TRUE
        )
    }
    
    if (has_flow) {
      p <- p + scale_y_continuous(
        name = "Water Level (ft)",
        sec.axis = sec_axis(~ . * flow_scale, name = "Discharge / Reference Flow (cfs)")
      )
    } else {
      p <- p + scale_y_continuous(name = "Water Level (ft)")
    }
    
    p +
      scale_color_manual(
        values = c(
          "USGS Gage Height (ft)"    = "#7570B3",
          "Reconstructed Stage (ft)" = "gray65",
          "USGS Discharge (cfs)"     = "#56B4E9",
          "Reference Flow (cfs)"     = "#CC79A7",
          "Original (Before)"        = "#E69F00",
          "constant_flat"            = "#0072B2",
          "constant_seasonal"        = "#009E73",
          "linear_drift"             = "#D55E00"
        ),
        labels = c(
          "USGS Gage Height (ft)"    = "USGS Gage Height (ft)",
          "Reconstructed Stage (ft)" = "Reconstructed Stage (ft)",
          "USGS Discharge (cfs)"     = "USGS Discharge (cfs)",
          "Reference Flow (cfs)"     = "Reference Flow (cfs)",
          "Original (Before)"        = "Original (Before)",
          "constant_flat"            = "After: Constant (Flat)",
          "constant_seasonal"        = "After: Constant (Seasonal)",
          "linear_drift"             = "After: Linear Drift"
        )
      ) +
      labs(
        title = paste0(site_labels[input$selected_site], " — Water Level Correction"),
        x = NULL,
        color = NULL
      ) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "top",
        axis.text.x = element_text(angle = 35, hjust = 1),
        panel.grid.minor = element_blank()
      )
  })

  # Dynamically render either ggplotly or static ggplot
  output$plot_container <- renderUI({
    if (input$plot_engine == "plotly") {
      plotlyOutput("interactive_plot", height = "620px")
    } else {
      plotOutput("static_plot", height = "620px")
    }
  })
  
  output$interactive_plot <- renderPlotly({
    ggplotly(build_plot(), tooltip = "text", dynamicTicks = TRUE) %>%
      layout(
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12),
        margin = list(t = 90)
      )
  })
  
  output$static_plot <- renderPlot({
    build_plot()
  }, res = 110)
  
  # Summary table below the plot
  output$summary_table <- renderTable({
    filtered_data() %>%
      summarise(
        `Records`              = n(),
        `Median Original (ft)` = round(median(Water_Level_NoIce_ft, na.rm = TRUE), 3),
        `Median Corrected (ft)`= round(median(Water_level_corrected_ft, na.rm = TRUE), 3),
        `Min Shift Applied (ft)`= round(min(applied_shift_ft, na.rm = TRUE), 3),
        `Max Shift Applied (ft)`= round(max(applied_shift_ft, na.rm = TRUE), 3)
      )
  })
}

shinyApp(ui = ui, server = server)