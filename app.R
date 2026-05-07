# Load necessary libraries
library(shiny)
library(dplyr)
library(ggplot2)
library(plotly)
library(leaflet)
library(lubridate)
library(data.table)
library(geosphere)
library(shinydashboard)
library(purrr)

# ── Appsilon-inspired ggplot2 theme ─────────────────────────────────────────
theme_runner <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      plot.title        = element_text(size = 13, face = "bold", colour = "#15354A",
                                       margin = margin(b = 8)),
      plot.background   = element_rect(fill = "white", colour = NA),
      panel.background  = element_rect(fill = "white", colour = NA),
      panel.grid.major  = element_line(colour = "#E3E7E9", linewidth = 0.5),
      panel.grid.minor  = element_blank(),
      axis.text         = element_text(colour = "#6E757B", size = 10),
      axis.title        = element_text(colour = "#525252", size = 11, face = "bold"),
      axis.line         = element_line(colour = "#B3B8BA", linewidth = 0.35),
      legend.position   = "none",
      plot.margin       = margin(14, 14, 10, 14)
    )
}

# ── Consistent plotly hover styling ─────────────────────────────────────────
hover_layout <- function(plt) {
  plt %>% layout(
    showlegend  = FALSE,
    hoverlabel  = list(
      bgcolor     = "#15354A",
      font        = list(color = "#ffffff", family = "sans-serif", size = 13),
      bordercolor = "#0099F9"
    )
  )
}

# ── Format decimal minutes as MM:SS ─────────────────────────────────────────
fmt_mmss <- function(mins) {
  m <- as.integer(floor(mins))
  s <- as.integer(round((mins - floor(mins)) * 60))
  sprintf("%d:%02d", m, s)
}

# ========================
# Read and Preprocess Data
# ========================

# Read and process CSV files
run_data <- list.files(path = 'data/', pattern = '*.csv', full.names = T) %>%
  map_df(~fread(., colClasses = c("date" = "Date")), .id = "run") %>% 
  as_tibble()

# Convert time to POSIXct for proper time handling
run_data$datetime <- as.POSIXct(paste(run_data$date, run_data$time), format = "%Y-%m-%d %H:%M:%OS")

# Ensure data types and add run number
run_data <- run_data %>%
  mutate(lat = as.numeric(lat),
         lng = as.numeric(lng),
         elevation = as.numeric(elevation),
         run = as.numeric(run)) %>%
  arrange(run)

# Create run summary for reference
run_summary <- run_data %>%
  group_by(run, date) %>%
  summarise(
    distance = distHaversine(cbind(lng[1], lat[1]), cbind(lng[n()], lat[n()])) / 1000,
    time_minutes = as.numeric(difftime(max(datetime), min(datetime), units = "mins")),
    .groups = 'drop'
  )

# ==============
# User Interface
# ==============

# Define UI with dashboard layout
ui <- dashboardPage(
  dashboardHeader(title = "Run Tracker Dashboard"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Single Run Analysis", tabName = "single",    icon = icon("person-running")),
      menuItem("Multi-Run Comparison", tabName = "comparison", icon = icon("chart-bar")),
      menuItem("Overall Statistics",  tabName = "overall",   icon = icon("chart-simple")),
      menuItem("Help",                tabName = "help",      icon = icon("circle-question"))
    ),
    br(),
    h4("Filters"),
    selectInput("run", "Select Run:", 
                choices = setNames(run_data$run %>% unique() %>% sort(), 
                                   paste("Run", run_data$run %>% unique() %>% sort()))),
    radioButtons("units", "Units:", 
                 choices = c("Metric (km, m/s)" = "metric", "Imperial (miles, ft/s)" = "imperial"),
                 selected = "metric"),
    sliderInput("lastNRuns", "Show last N runs:", min = 1, max = 30, value = 10),
    hr(),
    downloadButton("downloadData", "Download Data"),
    actionButton("update", "Update View", class = "btn-primary")
  ),
  dashboardBody(
    tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")),
    tabItems(
      # Single Run Tab
      tabItem(tabName = "single",
              fluidRow(
                column(12,
                       h2("Single Run Analysis"),
                       box(width = 12, title = "Run Map", solidHeader = TRUE, status = "primary",
                           leafletOutput("map")),
                       column(6,
                              box(width = 12, title = "Summary Statistics", solidHeader = TRUE,
                                  tableOutput("summary"))),
                       column(6,
                              box(width = 12, title = "Key Metrics", solidHeader = TRUE,
                                  verbatimTextOutput("keyMetrics")))
                )
              ),
              fluidRow(
                column(6,
                       box(width = 12, title = "Speed Profile", solidHeader = TRUE,
                           plotlyOutput("speedPlot", height = "350px"))),
                column(6,
                       box(width = 12, title = "Elevation Profile", solidHeader = TRUE,
                           plotlyOutput("elevationPlot", height = "350px")))
              ),
              fluidRow(
                column(6,
                       box(width = 12, title = "Time per Kilometre / Mile", solidHeader = TRUE,
                           plotlyOutput("timePerKmPlot", height = "350px"))),
                column(6,
                       box(width = 12, title = "Speed Zones", solidHeader = TRUE,
                           plotlyOutput("speedZones", height = "350px")))
              ),
              fluidRow(
                column(6,
                       box(width = 12, title = "Pace Zones", solidHeader = TRUE,
                           plotlyOutput("paceZones", height = "350px")))
              )
      ),
      
      # Multi-Run Comparison Tab
      tabItem(tabName = "comparison",
              fluidRow(
                column(12,
                       h2("Multi-Run Comparison"),
                       box(width = 12, title = "Recent Runs Overview", solidHeader = TRUE, status = "info",
                           tableOutput("recentRunsTable"))
                )
              ),
              fluidRow(
                column(6,
                       box(width = 12, title = "Distance Trend", solidHeader = TRUE,
                           plotlyOutput("distanceTrend", height = "350px"))),
                column(6,
                       box(width = 12, title = "Average Speed Trend", solidHeader = TRUE,
                           plotlyOutput("speedTrend", height = "350px")))
              ),
              fluidRow(
                column(6,
                       box(width = 12, title = "Duration Trend", solidHeader = TRUE,
                           plotlyOutput("durationTrend", height = "350px"))),
                column(6,
                       box(width = 12, title = "Elevation Gain Trend", solidHeader = TRUE,
                           plotlyOutput("elevationGainTrend", height = "350px")))
              )
      ),
      
      # Overall Statistics Tab
      tabItem(tabName = "overall",
              fluidRow(
                column(12,
                       h2("Overall Running Statistics"),
                       box(width = 12, title = "Career Statistics", solidHeader = TRUE, status = "success",
                           tableOutput("careerStats"))
                )
              ),
              fluidRow(
                column(6,
                       box(width = 12, title = "Distance Distribution", solidHeader = TRUE,
                           plotlyOutput("distanceHistogram", height = "350px"))),
                column(6,
                       box(width = 12, title = "Speed Distribution", solidHeader = TRUE,
                           plotlyOutput("speedHistogram", height = "350px")))
              ),
              fluidRow(
                column(6,
                       box(width = 12, title = "Pace Distribution", solidHeader = TRUE,
                           plotlyOutput("paceDistribution", height = "350px"))),
                column(6,
                       box(width = 12, title = "Duration Distribution", solidHeader = TRUE,
                           plotlyOutput("durationHistogram", height = "350px")))
              )
      ),
      
      # Help Tab
      tabItem(tabName = "help",
              fluidRow(
                column(12,
                       h2("Help & Documentation"),
                       box(width = 12, title = "How to Use This App", solidHeader = TRUE,
                           HTML("<h4>Single Run Analysis</h4>
                    <p>View detailed information about a specific run including:</p>
                    <ul>
                      <li><strong>Map:</strong> Visual representation of the run route</li>
                      <li><strong>Speed Profile:</strong> How your speed varied throughout the run</li>
                      <li><strong>Elevation Profile:</strong> Terrain elevation changes</li>
                      <li><strong>Time per Kilometre:</strong> Pace for each km segment</li>
                      <li><strong>Speed Zones:</strong> Time spent in different speed ranges</li>
                    </ul>
                    
                    <h4>Multi-Run Comparison</h4>
                    <p>Analyze trends across your recent runs:</p>
                    <ul>
                      <li>Compare distance, speed, and duration across runs</li>
                      <li>Track elevation gain progression</li>
                      <li>Use 'Show last N runs' slider to adjust comparison window</li>
                    </ul>
                    
                    <h4>Overall Statistics</h4>
                    <p>View aggregate statistics across all your runs:</p>
                    <ul>
                      <li>Total distance, time, and runs</li>
                      <li>Distribution plots show how your runs vary</li>
                      <li>Career stats include averages and extremes</li>
                    </ul>
                    
                    <h4>Features</h4>
                    <ul>
                      <li><strong>Unit Toggle:</strong> Switch between metric and imperial units</li>
                      <li><strong>Download:</strong> Export current run data as CSV</li>
                    </ul>"))
                )
              )
      )
    )
  )
)

server <- function(input, output) {
  # Filter data based on input &
  # Calculate distance between consecutive points
  filtered_data <- reactive({
    data <- run_data %>%
      filter(run == input$run) %>%
      mutate(distance_m = c(0, distHaversine(cbind(lng[-nrow(.)], lat[-nrow(.)]), 
                                             cbind(lng[-1], lat[-1]))),
             time_diff_hours = as.numeric(difftime(datetime, lag(datetime, default = first(datetime)), units = "hours")),
             speed_kmh = ifelse(time_diff_hours == 0, 0, (distance_m / 1000) / time_diff_hours),
             pace = ifelse(speed_kmh == 0, 0, 60 / speed_kmh)) # Pace in minutes per km
    
    # Apply unit conversion if needed
    if (input$units == "imperial") {
      data <- data %>%
        mutate(
          distance_m = distance_m * 0.000621371,  # metres to miles
          elevation = elevation * 3.28084,         # metres to feet
          speed_kmh = speed_kmh * 0.621371,       # km/h to mph
          pace = ifelse(speed_kmh == 0, 0, 60 / speed_kmh)
        )
    }
    
    data
  })
  
  # Calculate summary statistics and create a formatted table
  summary_table <- reactive({
    data <- filtered_data()

    if (nrow(data) == 0) return(NULL)

    is_imperial <- input$units == "imperial"
    unit_dist  <- if (is_imperial) "mi"  else "km"
    unit_speed <- if (is_imperial) "mph" else "km/h"
    unit_elev  <- if (is_imperial) "ft"  else "m"

    # Pre-compute divisor outside summarise() — keeps each line single-expression
    dist_divisor <- if (is_imperial) 1 else 1000   # miles stay as-is; metres → km

    summary_stats <- data %>%
      summarise(
        total_dist_raw = sum(distance_m,  na.rm = TRUE),        # metres (metric) or miles (imperial)
        total_hours    = as.numeric(difftime(max(datetime), min(datetime), units = "hours")),
        total_mins     = as.numeric(difftime(max(datetime), min(datetime), units = "mins")),
        # max speed: use 99th-percentile to suppress GPS spike outliers
        max_speed      = quantile(speed_kmh, 0.99, na.rm = TRUE),
        elevation_gain = sum(ifelse(elevation - lag(elevation) > 0,
                                    elevation - lag(elevation), 0), na.rm = TRUE),
        elevation_loss = -sum(ifelse(elevation - lag(elevation) < 0,
                                     elevation - lag(elevation), 0), na.rm = TRUE),
        max_elevation  = max(elevation),
        min_elevation  = min(elevation)
      ) %>%
      mutate(
        # Derive distance-dependent stats in mutate() so total_dist_raw is available
        total_distance = round(total_dist_raw / dist_divisor, 2),
        # Avg speed = total distance / total elapsed time (not mean of instantaneous speeds)
        avg_speed      = round((total_dist_raw / dist_divisor) / total_hours, 2),
        max_speed      = round(max_speed, 2),
        total_time     = sprintf("%.0f mins", total_mins),
        elevation_gain = round(elevation_gain, 1),
        elevation_loss = round(elevation_loss, 1),
        max_elevation  = round(max_elevation,  1),
        min_elevation  = round(min_elevation,  1)
      )

    data.frame(
      Metric = c(
        paste0("Total Distance (", unit_dist, ")"),
        paste0("Average Speed (", unit_speed, ")"),
        paste0("Max Speed (", unit_speed, ")"),
        "Total Time",
        paste0("Elevation Gain (", unit_elev, ")"),
        paste0("Elevation Loss (", unit_elev, ")"),
        paste0("Max Elevation (", unit_elev, ")"),
        paste0("Min Elevation (", unit_elev, ")")
      ),
      Value = c(
        as.character(summary_stats$total_distance),
        as.character(summary_stats$avg_speed),
        as.character(summary_stats$max_speed),
        summary_stats$total_time,
        as.character(summary_stats$elevation_gain),
        as.character(summary_stats$elevation_loss),
        as.character(summary_stats$max_elevation),
        as.character(summary_stats$min_elevation)
      )
    )
  })
  
  # Render summary table
  output$summary <- renderTable(
    summary_table(),
    colnames = FALSE
  )
  
  output$speedPlot <- renderPlotly({
    data <- filtered_data()
    if (nrow(data) == 0) return(NULL)

    speed_unit <- if (input$units == "imperial") "mph" else "km/h"

    p <- ggplot(data, aes(x = datetime, y = speed_kmh)) +
      geom_line(aes(text = paste0("Time: ", format(datetime, "%H:%M:%S"),
                                  "<br>Speed: ", round(speed_kmh, 2), " ", speed_unit)),
                colour = "#0099F9", linewidth = 0.9) +
      labs(title = "Speed Profile", x = "Time", y = paste0("Speed (", speed_unit, ")")) +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })
  
  # Render time per km / mile plot
  output$timePerKmPlot <- renderPlotly({
    data <- filtered_data()

    if (nrow(data) == 0) return(NULL)

    is_imperial  <- input$units == "imperial"
    split_label  <- if (is_imperial) "Mile" else "Kilometre"
    split_unit   <- if (is_imperial) "mi"   else "km"

    # Cumulative distance: imperial distance_m is already miles; metric is metres
    cum_divisor <- if (is_imperial) 1 else 1000
    data <- data %>%
      mutate(cumulative_dist = cumsum(distance_m) / cum_divisor)

    splits <- data %>%
      group_by(split = floor(cumulative_dist)) %>%
      summarise(split_time = as.numeric(max(datetime) - min(datetime), units = "mins"),
                .groups = "drop")

    if (nrow(splits) == 0 || any(is.na(splits$split_time))) return(NULL)

    p <- ggplot(splits, aes(x = split, y = split_time,
                            text = paste0(split_label, " ", split,
                                          "<br>Time: ", round(split_time, 1), " min"))) +
      geom_bar(stat = "identity", fill = "#15354A", alpha = 0.85) +
      labs(title = paste("Time per", split_label),
           x = split_label, y = "Time (mins)") +
      theme_runner() +
      scale_x_continuous(breaks = seq(0, max(splits$split), by = 1)) +
      scale_y_continuous(limits = c(0, max(splits$split_time) * 1.1))

    hover_layout(ggplotly(p, tooltip = "text"))
  })
  
  # Render map
  output$map <- renderLeaflet({
    data <- filtered_data()
    
    if (nrow(data) == 0) {
      return(NULL)
    }
    
    # Add markers for important landmarks or points of interest
    landmarks <- data.frame(
      lng = c(22.583218134382616, 22.567130342889197, 22.591479417992215, 22.646181448644302, 22.640511116198663, 22.58295), # -32.29847353497642, 22.640511116198663
      lat = c(-32.35040179580082, -32.33089094692737, -32.27901752073591, -32.33737303577757, -32.29847353497642, -32.35671),
      name = c("Beaufort West Museum", "Wagon Wheel Country Lodge", "Lemoenfontein Game Lodge", "Steenbokkie Private Nature Reserve", "Karoo Gateway Airport (FABW) Beaufort West", "Beaufort West"),
      description = c(
        "A museum showcasing the history of Beaufort West.", 
        "A country lodge with beautiful landscapes.", 
        "A game lodge with various wildlife.", 
        "A private nature reserve.", 
        "A small airport serving Beaufort West.", 
        "The town of Beaufort West."),
      image_url = c(
        "https://www.beaufortwestmuseum.co.za/wp-content/uploads/2019/03/42862252_277518359637190_5353228923001418517_n-470x600.jpg",
        "https://www.sa-venues.com/visit/wagonwheel/01.jpg",
        "https://cf.bstatic.com/xdata/images/hotel/max1024x768/141807197.jpg?k=8f6a42a89bd9c08eac3bd8360014e1acde435cd21bab12798902d0bb2f0442a7&o=&hp=1",
        "https://www.pitchup.com/images/1/image/private/s--k78AIzmn--/c_limit,h_2400,w_3200/e_improve,fl_progressive/q_auto/b_rgb:000,g_south_west,l_pitchup.com_wordmark_white_watermark,o_15/v1532945176/steenbokkie_nature_reserve/359322.jpg",
        "data:image/jpeg;base64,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",
        "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcTOBpIvgiAVZrNnpm_mnDhQuBAhjQgPsTu2KA&s"
      )
    )
    
    leaflet(data) %>%
      addProviderTiles(providers$Stadia.StamenTerrain) %>%
      addPolylines(lng = ~lng, lat = ~lat, color = "#0099F9", weight = 3, opacity = 0.9) %>%
      addMarkers(data = landmarks, lng = ~lng, lat = ~lat, popup = ~paste("<b>", name, "</b><br>", description, "<br><img src=", image_url, "' width='100px'/>"), label = ~name, labelOptions = labelOptions(noHide = TRUE)) %>%
      setView(lng = mean(data$lng), lat = mean(data$lat), zoom = 13) %>%
      addControl("<h4>Interactive Map of Your Run</h4>", position = "topright")
  })
  
  # Render elevation plot
  output$elevationPlot <- renderPlotly({
    data <- filtered_data()

    if (nrow(data) == 0) return(NULL)

    elev_unit <- if (input$units == "imperial") "ft" else "m"

    p <- ggplot(data, aes(x = datetime, y = elevation)) +
      geom_area(fill = "#0099F9", alpha = 0.12) +
      geom_line(aes(text = paste0("Time: ", format(datetime, "%H:%M:%S"),
                                  "<br>Elevation: ", round(elevation, 1), " ", elev_unit)),
                colour = "#0099F9", linewidth = 0.9) +
      labs(title = "Elevation Profile", x = "Time",
           y = paste0("Elevation (", elev_unit, ")")) +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })
  
  output$speedZones <- renderPlotly({
    data <- filtered_data()

    if (nrow(data) == 0) return(NULL)

    is_imperial  <- input$units == "imperial"
    speed_unit   <- if (is_imperial) "mph" else "km/h"

    # Zone thresholds — always defined in km/h, converted when imperial
    slow_thresh <- if (is_imperial) round(5  * 0.621371, 1) else 5   # 3.1 mph / 5 km/h
    fast_thresh <- if (is_imperial) round(10 * 0.621371, 1) else 10  # 6.2 mph / 10 km/h

    data <- data %>%
      mutate(speed_zone = case_when(
        speed_kmh <  slow_thresh ~ "Slow",
        speed_kmh >= slow_thresh & speed_kmh < fast_thresh ~ "Moderate",
        speed_kmh >= fast_thresh ~ "Fast"
      ))

    zone_summary <- data %>%
      group_by(speed_zone) %>%
      summarise(time_in_zone = n(), .groups = "drop") %>%
      mutate(
        percentage = round((time_in_zone / sum(time_in_zone)) * 100, 1),
        tooltip = paste0(
          "<b>", speed_zone, "</b><br>",
          "Range: ", case_when(
            speed_zone == "Slow"     ~ paste0("< ", slow_thresh, " ", speed_unit),
            speed_zone == "Moderate" ~ paste0(slow_thresh, "–", fast_thresh, " ", speed_unit),
            speed_zone == "Fast"     ~ paste0("> ", fast_thresh, " ", speed_unit)
          ), "<br>",
          "Time in zone: <b>", percentage, "%</b>"
        ),
        speed_zone = factor(speed_zone, levels = c("Slow", "Moderate", "Fast"))
      )

    p <- ggplot(zone_summary,
                aes(x = speed_zone, y = percentage, fill = speed_zone, text = tooltip)) +
      geom_bar(stat = "identity", alpha = 0.90) +
      scale_fill_manual(values = c("Slow" = "#FCD73D", "Moderate" = "#0099F9", "Fast" = "#FF364A")) +
      scale_y_continuous(limits = c(0, max(zone_summary$percentage) * 1.15)) +
      labs(title = "Time Spent in Speed Zones", x = NULL, y = "Percentage (%)") +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })

  # Pace Zones
  output$paceZones <- renderPlotly({
    data <- filtered_data()
    if (nrow(data) == 0) return(NULL)

    is_imperial <- input$units == "imperial"
    pace_unit   <- if (is_imperial) "min/mi" else "min/km"

    # Thresholds: Fast < 5 min/km (8.0 min/mi), Slow > 7 min/km (11.3 min/mi)
    fast_thresh <- if (is_imperial) 8.0  else 5
    slow_thresh <- if (is_imperial) 11.3 else 7

    pace_data <- data %>%
      filter(speed_kmh > 0.5) %>%   # exclude near-stationary GPS noise
      mutate(
        pace_val  = 60 / speed_kmh, # min/km (metric) or min/mi (imperial — speed_kmh already mph)
        pace_zone = case_when(
          pace_val <  fast_thresh  ~ "Fast",
          pace_val <= slow_thresh  ~ "Moderate",
          TRUE                     ~ "Slow"
        )
      )

    if (nrow(pace_data) == 0) return(NULL)

    zone_summary <- pace_data %>%
      group_by(pace_zone) %>%
      summarise(time_in_zone = n(), .groups = "drop") %>%
      mutate(
        percentage = round((time_in_zone / sum(time_in_zone)) * 100, 1),
        tooltip = paste0(
          "<b>", pace_zone, "</b><br>",
          "Range: ", case_when(
            pace_zone == "Fast"     ~ paste0("< ", fast_thresh, " ", pace_unit),
            pace_zone == "Moderate" ~ paste0(fast_thresh, "–", slow_thresh, " ", pace_unit),
            pace_zone == "Slow"     ~ paste0("> ", slow_thresh, " ", pace_unit)
          ), "<br>",
          "Time in zone: <b>", percentage, "%</b>"
        ),
        pace_zone = factor(pace_zone, levels = c("Slow", "Moderate", "Fast"))
      )

    p <- ggplot(zone_summary,
                aes(x = pace_zone, y = percentage, fill = pace_zone, text = tooltip)) +
      geom_bar(stat = "identity", alpha = 0.90) +
      scale_fill_manual(values = c("Slow" = "#FCD73D", "Moderate" = "#0099F9", "Fast" = "#FF364A")) +
      scale_y_continuous(limits = c(0, max(zone_summary$percentage) * 1.15)) +
      labs(title = "Time Spent in Pace Zones", x = NULL, y = "Percentage (%)") +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })

  # Key Metrics display for current run
  output$keyMetrics <- renderText({
    data <- filtered_data()

    if (nrow(data) == 0) return("No data available")

    is_imperial  <- input$units == "imperial"
    unit_dist    <- if (is_imperial) "mi"     else "km"
    unit_pace    <- if (is_imperial) "min/mi" else "min/km"
    dist_divisor <- if (is_imperial) 1 else 1000

    # Total distance and elapsed time — same method as summary_table for consistency
    total_dist <- sum(data$distance_m, na.rm = TRUE) / dist_divisor
    total_time <- as.numeric(difftime(max(data$datetime), min(data$datetime), units = "mins"))

    # Pace = elapsed time / distance (accurate; avoids GPS-jitter bias of mean(1/speed))
    avg_pace_dec <- total_time / total_dist
    pace_mins    <- floor(avg_pace_dec)
    pace_secs    <- round((avg_pace_dec - pace_mins) * 60)
    avg_pace_str <- sprintf("%d:%02d %s", pace_mins, pace_secs, unit_pace)

    paste(
      sprintf("Total Distance: %.2f %s\n", total_dist, unit_dist),
      sprintf("Average Pace: %s\n",        avg_pace_str),
      sprintf("Total Duration: %.0f minutes (%.1f hours)", total_time, total_time / 60)
    )
  })
  
  # ==================
  # Multi-Run Comparison Functions
  # ==================
  
  # Get recent runs data
  recent_runs_data <- reactive({
    n_runs <- input$lastNRuns
    recent_runs <- run_data %>%
      group_by(run, date) %>%
      summarise(
        distance_km = sum(distHaversine(
          cbind(head(lng, -1), head(lat, -1)),
          cbind(tail(lng, -1), tail(lat, -1))
        ), na.rm = TRUE) / 1000,
        duration_min = as.numeric(difftime(max(datetime), min(datetime), units = "mins")),
        elev_gain = sum(ifelse(elevation - lag(elevation) > 0, elevation - lag(elevation), 0), na.rm = TRUE),
        avg_speed = distance_km / (duration_min / 60),
        .groups = 'drop'
      ) %>%
      arrange(desc(run)) %>%
      slice(1:n_runs) %>%
      arrange(desc(run))

    # Apply unit conversion if needed
    if (input$units == "imperial") {
      recent_runs <- recent_runs %>%
        mutate(
          distance_km = distance_km * 0.621371,  # km to miles
          avg_speed   = avg_speed   * 0.621371,  # km/h to mph
          elev_gain   = elev_gain   * 3.28084    # metres to feet
        )
    }

    recent_runs
  })
  
  # Recent runs table
  output$recentRunsTable <- renderTable({
    data <- recent_runs_data()
    
    if (nrow(data) == 0) {
      return(NULL)
    }
    
    display_data <- data %>%
      mutate(
        Run = as.integer(run),
        Date = format(as.Date(date, origin = "1970-01-01"), "%d %b %Y"),
        Distance = sprintf("%.2f %s", distance_km, if(input$units == "metric") "km" else "mi"),
        Duration = sprintf("%.0f min", duration_min),
        `Avg Speed` = sprintf("%.2f %s/h", avg_speed, if(input$units == "metric") "km" else "mi"),
        `Elev Gain` = sprintf("%.0f %s", elev_gain, if(input$units == "metric") "m" else "ft")
      ) %>%
      select(Run, Date, Distance, Duration, `Avg Speed`, `Elev Gain`)
    
    display_data
  })
  
  # Integer x-axis breaks helper for run numbers
  int_x <- function(data_col) {
    rng <- range(as.integer(data_col), na.rm = TRUE)
    scale_x_continuous(breaks = seq(rng[1], rng[2], by = max(1L, ceiling((rng[2] - rng[1]) / 10L))))
  }

  # Distance trend
  output$distanceTrend <- renderPlotly({
    data <- recent_runs_data()
    if (nrow(data) == 0) return(NULL)

    unit_label <- if(input$units == "metric") "km" else "mi"
    run_int    <- as.integer(data$run)

    p <- ggplot(data, aes(x = run_int, y = distance_km)) +
      geom_line(colour = "#0099F9", linewidth = 1) +
      geom_point(aes(text = paste0("Run: ", run_int,
                                   "<br>Distance: ", round(distance_km, 2), " ", unit_label)),
                 colour = "#0099F9", size = 3, fill = "white", shape = 21, stroke = 2) +
      int_x(data$run) +
      labs(title = "Distance Trend (Recent Runs)", x = "Run Number", y = paste("Distance", unit_label)) +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })

  # Speed trend
  output$speedTrend <- renderPlotly({
    data <- recent_runs_data()
    if (nrow(data) == 0) return(NULL)

    unit_label <- if(input$units == "metric") "km/h" else "mi/h"
    run_int    <- as.integer(data$run)

    p <- ggplot(data, aes(x = run_int, y = avg_speed)) +
      geom_line(colour = "#FF364A", linewidth = 1) +
      geom_point(aes(text = paste0("Run: ", run_int,
                                   "<br>Avg Speed: ", round(avg_speed, 2), " ", unit_label)),
                 colour = "#FF364A", size = 3, fill = "white", shape = 21, stroke = 2) +
      int_x(data$run) +
      labs(title = "Average Speed Trend (Recent Runs)", x = "Run Number", y = paste("Speed", unit_label)) +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })

  # Duration trend
  output$durationTrend <- renderPlotly({
    data <- recent_runs_data()
    if (nrow(data) == 0) return(NULL)

    run_int <- as.integer(data$run)

    p <- ggplot(data, aes(x = run_int, y = duration_min)) +
      geom_line(colour = "#1e9e5c", linewidth = 1) +
      geom_point(aes(text = paste0("Run: ", run_int,
                                   "<br>Duration: ", round(duration_min, 0), " min")),
                 colour = "#1e9e5c", size = 3, fill = "white", shape = 21, stroke = 2) +
      int_x(data$run) +
      labs(title = "Duration Trend (Recent Runs)", x = "Run Number", y = "Duration (minutes)") +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })

  # Elevation gain trend
  output$elevationGainTrend <- renderPlotly({
    data <- recent_runs_data()
    if (nrow(data) == 0) return(NULL)

    unit_label <- if(input$units == "metric") "m" else "ft"
    run_int    <- as.integer(data$run)

    p <- ggplot(data, aes(x = run_int, y = elev_gain,
                          text = paste0("Run: ", run_int,
                                        "<br>Elev Gain: ", round(elev_gain, 0), " ", unit_label))) +
      geom_bar(stat = "identity", fill = "#770F7C", alpha = 0.85) +
      int_x(data$run) +
      labs(title = "Elevation Gain Trend (Recent Runs)", x = "Run Number", y = paste("Elevation Gain", unit_label)) +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })
  
  # ==================
  # Overall Statistics Functions
  # ==================
  
  # All runs summary data
  all_runs_data <- reactive({
    all_runs <- run_data %>%
      group_by(run, date) %>%
      summarise(
        distance_km = sum(distHaversine(
          cbind(head(lng, -1), head(lat, -1)),
          cbind(tail(lng, -1), tail(lat, -1))
        ), na.rm = TRUE) / 1000,
        duration_min = as.numeric(difftime(max(datetime), min(datetime), units = "mins")),
        elev_gain = sum(ifelse(elevation - lag(elevation) > 0, elevation - lag(elevation), 0), na.rm = TRUE),
        avg_speed = distance_km / (duration_min / 60),
        .groups = 'drop'
      ) %>%
      arrange(run)

    # Apply unit conversion if needed
    if (input$units == "imperial") {
      all_runs <- all_runs %>%
        mutate(
          distance_km = distance_km * 0.621371,  # km to miles
          avg_speed   = avg_speed   * 0.621371,  # km/h to mph
          elev_gain   = elev_gain   * 3.28084    # metres to feet
        )
    }

    all_runs
  })
  
  # Career statistics table
  output$careerStats <- renderTable({
    data <- all_runs_data()
    
    if (nrow(data) == 0) {
      return(NULL)
    }
    
    unit_dist <- if(input$units == "metric") "km" else "mi"
    unit_elev <- if(input$units == "metric") "m" else "ft"
    unit_speed <- if(input$units == "metric") "km/h" else "mi/h"
    
    # Format total time as H:MM
    total_mins_all  <- sum(data$duration_min)
    total_hrs_whole <- floor(total_mins_all / 60)
    total_mins_rem  <- round(total_mins_all %% 60)
    total_time_fmt  <- sprintf("%d:%02d h:mm", total_hrs_whole, total_mins_rem)

    career_table <- data.frame(
      Metric = c(
        "Total Runs",
        "Total Distance",
        "Total Time",
        "Average Distance per Run",
        "Average Speed",
        "Fastest Speed",
        "Longest Run",
        "Total Elevation Gain",
        "Average Elevation Gain"
      ),
      Value = c(
        nrow(data),
        sprintf("%.2f %s", sum(data$distance_km), unit_dist),
        total_time_fmt,
        sprintf("%.2f %s", mean(data$distance_km), unit_dist),
        sprintf("%.2f %s", mean(data$avg_speed), unit_speed),
        sprintf("%.2f %s", max(data$avg_speed), unit_speed),
        sprintf("%.2f %s", max(data$distance_km), unit_dist),
        sprintf("%.0f %s", sum(data$elev_gain), unit_elev),
        sprintf("%.0f %s", mean(data$elev_gain), unit_elev)
      )
    )
    
    career_table
  })
  
  # Helper: pre-bin a numeric vector into n_bins equal-width buckets with tooltip labels
  make_bins <- function(x, n_bins = 15, unit = "") {
    bw     <- (max(x) - min(x)) / n_bins
    breaks <- seq(min(x), max(x) + bw, by = bw)
    cut_x  <- cut(x, breaks = breaks, include.lowest = TRUE, right = FALSE)
    data.frame(x = x, bin = cut_x) %>%
      group_by(bin) %>%
      summarise(count = n(), .groups = "drop") %>%
      mutate(
        lo      = as.numeric(sub("\\[?([-0-9.]+),.*",  "\\1", as.character(bin))),
        hi      = as.numeric(sub(".*,([-0-9.]+)\\)?$", "\\1", as.character(bin))),
        mid     = (lo + hi) / 2,
        tooltip = paste0(round(lo, 2), "–", round(hi, 2), if (nzchar(unit)) paste0(" ", unit) else "",
                         "<br>Runs: ", count)
      )
  }

  # Distance histogram
  output$distanceHistogram <- renderPlotly({
    data <- all_runs_data()
    if (nrow(data) == 0) return(NULL)

    unit_label <- if(input$units == "metric") "km" else "mi"
    bins <- make_bins(data$distance_km, unit = unit_label)

    p <- ggplot(bins, aes(x = mid, y = count, width = (hi - lo) * 0.95, text = tooltip)) +
      geom_col(fill = "#0099F9", alpha = 0.80, colour = "white") +
      labs(title = "Distance Distribution", x = paste("Distance", unit_label), y = "Frequency") +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })

  # Speed histogram
  output$speedHistogram <- renderPlotly({
    data <- all_runs_data()
    if (nrow(data) == 0) return(NULL)

    unit_label <- if(input$units == "metric") "km/h" else "mi/h"
    bins <- make_bins(data$avg_speed, unit = unit_label)

    p <- ggplot(bins, aes(x = mid, y = count, width = (hi - lo) * 0.95, text = tooltip)) +
      geom_col(fill = "#FF364A", alpha = 0.80, colour = "white") +
      labs(title = "Average Speed Distribution", x = paste("Speed", unit_label), y = "Frequency") +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })

  # Pace distribution
  output$paceDistribution <- renderPlotly({
    data <- all_runs_data()
    if (nrow(data) == 0) return(NULL)

    unit_label <- if(input$units == "metric") "min/km" else "min/mi"
    pace_vals  <- 60 / data$avg_speed
    bins <- make_bins(pace_vals, unit = unit_label) %>%
      mutate(tooltip = paste0(fmt_mmss(lo), "–", fmt_mmss(hi), " ", unit_label,
                              "<br>Runs: ", count))

    p <- ggplot(bins, aes(x = mid, y = count, width = (hi - lo) * 0.95, text = tooltip)) +
      geom_col(fill = "#1e9e5c", alpha = 0.80, colour = "white") +
      scale_x_continuous(labels = fmt_mmss) +
      labs(title = "Pace Distribution", x = paste("Pace", unit_label), y = "Frequency") +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })

  # Duration histogram
  output$durationHistogram <- renderPlotly({
    data <- all_runs_data()
    if (nrow(data) == 0) return(NULL)

    bins <- make_bins(data$duration_min, unit = "min") %>%
      mutate(tooltip = paste0(fmt_mmss(lo), "–", fmt_mmss(hi),
                              "<br>Runs: ", count))

    p <- ggplot(bins, aes(x = mid, y = count, width = (hi - lo) * 0.95, text = tooltip)) +
      geom_col(fill = "#770F7C", alpha = 0.80, colour = "white") +
      scale_x_continuous(labels = fmt_mmss) +
      labs(title = "Duration Distribution", x = "Duration (min:sec)", y = "Frequency") +
      theme_runner()

    hover_layout(ggplotly(p, tooltip = "text"))
  })
  
  # Download handler
  output$downloadData <- downloadHandler(
    filename = function() {
      paste("run_data_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(filtered_data(), file, row.names = FALSE)
    }
  )
}

# Run the application
shinyApp(ui = ui, server = server)