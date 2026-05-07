# 🏃 Run Tracker Dashboard

An interactive GPS running analytics dashboard built with R Shiny. Load your own GPS run data to visualise routes, analyse performance, and track progress over time.

![R](https://img.shields.io/badge/R-%3E%3D4.1-276DC3?logo=r&logoColor=white)
![Shiny](https://img.shields.io/badge/Shiny-1.x-blue)
![License](https://img.shields.io/badge/license-MIT-green)

---

## Table of Contents

- [Overview](#overview)
- [Features](#features)
- [Requirements](#requirements)
- [Installation](#installation)
- [Running the App](#running-the-app)
- [Using the App](#using-the-app)
  - [Sidebar Controls](#sidebar-controls)
  - [Single Run Analysis](#single-run-analysis)
  - [Multi-Run Comparison](#multi-run-comparison)
  - [Overall Statistics](#overall-statistics)
- [Data Format](#data-format)
- [Adding Your Own Data](#adding-your-own-data)
- [Project Structure](#project-structure)

---

## Overview

The Run Tracker Dashboard reads GPS tracking data from CSV files and provides a comprehensive suite of analytics across four tabs. It was designed for recreational runners who want to go beyond the summary numbers offered by fitness apps and explore the raw shape of their runs — route maps, km splits, elevation profiles, speed zone breakdowns, and multi-run trends.

The sample data included in `data/` covers 30 runs recorded in the Beaufort West area of South Africa (Feb–Mar 2019).

---

## Features

| Feature | Detail |
|---|---|
| **Interactive route map** | Leaflet map with terrain tiles, run polyline, and local landmarks |
| **Speed profile** | Line chart of speed (km/h or mph) over time |
| **Elevation profile** | Area chart with colour-coded ascent / descent |
| **Km splits** | Bar chart of time spent per kilometre |
| **Speed zones** | Time distribution across Slow / Moderate / Fast zones |
| **Multi-run trends** | Line and bar charts for distance, speed, duration, and elevation gain |
| **Career statistics** | Aggregate totals and averages across all runs |
| **Distribution plots** | Histograms of distance, speed, pace, and duration |
| **Metric / Imperial toggle** | Switch all units at any time |
| **CSV export** | Download the processed data for any selected run |

---

## Requirements

- **R** ≥ 4.1  
- **RStudio** (recommended) or any R environment

### R Packages

| Package | Purpose |
|---|---|
| `shiny` | Web application framework |
| `shinydashboard` | Dashboard layout |
| `dplyr` | Data manipulation |
| `ggplot2` | Plots |
| `leaflet` | Interactive maps |
| `lubridate` | Date/time handling |
| `data.table` | Fast CSV reading (`fread`) |
| `geosphere` | Haversine distance calculation |
| `purrr` | Functional helpers (`map_df`) |

---

## Installation

### Option A — Using renv (recommended)

The project includes an `renv.lock` file that pins all package versions. To restore the exact environment:

```r
# Install renv if you don't have it
install.packages("renv")

# Restore the locked package versions
renv::restore()
```

### Option B — Install packages manually

```r
install.packages(c(
  "shiny",
  "shinydashboard",
  "dplyr",
  "ggplot2",
  "leaflet",
  "lubridate",
  "data.table",
  "geosphere",
  "purrr"
))
```

---

## Running the App

### From RStudio

1. Open `runners_app_new.Rproj` in RStudio
2. Open `app.R`
3. Click **Run App** in the top-right corner of the editor, or run:

```r
shiny::runApp()
```

### From the R console

```r
setwd("path/to/runners_app_new")
shiny::runApp()
```

### From the terminal

```bash
Rscript -e "shiny::runApp('path/to/runners_app_new')"
```

The app will open in your default browser (or the RStudio Viewer pane). The data loading step runs on startup and typically completes in under a second for 30 runs.

---

## Using the App

### Sidebar Controls

The sidebar is always visible and controls behaviour across all tabs.

| Control | Description |
|---|---|
| **Select Run** | Choose which individual run to analyse in the Single Run tab (Run 1–30) |
| **Units** | Toggle between Metric (km, m) and Imperial (miles, ft) — updates all tabs instantly |
| **Show last N runs** | Slider controlling how many recent runs appear in the Multi-Run Comparison tab |
| **Download Data** | Exports the currently selected run's processed data (with calculated speed, pace, and cumulative distance) as a `.csv` file |
| **Update View** | Manually triggers a refresh if outputs have not automatically updated |

---

### Single Run Analysis

Provides a deep dive into one run at a time. Select a run from the **Select Run** dropdown in the sidebar.

#### Run Map
An interactive Leaflet map rendered on a terrain tile layer. The blue polyline traces the exact GPS route. Labelled markers show local landmarks. You can:
- Zoom and pan freely
- Click any landmark marker to open a popup with its name, description, and photo

#### Summary Statistics
A formatted table showing eight key metrics for the selected run:

| Metric | Description |
|---|---|
| Total Distance | Sum of all GPS segment distances (Haversine formula) |
| Average Speed | Mean speed across all data points |
| Max Speed | Peak speed recorded during the run |
| Total Time | Elapsed time from first to last GPS point |
| Elevation Gain | Cumulative positive elevation change |
| Elevation Loss | Cumulative negative elevation change |
| Max Elevation | Highest point reached |
| Min Elevation | Lowest point reached |

#### Key Metrics
A quick-read panel showing total distance, average pace (min/km or min/mi), and total duration in both minutes and hours.

#### Speed Profile
A line chart plotting speed against time. Useful for identifying walk breaks, fatigue, and sprint finishes.

#### Elevation Profile
An area chart overlaying the run's elevation against time. Ascending segments are filled in blue; descending segments in red, making climbs and descents immediately visible.

#### Time per Kilometre
A bar chart showing how long each kilometre took. Longer bars = slower kilometres. Useful for pacing analysis.

#### Speed Zones
A bar chart showing the percentage of the run spent in each speed zone:

| Zone | Speed (metric) |
|---|---|
| 🟡 Slow | < 5 km/h |
| 🔵 Moderate | 5–10 km/h |
| 🔴 Fast | > 10 km/h |

---

### Multi-Run Comparison

Tracks trends across your most recent runs. The number of runs shown is controlled by the **Show last N runs** slider.

| Chart | What it shows |
|---|---|
| **Recent Runs Overview** | A summary table (run number, date, distance, duration, avg speed, elevation gain) |
| **Distance Trend** | How far you ran across recent runs |
| **Average Speed Trend** | Whether your average pace is improving over time |
| **Duration Trend** | How long each run took |
| **Elevation Gain Trend** | Vertical metres (or feet) climbed per run |

All charts use the same run number on the x-axis, making it easy to cross-reference between them.

---

### Overall Statistics

A summary across **all** runs in the dataset, regardless of the sidebar slider.

#### Career Statistics Table

| Metric | Description |
|---|---|
| Total Runs | Count of all loaded run files |
| Total Distance | Sum across all runs |
| Total Time | Cumulative time in hours |
| Average Distance per Run | Mean distance |
| Average Speed | Mean speed across all runs |
| Fastest Run | Highest average speed recorded |
| Longest Run | Greatest distance in a single run |
| Total Elevation Gain | Cumulative vertical metres climbed |
| Average Elevation Gain | Mean elevation gain per run |

#### Distribution Plots

Four histograms showing the spread of your running data:

- **Distance Distribution** — how consistently long your runs are
- **Speed Distribution** — your typical speed range
- **Pace Distribution** — time per km (or mile) distribution
- **Duration Distribution** — how long your runs typically last

---

## Data Format

Each CSV file in the `data/` folder represents one run. Files must contain exactly these five columns:

| Column | Type | Description | Example |
|---|---|---|---|
| `lng` | numeric | Longitude (decimal degrees) | `22.583218` |
| `lat` | numeric | Latitude (decimal degrees) | `-32.350401` |
| `elevation` | numeric | Elevation above sea level (metres) | `887.4` |
| `date` | date | Recording date (`YYYY-MM-DD`) | `2019-02-14` |
| `time` | time | Recording time (`HH:MM:SS`) | `06:32:11` |

> **Note:** GPS data is typically recorded at 1-second intervals, though the app handles irregular intervals correctly via time-differencing.

---

## Adding Your Own Data

1. Export your GPS data from your running app or device as CSV
2. Rename or reformat columns to match the schema above
3. Save each run as a separate `.csv` file (e.g. `001.csv`, `031.csv`)
4. Place the files in the `data/` folder
5. Restart the app — it will automatically detect and load all CSV files

**Tips:**
- Most GPS apps (Garmin Connect, Strava, Wahoo) can export in `.gpx` or `.fit` format. Use a converter such as [GPSBabel](https://www.gpsbabel.org/) or the R package `trackeR` to convert to CSV
- The map landmarks in `app.R` are hardcoded to the Beaufort West area — update the `landmarks` data frame in the `output$map` render block to add your own points of interest
- The app handles any number of runs; the slider maximum is set dynamically from the number of files loaded

---

## Project Structure

```
runners_app_new/
├── app.R                   # Main application (UI + server)
├── USER_GUIDE.Rmd          # Extended user documentation (Rmd format)
├── runners_app_new.Rproj   # RStudio project file
├── renv.lock               # Package version lockfile
├── renv/                   # renv environment
├── data/
│   ├── 002.csv             # Individual run GPS files
│   ├── 003.csv
│   └── ...                 # (30 runs total in sample data)
└── www/
    └── custom.css          # Appsilon-inspired custom styling
```

---

*Built with R Shiny · Styled with the [Appsilon](https://www.appsilon.com) design system*
