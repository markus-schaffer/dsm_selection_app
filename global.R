# global.R
# Global configurations, library loading, and data generation for the Shiny app

# ============================================================================
# LOAD REQUIRED LIBRARIES
# ============================================================================

library(shiny)
library(shinydashboard)
library(leaflet)
library(sf)
library(data.table)
library(lubridate)
library(plotly)
library(DT)
library(stringr)
library(shinyWidgets)
library(shinyjs)
library(htmltools)
library(RPostgres)
library(DBI)

# ============================================================================
# SET SEED FOR REPRODUCIBILITY
# ============================================================================

set.seed(2025)

# ============================================================================
# DEFINE CONSTANTS
# ============================================================================

# Timezone for temporal analysis
APP_TIMEZONE <- "Europe/Copenhagen"

# Valid temporal range for analysis
TEMPORAL_RANGE_MIN <- as.POSIXct("2020-01-01 00:00:00", tz = APP_TIMEZONE)
TEMPORAL_RANGE_MAX <- as.POSIXct("2026-06-01 00:00:00", tz = APP_TIMEZONE)

# ============================================================================
# SOURCE UTILITY FUNCTIONS AND MODULES
# ============================================================================

source("R/utils.R")
source("R/db_queries.R")
source("R/modules/db_module.R")
source("R/modules/map_module.R")
source("R/modules/data_module.R")
source("R/modules/timeseries_module.R")
source("R/demo_setup.R")

# ============================================================================
# DEFINE CONSTANTS
# ============================================================================

# Column names for parallel coordinates plot
# These columns must exist in merged_data()$group_data after the on-the-fly
# SHM metrics have been merged onto the building records.
parcols <- c("avg_daily_kwh",
             "peak_contribution",
             "bldg_type",
             "bldg_representative_period",
             "bldg_is_renovated",
             "bldg_sup_heating_code",
             "energy_label_classification",
             "total_heat_loss_coefficient",
             "infiltration",
             "window_to_wall_share",
             "win_conductance_share",
             "time_constant",
             "volume_to_envelope_area_ratio",
             "epc_has_secondary_heating")
