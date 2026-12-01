
# DSM Selection App

## Overview

A Shiny dashboard for exploring smart heat meter (SHM) data across district
heating zones. You pick zones on a map, choose a time window, inspect the
buildings and their usage metrics, and drill into the time series of a single
building group.

This app accompanies the scientific paper *Data-Driven Building Selection for
Demand-Side Management in District Heating Networks: A Case Study from Denmark*
by Lasse Bækdal Ahrendsen, Markus Schaffer and Michal Zbigniew Pomianowski
(currently in press). See [Citation](#citation).

The app requires a PostgreSQL database. If you connect to a blank database, the
**Create Demo Database** button on the **Start** tab creates the required
`public`-schema tables and populates them with synthetic 2025 demo data, so you
can try the app without real data.

## Quick Start

1. Install the R packages (the project uses `renv`: run `renv::restore()`).
2. Run `shiny::runApp()` from the project folder.
3. On the **Start** tab, enter host, port, database name, username and password, then connect.
4. On a blank database, click **Create Demo Database** and wait for setup to finish.
5. Follow the workflow below.

## Using the App

The sidebar has four tabs, intended to be used in this order.

| Tab | What you do |
|-----|-------------|
| **Start** | Connect to PostgreSQL; optionally create the demo database. |
| **Map View** | Set the date range and hour-of-day window, then click zone polygons to select or deselect them. Multiple zones are allowed; the selection and time range are shown in the controls box. Use the clear button to reset the selection. |
| **Data Selection** | Review buildings in the selected zones. A parallel coordinates plot and a hierarchical records table show building attributes together with **Average Daily Usage** and **Peak Contribution** for the chosen window. Select a row (building group) to carry it to the next tab. Download the table as CSV. |
| **Time Series Analysis** | View the raw time series for the selected building group, choose which meters/series to show, see the 24-hour profile, and browse the underlying tables. Download the plot as PNG. |

If **Data Selection** shows "Select one or more Zones on the Map tab", go back to
**Map View** and select at least one zone. With demo data, choose dates within 2025.

## Database Setup Details

### Prerequisites

- R packages: `RPostgres`, `DBI`, `shiny`, `shinydashboard`, `leaflet`, `sf`, `data.table`, and others (see `global.R`)
- PostgreSQL database with the required `public` tables described below
- Valid database credentials

### Starting the Application

1. Launch the app with `shiny::runApp()`
2. Open the **Start** tab
3. Connect to the database
4. If needed, click **Create Demo Database**

## Database Schema

All application tables live in the `public` schema.

### public.distribution_zone

Spatial zone information:

- `sub_zone` (text): Zone identifier
- `geometry` (text): Spatial geometry in WKT format

### public.bldgs_bbr_shm_epc

Building master data. 80% of rows have EPC data; the remaining 20% contain only
BBR-derived attributes.

- `sub_zone` (text): Zone identifier
- `shm_id` (bigint): Smart heat meter identifier
- `bldg_group` (text): Building group identifier (for example `ZONE_A_GRP1`)
- `building_id_hash` (text): Building identifier
- `epc_label_id` (bigint): EPC label identifier, nullable
- `epc_bldg_id` (bigint): EPC building identifier, nullable
- `bldg_type` (text): Building type
- `bldg_representative_period` (integer): Construction/renovation period proxy, 1 (oldest) to 10 (newest)
- `bldg_is_renovated` (boolean): Renovation flag
- `bldg_sup_heating_code` (text): Supplementary heating type (`DH`, `HP`, `GAS`)
- `energy_label_classification` (text): EPC energy label, nullable
- `total_heat_loss_coefficient` (numeric): Heat loss coefficient, nullable
- `infiltration` (numeric): Infiltration rate, nullable
- `window_to_wall_share` (numeric): Window-to-wall share, nullable
- `win_conductance_share` (numeric): Window conductance share, nullable
- `time_constant` (numeric): Thermal time constant, nullable
- `volume_to_envelope_area_ratio` (numeric): Volume-to-envelope ratio, nullable
- `epc_has_secondary_heating` (boolean): Secondary heating flag, nullable

### public.cust_bbr

Building-group-to-meter mapping:

- `bldg_group` (text): Building group identifier
- `shm_id` (bigint): Smart heat meter identifier

### public.processed_shm

Raw cumulative SHM readings for all meters:

- `shm_id` (bigint): Smart heat meter identifier
- `time_rounded` (timestamptz): Measurement timestamp
- `heat_energy_kwh` (numeric): Cumulative heat energy reading
- `shm_is_hourly` (boolean): `TRUE` for hourly-resolution meters, `FALSE` for daily-only meters

Demo data covers full-year 2025. 80% of SHMs have hourly resolution and 20% have daily resolution.

### public.processed_shm_daily

Precomputed daily energy deltas for all meters:

- `shm_id` (bigint): Smart heat meter identifier
- `day` (date): Calendar day in Europe/Copenhagen
- `daily_kwh` (numeric): Energy used that day, already differenced

For hourly meters, this table stores daily totals aggregated from hourly deltas.
For daily-only meters, it stores the directly available daily deltas.

## Removed Legacy Structures

The app no longer uses the former research-schema building/aggregate tables or
any separate space-heating-only cumulative table. The demo setup now creates
only the `public` tables documented above.

## Application Data Flow

### Map/Data Selection Flow

1. User selects zones and a date/hour window on the **Map View** tab
2. App loads building metadata from `public.bldgs_bbr_shm_epc`
3. App computes **Average Daily Usage** on the fly from `public.processed_shm_daily`
4. App computes **Peak Contribution** on the fly from hourly deltas derived from `public.processed_shm`
5. App merges the per-`shm_id` metrics onto building records for the parallel coordinates plot and hierarchical table

### Time Series Flow

1. User selects a `bldg_group`
2. App looks up its `shm_id` values in `public.cust_bbr`
3. App queries `public.processed_shm`
4. App converts cumulative readings to deltas client-side for plotting and tables

## Naming Convention

The app uses snake_case column names that can be displayed through the shared
`prettify_names()` helper in `R/utils.R`. Known acronyms such as `SHM`, `EPC`,
`BBR`, `ID`, `KWH`, `DHW`, and `SH` are upper-cased automatically in UI labels.

## Troubleshooting

### Missing Tables

If the app reports missing tables or columns:

- Verify that all required tables exist in `public`
- Re-run **Create Demo Database** against a fresh/empty database if needed
- Ensure the database user has `SELECT`, `CREATE`, `DROP`, and `INSERT` permissions

### No Data Returned

If queries return empty results:

- Verify the selected `sub_zone` values exist in `public.distribution_zone`
- Check that the selected date range overlaps the 2025 demo data
- Confirm `public.processed_shm` and `public.processed_shm_daily` were populated

### Performance Notes

The app keeps query-time work intentionally small by:

- Using parameterized SQL queries
- Precomputing daily deltas in `public.processed_shm_daily`
- Computing peak contribution only for hourly SHMs using `shm_is_hourly`
- Indexing `sub_zone`, `shm_id`, and time/day lookup columns

## Citation

If you use this app, please cite the accompanying paper (in press; venue, pages and DOI to be added on publication):

```bibtex
@article{ahrendsen_data_driven_building_selection,
  title  = {Data-Driven Building Selection for Demand-Side Management in District Heating Networks: A Case Study from {Denmark}},
  author = {Ahrendsen, Lasse B{\ae}kdal and Schaffer, Markus and Pomianowski, Michal Zbigniew},
  note   = {In press},
  year   = {2026}
}
```
