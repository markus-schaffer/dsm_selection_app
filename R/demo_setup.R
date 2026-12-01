#' Set up a local demo database
#'
#' Creates the required schemas and tables, then populates them with
#' deterministic synthetic data that matches the app's query expectations.
#'
#' Data covers full-year 2025 (Europe/Copenhagen timezone) for 400 buildings
#' across 5 distribution zones.
#'
#' Group composition (80 % of groups are single-building STANDARD groups):
#' \itemize{
#'   \item STANDARD (1:1) – 80 \% of groups, each with exactly 1 building and
#'         1 SHM.  This gives 80 STANDARD buildings across 100 groups.
#'   \item BFE            – 10 \% of groups, one shared SHM per group with
#'         \code{n_nonstd_bldgs} buildings each (16 buildings / group).
#'   \item MIXED          –  5 \% of groups, first 8 buildings individually
#'         metered, remaining 8 share one SHM.
#'   \item INCOMPLETE     –  5 \% of groups, two shared SHMs per group
#'         (buildings 1-8 share meter A, buildings 9-16 share meter B).
#' }
#'
#' \strong{Group count math} (targeting 400 total buildings):
#' \itemize{
#'   \item 5 zones × 20 groups/zone = 100 groups total
#'   \item 80 STANDARD groups × 1 building = 80 buildings
#'   \item 10 BFE groups × 16 buildings    = 160 buildings
#'   \item  5 MIXED groups × 16 buildings  =  80 buildings
#'   \item  5 INCOMPLETE groups × 16 bldgs =  80 buildings
#'   \item Total = 80 + 160 + 80 + 80      = 400 buildings  ✓
#' }
#'
#' \strong{Meter-level 80/20 hourly/daily split}:
#' \itemize{
#'   \item 80 STANDARD meters + 10 BFE meters + 45 MIXED meters
#'         + 10 INCOMPLETE meters = 145 distinct \code{shm_id}s
#'   \item 80 \% of 145 = 116 hourly meters; 29 daily-only meters
#'   \item The split is applied via a seeded shuffle of all shm_ids.
#' }
#'
#' Combined SHM data is stored in \code{public.processed_shm}; precomputed
#' daily deltas for all meters are stored in \code{public.processed_shm_daily}.
#'
#' @param conn Active DBI connection
#' @return Named list with \code{success} flag and status \code{message}
setup_demo_db <- function(conn) {
  tryCatch({
    if (is.null(conn) || !DBI::dbIsValid(conn)) {
      stop("No active database connection is available.")
    }

    # Reproducibility: matches the seed used in global.R
    set.seed(2025)

    tz_name <- "Europe/Copenhagen"

    # ================================================================
    # 1. Distribution zones (5 zones with synthetic WKT geometry)
    # ================================================================
    zone_names     <- paste0("ZONE_", LETTERS[1:5])
    zone_positions <- data.frame(
      sub_zone = zone_names,
      x_idx    = c(0, 1, 2, 0, 1),
      y_idx    = c(0, 0, 0, 1, 1),
      stringsAsFactors = FALSE
    )
    distribution_zone <- transform(
      zone_positions["sub_zone"],
      geometry = vapply(seq_len(nrow(zone_positions)), function(i) {
        x_min <- 720000 + zone_positions$x_idx[i] * 1000
        y_min <- 6170000 + zone_positions$y_idx[i] * 1000
        x_max <- x_min + 1000
        y_max <- y_min + 1000
        sprintf(
          "POLYGON((%d %d, %d %d, %d %d, %d %d, %d %d))",
          x_min, y_min, x_max, y_min, x_max, y_max, x_min, y_max, x_min, y_min
        )
      }, character(1))
    )

    # ================================================================
    # 2. Group structure constants
    #
    # Target: ~400 buildings total with 80 % of GROUPS being
    #   single-building STANDARD (1:1) groups.
    #
    # Layout per zone (20 groups/zone, 5 zones = 100 groups total):
    #   groups  1–16 : STANDARD  (1 building each) → 16 bldgs/zone
    #   groups 17–18 : BFE       (16 bldgs each)   → 32 bldgs/zone
    #   group  19    : MIXED     (16 bldgs)         → 16 bldgs/zone
    #   group  20    : INCOMPLETE(16 bldgs)         → 16 bldgs/zone
    #                                       Total  : 80 bldgs/zone × 5 = 400 ✓
    #
    # Proportions across 100 groups:
    #   STANDARD:   80 groups = 80 %
    #   BFE:        10 groups = 10 %
    #   MIXED:       5 groups =  5 %
    #   INCOMPLETE:  5 groups =  5 %
    # ================================================================
    n_zones              <- 5L
    n_std_grps_per_zone  <- 16L   # STANDARD groups per zone (1 building each)
    n_bfe_grps_per_zone  <- 2L    # BFE groups per zone
    n_mixed_grps_per_zone <- 1L   # MIXED groups per zone
    n_inc_grps_per_zone  <- 1L    # INCOMPLETE groups per zone
    n_nonstd_grps_per_zone <- n_bfe_grps_per_zone +
                              n_mixed_grps_per_zone +
                              n_inc_grps_per_zone    # = 4 non-standard/zone
    n_grps_per_zone      <- n_std_grps_per_zone + n_nonstd_grps_per_zone  # = 20
    n_nonstd_bldgs       <- 16L   # buildings per non-standard group

    # Verify totals
    n_std_bldgs   <- n_zones * n_std_grps_per_zone * 1L        # 80
    n_bfe_bldgs   <- n_zones * n_bfe_grps_per_zone * n_nonstd_bldgs  # 160
    n_mixed_bldgs <- n_zones * n_mixed_grps_per_zone * n_nonstd_bldgs # 80
    n_inc_bldgs   <- n_zones * n_inc_grps_per_zone * n_nonstd_bldgs  # 80
    n_buildings   <- n_std_bldgs + n_bfe_bldgs + n_mixed_bldgs + n_inc_bldgs  # 400

    # ================================================================
    # 3. Building skeleton
    #    STANDARD groups: group_idx 1..n_std_grps_per_zone, bldg_idx = 1
    #    Non-standard  : group_idx (n_std+1)..(n_std+n_nonstd), bldg_idx 1..n_nonstd_bldgs
    # ================================================================

    # Standard part: one row per (zone, group) since bldg_idx is always 1
    std_df <- data.frame(
      zone_idx  = rep(seq_len(n_zones), each = n_std_grps_per_zone),
      group_idx = rep(seq_len(n_std_grps_per_zone), times = n_zones),
      bldg_idx  = 1L,
      stringsAsFactors = FALSE
    )

    # Non-standard part: n_nonstd_bldgs rows per (zone, group)
    nonstd_groups_per_zone <- seq(n_std_grps_per_zone + 1L,
                                  n_grps_per_zone)  # 17:20
    nonstd_df <- data.frame(
      zone_idx  = rep(seq_len(n_zones), each = n_nonstd_grps_per_zone * n_nonstd_bldgs),
      group_idx = rep(rep(nonstd_groups_per_zone, each = n_nonstd_bldgs), times = n_zones),
      bldg_idx  = rep(seq_len(n_nonstd_bldgs), times = n_zones * n_nonstd_grps_per_zone),
      stringsAsFactors = FALSE
    )

    bldg_seed <- rbind(std_df, nonstd_df)
    bldg_seed <- bldg_seed[
      order(bldg_seed$zone_idx, bldg_seed$group_idx, bldg_seed$bldg_idx), ]
    row.names(bldg_seed) <- NULL
    bldg_seed$bldg_global <- seq_len(n_buildings)
    bldg_seed$sub_zone    <- zone_names[bldg_seed$zone_idx]
    bldg_seed$bldg_group  <- paste0(
      bldg_seed$sub_zone, "_GRP", bldg_seed$group_idx
    )

    # ================================================================
    # 4. Linkage scenario assignment (deterministic from group_idx)
    #
    #   group_idx  1–16 → STANDARD   (80 % of groups)
    #   group_idx 17–18 → BFE        (10 %)
    #   group_idx    19 → MIXED       (5 %)
    #   group_idx    20 → INCOMPLETE  (5 %)
    # ================================================================
    bldg_seed$linkage_scenario <- with(bldg_seed, {
      g_std_end  <- n_std_grps_per_zone                              # 16
      g_bfe_end  <- n_std_grps_per_zone + n_bfe_grps_per_zone        # 18
      g_mix_end  <- g_bfe_end  + n_mixed_grps_per_zone               # 19
      ifelse(group_idx <= g_std_end, "STANDARD",
        ifelse(group_idx <= g_bfe_end, "BFE",
          ifelse(group_idx <= g_mix_end, "MIXED", "INCOMPLETE")
        )
      )
    })

    # ================================================================
    # 5. Composite ID assignment
    #
    #   base = zone_idx * 10000 + group_idx * 100
    #
    #   STANDARD:    base + 1           (only 1 building; bldg_idx always = 1)
    #   BFE:         base + 99          (one shared ID for all buildings)
    #   MIXED:       base + bldg_idx    if bldg_idx ≤ 8  (individual meters)
    #                base + 98          if bldg_idx > 8  (shared meter)
    #   INCOMPLETE:  base + 97          if bldg_idx ≤ 8  (shared meter A)
    #                base + 96          if bldg_idx > 8  (shared meter B)
    # ================================================================
    base_id <- bldg_seed$zone_idx * 10000L + bldg_seed$group_idx * 100L

    bldg_seed$shm_id <- with(bldg_seed, {
      ifelse(linkage_scenario == "STANDARD",
        base_id + 1L,
      ifelse(linkage_scenario == "BFE",
        base_id + 99L,
      ifelse(linkage_scenario == "MIXED",
        ifelse(bldg_idx <= 8L, base_id + bldg_idx, base_id + 98L),
      # INCOMPLETE: two shared meters per group
        ifelse(bldg_idx <= 8L, base_id + 97L, base_id + 96L)
      )))
    })

    # ================================================================
    # 6. Hourly/daily SHM split – applied at shm_id (meter) level
    #
    # Distinct shm_id counts by scenario:
    #   STANDARD:    80 groups × 1 meter/group             =  80 CIDs
    #   BFE:         10 groups × 1 meter/group             =  10 CIDs
    #   MIXED:        5 groups × (8 individual + 1 shared) =  45 CIDs
    #   INCOMPLETE:   5 groups × 2 meters/group            =  10 CIDs
    #                                              Total   = 145 CIDs
    #
    # 80/20 split:
    #   round(0.80 × 145) = 116 hourly meters
    #   145 − 116         =  29 daily-only meters
    # ================================================================
    all_cids <- sort(unique(bldg_seed$shm_id))
    n_cids   <- length(all_cids)   # = 145

    # Validation (comment for code-review convenience):
    # n_std_cids = 80, n_bfe_cids = 10, n_mixed_cids = 45, n_inc_cids = 10
    # Total = 145;  80% hourly = 116 CIDs;  20% daily = 29 CIDs

    n_hourly_cids <- round(0.8 * n_cids)    # 116
    n_daily_cids  <- n_cids - n_hourly_cids  # 29

    cid_shuf      <- sample(n_cids)          # seeded shuffle
    hourly_cids   <- sort(all_cids[cid_shuf[seq_len(n_hourly_cids)]])
    daily_cids    <- sort(all_cids[cid_shuf[seq(n_hourly_cids + 1L, n_cids)]])

    bldg_seed$shm_resolution <- ifelse(
      bldg_seed$shm_id %in% hourly_cids, "HOURLY", "DAILY"
    )

    # ================================================================
    # 7. EPC availability (80 % of buildings have EPC, 20 % BBR-only)
    #    Assignment is independent of the SHM resolution split.
    # ================================================================
    epc_shuf   <- sample(n_buildings)
    n_with_epc <- as.integer(n_buildings * 0.8)   # = 320
    epc_avail  <- logical(n_buildings)
    epc_avail[epc_shuf[seq_len(n_with_epc)]] <- TRUE
    bldg_seed$epc_available <- epc_avail

    # ================================================================
    # 8. Building KPI attributes
    # ================================================================

    # --- BBR-derived attributes (always populated) ---
    btype_choices <- c(
      "Detached house", "Apartment block", "Terraced house", "Office", "School"
    )
    bldg_seed$bldg_type <- btype_choices[
      (bldg_seed$bldg_global - 1L) %% length(btype_choices) + 1L
    ]

    # Construction/renovation period: integer 1 (oldest) to 10 (newest)
    bldg_seed$bldg_representative_period <- as.integer(
      1L + ((bldg_seed$zone_idx + bldg_seed$group_idx + bldg_seed$bldg_idx - 3L) %% 10L)
    )

    bldg_seed$bldg_is_renovated <- (
      (bldg_seed$bldg_idx + bldg_seed$group_idx) %% 2L == 0L
    )

    heating_codes <- c("DH", "HP", "GAS")
    bldg_seed$bldg_sup_heating_code <- heating_codes[
      (bldg_seed$group_idx - 1L) %% 3L + 1L
    ]

    bldg_seed$building_id_hash <- paste0(
      "BLDG_", formatC(bldg_seed$bldg_global, width = 4L, flag = "0")
    )

    # --- EPC-derived attributes ---
    # Energy labels: A2020 > A > B > C > D > E > F > G
    label_choices <- c("A2020", "A", "B", "C", "D", "E", "F", "G")
    bldg_seed$energy_label_classification <- label_choices[
      ((bldg_seed$zone_idx + bldg_seed$group_idx + bldg_seed$bldg_idx - 3L) %% 8L) + 1L
    ]

    bldg_seed$epc_label_id <- bldg_seed$shm_id * 10L + 1L
    bldg_seed$epc_bldg_id <- bldg_seed$shm_id * 10L + 2L

    # Smooth per-building variation components in [0, 1]
    # Use bldg_global for the building-level gradient (works for groups of any size)
    v     <- (bldg_seed$zone_idx  - 1L) / (n_zones - 1L)             # zone gradient
    g     <- (bldg_seed$group_idx - 1L) / (n_grps_per_zone - 1L)     # group gradient within zone
    b     <- (bldg_seed$bldg_global - 1L) / (n_buildings - 1L)       # global building gradient
    noise <- runif(n_buildings, -0.03, 0.03)                           # seeded small noise

    # total_heat_loss_coefficient: 0.5 – 3.5 W/K/m²
    bldg_seed$total_heat_loss_coefficient <- round(
      pmax(0.5, pmin(3.5,
        0.5 + 3.0 * (v * 0.4 + g * 0.35 + b * 0.25 + noise * 0.5)
      )), 2
    )

    # infiltration: 0.05 – 1.0 L/s/m²
    bldg_seed$infiltration <- round(
      pmax(0.05, pmin(1.0,
        0.05 + 0.95 * (v * 0.3 + g * 0.4 + b * 0.3 + noise)
      )), 3
    )

    # window_to_wall_share: 5 – 40 % (percentage scale)
    bldg_seed$window_to_wall_share <- round(
      pmax(5, pmin(40,
        5 + 35 * (g * 0.5 + b * 0.4 + v * 0.1 + noise * 2)
      )), 1
    )

    # win_conductance_share: 10 – 60 %
    bldg_seed$win_conductance_share <- round(
      pmax(10, pmin(60,
        10 + 50 * (v * 0.3 + g * 0.4 + b * 0.3 + noise * 2)
      )), 1
    )

    # time_constant: 20 – 300 hours
    bldg_seed$time_constant <- round(
      pmax(20, pmin(300,
        20 + 280 * (v * 0.3 + b * 0.4 + g * 0.3 + noise * 0.5)
      )), 1
    )

    # volume_to_envelope_area_ratio: 0.8 – 3.5 m
    bldg_seed$volume_to_envelope_area_ratio <- round(
      pmax(0.8, pmin(3.5,
        0.8 + 2.7 * (g * 0.4 + b * 0.35 + v * 0.25 + noise * 0.3)
      )), 3
    )

    bldg_seed$epc_has_secondary_heating <- (
      (bldg_seed$zone_idx + bldg_seed$bldg_idx) %% 3L == 0L
    )

    # Set EPC columns to NA for buildings without EPC data (→ SQL NULL)
    epc_cols <- c(
      "energy_label_classification", "total_heat_loss_coefficient",
      "infiltration", "window_to_wall_share",
      "win_conductance_share", "time_constant",
      "volume_to_envelope_area_ratio", "epc_has_secondary_heating",
      "epc_label_id", "epc_bldg_id"
    )
    for (col in epc_cols) {
      bldg_seed[[col]][!bldg_seed$epc_available] <- NA
    }

    # Assemble the final bldgs_bbr_shm_epc data frame (column order matches DB)
    bldgs_bbr_shm_epc <- data.frame(
      sub_zone                                    = bldg_seed$sub_zone,
      shm_id                                = bldg_seed$shm_id,
      bldg_group                                  = bldg_seed$bldg_group,
      building_id_hash                            = bldg_seed$building_id_hash,
      epc_label_id                             = bldg_seed$epc_label_id,
      epc_bldg_id                             = bldg_seed$epc_bldg_id,
      bldg_type                     = bldg_seed$bldg_type,
      bldg_representative_period                  = bldg_seed$bldg_representative_period,
      bldg_is_renovated                           = bldg_seed$bldg_is_renovated,
      bldg_sup_heating_code                       = bldg_seed$bldg_sup_heating_code,
      energy_label_classification                 = bldg_seed$energy_label_classification,
      total_heat_loss_coefficient                 = bldg_seed$total_heat_loss_coefficient,
      infiltration                                = bldg_seed$infiltration,
      window_to_wall_share                        = bldg_seed$window_to_wall_share,
      win_conductance_share = bldg_seed$win_conductance_share,
      time_constant                               = bldg_seed$time_constant,
      volume_to_envelope_area_ratio               = bldg_seed$volume_to_envelope_area_ratio,
      epc_has_secondary_heating                   = bldg_seed$epc_has_secondary_heating,
      stringsAsFactors = FALSE
    )

    # ================================================================
    # 9. Time sequences for full year 2025 (Europe/Copenhagen)
    # ================================================================
    day_seq  <- seq(
      as.POSIXct("2025-01-01 00:00:00", tz = tz_name),
      as.POSIXct("2025-12-31 00:00:00", tz = tz_name),
      by = "day"
    )
    hour_seq <- seq(
      as.POSIXct("2025-01-01 00:00:00", tz = tz_name),
      as.POSIXct("2025-12-31 23:00:00", tz = tz_name),
      by = "hour"
    )
    n_days  <- length(day_seq)    # = 365
    n_hours <- length(hour_seq)   # = 8760

    # ================================================================
    # 10. cust_bbr: unique (bldg_group, shm_id) pairs
    # ================================================================
    cust_bbr <- unique(bldgs_bbr_shm_epc[c("bldg_group", "shm_id")])

    # ================================================================
    # 12. Realistic Danish heat-energy time series
    #
    #     Each shm_id gets a cumulative SHM meter reading
    #     (kWh, non-decreasing) reflecting:
    #       - Seasonal pattern: high winter demand, near-zero summer (SH)
    #       - Diurnal profile: morning (~07:00) and evening (~19:00) peaks
    #       - Flat/low year-round DHW base load
    #       - Per-composite-id scale factor for realistic spread
    #
    #     processed_shm       = cumulative (SH + DHW) — all meters
    #     processed_shm_daily = daily deltas              — all meters
    # ================================================================

    # --- Seasonal shape (peak mid-Jan, trough mid-Jul) ---
    doy_h    <- as.integer(format(hour_seq, "%j"))
    hod_h    <- as.integer(format(hour_seq, "%H"))

    # sh_seas_h ∈ [0, 1]: 1 = peak winter, 0 = peak summer
    sh_seas_h <- pmax(0, (1 + cos((doy_h - 15L) * 2 * pi / 365)) / 2)

    # Daily seasonal for daily-only meters
    doy_d2    <- as.integer(format(day_seq, "%j"))
    sh_seas_d <- pmax(0, (1 + cos((doy_d2 - 15L) * 2 * pi / 365)) / 2)

    # --- Diurnal profile (normalized so mean = 1 over 24 h) ---
    diurnal_raw <- c(
      0.40, 0.30, 0.28, 0.27, 0.30, 0.60,  # 00–05  low overnight
      1.20, 1.50, 1.45, 1.20, 0.95, 0.85,  # 06–11  morning peak
      0.80, 0.80, 0.88, 0.95, 1.10, 1.30,  # 12–17  midday low + rise
      1.50, 1.55, 1.40, 1.20, 1.00, 0.75   # 18–23  evening peak + taper
    )
    diurnal_norm <- diurnal_raw / sum(diurnal_raw) * 24  # mean = 1
    diurnal_h    <- diurnal_norm[hod_h + 1L]             # 8760 values

    # --- DHW shape: modest seasonal uplift in winter ---
    dhw_seas_h <- 1.0 + 0.15 * sh_seas_h   # ∈ [1.0, 1.15]
    dhw_seas_d <- 1.0 + 0.15 * sh_seas_d

    # --- Combined rate shapes (relative, not yet scaled to kWh) ---
    sh_rate_h  <- sh_seas_h  * diurnal_h
    dhw_rate_h <- dhw_seas_h * diurnal_h
    sh_rate_d  <- sh_seas_d              # no intraday shape for daily
    dhw_rate_d <- dhw_seas_d

    # --- Reference annual totals and normalisation factors ---
    sh_annual_ref  <- 8000   # kWh/year (space heating, reference meter)
    dhw_annual_ref <- 2000   # kWh/year (DHW, reference meter)

    sh_per_unit_h  <- 1 / sum(sh_rate_h)
    dhw_per_unit_h <- 1 / sum(dhw_rate_h)
    sh_per_unit_d  <- 1 / sum(sh_rate_d)
    dhw_per_unit_d <- 1 / sum(dhw_rate_d)

    # --- Per-composite-id scale (0.5 to 2.0, deterministic) ---
    n_hcids      <- length(hourly_cids)   # = 116
    n_dcids      <- length(daily_cids)    # = 29
    bldg_scale_h <- 0.5 + 1.5 * ((hourly_cids %% 200L) / 200)
    bldg_scale_d <- 0.5 + 1.5 * ((daily_cids  %% 200L) / 200)

    # ---- Hourly meters: combined increments ----
    sh_incr_h   <- rep(sh_rate_h,  times = n_hcids) *
                   rep(bldg_scale_h * sh_annual_ref  * sh_per_unit_h,  each = n_hours)
    dhw_incr_h  <- rep(dhw_rate_h, times = n_hcids) *
                   rep(bldg_scale_h * dhw_annual_ref * dhw_per_unit_h, each = n_hours)
    comb_incr_h <- sh_incr_h + dhw_incr_h

    cb_mat  <- matrix(comb_incr_h, nrow = n_hours)
    comb_cum <- as.vector(apply(cb_mat, 2L, cumsum))
    rm(cb_mat, sh_incr_h, dhw_incr_h)

    processed_shm_hourly <- data.frame(
      shm_id = rep(hourly_cids, each = n_hours),
      time_rounded = rep(hour_seq, times = n_hcids),
      heat_energy_kwh = round(comb_cum, 3),
      shm_is_hourly = TRUE,
      stringsAsFactors = FALSE
    )
    processed_shm_daily_hourly <- as.data.table(data.frame(
      shm_id = rep(hourly_cids, each = n_hours),
      day = as.Date(rep(hour_seq, times = n_hcids), tz = tz_name),
      daily_kwh = comb_incr_h,
      stringsAsFactors = FALSE
    ))[, .(daily_kwh = round(sum(daily_kwh), 3)), by = .(shm_id, day)]
    rm(comb_cum, comb_incr_h)

    # ---- Daily-only meters: combined increments only ----
    sh_incr_d   <- rep(sh_rate_d,  times = n_dcids) *
                   rep(bldg_scale_d * sh_annual_ref  * sh_per_unit_d,  each = n_days)
    dhw_incr_d  <- rep(dhw_rate_d, times = n_dcids) *
                   rep(bldg_scale_d * dhw_annual_ref * dhw_per_unit_d, each = n_days)
    comb_incr_d <- sh_incr_d + dhw_incr_d

    d_mat      <- matrix(comb_incr_d, nrow = n_days)
    comb_cum_d <- as.vector(apply(d_mat, 2L, cumsum))
    rm(d_mat, sh_incr_d, dhw_incr_d)

    processed_shm_daily_only <- data.frame(
      shm_id = rep(daily_cids, each = n_days),
      time_rounded = rep(day_seq, times = n_dcids),
      heat_energy_kwh = round(comb_cum_d, 3),
      shm_is_hourly = FALSE,
      stringsAsFactors = FALSE
    )
    processed_shm_daily_daily <- data.table(
      shm_id = rep(daily_cids, each = n_days),
      day = as.Date(rep(day_seq, times = n_dcids), tz = tz_name),
      daily_kwh = round(comb_incr_d, 3)
    )
    rm(comb_cum_d, comb_incr_d)

    # ---- Combine into final tables ----
    processed_shm <- rbind(processed_shm_hourly, processed_shm_daily_only)
    processed_shm_daily <- rbindlist(list(processed_shm_daily_hourly, processed_shm_daily_daily), use.names = TRUE)
    setorder(processed_shm_daily, shm_id, day)
    rm(processed_shm_hourly, processed_shm_daily_only, processed_shm_daily_hourly, processed_shm_daily_daily)

    # ================================================================
    # 13. Database: drop existing tables and recreate public tables
    # ================================================================
    DBI::dbExecute(conn, "DROP TABLE IF EXISTS public.processed_shm_daily")
    DBI::dbExecute(conn, "DROP TABLE IF EXISTS public.processed_shm")
    DBI::dbExecute(conn, "DROP TABLE IF EXISTS public.cust_bbr")
    DBI::dbExecute(conn, "DROP TABLE IF EXISTS public.bldgs_bbr_shm_epc")
    DBI::dbExecute(conn, "DROP TABLE IF EXISTS public.distribution_zone")

    DBI::dbExecute(conn, "
      CREATE TABLE public.distribution_zone (
        sub_zone TEXT PRIMARY KEY,
        geometry TEXT
      )
    ")
    DBI::dbExecute(conn, "
      CREATE TABLE public.bldgs_bbr_shm_epc (
        sub_zone TEXT,
        shm_id BIGINT,
        bldg_group TEXT,
        building_id_hash TEXT,
        epc_label_id BIGINT,
        epc_bldg_id BIGINT,
        bldg_type TEXT,
        bldg_representative_period INTEGER,
        bldg_is_renovated BOOLEAN,
        bldg_sup_heating_code TEXT,
        energy_label_classification TEXT,
        total_heat_loss_coefficient NUMERIC,
        infiltration NUMERIC,
        window_to_wall_share NUMERIC,
        win_conductance_share NUMERIC,
        time_constant NUMERIC,
        volume_to_envelope_area_ratio NUMERIC,
        epc_has_secondary_heating BOOLEAN
      )
    ")
    DBI::dbExecute(conn, "
      CREATE TABLE public.cust_bbr (
        bldg_group TEXT,
        shm_id BIGINT
      )
    ")
    DBI::dbExecute(conn, "
      CREATE TABLE public.processed_shm (
        shm_id BIGINT,
        time_rounded TIMESTAMPTZ,
        heat_energy_kwh NUMERIC,
        shm_is_hourly BOOLEAN
      )
    ")
    DBI::dbExecute(conn, "
      CREATE TABLE public.processed_shm_daily (
        shm_id BIGINT,
        day DATE,
        daily_kwh NUMERIC
      )
    ")

    # ================================================================
    # 14. Write data to database
    # ================================================================
    DBI::dbWriteTable(
      conn, DBI::Id(schema = "public", table = "distribution_zone"),
      distribution_zone, append = TRUE, row.names = FALSE
    )
    DBI::dbWriteTable(
      conn, DBI::Id(schema = "public", table = "bldgs_bbr_shm_epc"),
      bldgs_bbr_shm_epc, append = TRUE, row.names = FALSE
    )
    DBI::dbWriteTable(
      conn, DBI::Id(schema = "public", table = "cust_bbr"),
      cust_bbr, append = TRUE, row.names = FALSE
    )
    DBI::dbWriteTable(
      conn, DBI::Id(schema = "public", table = "processed_shm"),
      processed_shm, append = TRUE, row.names = FALSE
    )
    DBI::dbWriteTable(
      conn, DBI::Id(schema = "public", table = "processed_shm_daily"),
      as.data.frame(processed_shm_daily), append = TRUE, row.names = FALSE
    )

    # ================================================================
    # 15. Indexes
    # ================================================================
    DBI::dbExecute(conn,
      "CREATE INDEX IF NOT EXISTS idx_bldgs_zone_shm
         ON public.bldgs_bbr_shm_epc (sub_zone, shm_id)"
    )
    DBI::dbExecute(conn,
      "CREATE INDEX IF NOT EXISTS idx_shm_id_time
         ON public.processed_shm (shm_id, time_rounded)"
    )
    DBI::dbExecute(conn,
      "CREATE INDEX IF NOT EXISTS idx_shm_daily_id_day
         ON public.processed_shm_daily (shm_id, day)"
    )

    list(
      success = TRUE,
      message = sprintf(
        paste(
          "Demo database created successfully.",
          "Inserted %d zones, %d buildings across %d groups",
          "(%d STANDARD 1:1, %d BFE, %d MIXED, %d INCOMPLETE).",
          "%d distinct shm_ids (%d hourly / %d daily-only).",
          "%d processed_shm rows, %d processed_shm_daily rows.",
          "EPC data available for %d of %d buildings."
        ),
        nrow(distribution_zone),
        nrow(bldgs_bbr_shm_epc),
        n_zones * n_grps_per_zone,
        sum(bldg_seed$linkage_scenario == "STANDARD"),
        sum(bldg_seed$linkage_scenario == "BFE"),
        sum(bldg_seed$linkage_scenario == "MIXED"),
        sum(bldg_seed$linkage_scenario == "INCOMPLETE"),
        n_cids, n_hourly_cids, n_daily_cids,
        nrow(processed_shm),
        nrow(processed_shm_daily),
        sum(bldg_seed$epc_available),
        nrow(bldgs_bbr_shm_epc)
      )
    )
  }, error = function(e) {
    list(
      success = FALSE,
      message = paste("Demo database setup failed:", e$message)
    )
  })
}
