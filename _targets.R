# Pipeline: run with targets::tar_make(), inspect with targets::tar_read(<name>).

library(targets)

tar_option_set(
  packages = c(
    "DBI", "odbc", "pool", "duckdb", "dplyr", "tibble", "tidyr",
    "sf", "ggplot2", "ggridges", "patchwork", "scales", "ragg", "systemfonts"
  )
)

tar_source("R")

list(
  # Database catalogue ----------------------------------------------------------
  # The database changes outside the pipeline, so its catalogue is read on
  # every run. It is cheap (system catalogue only) and the targets below only
  # rebuild when it actually changed (including the tables' row counts).
  tar_target(
    db_catalog,
    fetch_catalog(),
    cue = tar_cue(mode = "always")
  ),
  tar_target(db_tables, db_catalog$tables),
  tar_target(db_columns, db_catalog$columns),
  tar_target(db_table_overview, summarise_tables(db_tables, db_columns)),

  # Depth to groundwater per well -----------------------------------------------
  tar_target(
    well_config,
    list(
      # gw_base: metadata (fills the gaps of the FARM master data) and levels
      meta_table = "tbl_meta_well",          # replaced tbl_meta_well_import in the update of 2026-11
      meta_id = "well_id",
      elev_gs = "elev_gs",       # elevation of the ground surface, m a.s.l.
      screen_top = "screen_top", # depth of the screen top, m below ground
      screen_bot = "screen_bot", # depth of the screen bottom, m below ground
      gwl_table = "tbl_gwl_raw",
      gwl_id = "well_id",        # well ID of the levels (as meta_id)
      # key of the levels: gwl_table has no well ID but this column, which is
      # also in meta_table (one number per well, since the update of 2026-11);
      # the levels get meta_id by joining the two on the server. NULL:
      # gwl_table has the column gwl_id itself.
      gwl_key = "well_pk",
      gwl_date = NULL,           # NULL: the one date column of gwl_table
      gwl_level = "gwl",         # groundwater level, m a.s.l.
      x = "x_25832",             # coordinate columns of meta_table; NULL: found
      y = "y_25832",             #   by their names (x/y, rw/hw, lon/lat, ...)
      crs = 25832,               # EPSG code of the gw_base x/y; NULL: guessed per well

      # checks of single measurements (on the server)
      gwl_valid_range = c(-100, 3000), # m a.s.l.; outside: error codes like -999
      dtw_valid_range = c(-2, 150),    # m below ground; outside: implausible

      # recent window: the last recent_years up to the reference month
      # (reference_date, NULL: today); monthly means further than
      # max(spike_mad * MAD, spike_min_dev) m from the well's median there are
      # removed as spikes
      recent_years = 10,
      reference_date = NULL,
      spike_mad = 5,
      spike_min_dev = 1,
      # TRUE: a spike must also lie that far from both neighbouring months,
      # so real events lasting some months (wet winters, droughts) stay
      spike_neighbours = TRUE,
      # usable: each season (DJF, MAM, JJA, SON) has data in at least this
      # many years of the recent window
      min_years_per_season = 5,
      # mean, annual low etc. over the window_years most recent years with data
      # in the recent window (not necessarily consecutive)
      window_years = 5
    )
  ),
  # the month the recent window ends with: checked on every run, changes
  # (and reruns the queries) only when a new month starts
  tar_target(
    reference_month,
    current_reference_month(well_config$reference_date),
    cue = tar_cue(mode = "always")
  ),
  tar_target(well_spec, resolve_well_spec(well_config, db_columns, db_tables, reference_month)),
  # gw_base metadata (used to fill the FARM table): a checksum of the columns
  # used on every run (the table is small), so changed values (e.g. screen
  # depths filled in) rerun the metadata query
  # ID mapping between FARM and the other sources, per source and state
  # (config/id_mapping.csv): which FARM column holds the ID, which column of
  # the other source it matches, or that the wells cannot be linked
  tar_target(id_mapping_file, "config/id_mapping.csv", format = "file"),
  tar_target(id_mapping, read_id_mapping(id_mapping_file)),
  tar_target(meta_spec, meta_query_spec(well_spec, id_mapping)),
  tar_target(meta_checksum, fetch_meta_checksum(meta_spec), cue = tar_cue(mode = "always")),
  tar_target(gwbase_meta, fetch_well_meta(meta_spec, meta_checksum)),

  # The wells analysed: FARM master data, filled from gw_base -------------------
  # Where FARM has no ground elevation, screen depth or coordinates, the
  # value of the same well in gw_base is used (linked by state and ID: state
  # prefix such as HE_, signs and leading zeros removed; ID columns from the
  # mapping). A ground elevation still missing is estimated from the
  # measuring point height minus the median stick-up of the state (of
  # Germany where the state has fewer than stickup_min_pairs wells with both
  # values). Column names as in the file; case, umlauts, spaces and signs do
  # not matter.
  tar_target(
    farm_config,
    list(
      file = "cache/check_farm/stammdaten_geo.csv",
      columns = list(
        id = "messstellen_id", state = "bundesland",
        elev_gs = "gok__m_nn_", elev_mp = "messpunkth\u00f6he__m_nn_",
        screen_top = "filter_ok_unter_gok", screen_bot = "filter_uk_unter_gok",
        x = "x", y = "y", epsg = "epsg"
      ),
      stickup_min_pairs = 10,
      # known errors in the FARM coordinates per state (fix_farm_coords()):
      # HE was converted from Gauss-Krueger (DHDN) to UTM without the datum
      # shift, about 150 m off (checked against the HE master data)
      coord_fixes = list(HE = "dhdn_as_etrs89"),
      # screen depths (check_screens()): FARM screens below the measuring point
      # (top and bottom differ from gw_base by the stick-up within tolerance_m)
      # get the stick-up subtracted; mp_states: for all FARM wells of these
      # states; screens with top not above bottom (length 0) are dropped
      screen_checks = list(tolerance_m = 0.1, min_stickup_m = 0.1, mp_states = character(0)),
      # states whose FARM records are replaced by a separate master data file
      # (replace_farm_states()): NI has only hashed IDs and no coordinates in
      # the FARM table. Screens: "below ground", "m NN" or "auto".
      state_files = list(
        NI = list(
          file = "cache/check_farm/states_separate/NI_Stammdaten.xlsx",
          columns = list(
            id = "MS_NR", elev_gs = "MS_GOKNN", elev_mp = "MS_MBPNN",
            screen_top = "MS_FOK", screen_bot = "MS_FUK",
            x = "MS_UTMRECHTS", y = "MS_UTMHOCH", utm_zone = "MS_UTMZONE"
          ),
          screen_reference = "auto"
        )
      )
    )
  ),
  # ID check (R/id_check.R, app scripts/id_check/app.R): the truth table of
  # checked links (git-ignored; read on every run, small), the links with
  # their evidence and candidates for the app, and a report.
  tar_target(
    id_check_settings,
    list(
      links_file = "config/id_links.csv",
      search_radius_m = 100,   # candidates within this distance
      max_distance_m = 100,    # links further apart are flagged
      max_elev_diff_m = 1,     # ground elevation or screens differing more are flagged
      min_fuzzy_chars = 5,     # ID similarity only for IDs this long
      max_edit = 1,            # at most this many edits between similar IDs
      max_candidate_distance_m = 1000, # similar IDs further apart are not shown
      n_candidates = 3,        # candidates shown per well
      sample_per_group = 20,   # links to check per ID system before accepting the rest
      seed = 1
    )
  ),
  tar_target(id_links, read_id_links(id_check_settings$links_file), cue = tar_cue("always")),
  tar_target(farm_file, farm_config$file, format = "file"),
  tar_target(
    farm_state_files,
    vapply(farm_config$state_files, function(f) f$file, character(1)),
    format = "file"
  ),
  tar_target(
    farm_meta,
    read_farm_meta(farm_file, farm_config, id_mapping) |>
      replace_farm_states(farm_config$state_files, farm_state_files) |>
      fix_farm_coords(farm_config$coord_fixes)
  ),
  # one row per FARM well: the values used and where they come from
  # (*_from: FARM, gw_base, estimated from measuring point, missing)
  tar_target(
    well_meta,
    fill_farm_meta(farm_meta, gwbase_meta, id_mapping, well_config$crs, farm_config$stickup_min_pairs, id_links,
                   farm_config$screen_checks)
  ),

  # Levels of the analysis wells: three sources by priority ------------------------
  # 1. the state level series (state deliveries), read from the
  #    delivery folders (R/state_levels.R); 2. the linked gw_base well; 3. the
  #    nearest gw_base well with levels within neighbour_radius_m.
  tar_target(level_config, list(neighbour_radius_m = 10)),
  # folders of the deliveries and the states read; a state whose files
  # cannot be read is left out with a warning. use_mentor: also the MENTOR
  # level rows (not needed: MENTOR is also in gw_base; the MENTOR master
  # data tables for ground elevations and IDs are read either way)
  tar_target(
    state_levels_config,
    list(
      dir_orig = "//Bgr.local/GZH/daten/b2/B22-Farm/PROJEKTE/FARM/Daten/Originaldaten_Laender",
      dir_gwst = "//Bgr.local/GZH/daten/b2/B22-Farm/PROJEKTE/FARM/Daten/Datenanalyse/Grundwasserstaende",
      dir_dbstamm = "//Bgr.local/GZH/daten/b2/B22-Farm/PROJEKTE/FARM/Daten/Datenbank_Laender/Stammdaten",
      states = c("MV", "SH", "BB", "BW", "BY", "HE", "RP", "NI", "NW"),
      use_mentor = FALSE,
      # the later MENTOR delivery of BY (keyed by LGD number, translated to
      # the FARM ID): the only level source of most BY FARM wells
      use_by_nachlieferung = TRUE
    )
  ),
  # keys of the FARM wells for the state series (from the FARM table and the
  # mapping only, so changes in gw_base do not reread the deliveries): only
  # their rows are kept
  tar_target(
    state_levels_keep,
    unique(stats::na.omit(farm_state_levels_keys(farm_meta, id_mapping, id_links)$key))
  ),
  # size and time of every input file, on every run: changed or new
  # deliveries rebuild the state series
  tar_target(state_levels_inputs, state_level_input_info(state_levels_config), cue = tar_cue(mode = "always")),
  # one row per FARM well and date; also output/state_levels_wells.csv (one
  # row per well) and output/state_levels_log.csv (per state: rows read and
  # kept, notes such as a cut-off Excel export, or the error)
  tar_target(
    state_levels_build,
    build_state_levels(state_levels_config, state_levels_inputs, state_levels_keep)
  ),
  tar_target(state_levels_raw, state_levels_build$levels),
  tar_target(
    state_levels_log_csv,
    write_csv_file(state_levels_build$log, "output/state_levels_log.csv"),
    format = "file"
  ),
  tar_target(
    state_levels_wells_csv,
    write_csv_file(summarise_state_level_wells(state_levels_raw), "output/state_levels_wells.csv"),
    format = "file"
  ),
  tar_target(state_level_ids, state_levels_build$ids),
  tar_target(state_levels, prepare_state_levels(state_levels_raw, id_mapping)),
  tar_target(state_series, link_state_levels(state_levels, well_meta)),
  tar_target(level_counts_spec, level_count_spec(well_spec)),
  tar_target(gwbase_level_counts, fetch_gwbase_level_counts(level_counts_spec)),
  # every candidate series per well: state series, linked gw_base well,
  # nearest other gw_base well within the radius
  tar_target(
    level_candidate_series,
    level_candidates(
      well_meta, state_series, gwbase_level_counts, gwbase_meta, well_config$crs,
      level_config$neighbour_radius_m, well_config$gwl_valid_range
    )
  ),
  # only the settings the server queries use and the gw_base wells whose
  # levels are read, with the (filled) ground elevation: a change of other
  # settings (spikes, years per season, scenarios, plots) does not rerun them
  tar_target(query_spec, server_query_spec(well_spec, well_elevations(well_meta, level_candidate_series))),
  tar_target(gwl_monthly_gwbase, fetch_gwl_monthly(query_spec)),
  tar_target(gwl_monthly_state, state_monthly(state_series, query_spec)),
  # window statistics of every candidate; per well the first usable one
  # over time (else the first with valid levels) is used
  tar_target(
    gwl_monthly_candidates,
    candidate_monthly(gwl_monthly_gwbase, gwl_monthly_state, level_candidate_series)
  ),
  tar_target(gwl_stats_candidates, summarise_gwl_monthly(gwl_monthly_candidates, well_spec)),
  tar_target(
    level_sources,
    choose_level_sources(well_meta, level_candidate_series, gwl_stats_candidates, well_spec)
  ),
  tar_target(well_meta_levels, add_level_sources(well_meta, level_sources)),
  # wells whose screens were corrected or dropped (check_screens())
  tar_target(screen_checks_csv, write_screen_checks(well_meta), format = "file"),
  tar_target(
    id_check_data,
    check_id_links(farm_meta, gwbase_meta, state_level_ids, id_mapping, well_config$crs, id_check_settings,
                   farm_config$screen_checks)
  ),
  tar_target(
    id_check_report,
    write_id_check_report(
      id_check_data, id_links,
      known = list(coord_fixes = farm_config$coord_fixes, screen_checks = farm_config$screen_checks,
                   screens = dplyr::select(well_meta, state, farm_id, screen_issue))
    ),
    format = "file"
  ),
  # the joined and filled master table: one row per analysis well, the values
  # used, where each comes from, and the level source
  tar_target(
    well_meta_csv,
    write_csv_file(well_meta_levels, "output/well_meta_filled.csv"),
    format = "file"
  ),
  tar_target(
    farm_filling_plot,
    plot_farm_filling(well_meta_levels, plot_config, plot_font),
    format = "file"
  ),
  # monthly means of every analysis well under its own well_id
  tar_target(gwl_monthly, combine_monthly(gwl_monthly_gwbase, gwl_monthly_state, level_sources)),
  tar_target(gwl_stats, summarise_gwl_monthly(gwl_monthly, well_spec)),
  tar_target(well_dtw, assess_well_dtw(well_meta_levels, gwl_stats, well_spec)),
  tar_target(well_availability, summarise_well_availability(well_dtw, well_spec)),
  tar_target(gwl_checks, summarise_gwl_checks(well_dtw)),

  # Scenarios -----------------------------------------------------------------------
  # Each scenario filters the usable wells by five criteria (m below
  # ground), in this order: mean depth to groundwater between dtw_mean_min
  # and dtw_mean_max; maximum depth below dtw_max; screen position: the top
  # by screen_rule ("below": 0 to top_below_max m below the mean water
  # table; "spans": above it, so the screen reaches across; "none": no rule)
  # and the bottom bot_below_min to bot_below_max m below the mean water
  # table; not falling dry (screen bottom deeper than the typical annual
  # low); screen length from screen_length_min to screen_length_max.
  # NA: no limit. The order of the rows is the order in the plots (the
  # fitted scenario "Even coverage" follows last).
  tar_target(
    scenarios_fixed,
    tibble::tribble(
      ~id, ~name, ~dtw_mean_min, ~dtw_mean_max, ~dtw_max, ~screen_rule, ~top_below_max,
        ~bot_below_min, ~bot_below_max, ~screen_length_min, ~screen_length_max, ~colour, ~purpose,
      "national_2020", "National (2020)", 1, 5, 10, "below", 3, NA, 4, 1, 4, "#B5446E",
        "National criteria (2020): screen top 0-2 m (at most 3 m) below the water table, screen 1-4 m long, bottom at most 4 m below the water table.",
      "farm_tolerant", "FARM tolerant", 1, 5, 10, "below", 3, NA, NA, NA, 4, "#F0A202",
        "As FARM strict, but with the screen top up to 3 m below the water table and screens up to 4 m (FARM, tolerant).",
      "eu_efsa_2023", "EU (EFSA 2023)", 1, 5, 10, "none", NA, 1, 2, 1, 2, "#3D5A80",
        "EU criteria (EFSA 2023): screen 1-2 m long with the bottom 1-2 m below the water table, so it reaches up to the water table.",
      "farm_strict", "FARM strict", 1, 5, 10, "below", 2, NA, NA, NA, 2, "#E4572E",
        "Shallow groundwater and a short screen just below the water table (FARM, strict).",
      "very_shallow", "Very shallow", 0.5, 3, 5, "below", 1, NA, NA, NA, 2, "#1B998B",
        "Groundwater within 3 m of the surface, which seepage water reaches fastest, and a short screen right below the water table.",
      "screen_at_water_table", "Screen at the water table", 1, 5, 10, "spans", NA, NA, NA, NA, 3, "#2E86AB",
        "Screens across the water table sample the uppermost, youngest groundwater, where substances from the surface arrive first."
    )
  ),
  # Scenario fitted to the data for wells across all of Germany, also in the
  # south: Germany is divided into cells of cell_km; of all threshold
  # combinations on the grids whose wells cover at least keep_share of the
  # cells the loosest combination covers, the strictest (each threshold
  # scaled 0..1 on its grid, weighted, the smallest sum). Maximum depth =
  # dtw_mean_max + dtw_max_extra. Screen top below the water table and "not
  # falling dry" as in the other scenarios.
  tar_target(
    coverage_settings,
    list(
      id = "even_coverage", name = "Even coverage", colour = "#6A4C93",
      cell_km = 50, dtw_mean_min = 0, keep_share = 0.8,
      grids = list(
        dtw_mean_max = seq(1, 15, by = 0.5),
        dtw_max_extra = 1:8,
        top_below_max = 1:5,
        screen_length_max = 1:6
      ),
      # weight of each threshold when choosing the strictest combination:
      # higher = loosening it costs more, so it stays stricter
      weights = list(dtw_mean_max = 1, dtw_max_extra = 1, top_below_max = 1, screen_length_max = 1)
    )
  ),
  tar_target(scenario_optimisation, optimise_coverage_scenario(well_points, coverage_settings)),
  tar_target(scenarios, dplyr::bind_rows(scenarios_fixed, scenario_optimisation$scenario)),
  tar_target(
    plot_config,
    list(
      font = "Noto Sans Display",  # BGR corporate design, from Google Fonts if missing
      dir = "plots",
      distribution_max_m = 16,     # x axis of the distributions, m below ground
      # width of the distribution curves: "count" (in proportion to the number
      # of wells, selected inside usable), "sqrt" (the same, square root, small
      # scenarios better visible) or "own" (each curve to its own maximum)
      distribution_scale = "sqrt",
      caption = paste(
        "Data: FARM master data, filled from gw_base (tbl_meta_well);",
        "groundwater levels: state deliveries, gw_base (tbl_gwl_raw).",
        "Borders: Natural Earth."
      )
    )
  ),
  # coordinates of the analysis table are in EPSG 25832 (fill_farm_meta())
  tar_target(well_points, wells_to_points(well_dtw, crs = 25832)),
  # the cache folders are listed on every run, so borders and plots are
  # updated when files are added there (state borders, fonts)
  tar_target(naturalearth_files, list_naturalearth_files(), cue = tar_cue(mode = "always")),
  tar_target(germany, read_germany(files = naturalearth_files)),
  tar_target(plot_font, setup_plot_font(plot_config$font), cue = tar_cue(mode = "always")),
  tar_target(scenario_wells, evaluate_scenarios(well_dtw, scenarios)),
  tar_target(scenario_steps, count_scenario_steps(scenario_wells, scenarios)),
  # one row per analysis well: metadata, depths, drop-out step, scenarios met
  tar_target(
    well_results_csv,
    write_csv_file(well_results_table(well_dtw, scenario_wells, scenarios, well_spec), "output/well_results.csv"),
    format = "file"
  ),
  tar_target(
    scenario_plots,
    plot_scenarios(scenarios, well_points, scenario_wells, scenario_steps, germany, plot_config, plot_font),
    format = "file"
  ),
  tar_target(
    sankey_plots,
    plot_sankeys(well_dtw, scenarios, scenario_steps, well_spec, plot_config, plot_font),
    format = "file"
  ),
  tar_target(
    optimisation_plot,
    plot_coverage_optimisation(scenario_optimisation, germany, plot_config, plot_font),
    format = "file"
  ),
  tar_target(
    screen_map_plot,
    plot_missing_screens(well_points, germany, plot_config, plot_font),
    format = "file"
  ),
  # the wells at the step where they drop out, one map per step
  tar_target(
    dropout_map_plot,
    plot_dropout_map(well_dtw, well_points, germany, well_spec, plot_config, plot_font),
    format = "file"
  ),
  # scenarios_fixed drawn at a schematic well profile
  tar_target(
    scenario_schematic_plot,
    plot_scenario_schematics(scenarios_fixed, plot_config, plot_font),
    format = "file"
  ),
  tar_target(
    sankey_combined_plot,
    plot_sankey_combined(well_dtw, scenarios, scenario_wells, scenario_steps, well_spec, plot_config, plot_font),
    format = "file"
  ),
  # Drop-out per state (prefix of the well ID)
  tar_target(state_drop_out, state_attrition(well_dtw, scenario_wells, scenarios, well_spec)),
  tar_target(
    state_drop_out_plot,
    plot_state_attrition(state_drop_out, scenarios, well_spec, plot_config, plot_font),
    format = "file"
  ),
  # the same chain with the gains of each filling step (diverging colours)
  tar_target(state_filling_table, state_filling(well_dtw)),
  tar_target(
    state_filling_plot,
    plot_state_filling(state_filling_table, well_spec, level_config$neighbour_radius_m, plot_config, plot_font),
    format = "file"
  ),
  # Diagnostic sheets: n_per_group random wells from each group (selected by
  # a scenario, usable but not selected, not usable), per_page per page;
  # change seed for another sample
  tar_target(diagnostic_settings, list(n_per_group = 8, per_page = 4, seed = 1)),
  tar_target(
    diagnostic_plots,
    plot_well_diagnostics(
      well_dtw, gwl_monthly, scenario_wells, scenarios, well_spec,
      diagnostic_settings, plot_config, plot_font
    ),
    format = "file"
  ),
  # Figures for choosing the thresholds (plots/thresholds/): the recent window
  # and years per season over history_years, the years for the mean, the
  # spike rule for each factor and minimum deviation, the plausibility limits,
  # the candidate_codes (error codes) and the top_values removed values
  tar_target(
    threshold_settings,
    list(
      history_years = 30, recent_years = 3:20,
      spike_mad = c(3, 4, 5, 6, 8, 10), spike_min_dev = c(0.5, 1, 2),
      top_values = 15,
      candidate_codes = c(0, -1, -9, -99, -999, -9999, 99, 999, 9999)
    )
  ),
  # the threshold settings the server queries use, likewise
  tar_target(
    threshold_query_settings,
    threshold_settings[c("history_years", "candidate_codes", "top_values")]
  ),
  tar_target(gwl_year_seasons_gwbase, fetch_year_seasons(query_spec, threshold_query_settings)),
  tar_target(
    gwl_year_seasons,
    combine_year_seasons(gwl_year_seasons_gwbase, state_series, level_sources, query_spec, threshold_query_settings)
  ),
  tar_target(gwl_depth_histogram, fetch_depth_histogram(query_spec)),
  tar_target(gwl_candidate_codes, fetch_candidate_codes(query_spec, threshold_query_settings)),
  tar_target(gwl_removed_values, fetch_removed_values(query_spec, threshold_query_settings)),
  tar_target(
    threshold_plots,
    plot_threshold_checks(
      gwl_year_seasons, gwl_depth_histogram, gwl_candidate_codes, gwl_removed_values, gwl_monthly,
      well_dtw, well_spec, threshold_settings, plot_config, plot_font
    ),
    format = "file"
  ),
  tar_target(
    method_flowchart_plot,
    plot_method_flowchart(
      well_spec, coverage_settings, plot_config, level_config$neighbour_radius_m, plot_font,
      state_files = farm_config$state_files
    ),
    format = "file"
  ),
  tar_target(
    flowchart_plot,
    plot_flowchart(well_dtw, scenarios, scenario_steps, well_spec, plot_config, plot_font),
    format = "file"
  ),

  # Source check (temporary) ------------------------------------------------------
  # Compares the metadata of gw_base with FARM, meer and the original state
  # data; outputs in plots/source_check/ and output/source_check/. Remove this
  # block and R/source_check.R when the check is done.
  tar_target(
    check_settings,
    list(
      dir = "cache",
      farm_file = "check_farm/stammdaten_geo.csv",
      meer_dir = "check_meer", meer_pattern = "hoehe_abweichung",
      laender_dir = "check_original-laender", laender_pattern = "Stammdaten",
      # Columns per source: the ID and the compared fields (names as in the
      # files; case, umlauts, spaces and signs do not matter). Entries for a
      # single state file as e.g. laender_ST = list(id = "Messtellen_ID")
      # override those of the type. A field left out is not compared.
      mapping = list(
        farm = list(
          id = "messstellen_id", elev_mp = "messpunkth\u00f6he__m_nn_", elev_gs = "gok__m_nn_",
          screen_bot = "filter_uk_unter_gok", screen_top = "filter_ok_unter_gok"
        ),
        meer = list(
          id = "Messstelle_FARM", elev_gs = "Hoehe_GOK_gemeldet_m_NN", screen_top = "Filter_m_u_GOK"
        ),
        laender = list(
          id = "Messtellen-ID", elev_mp = "Messpunkth\u00f6he [m NN]", elev_gs = "GOK [m NN]",
          screen_bot = "Filter-UK unter GOK", screen_top = "Filter-OK unter GOK"
        ),
        laender_ST = list(id = "Messtellen_ID"),
        gw_base = list(id = "well_id", elev_gs = "elev_gs", screen_bot = "screen_bot", screen_top = "screen_top")
      ),
      # gw_base coordinates (EPSG 25832), for the distance of linked wells
      gwbase_coords = list(x = "x_25832", y = "y_25832"),
      # Wells are linked by state and ID; a state prefix ("HE_", "HE-") is
      # removed from the IDs first. To link a file by another gw_base
      # column, name it per file name or source type, e.g.
      # list("Stammdaten_HE.xlsx" = "mst_nr"). With id_auto = TRUE the best
      # gw_base column is used where the mapped ID links less than half of
      # a file's wells and another column at least 20 points more.
      id_pairs = list(),
      id_auto = TRUE,
      # reference of the comparison of the meer wells (meer_differences.png,
      # meer_map.png, meer_large_differences.csv): "states", "gw_base",
      # "farm" or "meer"
      meer_reference = "states",
      # differences larger than this (m) are listed in meer_large_differences.csv
      report_threshold_m = 1
    )
  ),
  tar_target(check_files, check_input_files(check_settings), format = "file"),
  tar_target(check_sources, read_check_sources(check_files, check_settings)),
  tar_target(check_gwbase, fetch_gwbase_check(meta_spec, db_columns, meta_checksum)),
  tar_target(check_matching, check_id_matching(check_sources, check_gwbase, check_settings)),
  tar_target(check_pairs, choose_id_pairs(check_matching, check_settings)),
  tar_target(check_joined, check_join(check_sources, check_gwbase, check_pairs, check_settings)),
  tar_target(check_values_long, check_values(check_joined, check_sources$report)),
  # per pair of sources and state: wells in both, only in one
  tar_target(check_overlap, check_id_overlap(check_joined)),
  # the meer wells with the values of all sources side by side (one row per
  # well; look at it with tar_read(check_meer))
  tar_target(check_meer, check_meer_table(check_joined, check_values_long)),
  # the meer wells with the elevations of all sources side by side and the
  # differences between every pair of sources (tar_read(check_meer_elevation))
  tar_target(check_meer_elevation, check_meer_elevation_table(check_meer)),
  tar_target(
    check_meer_elevation_csv,
    write_csv_file(check_meer_elevation, "output/source_check/meer_elevation.csv"),
    format = "file"
  ),
  tar_target(
    check_outputs,
    write_source_check(
      check_sources, check_matching, check_pairs, check_joined, check_values_long,
      check_overlap, check_meer, check_settings, germany, plot_config, plot_font
    ),
    format = "file"
  )
)
