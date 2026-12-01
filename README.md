# groundwater_obswells

Analyses how suitable groundwater observation wells are. The wells are those
of the FARM master data (`cache/check_farm/stammdaten_geo.csv`; NI from the
NI master data), with gaps filled from gw_base, a Microsoft SQL Server
database. The groundwater levels come from the state deliveries and gw_base.

## Setup

1. Install the R packages and the ODBC driver
   ([ODBC Driver 18 for SQL Server](https://learn.microsoft.com/sql/connect/odbc/download-odbc-driver-for-sql-server)):

   ```r
   install.packages(c(
     "targets", "odbc", "pool", "duckdb", "DBI", "dplyr", "tibble", "tidyr", "keyring",
     "sf", "ggplot2", "ggridges", "patchwork", "marquee", "scales", "ragg",
     "systemfonts", "rnaturalearthdata", "withr", "readxl", "readr", "foreign", "shiny"
   ))
   ```

2. Create `.Renviron` in the project folder with the connection details.
   `.Renviron` is git-ignored, so never commit these anywhere else.

   ```
   DB_SERVER=<server>
   DB_PORT=<port>
   DB_NAME=<database name>
   DB_USER=<user>
   # optional
   # DB_DRIVER=ODBC Driver 18 for SQL Server
   # DB_TRUST_SERVER_CERTIFICATE=yes
   # DB_SCHEMAS=dbo
   ```

   `DB_PORT` can be left out for the default port 1433. Set
   `DB_TRUST_SERVER_CERTIFICATE=yes` if the connection fails with a
   certificate error (common for servers inside a network). `DB_SCHEMAS`
   limits the catalogue to these schemas (comma-separated).
3. Restart R in the project folder, so it reads `.Renviron`.
4. Store the password once in the system keyring (Windows Credential Manager,
   macOS Keychain, Secret Service on Linux); this prompts for it:

   ```r
   targets::tar_source("R")
   set_db_password()
   ```

   `DB_PASSWORD` in `.Renviron` works as well, the keyring is safer.

## Run

```r
targets::tar_make()
targets::tar_read(db_table_overview)   # one row per table
targets::tar_read(db_columns)          # one row per column

targets::tar_read(well_meta)           # FARM wells, filled from gw_base
targets::tar_read(well_meta_levels)    # the same with the level source of each well
targets::tar_read(level_sources)       # which level series each well uses
targets::tar_read(well_availability)   # how far the data go, in numbers
targets::tar_read(gwl_checks)          # measurements removed by the checks
targets::tar_read(well_dtw)            # one row per well
targets::tar_read(scenario_steps)      # wells per scenario after each criterion
```

Tables in `output/`:

- `well_meta_filled.csv` (target `well_meta_csv`): the joined and filled
  master table, one row per analysis well, with the values used, where each
  comes from (FARM, NI file, gw_base, estimated) and the level source.
- `well_results.csv` (target `well_results_csv`): one row per analysis well
  with the metadata, depths and flags of `well_dtw`, the step where the well
  drops out (`dropout_step`), per scenario whether it meets it
  (`in_<scenario id>`) and its scenario group (`scenario_group`, the most
  selective scenario it meets).
- `farm_filling.csv`, `farm_stickup.csv`, `state_levels_log.csv`,
  `state_levels_wells.csv`: see below.

The figures are written to `plots/`: `flowchart.png`,
`sankey_wells.png` (where the wells drop out on the way to the usable
wells), `sankey_scenarios.png` (the same for the criteria of each scenario),
`sankey_combined.png` (preprocessing and scenarios in one diagram; each
usable well is counted once, in the most selective scenario it meets),
`missing_screen_depths.png` (where screen depths are missing, per state),
`dropout_map.png` (one map per step: the wells dropping out there and the
usable wells), `scenario_schematics.png` (the thresholds of each fixed
scenario as arrow spans at a schematic well profile),
`scenario_optimisation.png` (the cells covered by the "Even coverage"
scenario and how its thresholds were fitted),
`method_flowchart.png` (all checking and filtering steps in short words,
with the thresholds from the settings),
one `scenario_<id>.png` per scenario,
`state_attrition.png` (per state: wells lost at each step, usable wells and
wells per scenario), `state_filling.png` (the same chain with the wells
gained by each filling step: ground elevation from gw_base or estimated,
levels from the linked or a nearby gw_base well, screens from gw_base; lost
in red, gained in teal, and how many usable wells need a filled value;
table in `output/state_filling.csv`) and `diagnostics/wells_NN.png` (diagnostic sheets of a
random sample of wells: monthly depths, removed spikes, mean window, mean,
annual low and maximum depth, screen, and the result of each scenario;
sample size and seed in `diagnostic_settings`).

`plots/thresholds/` helps to choose the preprocessing settings from the
data (ranges in `threshold_settings`):

- `recent_window.png`: usable wells for each recent window (3-20 years) and
  minimum number of years with data per season, and how many wells have
  data within the last N years
- `mean_window.png`: how much the mean level changes with the number of most
  recent years behind it, and how many wells have that many years
- `spikes.png`: share of monthly means removed and wells affected for each
  factor of the MAD and minimum deviation, with and without the neighbour
  condition
- `valid_ranges.png`: the implied depth of all measurements with the
  plausibility limits, how often common error codes occur (`candidate_codes`;
  grey ones lie inside the valid range and are kept as levels), and the
  removed values found in the most wells

## Wells: FARM master data, filled from gw_base

The wells analysed are the records of the FARM master data
(`farm_config$file`; column names in `farm_config$columns`, case, umlauts,
spaces and signs do not matter). Each FARM well is linked to the other
sources by state and ID: the state from the state column (codes or names) or
an ID prefix, the IDs with a state prefix such as `HE_`, all signs other than
letters and digits and leading zeros removed (`R/link.R`).

Which ID columns belong together is set per source and state in
`config/id_mapping.csv` (tracked):

| Column | Meaning |
|---|---|
| `source` | `gw_base` (metadata) or `state_levels` (state level series) |
| `state` | state code, or `*` for all states without a row of their own |
| `farm_column` | FARM column with the ID (e.g. `messstellen_id2` for MV) |
| `other_column` | column of the other source (gw_base: `well_id` or another metadata column; state series: `messstellen_id` or `id_alt`) |
| `link` | `id`, or `none` where the wells cannot be linked |
| `note` | why |

NI: the FARM table has only hashed IDs and no coordinates for NI. Its NI
records are therefore replaced by the NI master data
(`cache/check_farm/states_separate/NI_Stammdaten.xlsx`, setting
`farm_config$state_files`): ID `MS_NR`, ground elevation `MS_GOKNN`,
measuring point `MS_MBPNN`, screen `MS_FOK`/`MS_FUK`, coordinates
`MS_UTMRECHTS`/`MS_UTMHOCH` with the zone `MS_UTMZONE`. Whether the screen
values are depths or elevations (m NN) is detected from the order of top and
bottom and reported. The NI wells are then linked by ID like all others.
Further states can be replaced the same way.

Screen depths (`farm_config$screen_checks`, `check_screens()`): FARM screens
given below the measuring point instead of below ground (seen in NI and
other states) are found where top and bottom both differ from the linked
gw_base well by the stick-up (measuring point minus ground elevation, at
least `min_stickup_m`) within `tolerance_m` (0.1 m); the stick-up is
subtracted (`screen_*_from`: "FARM, corrected (measuring point)"). For a
state where this holds for all wells, `mp_states` applies it to every FARM
well with a stick-up, also without gw_base. Screens with the top not above
the bottom (length 0) are dropped, in FARM and in gw_base; gw_base fills
where valid there. `screen_issue` in `well_meta` says what was done;
`output/screen_checks.csv` lists the wells, `screen_checks_per_state.csv`
the numbers per state and issue. The ID check compares the screens after
these checks, so such wells no longer flag their link.

HE coordinates: the FARM table converted the HE Gauss-Krueger coordinates
(DHDN) to UTM without the datum shift, so all HE wells lay about 150 m
north-east of their position (checked against the HE master data of the
state). `farm_config$coord_fixes` (`HE = "dhdn_as_etrs89"`) reads them back
to the DHDN positions and transforms them properly; the log reports the
wells and the median shift. Other states can be checked in
`output/id_check/coordinate_offsets_per_state.csv` (median offset of FARM
against gw_base per state, and how many links point the same way).

### ID check (truth table of the links)

The rules link by ID only. To check the links by hand, the pipeline builds
`id_check_data` (`R/id_check.R`): every rule link between a FARM well and
gw_base or the state series, with independent evidence (distance of the
coordinates, differences of ground elevation and screens), the rule that
made it (identical, after case/signs, state prefix or leading zeros, and
the ID columns), and candidates for unlinked or flagged wells (within
`search_radius_m`, or a similar ID in the same state: same digits, one ID
with something added, one edit apart; similar IDs further than
`max_candidate_distance_m` are left out). Checks: FARM wells with several
matches, IDs matched by several FARM wells, IDs that are equal only after
the normalisation. Settings in `id_check_settings`.

The app goes through them by ID system (state and rule), flagged wells
first, then a random sample; after `sample_per_group` (20) clean ones the
rest of the ID system can be accepted at once (not the flagged ones):

```r
shiny::runApp("scripts/id_check")
```

Each well is one table: the FARM well in the first row, below it the rule
links and candidates of the source chosen on the left. The IDs are compared
character by character with the FARM ID (green the same, red different or
added, a red dot for a missing character), the values green within and red
beyond the limits.

Keys: `Enter`/`Space` confirm, `1`-`9` take an option (a rule link or a
candidate), `X` reject, `N` no match, `S` skip, `U` undo, `A` accept the rest
of the ID system, `B` (or the button "Back to last decision") shows the last
decided well again, each further press one more back: a new decision
replaces the old one, `S` (or "Queue") keeps it and returns to the queue. Every decision is saved at once to the truth table
`config/id_links.csv` (git-ignored, as it holds well IDs): one row per FARM
well, source and linked ID, also for wells without a link, with the status
`auto` (rules, not checked), `confirmed`, `system_checked`,
`linked_manually`, `rejected` or `no_match_confirmed`, the date, a note and
the evidence. The pipeline reads it on every run: where it has a decision,
the decision replaces the rule-based link (`id_check_gw_base`,
`id_check_state_levels` in `well_meta`), elsewhere the rules apply.
A decision keeps the flag and evidence it was made on (`flag_decided`,
`evidence_decided`). When new data change the evidence (e.g. updated gw_base
metadata), decided wells with reasons their decision did not see come back
to the app's queue with a red note, and are listed in
`output/id_check/decisions_with_new_reasons.csv`. Decisions without new
reasons stay. The known causes of flags (HE coordinates apart because of
the missing DHDN datum shift in FARM, screens below the measuring point or
of length 0) are explained in the report for the states; where the
deviation is gone after the correction, the state need not check the row
("Vom Land zu pruefen: nein").

The report for the states is in German (`R/id_report.R`):
`output/id_check/auffaellige_messstellen.csv` (for Excel: semicolons, decimal
comma, UTF-8 with byte order mark), `.xlsx` (with the package writexl) and
`.html` (a table with filters for state, open point and "Vom Land zu
pruefen", a search, sortable columns, values beyond the limits in red,
long texts cut to one line and shown in full on hover). Only the links to
gw_base (the state series are the states' own data). One row per link that
is flagged in the data as delivered (before the corrections of the
pipeline), was flagged at the decision, or is flagged now; so the wells
corrected by the pipeline (e.g. the HE coordinates) are listed too, with
"Vom Land zu pruefen: nein". Columns: state, FARM-ID, gw_base-ID, "Vom Land
zu pruefen", open points, ground elevation and screen top and bottom of
FARM and gw_base with their differences, distance and coordinates of both.
FARM values are those after the corrections (screens, HE coordinates).

`output/id_check/` reports the wells per status, the checks, decisions
that break one-to-one, and the median coordinate offset of FARM against
gw_base per state (a systematic shift in one direction points to a datum or
CRS error, see HE above; also in the app's Checks tab).

Where FARM has no ground elevation, screen top or bottom or coordinates, the
value of the linked gw_base well is used. A ground elevation still missing
is estimated from the FARM measuring point height minus the median stick-up
(measuring point minus ground elevation) of the state's FARM wells with both
values (of Germany where a state has fewer than `stickup_min_pairs`, 10;
`output/farm_stickup.csv`).

`well_meta` has one row per FARM record: `well_id` (the gw_base ID;
`<state>_<FARM ID>` for wells not linked to gw_base), `farm_id`, `state`,
`in_gw_base`, `gwbase_link` (how the link was made, or why not), the values
used (coordinates in EPSG 25832; FARM codes PROJ does not know, such as 0,
are guessed from the coordinates) and per field where the value comes from
(`elev_gs_from`, `screen_top_from`, `screen_bot_from`, `coords_from`: FARM,
gw_base, estimated from measuring point, missing in both, or missing and the
well not linked to gw_base).

### Groundwater levels: three sources by priority

Each FARM well has up to three candidate series, in this order of priority.
Of these, it takes the first that is usable over time (data in the recent
window and every season in at least `min_years_per_season` years); if none
is, the first with at least one level inside `gwl_valid_range`. So an old or
cut-off state series does not win over a gw_base series with recent data.

1. the state level series: the state deliveries, read by the pipeline from
   the delivery folders (`state_levels_config`; `R/state_levels.R`). Size
   and time of every input file are checked on every run, so changed
   deliveries rebuild the series. MENTOR level data are not used
   (`use_mentor = FALSE`; they are also in gw_base), except the BY
   "Nachlieferung" (`use_by_nachlieferung = TRUE`), the only level source of
   most BY FARM wells; the MENTOR master data tables for ground elevations
   and IDs are read. Only the rows of wells that
   can be linked to a FARM well are kept. Text files are read as UTF-8 or,
   if not valid, as Windows-1252. A state whose files cannot be read is left
   out with a warning (no reader yet: SL, ST, SN, TH).
   `output/state_levels_log.csv` lists per state the rows read and kept, the
   wells kept, example IDs as read (to see why wells do not link), notes (e.g. an Excel export at the row limit of a sheet,
   probably cut off) or the error; `output/state_levels_wells.csv` the wells
   of the series. Levels in m a.s.l.; where only a depth was delivered, the
   level is ground elevation minus depth (below ground) or measuring point
   minus depth (below the measuring point, RP and the BW Abstich);
2. the linked gw_base well (`tbl_gwl_raw`);
3. the nearest gw_base well with levels within `neighbour_radius_m` (10 m)
   of the well's coordinates.

`level_sources` (and the columns `level_source`, `level_choice` (whether a
series of higher priority was passed over), `level_id`,
`level_distance_m` of `well_dtw`) tell which series a well uses. The levels
count as the well's own: the depths use its own (filled) ground elevation,
and the monthly means are stored under its `well_id` (`gwl_monthly`). The
gw_base series are checked and averaged on the server, the state series in
R with the same checks.

`plots/farm_filling.png` and `output/farm_filling.csv` show per field and
state where the values come from and which source gives the levels;
`output/well_meta_filled.csv` holds the table.

## Depth to groundwater

`well_dtw` has one row per FARM well, from `well_meta` and its level series.
Table and column names, thresholds and criteria are set in `well_config` in
`_targets.R`.

How the mean depth is calculated:

1. **Checks of single measurements** (on the server for gw_base, in R with
   the same rules for the state series): empty values, levels
   outside `gwl_valid_range` (error codes such as -999) and depths below
   ground outside `dtw_valid_range` (with the filled ground elevation) are
   left out and counted per well
   (`n_obs_empty`, `n_obs_out_of_range`, `n_obs_implausible_dtw`).
2. **Monthly means** of the valid measurements, so dense logger periods do
   not outweigh monthly manual readings.
3. **Recent window**: the last `recent_years` (10) years up to the current
   month (`reference_date`, NULL: today).
4. **Spikes**: monthly means further than `max(spike_mad * MAD,
   spike_min_dev)` from the well's median in the recent window are removed
   (`n_months_spike`). With `spike_neighbours` (default) only if they lie
   that far from both neighbouring months too: single outliers are removed,
   real events lasting some months (wet winters, droughts) stay.
5. **Mean window**: the `window_years` (5) most recent calendar years with
   data in the recent window, not necessarily consecutive, so the mean
   focuses on the latest data. `gwl_mean` is the mean of their monthly means;
   `gwl_mean_seasonal` averages each calendar month first and then the 12
   months, so a season with more gaps does not bias it (only when all 12
   calendar months have data).
6. **Depth below ground**: `dtw_mean = elev_gs - gwl_mean` (and
   `dtw_mean_seasonal`); `dtw_shallowest` and `dtw_deepest` from the highest
   and lowest monthly mean. Only wells with `elev_gs` get a depth.

How reliable the mean is: `min_years_per_season` (in how many years of the
recent window the season with the fewest years has data), `seasons`,
`coverage_recent` (share of the recent window's months with data),
`max_gap_months`, and `first_year_window`/`last_year_window`/
`n_years_window` (the years behind the mean).

`usable` is TRUE for wells with a depth, screen depths, valid data in the
recent window and each season (DJF, MAM, JJA, SON) with data in at least
`min_years_per_season` (5) of its years.
`water_table_vs_screen` tells whether the mean water table is above, within
or below the screen, and `flags` lists the problems found.

`well_availability` counts the wells left after each criterion, `gwl_checks`
the measurements removed by the checks.

The gw_base levels (`tbl_gwl_raw`) carry no well ID but the key `well_pk`,
one number per well, which is also in the metadata table (`tbl_meta_well`).
Every query of the levels joins the two on the server (`gwl_key` in
`well_config`, `gwl_source_sql()`), so the levels get the well ID
(`well_id`, with the state prefix) the rest of the pipeline links by. With
`gwl_key = NULL` the level table is read with its own `gwl_id` column.

Steps 1-2 run in SQL Server for the gw_base series (one scan of the table)
and in R for the state series, steps 3-5 in an in-memory DuckDB.

## Scenarios

The scenarios (`scenarios_fixed` and the optimised one in `_targets.R`)
select usable wells with shallow groundwater, where substances from the
surface show up with a short delay. Each applies five criteria, in m below
ground surface, in this order:

1. mean depth to groundwater between `dtw_mean_min` and `dtw_mean_max`
2. maximum depth to groundwater (deepest monthly mean of the mean window)
   less than `dtw_max`
3. screen position: the top by `screen_rule` (`below` = 0 to
   `top_below_max` m below the mean water table; `spans` = above it, so the
   screen reaches across the water table; `none` = no rule for the top),
   and where given the bottom `bot_below_min` to `bot_below_max` m below the
   mean water table
4. not falling dry: the screen bottom is deeper than the typical annual low
   (`dtw_annual_low` = ground surface minus the lowest monthly mean level of
   each year of the mean window, averaged over the years)
5. screen length from `screen_length_min` (where given) up to
   `screen_length_max`

Empty values (NA) mean no limit.

| Scenario | Mean depth | Max depth | Screen top | Screen bottom | Length |
|---|---|---|---|---|---|
| National (2020) | 1-5 m | < 10 m | 0-3 m below the water table | <= 4 m below the water table | 1-4 m |
| FARM tolerant | 1-5 m | < 10 m | 0-3 m below the water table | - | <= 4 m |
| EU (EFSA 2023) | 1-5 m | < 10 m | - | 1-2 m below the water table | 1-2 m |
| FARM strict | 1-5 m | < 10 m | 0-2 m below the water table | - | <= 2 m |
| Very shallow | 0.5-3 m | < 5 m | 0-1 m below the water table | - | <= 2 m |
| Screen at the water table | 1-5 m | < 10 m | above the water table | - | <= 3 m |
| Even coverage | fitted | fitted | fitted | - | fitted |

In all scenarios the screen bottom must be deeper than the annual low. The
table is in the order of the plots; `scenario_schematics.png` draws each
fixed scenario at a schematic well.

"Even coverage" is fitted to the data (`coverage_settings`) so its wells
are spread across all of Germany, also the south with its deeper
groundwater, while staying as shallow and strict as possible. Germany is
divided into cells of `cell_km` (50 km); of all threshold combinations on the
grids (mean depth limit 1-15 m, maximum depth = limit + 1-8 m, screen top
1-5 m below the water table, screen length 1-6 m) whose wells cover at least
`keep_share` (80 %) of the cells the loosest combination covers, the
strictest one wins: each threshold is scaled from 0 (strictest) to 1
(loosest) on its grid and the weighted sum (`weights`, default 1 each) is
the smallest. A higher `keep_share` covers more cells, mostly in the south,
with looser thresholds. `scenario_optimisation.png` maps the covered cells
and shows for each threshold how many cells a stricter or looser value
would cover.

Each scenario figure shows the selected wells on a map of Germany, their
number with the wells left after each criterion, and the distribution of
the four properties by depth, depth downwards (usable wells in grey,
selected wells in colour). The curves are in proportion to the number of
wells (`distribution_scale` in `plot_config`: "sqrt", the default, the
square root of it, so small scenarios stay visible; "count" linear; "own"
each curve to its own maximum). With "sqrt" and "count" the selected wells,
a subset, lie inside the grey curve everywhere. The
flow chart shows the steps from the metadata to the usable wells and, per
scenario, its five criteria with the wells left after each. The Sankey
diagrams show the same as flows: the band is the number of wells left, the
branches the wells dropped at each step. Flow chart and Sankey diagrams are
drawn with plain ggplot2 (no extension package). The figures are sized for
normal screens (11 inches wide). Font (Noto Sans Display, downloaded from Google Fonts if
missing), colours and captions follow the agriculture_crops plots; the
settings are in `plot_config`.

Coordinates: the columns are found by name (x/y, rw/hw, lon/lat, ...) and
their coordinate system is guessed from the value ranges per well (WGS84,
UTM 32/33 with zone prefix, Gauss-Krüger, plain UTM taken as zone 32). Set
`x`, `y` and `crs` in `well_config` if this goes wrong; the guess is
reported when the pipeline runs.

Borders: the Natural Earth state borders are downloaded once into
`cache/naturalearth/`. Where the download is blocked (proxy), put
`ne_10m_admin_1_states_provinces.zip` from naturalearthdata.com there by
hand, or copy the unpacked shapefile (`ne_10m_admin_1_states_provinces.*`)
from another project's cache; until then the maps show the country outline
from rnaturalearthdata.

## When the data are read again

The database changes outside the pipeline, so on every run it reads the
catalogue (row counts of the tables) and a checksum of the gw_base metadata
columns used. The queries rerun when:

- rows are added or deleted (row counts),
- values in the gw_base metadata change (checksum over well ID, ground
  elevation, screen depths and coordinates): the metadata query reruns,
- the FARM file, a separate state master data file (NI), the ID mapping, the
  decisions of the ID check or
  a file of the state deliveries changes
  (size and time of the delivery files are checked on every run),
- the analysis wells or their (filled) ground elevations change: the level
  queries rerun, as they read only these wells and check the depth below
  ground,
- the settings they use change (`query_spec`, `threshold_query_settings`),
- a new month starts, as the recent window moves on: the target
  `reference_month` is checked on every run and changes only then (fix the
  window with `reference_date` in `well_config`).

Corrected levels in `tbl_gwl_raw` with the same number of rows are read at
the next new month at the latest; to read them at once, run
`targets::tar_invalidate(starts_with("gwl_"))` before `tar_make()`.

## How it works

`R/db.R` connects through ODBC with a connection pool (pool package), so all
targets of a run share their connections. The catalogue queries (`R/catalog.R`) read
only SQL Server's catalogue views, so no table is scanned. The groundwater
levels (`R/wells.R`) are checked and averaged per month on the server, so
only the monthly means of the window come back; DuckDB does the rest. The
level queries need the analysis wells and their ground elevations, which
may come from FARM: `db_query_wells()` (`R/db.R`) writes them to a temporary
table `#well_elev` on the connection the query runs on (tempdb, no rights
beyond reading needed) and drops it afterwards. Results come back
as tibbles for dplyr.

## Source check (temporary)

Compares the well metadata of gw_base with three other sources and these
among each other, kept apart from the rest (targets `check_*`,
`R/source_check.R`, settings in `check_settings`), to be removed when done:
the analysis does not need it (the shared reading and linking functions are
in `R/link.R`). Needs the package readxl.

- Inputs in `cache/`: `check_farm/stammdaten_geo.csv` (FARM),
  `check_meer/FARM_*_hoehe_abweichung.*` (meer, with a DEM elevation) and
  `check_original-laender/*Stammdaten*` (original data of the states).
  Separator, decimal comma and encoding (UTF-8 or Windows-1252) are
  detected; all values are read as text first, so IDs keep their leading
  zeros.
- Columns: `check_settings$mapping` names, per source, the ID column and the
  columns of ground elevation, measuring point, screen top and bottom (a
  field left out is not compared; entries such as `laender_ST` apply to one
  state's file). Case, umlauts, spaces and signs in the names do not matter.
  `output/source_check/column_mapping.csv` shows which column was found.
- IDs: the wells of all sources are linked by state and ID. A state prefix
  (`HE_`, `HE-`), all signs other than letters and digits (spaces, `-`,
  `/`, `.`) and leading zeros are removed first: `HE_00001000`, `00001000`
  and `1000` (in Hessen) are the same well. `id_examples.csv` lists per
  source and state IDs found only in the source or only in gw_base, as
  written and as compared, to see why IDs do not match. The state comes from the file name, a state column (codes
  or names, also within longer names such as "Freie und Hansestadt Hamburg";
  values not recognised are reported as a warning) or the ID prefix. As a
  check, every gw_base column with text or whole numbers is also tried
  (`id_matching.csv`). If the mapped ID links less than half of a file's
  wells and another column clearly more, that column is used (`id_auto`,
  noted in `id_pairs.csv`); a column can also be set per file in
  `id_pairs`. For the distances between the coordinates of linked wells
  (`id_pairs.csv`, `check_meer`), EPSG codes that PROJ does not know (such
  as 0) count as missing, and the CRS is guessed from the coordinates.
- Do the IDs match? `plots/source_check/id_overlap.png` shows per pair of
  sources and state the wells in both, only in the left and only in the
  right source (`id_overlap.csv`); `id_overlap_meer.png` the share of the
  meer wells found in gw_base, FARM and the state data.
- The wells of the meer files: target `check_meer` (`tar_read(check_meer)`,
  also `meer_wells.csv`) has one row per meer well with the IDs, the values
  of gw_base, meer, FARM, the states and the meer DEM side by side
  (`elev_gs_farm`, ...), the differences to gw_base
  (`elev_gs_farm_minus_gw_base`, ...) and the distances of the coordinates
  to gw_base. `meer_differences.png` shows per field, source and state how
  many meer wells differ from the state data (the reference,
  `meer_reference`, since gw_base does not contain all wells) by how much,
  `meer_map.png` where (ground elevation), `meer_large_differences.csv` the
  differences above `report_threshold_m`. Target `check_meer_elevation`
  (written by target `check_meer_elevation_csv` to
  `output/source_check/meer_elevation.csv`): the meer wells with the ground elevation and
  measuring point of every source side by side and the difference between
  every pair of sources (`elev_gs_farm_minus_gw_base`,
  `elev_gs_dem_minus_meer`, ...). `values.csv` has the values of all wells of all
  sources side by side.

## Decision records

The decisions behind the data and methods (wells and linking, level checks,
windows, spikes, usable wells, scenarios, workflow) are recorded in
`docs/adr/`, one file per decision, in the same format as in the other
projects. They are kept locally and not in the repository (git-ignored).
Flow charts of the methods (Mermaid, for Quarto)
are in [`docs/diagrams/`](docs/diagrams/README.md).

## Planned

- NI: keep only the wells owned by the state (the column and rule of the
  filter in the NI master data are still to be determined).
- Estimated screens from the final depth, flagged as estimated: FARM has a
  column `endteufe__m_u__ansatzpunkt_` (screen depths are missing for most
  wells in BY, BW and ST).
- ID check: comparing the level series of linked wells as further evidence
  (identical series), not part of the app yet.
- BY linked to gw_base through the BDE table (Objektkennzahl to LGD number),
  instead of the MENTOR "Nachlieferung".
- A complete MV level export (the Excel file stops at the row limit).
- Umlauts written out in IDs before the normalisation (an invented example: `Mäh01` becomes `MH01`).
