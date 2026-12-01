# FARM master data, filled from gw_base ----------------------------------------------
#
# The wells analysed are those of the FARM master data (farm_config$file).
# Where FARM has no ground elevation, screen top or bottom or coordinates,
# the value of the same well in gw_base (tbl_meta_well) is used;
# where the ground elevation is still missing, it is estimated from the
# measuring point height minus the median stick-up of the state. The wells
# are linked to the other sources by state and ID (state_id_key()), with the
# ID columns of the mapping table (config/id_mapping.csv, read_id_mapping()).
# The groundwater levels: see R/levels.R.

# The ID mapping table: per source (gw_base, state_levels) and state (or "*"
# for all states without a row of their own) the FARM column with the ID
# (farm_column), the column of the other source (other_column), and whether
# the wells can be linked at all (link: "id" or "none"), with a note.
read_id_mapping <- function(path) {
  m <- utils::read.csv(path, colClasses = "character", na.strings = c("", "NA"), strip.white = TRUE)
  need <- c("source", "state", "farm_column", "other_column", "link")
  missing <- setdiff(need, names(m))
  if (length(missing) > 0) {
    stop("ID mapping ", path, ": columns missing: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  m <- tibble::as_tibble(m)
  m$link <- tolower(m$link)
  if (!all(m$link %in% c("id", "none"))) {
    stop("ID mapping ", path, ": link must be \"id\" or \"none\".", call. = FALSE)
  }
  for (s in unique(m$source)) {
    if (sum(m$source == s & m$state == "*") != 1) {
      stop("ID mapping ", path, ": source ", s, " needs exactly one row with state \"*\".", call. = FALSE)
    }
  }
  if (!"note" %in% names(m)) m$note <- NA_character_
  m
}

# The mapping row of `source` for each state in `states` (the state's own
# row, else the row "*").
id_mapping_for <- function(mapping, source, states) {
  m <- mapping[mapping$source == source, ]
  if (nrow(m) == 0) stop("ID mapping: no rows for source ", source, call. = FALSE)
  row <- match(states, m$state)
  row[is.na(row)] <- match("*", m$state)
  m[row, ]
}

# column of the FARM table holding the IDs of a FARM column
farm_id_field <- function(column) paste0("id_", norm_name(column))

# The FARM table: the columns of farm_config$columns and every FARM ID column
# named in the mapping (names as in the file; case, umlauts, spaces and signs
# do not matter), numbers parsed. State from the state column (codes or
# names) or the ID prefix.
read_farm_meta <- function(path, config, mapping) {
  d <- read_table_file(path)
  id_columns <- unique(stats::na.omit(c(config$columns$id, mapping$farm_column)))
  map <- c(unlist(config$columns), stats::setNames(id_columns, farm_id_field(id_columns)))
  map <- map[!duplicated(names(map))]
  found <- match(norm_name(map), norm_name(names(d)))
  if (is.na(found[names(map) == "id"])) {
    stop("FARM: ID column ", map[["id"]], " not found in ", path, ". Columns: ",
         paste(names(d), collapse = ", "), call. = FALSE)
  }
  if (any(is.na(found))) {
    warning("FARM: columns not found in ", basename(path), ": ",
            paste(unique(map[is.na(found)]), collapse = ", "), call. = FALSE)
  }
  column <- function(field) {
    i <- found[names(map) == field]
    if (length(i) == 0 || is.na(i)) return(rep(NA_character_, nrow(d)))
    x <- trimws(as.character(d[[i]]))
    ifelse(nzchar(x), x, NA_character_)
  }
  state_raw <- column("state")
  unknown <- unique(state_raw[!is.na(state_raw) & is.na(norm_state(state_raw))])
  if (length(unknown) > 0) {
    warning("FARM: state values not recognised: ", paste(utils::head(unknown, 10), collapse = ", "),
            call. = FALSE)
  }
  id <- column("id")
  out <- tibble::tibble(
    farm_row = seq_len(nrow(d)),
    farm_id = id,
    state = dplyr::coalesce(norm_state(state_raw), state_from_id(id)),
    elev_gs = parse_num(column("elev_gs")),
    elev_mp = parse_num(column("elev_mp")),
    screen_top = parse_num(column("screen_top")),
    screen_bot = parse_num(column("screen_bot")),
    x = parse_num(column("x")),
    y = parse_num(column("y")),
    epsg = gsub("[^0-9]", "", column("epsg"))
  )
  for (f in farm_id_field(id_columns)) out[[f]] <- column(f)
  out
}

# Replaces the records of single states in the FARM table by a separate
# master data file of that state (farm_config$state_files: per state the
# file and its columns, names as in the file). Used where the FARM table
# lacks the IDs or coordinates, e.g. NI (hashed IDs, no coordinates). The ID
# of the state file goes into every FARM ID column, so the mapping links it
# like any other FARM ID. Coordinates: UTM, the zone from `utm_zone` (EPSG
# 25832/25833), else guessed. Screens: `screen_reference` "below ground",
# "m NN" (converted with the ground elevation) or "auto" (m NN if the screen
# top lies mostly above the screen bottom).
replace_farm_states <- function(farm, state_files, paths) {
  if (length(state_files) == 0) return(farm)
  id_fields <- grep("^id_", names(farm), value = TRUE)
  for (st in names(state_files)) {
    cfg <- state_files[[st]]
    path <- paths[[match(st, names(state_files))]] # by position: file targets may lose names
    d <- read_table_file(path)
    cols <- unlist(cfg$columns)
    found <- match(norm_name(cols), norm_name(names(d)))
    if (is.na(found[names(cols) == "id"])) {
      stop("FARM ", st, ": ID column ", cols[["id"]], " not found in ", path, ". Columns: ",
           paste(names(d), collapse = ", "), call. = FALSE)
    }
    if (any(is.na(found))) {
      warning("FARM ", st, ": columns not found in ", basename(path), ": ",
              paste(cols[is.na(found)], collapse = ", "), call. = FALSE)
    }
    column <- function(field) {
      i <- found[names(cols) == field]
      if (length(i) == 0 || is.na(i)) return(rep(NA_character_, nrow(d)))
      x <- trimws(as.character(d[[i]]))
      ifelse(nzchar(x), x, NA_character_)
    }
    id <- column("id")
    elev_gs <- parse_num(column("elev_gs"))
    top <- parse_num(column("screen_top"))
    bot <- parse_num(column("screen_bot"))
    reference <- cfg$screen_reference %||% "auto"
    if (reference == "auto") {
      # depths: top < bottom; elevations: top > bottom
      reference <- if (isTRUE(stats::median(top - bot, na.rm = TRUE) > 0)) "m NN" else "below ground"
      message("FARM ", st, ": screen depths read as ", reference, " (from the order of top and bottom).")
    }
    if (reference == "m NN") {
      top <- elev_gs - top
      bot <- elev_gs - bot
    }
    zone <- suppressWarnings(as.integer(parse_num(column("utm_zone"))))
    epsg <- ifelse(zone %in% c(32L, 33L), paste0("258", zone), NA_character_)
    new <- tibble::tibble(
      farm_row = max(c(0L, farm$farm_row)) + seq_len(nrow(d)),
      farm_id = id,
      state = st,
      elev_gs = elev_gs,
      elev_mp = parse_num(column("elev_mp")),
      screen_top = top,
      screen_bot = bot,
      x = parse_num(column("x")),
      y = parse_num(column("y")),
      epsg = epsg
    )
    for (f in id_fields) new[[f]] <- id
    new <- dplyr::filter(new, !is.na(farm_id))
    dup <- unique(new$farm_id[duplicated(new$farm_id)])
    if (length(dup) > 0) {
      warning("FARM ", st, ": ", length(dup), " duplicate IDs in ", basename(path), ", first record used: ",
              paste(utils::head(dup, 5), collapse = ", "), call. = FALSE)
      new <- new[!duplicated(new$farm_id), ]
    }
    old <- farm$state %in% st
    message("FARM ", st, ": ", sum(old), " records of the FARM table replaced by ", nrow(new),
            " from ", basename(path), ".")
    farm <- dplyr::bind_rows(farm[!old, ], new)
  }
  farm
}

# Corrects known errors in the FARM coordinates per state
# (farm_config$coord_fixes, e.g. list(HE = "dhdn_as_etrs89")). The
# coordinates are returned in EPSG 25832.
#   dhdn_as_etrs89  the coordinates were made from DHDN positions (Gauss-
#                   Krueger) as if they were ETRS89, without the datum shift
#                   (about 150 m in Hessen): they are read back to those
#                   positions and transformed properly from DHDN to ETRS89.
fix_farm_coords <- function(farm, fixes) {
  # the coordinates as delivered, for the report of the corrections
  # (names(): $ on a missing tibble column warns)
  if (!"x_orig" %in% names(farm)) {
    farm$x_orig <- farm$x
    farm$y_orig <- farm$y
    farm$epsg_orig <- farm$epsg
  }
  if (length(fixes) == 0) return(farm)
  for (st in names(fixes)) {
    rows <- which(farm$state %in% st & !is.na(farm$x) & !is.na(farm$y))
    if (length(rows) == 0) next
    fix <- fixes[[st]]
    if (!identical(fix, "dhdn_as_etrs89")) {
      stop("farm_config$coord_fixes: unknown fix \"", fix, "\" for ", st, call. = FALSE)
    }
    xy <- coords_to_25832(farm$x[rows], farm$y[rows], farm$epsg[rows])
    ok <- !is.na(xy$x) & !is.na(xy$y)
    fixed <- undo_dhdn_as_etrs89(xy$x[ok], xy$y[ok])
    farm$x[rows[ok]] <- fixed[, 1]
    farm$y[rows[ok]] <- fixed[, 2]
    farm$epsg[rows[ok]] <- "25832"
    shift <- stats::median(sqrt((fixed[, 1] - xy$x[ok])^2 + (fixed[, 2] - xy$y[ok])^2))
    message("FARM ", st, ": coordinates of ", sum(ok), " wells corrected (", fix, "), median shift ",
            round(shift), " m.")
  }
  farm
}

# EPSG 25832 coordinates that were made from DHDN longitude/latitude as if
# it were ETRS89: back to longitude/latitude (GRS80), taken as DHDN (EPSG
# 4314) and transformed to EPSG 25832. Returns a matrix x, y.
undo_dhdn_as_etrs89 <- function(x, y) {
  pts <- sf::st_as_sf(data.frame(x = x, y = y), coords = c("x", "y"), crs = 25832)
  ll <- sf::st_coordinates(sf::st_transform(pts, 4258))
  dhdn <- sf::st_as_sf(data.frame(lon = ll[, 1], lat = ll[, 2]), coords = c("lon", "lat"), crs = 4314)
  sf::st_coordinates(sf::st_transform(dhdn, 25832))
}

# Screen depths checked before they are used (farm_config$screen_checks):
#   - FARM screens given below the measuring point instead of below ground:
#     both top and bottom differ from gw_base by the stick-up (measuring
#     point minus ground elevation, at least min_stickup_m) within
#     tolerance_m; the stick-up is subtracted. In the states of mp_states for
#     every FARM well with a stick-up, also without gw_base.
#   - top not above the bottom (length 0, or top below bottom), in FARM or in
#     gw_base: both values of that source are dropped (then gw_base fills,
#     where valid there).
# Returns the screens of both sources after the checks and per well the
# issues found ("" if none).
check_screens <- function(farm_top, farm_bot, gw_top, gw_bot, stickup, state, cfg = list()) {
  tol <- cfg$tolerance_m %||% 0.1
  min_su <- cfg$min_stickup_m %||% 0.1
  issue <- rep("", length(farm_top))
  add <- function(rows, text) issue[rows] <<- ifelse(issue[rows] == "", text, paste(issue[rows], text, sep = "; "))
  su_ok <- !is.na(stickup) & stickup >= min_su
  dt <- farm_top - gw_top
  db <- farm_bot - gw_bot
  mp_well <- su_ok & !is.na(dt) & !is.na(db) & abs(dt - stickup) <= tol & abs(db - stickup) <= tol
  mp_state <- !mp_well & su_ok & state %in% (cfg$mp_states %||% character(0)) &
    (!is.na(farm_top) | !is.na(farm_bot))
  fix <- mp_well | mp_state
  farm_top[fix] <- farm_top[fix] - stickup[fix]
  farm_bot[fix] <- farm_bot[fix] - stickup[fix]
  add(which(mp_well), "FARM screens below measuring point (as gw_base minus stick-up): stick-up subtracted")
  add(which(mp_state), "FARM screens below measuring point (state setting): stick-up subtracted")
  invalid <- function(top, bot) !is.na(top) & !is.na(bot) & top >= bot
  bad_farm <- invalid(farm_top, farm_bot)
  add(which(bad_farm & farm_top == farm_bot), "FARM screen length 0: dropped")
  add(which(bad_farm & farm_top > farm_bot), "FARM screen top below bottom: dropped")
  farm_top[bad_farm] <- NA_real_
  farm_bot[bad_farm] <- NA_real_
  bad_gw <- invalid(gw_top, gw_bot)
  add(which(bad_gw & gw_top == gw_bot), "gw_base screen length 0: dropped")
  add(which(bad_gw & gw_top > gw_bot), "gw_base screen top below bottom: dropped")
  gw_top[bad_gw] <- NA_real_
  gw_bot[bad_gw] <- NA_real_
  list(farm_top = farm_top, farm_bot = farm_bot, gw_top = gw_top, gw_bot = gw_bot,
       mp_fixed = fix, issue = issue)
}

# Wells with a screen issue (output/screen_checks.csv) and the number per
# state and issue (output/screen_checks_per_state.csv). Returns the paths.
write_screen_checks <- function(meta) {
  wells <- meta |>
    dplyr::filter(screen_issue != "") |>
    dplyr::select(state, well_id, farm_id, screen_issue, screen_top, screen_bot, screen_top_from,
                  screen_bot_from, elev_gs, elev_mp) |>
    dplyr::arrange(state, screen_issue, farm_id)
  issues <- strsplit(wells$screen_issue, "; ", fixed = TRUE)
  per_state <- tibble::tibble(state = rep(wells$state, lengths(issues)), screen_issue = unlist(issues)) |>
    dplyr::count(state, screen_issue, name = "wells") |>
    dplyr::arrange(state, dplyr::desc(wells))
  c(
    write_csv_file(wells, file.path("output", "screen_checks.csv")),
    write_csv_file(per_state, file.path("output", "screen_checks_per_state.csv"))
  )
}

# The key of each FARM record for `source` ("state ID" with the FARM column
# of the mapping; NA where the mapping says "none" or the ID is empty), and
# the mapping rows used.
farm_link_keys <- function(farm, mapping, source) {
  m <- id_mapping_for(mapping, source, farm$state)
  ids <- rep(NA_character_, nrow(farm))
  for (col in unique(stats::na.omit(m$farm_column))) {
    rows <- which(m$farm_column %in% col & m$link == "id")
    f <- farm_id_field(col)
    if (length(rows) > 0 && f %in% names(farm)) ids[rows] <- farm[[f]][rows]
  }
  list(key = state_id_key(farm$state, ids), ids = ids, mapping = m)
}

# The analysis table: one row per FARM record. Values from FARM where given,
# else from the linked gw_base well; a ground elevation still missing is
# estimated from the measuring point (estimate_elev_from_mp()). Columns:
#   well_id   gw_base well ID; for FARM wells not linked to gw_base
#             "<state>_<FARM ID>"
#   farm_id, state, in_gw_base, gwbase_link (how the link was made, or why
#             not), state_levels_key (key for the state level series)
#   elev_gs, elev_mp (FARM only), screen_top, screen_bot, x, y (EPSG 25832)
#   <field>_from, coords_from: "FARM", "gw_base", "estimated from measuring
#             point" (elev_gs only), "missing in both", "missing, not in
#             gw_base"
#   coords_epsg_from: how the FARM coordinates were transformed
#   id_check_gw_base, id_check_state_levels: status of the link in the ID
#             check's truth table (`id_links`, read_id_links(); "auto": by the
#             rules, not checked)
# `gwbase`: fetch_well_meta() (coordinates in EPSG `crs`; NULL: guessed),
# with the gw_base ID columns of the mapping. Where the truth table has a
# decision, it replaces the rule-based link (R/id_check.R).
fill_farm_meta <- function(farm, gwbase, mapping, crs = NULL, stickup_min_pairs = 10, id_links = NULL,
                           screen_checks = list()) {
  gw_xy <- coords_to_25832(gwbase$x, gwbase$y, crs %||% NA)
  gwbase$x <- gw_xy$x
  gwbase$y <- gw_xy$y
  gwbase$gw_state <- state_from_id(gwbase$well_id)

  links <- farm_link_keys(farm, mapping, "gw_base")
  farm$key <- links$key
  # without a state: by the ID alone, where it is unique in the gw_base column
  m <- links$mapping
  gw_row <- rep(NA_integer_, nrow(farm))
  for (col in unique(stats::na.omit(m$other_column[m$link == "id"]))) {
    if (!col %in% names(gwbase)) {
      stop("ID mapping: gw_base column ", col, " is not in the metadata query.", call. = FALSE)
    }
    gw_key <- state_id_key(gwbase$gw_state, gwbase[[col]])
    rows <- which(m$other_column %in% col & m$link == "id")
    gw_row[rows] <- match(farm$key[rows], gw_key)
    id_only <- norm_id(gwbase[[col]])
    unique_ids <- id_only[!is.na(id_only) & !id_only %in% id_only[duplicated(id_only)]]
    no_state <- rows[is.na(farm$state[rows])]
    farm_ids <- norm_id(links$ids[no_state])
    hit <- farm_ids %in% unique_ids
    gw_row[no_state[hit]] <- match(farm_ids[hit], id_only)
  }
  # decisions of the ID check
  id_check <- rep("auto", nrow(farm))
  if (!is.null(id_links) && nrow(id_links) > 0) {
    d <- id_link_decisions(farm, id_links, "gw_base")
    rule_other <- as.character(gwbase$well_id[gw_row])
    rej <- !is.na(gw_row) & paste(farm$state, farm$farm_id, rule_other, sep = "\r") %in%
      paste(d$rejected$state, d$rejected$farm_id, d$rejected$other_id, sep = "\r")
    gw_row[rej | d$no_match] <- NA_integer_
    id_check[rej] <- "rejected"
    id_check[d$no_match] <- "no_match_confirmed"
    has <- !is.na(d$accepted)
    gw_row[has] <- match(d$accepted[has], as.character(gwbase$well_id))
    id_check[has] <- d$accepted_status[has]
    lost <- has & is.na(gw_row)
    if (any(lost)) {
      warning("ID links: ", sum(lost), " accepted gw_base IDs not found in the metadata, e.g. ",
              paste(utils::head(d$accepted[lost], 3), collapse = ", "), call. = FALSE)
    }
  }
  gw <- gwbase[gw_row, ]
  linked <- !is.na(gw_row)
  # screens: below the measuring point corrected, length 0 dropped
  stickup <- farm$elev_mp - dplyr::coalesce(farm$elev_gs, gw$elev_gs)
  sc <- check_screens(farm$screen_top, farm$screen_bot, gw$screen_top, gw$screen_bot, stickup, farm$state,
                      screen_checks)
  farm$screen_top <- sc$farm_top
  farm$screen_bot <- sc$farm_bot
  gw$screen_top <- sc$gw_top
  gw$screen_bot <- sc$gw_bot
  source_of <- function(farm_value, gw_value, farm_fixed = FALSE) {
    dplyr::case_when(
      !is.na(farm_value) & farm_fixed ~ "FARM, corrected (measuring point)",
      !is.na(farm_value) ~ "FARM",
      !is.na(gw_value) ~ "gw_base",
      linked ~ "missing in both",
      .default = "missing, not in gw_base"
    )
  }
  farm_xy <- coords_to_25832(farm$x, farm$y, farm$epsg)
  sl <- farm_state_levels_keys(farm, mapping, id_links)
  out <- tibble::tibble(
    well_id = dplyr::coalesce(gw$well_id, paste0(dplyr::coalesce(farm$state, "unknown"), "_", farm$farm_id)),
    farm_id = farm$farm_id,
    state = farm$state,
    in_gw_base = linked,
    gwbase_link = dplyr::case_when(
      linked & id_check %in% id_accept_status ~ paste0("ID check (", id_check, ")"),
      id_check == "no_match_confirmed" ~ "none (ID check: no match)",
      id_check == "rejected" ~ "none (ID check: rule link rejected)",
      linked ~ paste0("ID (", m$farm_column, " = ", m$other_column, ")"),
      m$link == "none" ~ paste0("none (mapping: ", dplyr::coalesce(m$note, "not linkable"), ")"),
      .default = "ID not found in gw_base"
    ),
    state_levels_key = sl$key,
    elev_gs = dplyr::coalesce(farm$elev_gs, gw$elev_gs),
    elev_mp = farm$elev_mp,
    screen_top = dplyr::coalesce(farm$screen_top, gw$screen_top),
    screen_bot = dplyr::coalesce(farm$screen_bot, gw$screen_bot),
    x = dplyr::coalesce(farm_xy$x, gw$x),
    y = dplyr::coalesce(farm_xy$y, gw$y),
    elev_gs_from = source_of(farm$elev_gs, gw$elev_gs),
    screen_top_from = source_of(farm$screen_top, gw$screen_top, sc$mp_fixed),
    screen_bot_from = source_of(farm$screen_bot, gw$screen_bot, sc$mp_fixed),
    coords_from = source_of(farm_xy$x, gw$x),
    coords_epsg_from = farm_xy$from,
    screen_issue = sc$issue,
    id_check_gw_base = id_check,
    id_check_state_levels = sl$status
  )
  out <- dplyr::filter(out, !is.na(farm_id))
  estimate_elev_from_mp(out, stickup_min_pairs)
}

# Stick-up (measuring point height minus ground elevation) per state, from
# the FARM wells with both values in FARM: median and number of wells; the
# row "Germany" for all.
farm_stickup <- function(meta) {
  pairs <- dplyr::filter(meta, elev_gs_from == "FARM", !is.na(elev_mp)) |>
    dplyr::mutate(stickup = elev_mp - elev_gs)
  dplyr::bind_rows(
    dplyr::summarise(pairs, stickup_m = stats::median(stickup), n_wells = dplyr::n(), .by = state),
    tibble::tibble(state = "Germany", stickup_m = stats::median(pairs$stickup), n_wells = nrow(pairs))
  )
}

# Where the ground elevation is still missing and FARM has the measuring
# point height: elevation = measuring point - median stick-up of the state
# (of Germany where the state has fewer than `min_pairs` wells with both
# values). elev_gs_from "estimated from measuring point", elev_gs_stickup the
# stick-up used.
estimate_elev_from_mp <- function(meta, min_pairs = 10) {
  stick <- farm_stickup(meta)
  germany <- stick$stickup_m[stick$state == "Germany"]
  by_state <- dplyr::filter(stick, state != "Germany", n_wells >= min_pairs)
  used <- dplyr::coalesce(by_state$stickup_m[match(meta$state, by_state$state)], germany)
  est <- is.na(meta$elev_gs) & !is.na(meta$elev_mp) & !is.na(used)
  meta$elev_gs_stickup <- ifelse(est, used, NA_real_)
  meta$elev_gs[est] <- meta$elev_mp[est] - used[est]
  meta$elev_gs_from[est] <- "estimated from measuring point"
  meta
}

# Outputs -------------------------------------------------------------------------------

# Where a value comes from (fields) and which series gives the levels
# (levels): colours of the filling figure. The neighbour class is named
# after the radius (level_candidates()).
farm_fill_colours <- function(sources = character(0)) {
  neighbour <- unique(grep("within", sources, value = TRUE))
  c(
    "FARM" = "#2E86AB", "FARM, corrected (measuring point)" = "#7FB7D6", "gw_base" = "#F0A202",
    "estimated from measuring point" = "#6A4C93",
    "missing in both" = "#E4572E", "missing, not in gw_base" = "#A6A6A6",
    "state data" = "#1B998B", stats::setNames(rep("#B5446E", length(neighbour)), neighbour),
    "none" = "#D4D4D4"
  )
}
farm_field_labels <- c(
  elev_gs = "Ground elevation", screen_top = "Screen top", screen_bot = "Screen bottom",
  coords = "Coordinates", levels = "Groundwater levels"
)

# Per field and state (and Germany): the FARM wells by where the value comes
# from; for the levels, by the source of the level series.
summarise_farm_filling <- function(meta) {
  meta <- dplyr::mutate(meta, state = dplyr::coalesce(state, "unknown"), levels_from = level_source)
  long <- tidyr::pivot_longer(
    meta,
    c(elev_gs_from, screen_top_from, screen_bot_from, coords_from, levels_from),
    names_to = "field", values_to = "from"
  ) |>
    dplyr::mutate(field = sub("_from$", "", field))
  dplyr::bind_rows(long, dplyr::mutate(long, state = "Germany")) |>
    dplyr::count(state, field, from) |>
    dplyr::mutate(share = n / sum(n), .by = c(state, field))
}

# Figure of the filling and the table behind it (output/farm_filling.csv)
# and the stick-up per state (output/farm_stickup.csv). Returns the paths.
plot_farm_filling <- function(meta, plot_config, font = setup_plot_font(plot_config$font)) {
  setup_plot_font(plot_config$font)
  counts <- summarise_farm_filling(meta)
  dir.create("output", showWarnings = FALSE)
  tables <- c(
    write_csv_file(counts, file.path("output", "farm_filling.csv")),
    write_csv_file(farm_stickup(meta), file.path("output", "farm_stickup.csv"))
  )
  colours <- farm_fill_colours(counts$from)
  states <- setdiff(sort(unique(counts$state)), "Germany")
  d <- counts |>
    dplyr::mutate(
      from = factor(from, levels = names(colours)),
      field = factor(farm_field_labels[field], levels = farm_field_labels),
      state = factor(state, levels = rev(c("Germany", states)))
    )
  # right of the bars: values added (filled or estimated), for the levels the
  # wells with a series
  added <- d |>
    dplyr::filter(
      (field != farm_field_labels[["levels"]] & from %in% c("gw_base", "estimated from measuring point")) |
        (field == farm_field_labels[["levels"]] & from != "none")
    ) |>
    dplyr::summarise(n_added = sum(n), .by = c(state, field))
  totals <- d |>
    dplyr::distinct(state, field) |>
    dplyr::left_join(added, by = c("state", "field")) |>
    dplyr::mutate(
      n_added = dplyr::coalesce(n_added, 0L),
      label = ifelse(field == farm_field_labels[["levels"]], label_n(n_added), paste0("+", label_n(n_added)))
    )
  p <- ggplot2::ggplot(d, ggplot2::aes(share, state, fill = from)) +
    ggplot2::geom_col(width = 0.75, position = ggplot2::position_stack(reverse = TRUE), show.legend = FALSE) +
    ggplot2::geom_text(
      ggplot2::aes(x = 1.03, y = state, label = label),
      data = totals, inherit.aes = FALSE, hjust = 0, family = font, size = 2.5, colour = "grey30"
    ) +
    ggplot2::scale_fill_manual(values = colours, drop = FALSE) +
    ggplot2::scale_x_continuous(
      labels = scales::label_percent(), breaks = c(0, 0.5, 1),
      limits = c(0, 1.38), expand = ggplot2::expansion(0)
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::facet_wrap(ggplot2::vars(field), nrow = 1) +
    ggplot2::labs(
      x = "Share of the FARM wells (right: values added; for the levels, wells with a series)",
      y = NULL
    ) +
    theme_charts(font, base_size = 10) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold"),
      panel.spacing.x = grid::unit(1, "lines")
    )
  neighbour <- grep("within", names(colours), value = TRUE)[1]
  figure <- patchwork::wrap_plots(p) +
    patchwork::plot_annotation(
      title = "Where the values and the levels of the FARM wells come from",
      subtitle = paste0(
        "Per state, the FARM wells with the value ", colour_word("from FARM", "#2E86AB"), ", ",
        colour_word("filled from gw_base", "#F0A202"), " (same well, linked by state and ID), ",
        colour_word("estimated from the measuring point", "#6A4C93"), " (ground elevation only), ",
        colour_word("missing in both", "#E4572E"), " or ",
        colour_word("missing, the well not found in gw_base", "#8C8C8C"),
        ". Groundwater levels: the series of the ", colour_word("state data", "#1B998B"), ", of the ",
        colour_word("linked gw_base well", "#F0A202"), ", of a ",
        colour_word(if (is.na(neighbour)) "gw_base well nearby" else neighbour, "#B5446E"),
        ", or ", colour_word("none", "#A6A6A6"), ", in this order of priority."
      ),
      caption = "Data: FARM master data, gw_base (tbl_meta_well, tbl_gwl_raw), state deliveries.",
      theme = theme_maps(font)
    )
  png <- save_figure(
    figure, file.path(plot_config$dir, "farm_filling.png"),
    width = figure_width, height = 3.3 + 0.25 * (length(states) + 1)
  )
  c(tables, png)
}
