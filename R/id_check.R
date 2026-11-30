# ID check: links between FARM and the other sources, checked by hand --------------------
#
# The pipeline links the FARM wells to gw_base and the state series by rules
# (state + normalised ID, config/id_mapping.csv). The ID check app
# (scripts/id_check/app.R) shows each link with independent evidence
# (distance, ground elevation, screens) and candidates for unlinked wells, and
# writes the decisions to a truth table (id_check_settings$links_file,
# git-ignored). The pipeline then follows the truth table where it has a
# decision and the rules elsewhere (status "auto").
#
# Status of a row of the truth table (one row per FARM well, source and
# linked ID; one row without linked ID for wells without a link):
#   auto                rule-based, not checked
#   confirmed           link checked by hand and correct
#   system_checked      accepted with its ID system after a clean sample
#   linked_manually     link chosen by hand from the candidates
#   rejected            this pair is wrong; never linked
#   no_match_confirmed  checked: the well has no counterpart in the source

id_accept_status <- c("confirmed", "system_checked", "linked_manually")
id_status_levels <- c("auto", id_accept_status, "rejected", "no_match_confirmed")

id_links_template <- function() {
  tibble::tibble(
    source = character(), state = character(), farm_id = character(), farm_id_used = character(),
    farm_column = character(), other_id = character(), other_id_used = character(),
    other_column = character(), rule = character(), group = character(), status = character(),
    checked_on = character(), note = character(), flag = character(), distance_m = numeric(),
    d_elev_gs = numeric(), d_screen_top = numeric(), d_screen_bot = numeric(),
    flag_decided = character(), evidence_decided = character()
  )
}

# The evidence of rows as one text, kept with a decision (evidence_decided).
id_evidence_text <- function(d) {
  f <- function(x, digits) ifelse(is.na(x), "-", format(round(x, digits), nsmall = digits, trim = TRUE))
  sprintf("distance %s m; ground %s m; screen top %s m; screen bottom %s m",
          f(d$distance_m, 0), f(d$d_elev_gs, 2), f(d$d_screen_top, 2), f(d$d_screen_bot, 2))
}

# The reasons of a flag text, without the numbers ("152 m apart" ->
# "coordinates apart"), one list element per flag.
id_flag_reasons <- function(flag) {
  lapply(strsplit(dplyr::coalesce(flag, ""), "; ", fixed = TRUE), function(r) {
    r <- r[nzchar(r)]
    unique(sub("^[0-9]+ m apart$", "coordinates apart", r))
  })
}

# Reasons of the current flag that the flag at the decision did not have.
id_new_reasons <- function(flag_now, flag_decided) {
  now <- id_flag_reasons(flag_now)
  then <- id_flag_reasons(flag_decided)
  vapply(seq_along(now), function(i) paste(setdiff(now[[i]], then[[i]]), collapse = "; "), character(1))
}

# The truth table, or an empty one if the file does not exist yet.
read_id_links <- function(path) {
  if (!file.exists(path)) return(id_links_template())
  d <- utils::read.csv(path, colClasses = "character", na.strings = "", encoding = "UTF-8")
  d <- tibble::as_tibble(d)
  t <- id_links_template()
  for (col in setdiff(names(t), names(d))) d[[col]] <- NA_character_
  num <- c("distance_m", "d_elev_gs", "d_screen_top", "d_screen_bot")
  for (col in num) d[[col]] <- suppressWarnings(as.numeric(d[[col]]))
  # files written before flag_decided existed: the flag and evidence saved
  # with a decision are those of the decision (the pipeline did not change
  # during the review)
  first <- d$status %in% setdiff(id_status_levels, "auto") & is.na(d$flag_decided) & is.na(d$evidence_decided)
  d$flag_decided[first] <- d$flag[first]
  d$evidence_decided[first] <- id_evidence_text(d[first, ])
  unknown <- setdiff(unique(stats::na.omit(d$status)), id_status_levels)
  if (length(unknown) > 0) {
    warning("ID links ", path, ": unknown status ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  d[names(t)]
}

# Written to a temporary file first, so an interrupted write leaves the old
# table intact.
write_id_links <- function(links, path) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  tmp <- paste0(path, ".tmp")
  d <- links[names(id_links_template())]
  # data.table writes much faster, where installed
  if (requireNamespace("data.table", quietly = TRUE)) {
    data.table::fwrite(d, tmp, na = "", bom = FALSE)
  } else {
    utils::write.csv(d, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
  file.rename(tmp, path)
  path
}

id_row_key <- function(d) paste(d$source, d$state, d$farm_id, dplyr::coalesce(d$other_id, ""), sep = "\r")
id_well_key <- function(d) paste(d$source, d$state, d$farm_id, sep = "\r")

# The items of the pipeline (status auto) with the saved decisions on top;
# saved rows the items no longer have (e.g. links chosen by hand) are kept.
merge_id_links <- function(items, saved) {
  base <- items[intersect(names(id_links_template()), names(items))]
  base$status <- "auto"
  base$checked_on <- NA_character_
  base$note <- NA_character_
  base$flag_decided <- NA_character_
  base$evidence_decided <- NA_character_
  if (nrow(saved) == 0) return(base[names(id_links_template())])
  i <- match(id_row_key(base), id_row_key(saved))
  hit <- !is.na(i)
  base$status[hit] <- saved$status[i[hit]]
  base$checked_on[hit] <- saved$checked_on[i[hit]]
  base$note[hit] <- saved$note[i[hit]]
  base$flag_decided[hit] <- saved$flag_decided[i[hit]]
  base$evidence_decided[hit] <- saved$evidence_decided[i[hit]]
  extra <- saved[!id_row_key(saved) %in% id_row_key(base) & saved$status != "auto", ]
  dplyr::bind_rows(base[names(id_links_template())], extra[names(id_links_template())])
}

# Decisions of the truth table for the FARM records `farm` and one source:
# per record the accepted other ID (NA if none), whether "no match" was
# confirmed, the rejected pairs, and the status to report.
id_link_decisions <- function(farm, links, source) {
  l <- links[links$source == source & !is.na(links$status), ]
  k <- paste(farm$state, farm$farm_id, sep = "\r")
  lk <- paste(l$state, l$farm_id, sep = "\r")
  acc <- l[l$status %in% id_accept_status, ]
  ak <- paste(acc$state, acc$farm_id, sep = "\r")
  several <- unique(ak[duplicated(ak)])
  if (length(several) > 0) {
    warning("ID links (", source, "): ", length(several), " FARM wells with several accepted links; ",
            "the first is used.", call. = FALSE)
  }
  i <- match(k, ak)
  list(
    accepted = acc$other_id[i],
    accepted_status = acc$status[i],
    no_match = k %in% lk[l$status == "no_match_confirmed"],
    rejected = l[l$status == "rejected", c("state", "farm_id", "other_id")]
  )
}

# The key of each FARM record for the state series: by the rules, then the
# decisions of the truth table. Returns key and status.
farm_state_levels_keys <- function(farm, mapping, links = NULL) {
  key <- farm_link_keys(farm, mapping, "state_levels")$key
  status <- rep("auto", nrow(farm))
  if (is.null(links) || nrow(links) == 0) return(list(key = key, status = status))
  d <- id_link_decisions(farm, links, "state_levels")
  rej <- paste(farm$state, farm$farm_id, key, sep = "\r") %in%
    paste(d$rejected$state, d$rejected$farm_id, state_id_key(d$rejected$state, d$rejected$other_id), sep = "\r")
  key[rej | d$no_match] <- NA_character_
  status[rej] <- "rejected"
  status[d$no_match] <- "no_match_confirmed"
  has <- !is.na(d$accepted)
  key[has] <- state_id_key(farm$state[has], d$accepted[has])
  status[has] <- d$accepted_status[has]
  list(key = key, status = status)
}

# Rule step needed for two IDs to match: identical, after case and signs,
# after the state prefix, after leading zeros (the full normalisation).
id_rule_step <- function(a, b) {
  prefix <- paste0("^(", paste(state_codes, collapse = "|"), ")[_ -]+")
  l1 <- function(x) trimws(as.character(x))
  l2 <- function(x) gsub("[^A-Z0-9]", "", toupper(l1(x)))
  l3 <- function(x) gsub("[^A-Z0-9]", "", sub(prefix, "", toupper(l1(x))))
  dplyr::case_when(
    l1(a) == l1(b) ~ "identical",
    l2(a) == l2(b) ~ "case/signs",
    l3(a) == l3(b) ~ "state prefix",
    .default = "leading zeros"
  )
}

# Pairs of FARM records and records of the other source with the same key,
# for the ID columns of the mapping (all matches, not only the first). FARM
# records without a state: by the ID alone, where it is unique in the other
# source. `other`: state, other_id and the ID columns.
id_rule_pairs <- function(farm, mapping, source, other) {
  links <- farm_link_keys(farm, mapping, source)
  m <- links$mapping
  out <- list()
  for (col in unique(stats::na.omit(m$other_column[m$link == "id"]))) {
    if (!col %in% names(other)) {
      warning("ID check: column ", col, " not in ", source, call. = FALSE)
      next
    }
    rows <- which(m$other_column %in% col & m$link == "id" & !is.na(links$ids))
    if (length(rows) == 0) next
    o <- tibble::tibble(
      other_index = seq_len(nrow(other)),
      key = state_id_key(other$state, other[[col]]),
      norm = norm_id(other[[col]]),
      other_id_used = as.character(other[[col]])
    ) |>
      dplyr::filter(!is.na(norm))
    f <- tibble::tibble(
      farm_index = rows, key = links$key[rows], norm = norm_id(links$ids[rows]),
      farm_id_used = links$ids[rows], farm_column = m$farm_column[rows], other_column = col
    )
    with_state <- dplyr::inner_join(
      dplyr::filter(f, !is.na(farm$state[farm_index])), dplyr::select(o, -norm),
      by = "key", relationship = "many-to-many"
    )
    unique_norm <- o$norm[!o$norm %in% o$norm[duplicated(o$norm)]]
    no_state <- dplyr::filter(f, is.na(farm$state[farm_index]), norm %in% unique_norm) |>
      dplyr::select(-key) |>
      dplyr::inner_join(dplyr::select(o, -key), by = "norm")
    out[[col]] <- dplyr::bind_rows(
      dplyr::mutate(with_state, how = ""),
      dplyr::mutate(no_state, how = " (no state)")
    ) |>
      dplyr::select(farm_index, other_index, farm_id_used, farm_column, other_column, other_id_used, how)
  }
  empty <- tibble::tibble(farm_index = integer(), other_index = integer(), farm_id_used = character(),
                          farm_column = character(), other_column = character(), other_id_used = character(),
                          how = character())
  dplyr::bind_rows(c(list(empty), out)) |>
    dplyr::distinct(farm_index, other_index, .keep_all = TRUE)
}

# IDs of one side that differ as written but are equal after the
# normalisation (per state and column).
id_norm_duplicates <- function(side, state, column, ids) {
  d <- tibble::tibble(state = state, id = as.character(ids), key = state_id_key(state, ids)) |>
    dplyr::filter(!is.na(key)) |>
    dplyr::distinct(state, id, key)
  d |>
    dplyr::summarise(n = dplyr::n(), ids = paste(utils::head(id, 10), collapse = " | "), .by = c(state, key)) |>
    dplyr::filter(n > 1) |>
    dplyr::mutate(side = side, column = column, .before = 1)
}

# Candidates for FARM records `targets` in the other source: wells within
# `radius_m` (where both have coordinates) and IDs of the same state that are
# similar (same digits, one contained in the other, `max_edit` edits). At
# most `n` per record, nearest first.
id_candidates <- function(farm, targets, keys, other, other_keys, settings) {
  out <- list()
  r <- settings$search_radius_m
  # by distance
  f <- tibble::tibble(farm_index = targets, fx = farm$x25832[targets], fy = farm$y25832[targets]) |>
    dplyr::filter(!is.na(fx), !is.na(fy))
  if (nrow(f) > 0 && "x25832" %in% names(other)) {
    o <- tibble::tibble(other_index = seq_len(nrow(other)), ox = other$x25832, oy = other$y25832) |>
      dplyr::filter(!is.na(ox), !is.na(oy)) |>
      dplyr::mutate(cx = floor(ox / r), cy = floor(oy / r))
    shifts <- expand.grid(dx = -1:1, dy = -1:1)
    near <- lapply(seq_len(nrow(shifts)), function(s) {
      ff <- dplyr::mutate(f, cx = floor(fx / r) + shifts$dx[s], cy = floor(fy / r) + shifts$dy[s])
      dplyr::inner_join(ff, o, by = c("cx", "cy"), relationship = "many-to-many")
    }) |>
      dplyr::bind_rows() |>
      dplyr::mutate(distance_m = sqrt((fx - ox)^2 + (fy - oy)^2)) |>
      dplyr::filter(distance_m <= r) |>
      dplyr::transmute(farm_index, other_index, reason = paste0(round(distance_m), " m away"), edit = NA_integer_)
    out$near <- near
  }
  # by ID, within the state
  digits <- function(x) sub("^0+", "", gsub("[^0-9]", "", x))
  min_chars <- settings$min_fuzzy_chars
  fuzzy <- list()
  for (st in unique(stats::na.omit(farm$state[targets]))) {
    fi <- targets[farm$state[targets] %in% st & !is.na(keys[targets])]
    oi <- which(other$state %in% st & !is.na(other_keys))
    if (length(fi) == 0 || length(oi) == 0) next
    ok <- other_keys[oi]
    od <- digits(ok)
    for (i in fi) {
      k <- keys[i]
      same_digits <- nchar(digits(k)) >= 4 & od == digits(k)
      # one ID the other with something added at the start or end
      contained <- nchar(k) >= min_chars & nchar(ok) >= min_chars &
        (startsWith(ok, k) | endsWith(ok, k) | startsWith(k, ok) | endsWith(k, ok))
      edit <- rep(NA_integer_, length(ok))
      if (nchar(k) >= min_chars) {
        close <- abs(nchar(ok) - nchar(k)) <= settings$max_edit
        if (any(close)) edit[close] <- as.integer(utils::adist(k, ok[close]))
      }
      edited <- !is.na(edit) & edit <= settings$max_edit
      hit <- (same_digits | contained | edited) & ok != k
      if (!any(hit)) next
      reason <- ifelse(same_digits[hit], "same digits",
                       ifelse(contained[hit], "ID contained", paste0("ID ", edit[hit], " edit(s) apart")))
      fuzzy[[length(fuzzy) + 1]] <- tibble::tibble(
        farm_index = i, other_index = oi[hit], reason = reason, edit = edit[hit]
      )
    }
  }
  out$fuzzy <- dplyr::bind_rows(fuzzy)
  cand <- dplyr::bind_rows(out)
  if (nrow(cand) == 0) {
    return(tibble::tibble(farm_index = integer(), other_index = integer(), reason = character(), edit = integer()))
  }
  cand |>
    dplyr::summarise(reason = paste(unique(reason), collapse = "; "), edit = suppressWarnings(min(edit, na.rm = TRUE)),
                     .by = c(farm_index, other_index)) |>
    dplyr::mutate(edit = ifelse(is.finite(edit), edit, NA_integer_))
}

# Everything the app needs, per source (gw_base, state series):
#   items       one row per rule link (FARM record x linked record) and per
#               FARM record without a link, with rule, group, flags and the
#               evidence
#   candidates  other records for unlinked or suspicious FARM records
#   values      the values of both sides, for display
#   checks      FARM records with several links, records linked from several
#               FARM records, IDs equal only after the normalisation
check_id_links <- function(farm, gwbase, state_ids, mapping, crs, settings, screen_checks = list()) {
  fxy <- coords_to_25832(farm$x, farm$y, farm$epsg)
  farm$x25832 <- fxy$x
  farm$y25832 <- fxy$y
  gxy <- coords_to_25832(gwbase$x, gwbase$y, crs %||% NA)
  gwbase$x25832 <- gxy$x
  gwbase$y25832 <- gxy$y
  gwbase$state <- state_from_id(gwbase$well_id)
  gwbase$other_id <- as.character(gwbase$well_id)
  state_ids$other_id <- NA_character_ # set per row below (the column of the mapping)

  sources <- list(
    gw_base = list(other = gwbase, elev = "elev_gs", screens = TRUE),
    state_levels = list(other = state_ids, elev = "gok_m_nhn", screens = FALSE)
  )
  items <- list()
  candidates <- list()
  values <- list()
  checks_multi <- list()
  checks_dup <- list()
  for (src in names(sources)) {
    other <- sources[[src]]$other
    pairs <- id_rule_pairs(farm, mapping, src, other)
    if (src == "state_levels") {
      pairs$other_id <- pairs$other_id_used
    } else {
      pairs$other_id <- other$other_id[pairs$other_index]
    }
    pairs$rule <- paste0(pairs$farm_column, " = ", pairs$other_column, ": ",
                         id_rule_step(pairs$farm_id_used, pairs$other_id_used), pairs$how)
    oe <- other[[sources[[src]]$elev]]
    ev <- function(fi, oi) {
      has_xy <- "x25832" %in% names(other)
      tibble::tibble(
        dx = if (has_xy) farm$x25832[fi] - other$x25832[oi] else NA_real_,
        dy = if (has_xy) farm$y25832[fi] - other$y25832[oi] else NA_real_,
        distance_m = if (!has_xy) NA_real_ else
          sqrt((farm$x25832[fi] - other$x25832[oi])^2 + (farm$y25832[fi] - other$y25832[oi])^2),
        d_elev_gs = farm$elev_gs[fi] - oe[oi],
        d_screen_top = if (sources[[src]]$screens) sc(fi, oi)$top else NA_real_,
        d_screen_bot = if (sources[[src]]$screens) sc(fi, oi)$bot else NA_real_
      )
    }
    # screen differences after the screen checks of the pipeline
    # (check_screens()): screens below the measuring point or of length 0
    # are a data problem, not a sign of a wrong link
    sc <- function(fi, oi) {
      stickup <- farm$elev_mp[fi] - dplyr::coalesce(farm$elev_gs[fi], oe[oi])
      s <- check_screens(farm$screen_top[fi], farm$screen_bot[fi], other$screen_top[oi], other$screen_bot[oi],
                         stickup, farm$state[fi], screen_checks)
      list(top = s$farm_top - s$gw_top, bot = s$farm_bot - s$gw_bot)
    }
    linked <- dplyr::bind_cols(pairs, ev(pairs$farm_index, pairs$other_index))
    keys <- farm_link_keys(farm, mapping, src)
    m <- keys$mapping
    unlinked_rows <- setdiff(seq_len(nrow(farm)), linked$farm_index)
    unlinked <- tibble::tibble(
      farm_index = unlinked_rows, other_index = NA_integer_,
      farm_id_used = keys$ids[unlinked_rows], farm_column = m$farm_column[unlinked_rows],
      other_column = m$other_column[unlinked_rows], other_id_used = NA_character_, other_id = NA_character_,
      rule = as.character(ifelse(m$link[unlinked_rows] == "none", "not linkable (mapping)", "no match"))
    )
    it <- dplyr::bind_rows(linked, unlinked) |>
      dplyr::mutate(
        source = src, state = farm$state[farm_index], farm_id = farm$farm_id[farm_index],
        group = paste0(dplyr::coalesce(state, "no state"), " \u00b7 ", rule)
      )

    # checks: several links per FARM record or per linked record
    multi_farm <- dplyr::count(linked, farm_index) |> dplyr::filter(n > 1)
    multi_other <- dplyr::distinct(linked, farm_index, other_id) |> dplyr::count(other_id) |> dplyr::filter(n > 1)
    checks_multi[[src]] <- dplyr::bind_rows(
      linked |>
        dplyr::filter(farm_index %in% multi_farm$farm_index) |>
        dplyr::summarise(ids = paste(other_id, collapse = " | "), n = dplyr::n(), .by = farm_index) |>
        dplyr::transmute(source = src, problem = "FARM well with several matches",
                         state = farm$state[farm_index], id = farm$farm_id[farm_index], n, matched = ids),
      linked |>
        dplyr::filter(other_id %in% multi_other$other_id) |>
        dplyr::summarise(ids = paste(unique(farm$farm_id[farm_index]), collapse = " | "),
                         n = dplyr::n_distinct(farm_index), state = dplyr::first(farm$state[farm_index]),
                         .by = other_id) |>
        dplyr::transmute(source = src, problem = "matched by several FARM wells", state, id = other_id, n,
                         matched = ids)
    )
    # checks: IDs equal only after the normalisation
    dup_farm <- lapply(unique(stats::na.omit(m$farm_column)), function(col) {
      rows <- which(m$farm_column %in% col)
      id_norm_duplicates("FARM", farm$state[rows], col, keys$ids[rows])
    })
    dup_other <- lapply(unique(stats::na.omit(m$other_column)), function(col) {
      if (!col %in% names(other)) return(NULL)
      id_norm_duplicates(src, other$state, col, other[[col]])
    })
    checks_dup[[src]] <- dplyr::bind_rows(c(dup_farm, dup_other))

    # flags: several matches, duplicate keys, suspicious evidence
    dup_keys <- checks_dup[[src]]$key
    it <- it |>
      dplyr::mutate(
        flag = paste0(
          ifelse(farm_index %in% multi_farm$farm_index, "several matches; ", ""),
          ifelse(!is.na(other_id) & other_id %in% multi_other$other_id, "matched by several FARM wells; ", ""),
          ifelse(state_id_key(state, farm_id_used) %in% dup_keys |
                   (!is.na(other_id_used) & state_id_key(state, other_id_used) %in% dup_keys),
                 "ID duplicate after normalisation; ", ""),
          ifelse(!is.na(distance_m) & distance_m > settings$max_distance_m,
                 paste0(round(distance_m), " m apart; "), ""),
          ifelse(!is.na(d_elev_gs) & abs(d_elev_gs) > settings$max_elev_diff_m,
                 "ground elevation differs; ", ""),
          ifelse((!is.na(d_screen_top) & abs(d_screen_top) > settings$max_elev_diff_m) |
                   (!is.na(d_screen_bot) & abs(d_screen_bot) > settings$max_elev_diff_m),
                 "screens differ; ", "")
        ),
        flag = dplyr::na_if(sub("; $", "", flag), "")
      )
    items[[src]] <- it

    # candidates for unlinked and flagged FARM records
    targets <- unique(c(unlinked$farm_index[unlinked$rule == "no match"], it$farm_index[!is.na(it$flag)]))
    other_col <- if (src == "gw_base") "well_id" else "messstellen_id"
    other_keys <- norm_id(other[[other_col]])
    cand <- id_candidates(farm, targets, norm_id(keys$ids), other, other_keys, settings)
    cand <- dplyr::anti_join(cand, dplyr::select(linked, farm_index, other_index), by = c("farm_index", "other_index"))
    if (nrow(cand) > 0) {
      cand <- dplyr::bind_cols(cand, ev(cand$farm_index, cand$other_index)) |>
        dplyr::mutate(
          source = src, state = farm$state[farm_index], farm_id = farm$farm_id[farm_index],
          other_id = as.character(other[[other_col]][other_index]), other_column = other_col,
          other_id_used = other_id
        ) |>
        # similar IDs far apart are other wells of the same (dense) ID system
        dplyr::filter(is.na(distance_m) | distance_m <= settings$max_candidate_distance_m) |>
        dplyr::arrange(farm_index, is.na(distance_m) | distance_m > settings$search_radius_m, distance_m, edit) |>
        dplyr::slice_head(n = settings$n_candidates, by = farm_index)
    }
    candidates[[src]] <- cand

    # values of both sides, for display
    values[[src]] <- list(
      farm = tibble::tibble(farm_index = seq_len(nrow(farm)), farm_id = farm$farm_id, state = farm$state,
                            elev_gs = farm$elev_gs, elev_mp = farm$elev_mp, screen_top = farm$screen_top,
                            screen_bot = farm$screen_bot, x = farm$x25832, y = farm$y25832),
      other = tibble::tibble(other_index = seq_len(nrow(other)), other_id = as.character(other[[other_col]]),
                             state = other$state, elev_gs = oe,
                             screen_top = if (sources[[src]]$screens) other$screen_top else NA_real_,
                             screen_bot = if (sources[[src]]$screens) other$screen_bot else NA_real_,
                             x = if ("x25832" %in% names(other)) other$x25832 else NA_real_,
                             y = if ("y25832" %in% names(other)) other$y25832 else NA_real_)
    )
  }
  list(
    items = dplyr::bind_rows(items),
    candidates = dplyr::bind_rows(candidates),
    values = values,
    checks = list(
      multiple = dplyr::bind_rows(checks_multi), duplicates = dplyr::bind_rows(checks_dup),
      offsets = id_coord_offsets(dplyr::bind_rows(items))
    ),
    settings = settings
  )
}

# Offset of the FARM coordinates against the linked gw_base wells, per
# state: median dx, dy (FARM minus gw_base), distance and direction, and the
# share of links within 10 degrees of the median direction. A large share
# with a distance well above 0 means a systematic shift (e.g. a datum
# error), not single wrong wells.
id_coord_offsets <- function(items) {
  d <- items[items$source == "gw_base" & !is.na(items$dx) & !is.na(items$dy), ]
  if (nrow(d) == 0) {
    return(tibble::tibble(state = character(), links = integer(), dx_m = numeric(), dy_m = numeric(),
                          distance_m = numeric(), direction_deg = numeric(), same_direction = numeric()))
  }
  d |>
    dplyr::mutate(angle = atan2(dy, dx) * 180 / pi) |>
    dplyr::summarise(
      links = dplyr::n(),
      dx_m = round(stats::median(dx), 1),
      dy_m = round(stats::median(dy), 1),
      distance_m = round(stats::median(sqrt(dx^2 + dy^2)), 1),
      direction_deg = round(atan2(stats::median(dy), stats::median(dx)) * 180 / pi),
      # angles within 10 degrees of the median direction (only meaningful
      # where the distance is more than a few metres)
      same_direction = round(mean(abs(((angle - direction_deg + 180) %% 360) - 180) <= 10), 2),
      .by = state
    ) |>
    dplyr::arrange(dplyr::desc(distance_m))
}

# Decided wells whose current evidence has reasons the decision did not
# see (e.g. after new gw_base data): to be checked again.
id_changed_decisions <- function(merged) {
  d <- merged[merged$status != "auto", ]
  d$new_reasons <- id_new_reasons(d$flag, d$flag_decided)
  d[nzchar(d$new_reasons), c("source", "state", "farm_id", "other_id", "status", "checked_on",
                             "flag_decided", "flag", "new_reasons")]
}

# Decisions that break the one-to-one rule: a FARM well with several
# accepted links, or a linked ID accepted for several FARM wells.
id_link_conflicts <- function(links) {
  acc <- links[links$status %in% id_accept_status, ]
  dplyr::bind_rows(
    acc |>
      dplyr::summarise(n = dplyr::n(), ids = paste(other_id, collapse = " | "), .by = c(source, state, farm_id)) |>
      dplyr::filter(n > 1) |>
      dplyr::transmute(source, problem = "FARM well with several accepted links", state, id = farm_id, n,
                       matched = ids),
    acc |>
      dplyr::summarise(n = dplyr::n_distinct(farm_id), ids = paste(unique(farm_id), collapse = " | "),
                       state = dplyr::first(state), .by = c(source, other_id)) |>
      dplyr::filter(n > 1) |>
      dplyr::transmute(source, problem = "ID accepted for several FARM wells", state, id = other_id, n,
                       matched = ids)
  )
}

# The flagged links for the state authorities: per FARM well, source and
# reason one row, sorted by state and reason. For decided links the flag and
# evidence at the decision (as first flagged), with the decision and note;
# links not decided yet with the current flag. With the FARM values and
# those of the linked well.
# `known`: what the pipeline knows about the causes (id_known_causes()):
# the coordinate fixes per state and the screen issues per well.
id_flagged_report <- function(check, links, known = NULL) {
  merged <- merge_id_links(check$items, links)
  d <- merged |>
    dplyr::mutate(
      decided = status != "auto",
      flag_shown = dplyr::if_else(decided, flag_decided, flag),
      evidence = dplyr::if_else(decided, evidence_decided, id_evidence_text(merged))
    ) |>
    dplyr::filter(!is.na(flag_shown), nzchar(flag_shown), !is.na(other_id))
  if (nrow(d) == 0) {
    return(tibble::tibble(state = character(), reason = character(), detail = character()))
  }
  d$reason_list <- strsplit(d$flag_shown, "; ", fixed = TRUE)
  d <- tidyr::unnest_longer(d, reason_list, values_to = "detail")
  d$reason <- sub("^[0-9]+ m apart$", "coordinates apart", d$detail)
  fv <- dplyr::bind_rows(lapply(names(check$values), function(s) {
    dplyr::mutate(check$values[[s]]$farm, source = s)
  })) |> dplyr::distinct(source, state, farm_id, .keep_all = TRUE)
  ov <- dplyr::bind_rows(lapply(names(check$values), function(s) {
    dplyr::mutate(check$values[[s]]$other, source = s)
  })) |> dplyr::distinct(source, other_id, .keep_all = TRUE)
  d |>
    dplyr::left_join(dplyr::select(fv, source, state, farm_id, farm_elev_gs = elev_gs, farm_elev_mp = elev_mp,
                                   farm_screen_top = screen_top, farm_screen_bot = screen_bot,
                                   farm_x = x, farm_y = y),
                     by = c("source", "state", "farm_id")) |>
    dplyr::left_join(dplyr::select(ov, source, other_id, other_elev_gs = elev_gs, other_screen_top = screen_top,
                                   other_screen_bot = screen_bot, other_x = x, other_y = y),
                     by = c("source", "other_id")) |>
    id_known_causes(known, check$settings) |>
    dplyr::transmute(
      state, reason, detail, known_cause, to_check_by_state, source, farm_id, farm_id_used,
      other_id = other_id_used, rule, decision = status, checked_on, note, evidence,
      evidence_now = id_evidence_text(dplyr::pick(distance_m, d_elev_gs, d_screen_top, d_screen_bot)),
      all_reasons = flag_shown,
      farm_elev_gs, farm_elev_mp, farm_screen_top, farm_screen_bot,
      other_elev_gs, other_screen_top, other_screen_bot,
      farm_x = round(farm_x), farm_y = round(farm_y), other_x = round(other_x), other_y = round(other_y)
    ) |>
    dplyr::arrange(state, reason, source, farm_id)
}

# Known causes of flags, for the report to the states (column known_cause),
# and whether the state should check the row (to_check_by_state):
#   coordinates apart, in a state with the coordinate fix "dhdn_as_etrs89":
#     the FARM conversion without the DHDN datum shift; resolved if the
#     current distance (after the fix) is within max_distance_m
#   screens differ, where the pipeline corrected the screens of the well
#     (screen_issue): below the measuring point, or length 0; resolved if
#     the current screen differences are within max_elev_diff_m
# Other rows have no known cause and are for the state to check.
# `known`: list(coord_fixes = farm_config$coord_fixes, screens = well_meta
# with state, farm_id, screen_issue). Expects the columns of the report in
# progress (state, reason, farm_id, distance_m, d_screen_top, d_screen_bot).
id_known_causes <- function(d, known, settings) {
  d$known_cause <- NA_character_
  resolved <- rep(FALSE, nrow(d))
  if (!is.null(known)) {
    fixes <- known$coord_fixes %||% list()
    dhdn <- names(fixes)[vapply(fixes, identical, logical(1), "dhdn_as_etrs89")]
    coord <- d$reason == "coordinates apart" & d$state %in% dhdn
    near <- !is.na(d$distance_m) & d$distance_m <= settings$max_distance_m
    d$known_cause[coord] <- paste0(
      "FARM converted the state's Gauss-Krueger coordinates (DHDN, EPSG 31467) to UTM (ETRS89, EPSG 25832) ",
      "without the datum shift DHDN to ETRS89, which puts the wells about 150 m north-east; corrected in the ",
      "pipeline. ",
      # checked for HE only (ADR 31)
      ifelse(d$state[coord] == "HE",
             "The HE master data label these values ETRS89, but they are DHDN Gauss-Krueger (EPSG 31467). ", ""),
      ifelse(near[coord],
             paste0("After the correction ", round(d$distance_m[coord]), " m apart: resolved."),
             paste0("After the correction still ", ifelse(is.na(d$distance_m[coord]), "?", round(d$distance_m[coord])),
                    " m apart: a real deviation, to be checked by the state."))
    )
    resolved[coord] <- near[coord]
    if (!is.null(known$screens)) {
      s <- known$screens
      issue <- s$screen_issue[match(paste(d$state, d$farm_id), paste(s$state, s$farm_id))]
      issue[is.na(issue)] <- ""
      scr <- d$reason == "screens differ" & nzchar(issue)
      lim <- settings$max_elev_diff_m
      ok <- (is.na(d$d_screen_top) | abs(d$d_screen_top) <= lim) & (is.na(d$d_screen_bot) | abs(d$d_screen_bot) <= lim)
      text <- ifelse(grepl("below measuring point", issue),
                     "FARM screens given below the measuring point instead of below ground; corrected by the stick-up.",
                     ifelse(grepl("FARM screen length 0", issue),
                            "FARM screen top equals bottom (length 0); FARM screens dropped, gw_base used where valid.",
                            ifelse(grepl("gw_base screen length 0", issue),
                                   "gw_base screen top equals bottom (length 0); gw_base screens dropped.",
                                   paste0("Screens corrected in the pipeline: ", issue, "."))))
      d$known_cause[scr] <- paste(text[scr], ifelse(ok[scr], "After the correction the screens agree: resolved.",
                                                    "After the correction they still differ: to be checked by the state."))
      resolved[scr] <- ok[scr]
    }
  }
  d$to_check_by_state <- ifelse(resolved, "no", "yes")
  d
}

# Report of the pipeline (output/id_check/): links per source, state and
# status (auto = not checked yet), the checks and the conflicts of the
# decisions. Returns the paths.
write_id_check_report <- function(check, links, dir = "output/id_check", known = NULL) {
  merged <- merge_id_links(check$items, links)
  # per FARM well: its decision (the first one not "auto"), else "auto";
  # linked: with an accepted link, or a rule link not yet checked
  status <- merged |>
    dplyr::summarise(
      status = if (any(status != "auto")) status[status != "auto"][1] else "auto",
      linked = any(status %in% id_accept_status) |
        (!any(status != "auto") & any(!is.na(other_id))),
      .by = c(source, state, farm_id)
    ) |>
    dplyr::count(source, state, linked, status, name = "wells")
  c(
    write_csv_file(status, file.path(dir, "link_status.csv")),
    write_csv_file(check$checks$multiple, file.path(dir, "multiple_matches.csv")),
    write_csv_file(check$checks$duplicates, file.path(dir, "duplicates_after_normalisation.csv")),
    write_csv_file(check$checks$offsets, file.path(dir, "coordinate_offsets_per_state.csv")),
    # for the state authorities: in the format Excel opens directly
    write_excel_table(id_flagged_report(check, links, known), file.path(dir, "flagged_wells_by_state.csv")),
    write_csv_file(id_changed_decisions(merge_id_links(check$items, links)),
                   file.path(dir, "decisions_with_new_reasons.csv")),
    write_csv_file(id_link_conflicts(merged), file.path(dir, "decision_conflicts.csv"))
  )
}
