# Report of the flagged links for the state authorities (German) -----------------------
#
# One row per link (FARM well x linked well) that is or was flagged: in the
# data as delivered (before the corrections of the pipeline), at the
# decision in the ID check app, or now. With the values of both sides next
# to each other, the known cause (datum error of the HE coordinates, screens
# below the measuring point or of length 0) and whether the state should
# check the row. Written to output/id_check/ as auffaellige_messstellen.csv
# (Excel, German), .xlsx (with writexl) and .html (table with filters).

# German text of a reason (id_flag_reasons()), with the limits.
id_reason_de <- function(r, settings) {
  dplyr::case_when(
    r == "coordinates apart" ~ paste0("Koordinaten > ", settings$max_distance_m, " m auseinander"),
    r == "ground elevation differs" ~ paste0("Gel\u00e4ndeh\u00f6he weicht > ", settings$max_elev_diff_m, " m ab"),
    r == "screens differ" ~ paste0("Filterlage weicht > ", settings$max_elev_diff_m, " m ab"),
    r == "several matches" ~ "mehrere Treffer in der Quelle",
    r == "matched by several FARM wells" ~ "von mehreren FARM-Messstellen getroffen",
    r == "ID duplicate after normalisation" ~ "ID nach Vereinheitlichung doppelt",
    .default = r
  )
}

id_decision_de <- c(
  auto = "offen", confirmed = "best\u00e4tigt", system_checked = "best\u00e4tigt (ID-System gepr\u00fcft)",
  linked_manually = "von Hand verkn\u00fcpft", rejected = "abgelehnt", no_match_confirmed = "kein Gegenst\u00fcck"
)
id_source_de <- c(gw_base = "gw_base (Stammdaten)", state_levels = "Landesdaten (Ganglinien)")

# The report as a table with German column names. `known`:
# list(coord_fixes = farm_config$coord_fixes, screens = well_meta with
# state, farm_id, screen_issue).
id_report_table <- function(check, links, known = NULL) {
  settings <- check$settings
  lim_d <- settings$max_distance_m
  lim_m <- settings$max_elev_diff_m
  merged <- merge_id_links(check$items, links)
  raw_cols <- c("distance_raw_m", "d_screen_top_raw", "d_screen_bot_raw", "flag_raw")
  raw <- check$items[, intersect(c("source", "state", "farm_id", "other_id", raw_cols), names(check$items))]
  for (col in setdiff(raw_cols, names(raw))) raw[[col]] <- if (col == "flag_raw") NA_character_ else NA_real_
  raw <- dplyr::distinct(raw, source, state, farm_id, other_id, .keep_all = TRUE)
  d <- merged |>
    dplyr::filter(!is.na(other_id)) |>
    dplyr::left_join(raw, by = c("source", "state", "farm_id", "other_id"))
  # reasons as delivered or at the decision, and now
  then <- id_flag_reasons(paste(dplyr::coalesce(d$flag_decided, ""), dplyr::coalesce(d$flag_raw, ""), sep = "; "))
  now <- id_flag_reasons(d$flag)
  keep <- lengths(then) > 0 | lengths(now) > 0
  d <- d[keep, ]
  then <- then[keep]
  now <- now[keep]

  # known causes
  fixes <- known$coord_fixes %||% list()
  dhdn <- names(fixes)[vapply(fixes, identical, logical(1), "dhdn_as_etrs89")]
  issue <- rep("", nrow(d))
  if (!is.null(known$screens)) {
    s <- known$screens
    issue <- dplyr::coalesce(s$screen_issue[match(paste(d$state, d$farm_id), paste(s$state, s$farm_id))], "")
  }
  has <- function(reasons, r) vapply(reasons, function(x) r %in% x, logical(1))
  coord_known <- has(then, "coordinates apart") & d$state %in% dhdn
  coord_ok <- is.na(d$distance_m) | d$distance_m <= lim_d
  scr_known <- has(then, "screens differ") & nzchar(issue)
  scr_ok <- (is.na(d$d_screen_top) | abs(d$d_screen_top) <= lim_m) & (is.na(d$d_screen_bot) | abs(d$d_screen_bot) <= lim_m)
  cause_coord <- ifelse(
    coord_known,
    paste0(
      "FARM hat die Gau\u00df-Kr\u00fcger-Koordinaten des Landes (DHDN, EPSG 31467) ohne Datums\u00fcbergang nach UTM ",
      "(ETRS89, EPSG 25832) umgerechnet; die Messstellen lagen dadurch rund 150 m nach Nordosten verschoben. ",
      "In der Auswertung korrigiert. ",
      ifelse(d$state == "HE",
             "Die Stammdaten von HE bezeichnen diese Werte als ETRS89, es sind aber DHDN-Gau\u00df-Kr\u00fcger-Koordinaten. ", ""),
      ifelse(coord_ok, "Nach der Korrektur passen die Koordinaten.",
             "Auch nach der Korrektur weichen sie ab: bitte pr\u00fcfen.")
    ),
    ""
  )
  cause_screen <- ifelse(
    scr_known,
    paste0(
      ifelse(grepl("below measuring point", issue),
             "Filtertiefen in FARM auf den Messpunkt statt auf die Gel\u00e4ndeoberkante bezogen; um die Messpunkth\u00f6he \u00fcber Gel\u00e4nde korrigiert. ",
             ifelse(grepl("FARM screen length 0", issue),
                    "Filteroberkante gleich Filterunterkante in FARM (Filterl\u00e4nge 0); stattdessen gw_base-Werte verwendet. ",
                    ifelse(grepl("gw_base screen length 0", issue),
                           "Filteroberkante gleich Filterunterkante in gw_base (Filterl\u00e4nge 0); gw_base-Werte verworfen. ",
                           "Filtertiefen in der Auswertung korrigiert. "))),
      ifelse(scr_ok, "Nach der Korrektur passt die Filterlage.", "Auch nach der Korrektur weicht sie ab: bitte pr\u00fcfen.")
    ),
    ""
  )
  cause <- trimws(paste(cause_coord, cause_screen))
  # open: reasons without a known cause, or still there after the correction
  open <- lapply(seq_len(nrow(d)), function(i) {
    resolved <- c(if (coord_known[i] && coord_ok[i]) "coordinates apart",
                  if (scr_known[i] && scr_ok[i]) "screens differ")
    union(setdiff(then[[i]], resolved), now[[i]])
  })
  reasons_de <- function(x) vapply(x, function(r) paste(id_reason_de(r, settings), collapse = "; "), character(1))

  fv <- dplyr::bind_rows(lapply(names(check$values), function(s) dplyr::mutate(check$values[[s]]$farm, source = s))) |>
    dplyr::distinct(source, state, farm_id, .keep_all = TRUE)
  if (is.null(fv$x_orig)) fv$x_orig <- fv$x
  if (is.null(fv$y_orig)) fv$y_orig <- fv$y
  ov <- dplyr::bind_rows(lapply(names(check$values), function(s) dplyr::mutate(check$values[[s]]$other, source = s))) |>
    dplyr::distinct(source, other_id, .keep_all = TRUE)
  f <- fv[match(paste(d$source, d$state, d$farm_id), paste(fv$source, fv$state, fv$farm_id)), ]
  o <- ov[match(paste(d$source, d$other_id), paste(ov$source, ov$other_id)), ]
  r1 <- function(x, n) round(x, n)
  # German column names set as strings (not as argument names, which R
  # would have to translate to the native encoding)
  out <- tibble::as_tibble(stats::setNames(list(
    d$state,
    unname(dplyr::coalesce(id_source_de[d$source], d$source)),
    d$farm_id,
    dplyr::coalesce(d$other_id_used, d$other_id),
    reasons_de(then),
    reasons_de(now),
    cause,
    ifelse(lengths(open) > 0, "ja", "nein"),
    reasons_de(open),
    unname(dplyr::coalesce(id_decision_de[d$status], d$status)),
    d$checked_on,
    d$note,
    r1(d$distance_raw_m, 0),
    r1(d$distance_m, 0),
    r1(f$elev_gs, 2),
    r1(o$elev_gs, 2),
    r1(d$d_elev_gs, 2),
    r1(f$elev_mp, 2),
    r1(f$screen_top, 2),
    r1(o$screen_top, 2),
    r1(d$d_screen_top_raw, 2),
    r1(d$d_screen_top, 2),
    r1(f$screen_bot, 2),
    r1(o$screen_bot, 2),
    r1(d$d_screen_bot_raw, 2),
    r1(d$d_screen_bot, 2),
    r1(f$x_orig, 0),
    r1(f$y_orig, 0),
    r1(o$x, 0),
    r1(o$y, 0)
  ), c(
    "Bundesland",
    "Quelle",
    "FARM-ID",
    "ID in der Quelle",
    "Auff\u00e4llig (gelieferte Daten)",
    "Auff\u00e4llig (nach Korrektur)",
    "Bekannte Ursache",
    "Vom Land zu pr\u00fcfen",
    "Offene Punkte",
    "Entscheidung",
    "Gepr\u00fcft am",
    "Notiz",
    "Abstand geliefert (m)",
    "Abstand nach Korrektur (m)",
    "Gel\u00e4ndeh\u00f6he FARM (m NHN)",
    "Gel\u00e4ndeh\u00f6he Quelle (m NHN)",
    "\u0394 Gel\u00e4ndeh\u00f6he (m)",
    "Messpunkth\u00f6he FARM (m NHN)",
    "Filteroberkante FARM (m u. GOK)",
    "Filteroberkante Quelle (m u. GOK)",
    "\u0394 Filteroberkante geliefert (m)",
    "\u0394 Filteroberkante nach Korrektur (m)",
    "Filterunterkante FARM (m u. GOK)",
    "Filterunterkante Quelle (m u. GOK)",
    "\u0394 Filterunterkante geliefert (m)",
    "\u0394 Filterunterkante nach Korrektur (m)",
    "Rechtswert FARM geliefert",
    "Hochwert FARM geliefert",
    "Rechtswert Quelle",
    "Hochwert Quelle"
  )))
  # what the state needs first right after the IDs: to check or not, and what
  out <- out[, c(1:4, 8, 9, 5, 6, 7, 10:ncol(out))]
  first <- vapply(open, function(x) if (length(x) > 0) x[1] else "", character(1))
  ord <- order(out$Bundesland, out[["Vom Land zu pr\u00fcfen"]] != "ja", first, out[["FARM-ID"]])
  out <- out[ord, ]
  # the reason categories per row, for the filter of the HTML table
  attr(out, "categories") <- vapply(seq_len(nrow(d)), function(i) {
    paste(id_reason_de(union(then[[i]], now[[i]]), settings), collapse = "|")
  }, character(1))[ord]
  out
}

# HTML table of the report: filters for state, source, finding, "to be
# checked by the state", decision and free text; sortable columns; values
# beyond the limits in red. Self-contained (no internet needed).
write_id_report_html <- function(tab, path, settings) {
  esc <- function(x) {
    x <- ifelse(is.na(x), "", as.character(x))
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    gsub("\"", "&quot;", x, fixed = TRUE)
  }
  num_de <- function(x, digits) {
    ifelse(is.na(x), "", formatC(x, format = "f", digits = digits, decimal.mark = ",", big.mark = ""))
  }
  cats <- attr(tab, "categories") %||% rep("", nrow(tab))
  cols <- names(tab)
  is_num <- vapply(tab, is.numeric, logical(1))
  digits <- ifelse(grepl("Abstand|Rechtswert|Hochwert", cols), 0, 2)
  coord_col <- grepl("Rechtswert|Hochwert", cols)
  limit <- ifelse(grepl("^\u0394", cols), settings$max_elev_diff_m,
                  ifelse(grepl("^Abstand", cols), settings$max_distance_m, NA))
  cell <- function(j) {
    x <- tab[[j]]
    cls <- c(if (is_num[j]) "num", if (coord_col[j]) "coord", if (cols[j] %in% c("Bekannte Ursache", "Notiz")) "text")
    if (is_num[j]) {
      bad <- !is.na(limit[j]) & !is.na(x) & abs(x) > limit[j]
      cls_v <- paste(paste(cls, collapse = " "), ifelse(bad, "bad", ""))
      sprintf("<td class=\"%s\" data-v=\"%s\">%s</td>", trimws(cls_v), ifelse(is.na(x), "", x), num_de(x, digits[j]))
    } else if (cols[j] == "Vom Land zu pr\u00fcfen") {
      sprintf("<td><span class=\"tag %s\">%s</span></td>", ifelse(x == "ja", "yes", "no"), esc(x))
    } else {
      sprintf("<td class=\"%s\">%s</td>", paste(cls, collapse = " "), esc(x))
    }
  }
  body <- if (nrow(tab) == 0) "" else {
    cells <- do.call(paste0, lapply(seq_along(cols), cell))
    paste0(
      sprintf("<tr data-land=\"%s\" data-quelle=\"%s\" data-pruefen=\"%s\" data-entscheidung=\"%s\" data-gruende=\"%s\">",
              esc(tab$Bundesland), esc(tab$Quelle), esc(tab[["Vom Land zu pr\u00fcfen"]]), esc(tab$Entscheidung), esc(cats)),
      cells, "</tr>", collapse = "\n"
    )
  }
  head <- paste0(sprintf("<th class=\"%s\" data-col=\"%d\" data-num=\"%d\">%s</th>",
                         ifelse(coord_col, "coord", ""), seq_along(cols) - 1, as.integer(is_num), esc(cols)),
                 collapse = "")
  options <- function(values) paste0("<option value=\"\">alle</option>",
                                     paste0(sprintf("<option>%s</option>", esc(sort(unique(values[nzchar(values)])))),
                                            collapse = ""))
  all_cats <- unique(unlist(strsplit(cats, "|", fixed = TRUE)))
  n_yes <- sum(tab[["Vom Land zu pr\u00fcfen"]] == "ja")
  html <- paste0(
    "<!doctype html>\n<html lang=\"de\">\n<head>\n<meta charset=\"utf-8\">\n",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n",
    "<title>Auff\u00e4llige Messstellen-Verkn\u00fcpfungen</title>\n<style>\n", id_report_css, "</style>\n</head>\n<body>\n",
    "<h1>Auff\u00e4llige Verkn\u00fcpfungen von Messstellen</h1>\n",
    "<p class=\"lead\">Abgleich der FARM-Stammdaten mit gw_base und den Landesdaten. Jede Zeile ist eine ",
    "Verkn\u00fcpfung einer FARM-Messstelle mit einer Messstelle der Quelle, die in den gelieferten Daten, bei der ",
    "Pr\u00fcfung oder jetzt auff\u00e4llig ist. Grenzen: Koordinaten mehr als ", settings$max_distance_m,
    " m auseinander, Gel\u00e4ndeh\u00f6he oder Filterlage mehr als ", settings$max_elev_diff_m, " m verschieden. ",
    "&bdquo;Vom Land zu pr\u00fcfen: nein&ldquo; hei\u00dft, die Ursache ist bekannt und in der Auswertung behoben. ",
    "Koordinaten in ETRS89 / UTM 32N (EPSG 25832), H\u00f6hen in m NHN, Filtertiefen in m unter Gel\u00e4ndeoberkante. ",
    "Stand: ", format(Sys.Date(), "%d.%m.%Y"), ".</p>\n",
    "<div class=\"filters\">\n",
    "<label>Bundesland <select id=\"f_land\">", options(tab$Bundesland), "</select></label>\n",
    "<label>Quelle <select id=\"f_quelle\">", options(tab$Quelle), "</select></label>\n",
    "<label>Auff\u00e4lligkeit <select id=\"f_grund\">", options(all_cats), "</select></label>\n",
    "<label>Vom Land zu pr\u00fcfen <select id=\"f_pruefen\"><option value=\"\">alle</option><option>ja</option>",
    "<option>nein</option></select></label>\n",
    "<label>Entscheidung <select id=\"f_entscheidung\">", options(tab$Entscheidung), "</select></label>\n",
    "<label>Suche <input id=\"f_text\" type=\"search\" placeholder=\"ID, Notiz, ...\"></label>\n",
    "<label class=\"check\"><input id=\"f_coord\" type=\"checkbox\"> Koordinaten zeigen</label>\n",
    "<span id=\"count\"></span> <span class=\"muted\">(", n_yes, " vom Land zu pr\u00fcfen)</span>\n",
    "</div>\n<div class=\"wrap\">\n<table id=\"tab\" class=\"hide-coord\">\n<thead><tr>", head,
    "</tr></thead>\n<tbody>\n", body, "\n</tbody>\n</table>\n</div>\n",
    "<p class=\"muted\">Spaltenk\u00f6pfe anklicken zum Sortieren. Rot: Wert jenseits der Grenze.</p>\n",
    "<script>\n", id_report_js, "</script>\n</body>\n</html>\n"
  )
  con <- file(path, open = "wb")
  writeBin(charToRaw(enc2utf8(html)), con)
  close(con)
  path
}

id_report_css <- "
:root { --ink: #1f2937; --muted: #6b7280; --line: #e5e7eb; --head: #f3f4f6; --bad: #fde2dc; --badink: #9b2c16;
        --yes: #b8361e; --no: #17803d; }
body { font-family: 'Noto Sans', 'Segoe UI', Arial, sans-serif; color: var(--ink); margin: 16px 20px; background: #fff; }
h1 { font-size: 22px; margin: 0 0 6px; }
.lead { max-width: 1100px; font-size: 14px; line-height: 1.45; color: #374151; }
.filters { display: flex; flex-wrap: wrap; gap: 10px 16px; align-items: end; margin: 14px 0 10px; font-size: 13px; }
.filters label { display: flex; flex-direction: column; gap: 3px; color: var(--muted); }
.filters label.check { flex-direction: row; align-items: center; gap: 6px; color: var(--ink); }
select, input[type=search] { font: inherit; padding: 4px 6px; border: 1px solid #d1d5db; border-radius: 4px; color: var(--ink); }
#count { font-weight: 600; }
.muted { color: var(--muted); font-size: 12px; }
.wrap { overflow: auto; max-height: 75vh; border: 1px solid var(--line); border-radius: 6px; }
table { border-collapse: collapse; font-size: 12.5px; width: max-content; }
th, td { padding: 5px 8px; border-bottom: 1px solid var(--line); vertical-align: top; text-align: left; }
th { position: sticky; top: 0; background: var(--head); cursor: pointer; white-space: nowrap; z-index: 1; }
th:hover { background: #e5e7eb; }
th.asc::after { content: ' \\25B2'; } th.desc::after { content: ' \\25BC'; }
tbody tr:nth-child(even) { background: #fafafa; }
tbody tr:hover { background: #eef6fb; }
td.num { text-align: right; white-space: nowrap; font-variant-numeric: tabular-nums; }
td.text { min-width: 260px; max-width: 420px; white-space: normal; color: #374151; }
td.bad { background: var(--bad); color: var(--badink); font-weight: 600; }
.tag { display: inline-block; padding: 1px 8px; border-radius: 10px; font-weight: 600; font-size: 12px; color: #fff; }
.tag.yes { background: var(--yes); } .tag.no { background: var(--no); }
table.hide-coord .coord { display: none; }
"

id_report_js <- "
var table = document.getElementById('tab');
var rows = Array.prototype.slice.call(table.tBodies[0].rows);
function val(id) { return document.getElementById(id).value; }
function apply() {
  var land = val('f_land'), quelle = val('f_quelle'), grund = val('f_grund'), pruefen = val('f_pruefen'),
      ent = val('f_entscheidung'), text = val('f_text').toLowerCase(), n = 0;
  rows.forEach(function (r) {
    var ok = (!land || r.dataset.land === land) && (!quelle || r.dataset.quelle === quelle) &&
      (!grund || r.dataset.gruende.split('|').indexOf(grund) >= 0) &&
      (!pruefen || r.dataset.pruefen === pruefen) && (!ent || r.dataset.entscheidung === ent) &&
      (!text || r.textContent.toLowerCase().indexOf(text) >= 0);
    r.style.display = ok ? '' : 'none';
    if (ok) n++;
  });
  document.getElementById('count').textContent = n + ' von ' + rows.length + ' Zeilen';
}
['f_land', 'f_quelle', 'f_grund', 'f_pruefen', 'f_entscheidung'].forEach(function (id) {
  document.getElementById(id).addEventListener('change', apply);
});
document.getElementById('f_text').addEventListener('input', apply);
document.getElementById('f_coord').addEventListener('change', function () {
  table.classList.toggle('hide-coord', !this.checked);
});
Array.prototype.forEach.call(table.tHead.rows[0].cells, function (th) {
  th.addEventListener('click', function () {
    var col = +th.dataset.col, num = th.dataset.num === '1', asc = !th.classList.contains('asc');
    Array.prototype.forEach.call(table.tHead.rows[0].cells, function (h) { h.classList.remove('asc', 'desc'); });
    th.classList.add(asc ? 'asc' : 'desc');
    rows.sort(function (a, b) {
      var x = a.cells[col], y = b.cells[col], c;
      if (num) {
        var u = x.dataset.v === '' ? NaN : +x.dataset.v, v = y.dataset.v === '' ? NaN : +y.dataset.v;
        if (isNaN(u) && isNaN(v)) c = 0; else if (isNaN(u)) c = 1; else if (isNaN(v)) c = -1; else c = u - v;
        if (isNaN(u) || isNaN(v)) return c;
      } else {
        c = x.textContent.localeCompare(y.textContent, 'de');
      }
      return asc ? c : -c;
    });
    rows.forEach(function (r) { table.tBodies[0].appendChild(r); });
  });
});
apply();
"

# Writes the report: CSV for Excel (German), xlsx (with writexl), HTML.
# Earlier English versions of the report are removed. Returns the paths.
write_id_report <- function(check, links, known, dir) {
  tab <- id_report_table(check, links, known)
  unlink(file.path(dir, c("flagged_wells_by_state.csv", "flagged_wells_by_state.xlsx")))
  plain <- tab
  attr(plain, "categories") <- NULL
  c(
    write_excel_table(plain, file.path(dir, "auffaellige_messstellen.csv")),
    write_id_report_html(tab, file.path(dir, "auffaellige_messstellen.html"), check$settings)
  )
}
