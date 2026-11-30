# ID check: confirm or correct the links between FARM and the other sources ---------------
#
# Run from the project folder, after targets::tar_make() (it reads the target
# id_check_data):
#   shiny::runApp("scripts/id_check")
# The decisions are written to the truth table (id_check_settings$links_file,
# config/id_links.csv, git-ignored) after every key press; the pipeline uses
# them on the next run. Keys:
#   Enter / Space  confirm the link (the only rule link of the well)
#   1-9            take option n (a rule link: confirmed; a candidate: linked by hand)
#   X              reject the rule link(s)
#   N              no match: the well has no counterpart in this source
#   S              skip       U  undo       A  accept the rest of the ID system
#   B              back: show the last decided well again (again: the one
#                  before); a new decision replaces the old one, S returns
#                  to the queue and keeps the old one
# A accepts the undecided wells of the group with exactly one rule link and
# no flag ("system_checked"); in a "no match" group, those without
# candidates ("no_match_confirmed"). Flagged wells are always checked one by one.

library(shiny)

root <- normalizePath(Sys.getenv("OBSWELLS_ROOT", file.path(getwd(), "..", "..")))
source(file.path(root, "R", "link.R"), local = TRUE)
source(file.path(root, "R", "id_check.R"), local = TRUE)
check <- targets::tar_read(id_check_data, store = file.path(root, "_targets"))
settings <- check$settings
links_path <- file.path(root, settings$links_file)

well_key <- function(d) paste(d$source, d$state, d$farm_id, sep = "\r")
farm_values <- lapply(check$values, function(v) v$farm)
other_values <- lapply(check$values, function(v) v$other)
# The characters of `b` coloured against `a` (edit operations of adist()):
# same in green, substituted or added in red, characters of `a` missing in
# `b` as a red dot.
id_diff_html <- function(a, b) {
  vapply(seq_along(b), function(i) {
    x <- as.character(a[i])
    y <- as.character(b[i])
    if (is.na(y) || !nzchar(y)) return("")
    if (is.na(x)) return(htmltools::htmlEscape(y))
    ops <- strsplit(attr(utils::adist(x, y, counts = TRUE), "trafos")[1], "")[[1]]
    chars <- strsplit(y, "")[[1]]
    j <- 0
    out <- character(0)
    for (op in ops) {
      if (op == "D") {
        out <- c(out, "<span class='diff'>\u00b7</span>")
        next
      }
      j <- j + 1
      cls <- if (op == "M") "same" else "diff"
      out <- c(out, sprintf("<span class='%s'>%s</span>", cls, htmltools::htmlEscape(chars[j])))
    }
    paste(out, collapse = "")
  }, character(1))
}

fmt <- function(x, digits = 2) ifelse(is.na(x), "", format(round(x, digits), nsmall = digits, trim = TRUE))
esc <- function(x) htmltools::htmlEscape(ifelse(is.na(x), "", as.character(x)))

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { font-family: 'Noto Sans Display', 'Segoe UI', sans-serif; }
      table.ids { border-collapse: collapse; width: 100%; font-size: 13px; }
      table.ids th, table.ids td { padding: 4px 8px; border-bottom: 1px solid #e5e7eb; text-align: left; }
      table.ids th { background: #f3f4f6; }
      table.ids tr.farm td { background: #eef6fb; font-weight: 600; }
      td.bad { background: #fde2dc; color: #9b2c16; font-weight: 600; }
      td.good { background: #dcf3e6; color: #17603a; }
      span.same { color: #17803d; font-weight: 600; }
      span.diff { color: #c0391b; font-weight: 700; text-decoration: underline; }
      .flag { color: #b8361e; font-weight: 600; }
      .status { color: #4b5563; }
      .keys code { font-size: 12px; }
    ")),
    tags$script(HTML("
      $(document).on('keydown', function(e) {
        if ($(e.target).is('input, textarea, select')) return;
        var k = e.key;
        if (k === ' ') k = 'Enter';
        if (/^[1-9]$/.test(k) || ['Enter','x','X','n','N','s','S','u','U','a','A','b','B'].indexOf(k) >= 0) {
          e.preventDefault();
          Shiny.setInputValue('key', {k: k.toUpperCase(), t: Date.now()});
        }
      });
    "))
  ),
  titlePanel("ID check"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("source", "Source", c("gw_base", "state_levels")),
      selectInput("group", "ID system (state \u00b7 rule)", NULL),
      uiOutput("progress"),
      textInput("note", "Note for the next decision"),
      div(
        style = "margin-bottom: 10px;",
        actionButton("back", "\u25c0 Back to last decision (B)", onclick = "this.blur();"),
        actionButton("forward", "Queue (S)", onclick = "this.blur();")
      ),
      div(class = "keys",
          HTML("<p><code>Enter</code>/<code>Space</code> confirm &middot; <code>1-9</code> take option &middot;
                <code>X</code> reject &middot; <code>N</code> no match &middot; <code>S</code> skip &middot;
                <code>B</code> back to the last decision &middot; <code>U</code> undo &middot;
                <code>A</code> accept rest of the ID system</p>")),
      tags$small(class = "status", textOutput("saved"))
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Review", uiOutput("well")),
        tabPanel("Checks",
                 tags$p(class = "status", "For the source selected on the left (IDs equal after the normalisation: ",
                        "also within FARM)."),
                 h4("Several matches (rules)"), tableOutput("multiple"),
                 h4("IDs equal only after the normalisation"), tableOutput("duplicates"),
                 h4("Decisions that break one-to-one"), tableOutput("conflicts"),
                 h4("Coordinate offset FARM minus gw_base, per state (median)"),
                 tags$p(class = "status", "same_direction: share of links within 10\u00b0 of the median direction. ",
                        "A distance well above 0 with a high share points to a systematic shift (datum or CRS), ",
                        "not to single wrong wells."),
                 tableOutput("offsets")),
        tabPanel("Table",
                 h4("FARM wells per source, state and status"),
                 tags$p(class = "status", "Each FARM well counted once per source, under its decision; ",
                        "auto = not checked yet (linked or not linked by the rules)."),
                 tableOutput("summary"),
                 h4("Last decisions"), tableOutput("recent"))
      )
    )
  )
)

# the well key of every row and candidate, computed once (not per decision)
candidates <- check$candidates
candidates$wk <- well_key(candidates)

server <- function(input, output, session) {
  start <- merge_id_links(check$items, read_id_links(links_path))
  start$wk <- well_key(start)
  # per well what does not change with the decisions: source, group, flag,
  # and a fixed random rank for the order of the queue
  set.seed(settings$seed)
  well_info <- start |>
    dplyr::summarise(
      group = dplyr::first(group[!is.na(group)]),
      flag = paste(unique(stats::na.omit(flag)), collapse = "; "),
      .by = c(source, wk, state, farm_id)
    ) |>
    dplyr::mutate(rank = sample.int(dplyr::n()))
  rv <- reactiveValues(
    links = start, history = list(), skipped = character(0), saved = "not saved yet", armed = NA_character_,
    # decisions one by one, newest first: the well and its rows before the
    # decision; back_pos > 0: that entry is shown again (pinned)
    log = list(), back_pos = 0L
  )
  pinned <- reactive(if (rv$back_pos > 0) rv$log[[rv$back_pos]] else NULL)

  # wells with a decision (any row not "auto")
  decided_keys <- reactive(unique(rv$links$wk[rv$links$status != "auto"]))
  # decided wells whose current evidence has reasons the decision did not
  # see (e.g. after new gw_base data): back in the queue, named by key
  changed <- reactive({
    l <- rv$links[rv$links$status != "auto", ]
    new <- id_new_reasons(l$flag, l$flag_decided)
    keep <- nzchar(new)
    tapply(new[keep], l$wk[keep], function(x) paste(unique(x), collapse = "; "))
  })
  # one row per well of the source: group, flag, decided
  wells <- reactive({
    w <- well_info[well_info$source == input$source, ]
    w$decided <- w$wk %in% decided_keys() & !w$wk %in% names(changed())
    w
  })

  observe({
    w <- wells()
    # base R: this runs after every decision
    n <- table(w$group)
    done <- tapply(w$decided, w$group, sum)
    g <- data.frame(group = names(n), n = as.integer(n), done = as.integer(done[names(n)]))
    choices <- stats::setNames(g$group, paste0(g$group, "  (", g$done, "/", g$n, ")"))
    selected <- if (isolate(input$group) %in% g$group) isolate(input$group) else g$group[1]
    updateSelectInput(session, "group", choices = choices, selected = selected)
  })

  # queue of the group: flagged wells first, then in a fixed random order
  queue <- reactive({
    w <- wells()
    w <- w[w$group %in% input$group & !w$decided & !w$wk %in% rv$skipped, ]
    w[order(w$flag == "", w$rank), ]
  })
  current <- reactive({
    p <- pinned()
    if (!is.null(p)) return(well_info[well_info$wk == p$wk, ][1, ])
    q <- queue()
    if (nrow(q) == 0) NULL else q[1, ]
  })

  # options of the current well: its rule links, then the candidates
  options <- reactive({
    cur <- current()
    if (is.null(cur)) return(NULL)
    # a well shown again: the options as before its decision
    l <- if (!is.null(pinned())) pinned()$before else rv$links[rv$links$wk == cur$wk, ]
    # a well back for new reasons: all its links again, also rejected ones
    again <- is.null(pinned()) && cur$wk %in% names(changed())
    l <- l[!is.na(l$other_id) & (again | l$status != "rejected"), ]
    rule <- dplyr::transmute(l, kind = "rule link", other_id, other_id_used, other_column,
                             how = rule, distance_m, d_elev_gs, d_screen_top, d_screen_bot, flag)
    cand <- candidates[candidates$wk == cur$wk, ]
    cand <- dplyr::transmute(cand, kind = "candidate", other_id, other_id_used, other_column,
                             how = reason, distance_m, d_elev_gs, d_screen_top, d_screen_bot, flag = NA_character_)
    cand <- cand[!cand$other_id %in% rule$other_id, ]
    utils::head(dplyr::bind_rows(rule, cand), 9)
  })

  # the file is written after the next well is on screen (onFlushed), so
  # the writing does not delay it
  write_later <- function(d, text) {
    session$onFlushed(function() {
      write_id_links(d, links_path)
      rv$saved <- paste(text, format(Sys.time(), "%H:%M:%S"), "to", settings$links_file)
    }, once = TRUE)
  }
  save <- function(new) {
    rv$history <- c(list(rv$links), utils::head(rv$history, 49))
    rv$links <- new
    write_later(new, "saved")
    if (nzchar(input$note)) updateTextInput(session, "note", value = "")
  }
  stamp <- function(d, rows, status) {
    d$status[rows] <- status
    d$checked_on[rows] <- format(Sys.Date())
    # what the decision saw
    d$flag_decided[rows] <- d$flag[rows]
    d$evidence_decided[rows] <- id_evidence_text(d[rows, ])
    if (nzchar(input$note)) d$note[rows] <- input$note
    d
  }
  # the row of a well without a link, added where missing
  none_row <- function(d, cur) {
    i <- which(d$wk == cur$wk & is.na(d$other_id))
    if (length(i) > 0) return(list(d = d, i = i[1]))
    add <- d[which(d$wk == cur$wk)[1], ]
    add[, c("other_id", "other_id_used", "rule", "flag", "distance_m", "d_elev_gs", "d_screen_top", "d_screen_bot")] <- NA
    add$rule <- "no match"
    d <- dplyr::bind_rows(d, add)
    list(d = d, i = nrow(d))
  }

  decide <- function(action, option = NA) {
    cur <- current()
    if (is.null(cur)) return()
    d <- rv$links
    # a well shown again: back to its rows before the old decision first
    before <- if (!is.null(pinned())) pinned()$before else d[d$wk == cur$wk, ]
    if (!is.null(pinned())) d <- dplyr::bind_rows(d[d$wk != cur$wk, ], before)
    # a well back for new reasons: decided again from scratch
    if (is.null(pinned()) && cur$wk %in% names(changed())) {
      d$status[d$wk == cur$wk] <- "auto"
    }
    mine <- which(d$wk == cur$wk)
    rule_rows <- mine[!is.na(d$other_id[mine]) & d$status[mine] != "rejected" & d$rule[mine] != "no match"]
    if (action == "confirm") {
      if (length(rule_rows) != 1) {
        showNotification("Confirm needs exactly one rule link; take an option with 1-9.", type = "warning")
        return()
      }
      d <- stamp(d, rule_rows, "confirmed")
    } else if (action == "option") {
      o <- options()
      if (is.null(o) || option > nrow(o)) return()
      pick <- o[option, ]
      if (pick$kind == "rule link") {
        chosen <- rule_rows[d$other_id[rule_rows] == pick$other_id][1]
        d <- stamp(d, chosen, "confirmed")
        d <- stamp(d, setdiff(rule_rows, chosen), "rejected")
      } else {
        d <- stamp(d, rule_rows, "rejected")
        add <- d[mine[1], ]
        add$other_id <- pick$other_id
        add$other_id_used <- pick$other_id_used
        add$other_column <- pick$other_column
        add$rule <- paste("by hand:", pick$how)
        add[, c("flag", "distance_m", "d_elev_gs", "d_screen_top", "d_screen_bot")] <-
          pick[, c("flag", "distance_m", "d_elev_gs", "d_screen_top", "d_screen_bot")]
        d <- dplyr::bind_rows(d, add)
        d <- stamp(d, nrow(d), "linked_manually")
      }
    } else if (action == "reject") {
      if (length(rule_rows) == 0) return()
      d <- stamp(d, rule_rows, "rejected")
    } else if (action == "no_match") {
      d <- stamp(d, rule_rows, "rejected")
      n <- none_row(d, cur)
      d <- stamp(n$d, n$i, "no_match_confirmed")
    }
    rv$log <- c(list(list(wk = cur$wk, source = cur$source, group = cur$group, before = before)),
                utils::head(rv$log, 199))
    rv$back_pos <- 0L
    save(d)
  }

  # what A would accept in the group: wells not decided, not flagged, with
  # exactly one rule link (-> system_checked) or, without link, without
  # candidates (-> no_match_confirmed); the row numbers and the reason when
  # it is nothing
  acceptable <- function() {
    w <- wells()
    g <- w[w$group %in% input$group, ]
    open <- g[!g$decided, ]
    rest <- open[open$flag == "", ]
    d <- rv$links
    rows <- which(d$wk %in% rest$wk & d$status == "auto")
    linked <- rows[!is.na(d$other_id[rows])]
    one <- linked[d$wk[linked] %in% names(which(table(d$wk[linked]) == 1))]
    none <- rows[is.na(d$other_id[rows]) & !d$wk[rows] %in% candidates$wk & !d$wk[rows] %in% d$wk[linked]]
    why <- if (nrow(open) == 0) {
      "all wells of this ID system are decided"
    } else if (nrow(rest) == 0) {
      sprintf("all %d open wells are flagged and need a look one by one", nrow(open))
    } else {
      sprintf("the %d open unflagged wells have several rule links or candidates and need a look one by one",
              nrow(rest))
    }
    list(g = g, one = one, none = none, n = length(unique(d$wk[c(one, none)])), why = why)
  }

  accept_group <- function() {
    a <- acceptable()
    if (a$n == 0) {
      showNotification(paste0("A accepts nothing here: ", a$why, "."), type = "warning", duration = 8)
      return()
    }
    g <- a$g
    # before the sample is done: only on a second press
    if (sum(g$decided) < min(settings$sample_per_group, nrow(g)) && !identical(rv$armed, input$group)) {
      rv$armed <- input$group
      showNotification(sprintf("Only %d of %d sample wells checked. Press A again to accept %d wells anyway.",
                               sum(g$decided), settings$sample_per_group, a$n), type = "warning", duration = 8)
      return()
    }
    rv$armed <- NA_character_
    d <- stamp(rv$links, a$one, "system_checked")
    d <- stamp(d, a$none, "no_match_confirmed")
    save(d)
    showNotification(paste(length(a$one), "links accepted,", length(a$none), "wells without match confirmed."))
  }

  # back: the last decided well (each further press one more back), with
  # source and ID system switched to it
  go_back <- function() {
    if (rv$back_pos >= length(rv$log)) {
      showNotification("No earlier decision in this session.", type = "warning")
      return()
    }
    rv$back_pos <- rv$back_pos + 1L
    e <- rv$log[[rv$back_pos]]
    if (!identical(input$source, e$source)) updateSelectInput(session, "source", selected = e$source)
    if (!identical(input$group, e$group)) updateSelectInput(session, "group", selected = e$group)
  }
  observeEvent(input$back, go_back())
  observeEvent(input$forward, rv$back_pos <- 0L)

  observeEvent(input$key, {
    k <- input$key$k
    if (k == "ENTER") decide("confirm")
    else if (grepl("^[1-9]$", k)) decide("option", as.integer(k))
    else if (k == "X") decide("reject")
    else if (k == "N") decide("no_match")
    else if (k == "S" && rv$back_pos > 0) rv$back_pos <- 0L
    else if (k == "S" && !is.null(current())) rv$skipped <- c(rv$skipped, current()$wk)
    else if (k == "B") go_back()
    else if (k == "A") accept_group()
    else if (k == "U" && length(rv$history) > 0) {
      rv$links <- rv$history[[1]]
      rv$history <- rv$history[-1]
      rv$back_pos <- 0L
      write_later(rv$links, "undone, saved")
    }
  })

  output$progress <- renderUI({
    w <- wells()
    g <- w[w$group %in% input$group, ]
    done <- sum(g$decided)
    left_flagged <- sum(!g$decided & g$flag != "")
    a <- acceptable()
    sample_done <- done >= min(settings$sample_per_group, nrow(g))
    tagList(
      tags$p(sprintf("%d of %d wells decided; %d flagged still open.", done, nrow(g), left_flagged)),
      tags$p(sprintf("Sample: %d of %d.", min(done, settings$sample_per_group), settings$sample_per_group)),
      if (a$n > 0) {
        tags$p(if (sample_done) tags$b(sprintf("A accepts the %d remaining unflagged wells.", a$n)) else
          sprintf("A would accept %d unflagged wells (after the sample).", a$n))
      } else if (any(!g$decided)) {
        tags$p(class = "status", paste0("A accepts nothing here: ", a$why, "."))
      }
    )
  })

  output$well <- renderUI({
    cur <- current()
    if (is.null(cur)) return(tags$p("Nothing left in this ID system (skipped wells come back after a restart)."))
    src <- cur$source
    fv <- farm_values[[src]]
    f <- fv[match(paste(cur$state, cur$farm_id), paste(fv$state, fv$farm_id)), ]
    o <- options()
    ov <- other_values[[src]]
    v <- ov[match(o$other_id, ov$other_id), ]
    # green within the limits of id_check_settings, red beyond, none if unknown
    cls <- function(x, limit) ifelse(is.na(x), "", ifelse(abs(x) > limit, " class='bad'", " class='good'"))
    lim_m <- settings$max_elev_diff_m
    lim_d <- settings$max_distance_m
    head_row <- sprintf(
      "<tr class='farm'><td>FARM</td><td>%s</td><td>%s</td><td></td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td></td><td></td><td></td><td></td></tr>",
      esc(cur$farm_id), esc(norm_id(cur$farm_id)), fmt(f$elev_gs), fmt(f$elev_mp), fmt(f$screen_top),
      fmt(f$screen_bot), fmt(f$x, 0), fmt(f$y, 0)
    )
    rows <- if (is.null(o) || nrow(o) == 0) "" else paste(sprintf(
      paste0("<tr><td>%d &middot; %s &middot; %s</td><td>%s</td><td>%s</td><td>%s</td><td%s>%s</td><td></td>",
             "<td%s>%s</td><td%s>%s</td><td%s>%s</td><td%s>%s</td><td%s>%s</td><td%s>%s</td><td%s>%s</td><td%s>%s</td></tr>"),
      seq_len(nrow(o)), esc(src), esc(o$kind),
      id_diff_html(rep(cur$farm_id, nrow(o)), o$other_id_used),
      id_diff_html(rep(norm_id(cur$farm_id), nrow(o)), norm_id(o$other_id_used)), esc(o$how),
      cls(o$d_elev_gs, lim_m), fmt(v$elev_gs),
      cls(o$d_screen_top, lim_m), fmt(v$screen_top), cls(o$d_screen_bot, lim_m), fmt(v$screen_bot),
      cls(o$distance_m, lim_d), fmt(v$x, 0), cls(o$distance_m, lim_d), fmt(v$y, 0),
      cls(o$distance_m, lim_d), fmt(o$distance_m, 0),
      cls(o$d_elev_gs, lim_m), fmt(o$d_elev_gs),
      cls(o$d_screen_top, lim_m), fmt(o$d_screen_top),
      cls(o$d_screen_bot, lim_m), fmt(o$d_screen_bot)
    ), collapse = "")
    tagList(
      h3(sprintf("%s  %s", cur$state, cur$farm_id)),
      if (!is.null(pinned())) {
        now <- rv$links[rv$links$wk == cur$wk & rv$links$status != "auto", ]
        tags$div(
          style = "background: #fff4d6; padding: 6px 10px; margin-bottom: 8px; border-radius: 4px;",
          tags$b(sprintf("Shown again (%d back). ", rv$back_pos)),
          paste0(
            "Decision so far: ",
            paste(sprintf("%s%s", now$status, ifelse(is.na(now$other_id), "", paste0(" ", now$other_id))), collapse = "; "),
            ". A new decision replaces it; S or 'Queue' keeps it and returns to the queue."
          )
        )
      },
      if (is.null(pinned()) && cur$wk %in% names(changed())) {
        now <- rv$links[rv$links$wk == cur$wk & rv$links$status != "auto", ]
        tags$div(
          style = "background: #fde2dc; padding: 6px 10px; margin-bottom: 8px; border-radius: 4px;",
          tags$b("Back for new reasons. "),
          paste0(
            "Since your decision (", paste(unique(now$checked_on), collapse = ", "), ") the evidence has ",
            "changed: ", changed()[[cur$wk]], ". Decision so far: ",
            paste(sprintf("%s%s", now$status, ifelse(is.na(now$other_id), "", paste0(" ", now$other_id))), collapse = "; "),
            ". Decide again; S skips and keeps it for now."
          )
        )
      },
      tags$p(class = "status", sprintf("First row: the FARM well; below: rule links and candidates in %s.", src)),
      if (cur$flag != "") tags$p(class = "flag", cur$flag),
      if (is.null(o) || nrow(o) == 0) tags$p("No rule link and no candidate: N confirms that there is no match."),
      HTML(paste0(
        "<table class='ids'><tr><th>#</th><th>ID as written</th><th>normalised</th><th>rule / reason</th>",
        "<th>ground elev.</th><th>meas. point</th><th>screen top</th><th>screen bottom</th><th>x</th><th>y</th>",
        "<th>distance m</th><th>&Delta; ground</th><th>&Delta; top</th><th>&Delta; bottom</th></tr>",
        head_row, rows, "</table>"
      )),
      tags$p(class = "status", "Values in m (elevations m a.s.l., screens m below ground, coordinates EPSG 25832); ",
             "\u0394 = FARM minus the other source. IDs: characters as in the FARM ID in green, different or added ",
             "in red, missing ones as a red dot. Values: green within, red beyond the limits of id_check_settings ",
             "(", lim_d, " m apart, ", lim_m, " m difference).")
    )
  })

  output$saved <- renderText(rv$saved)
  # an empty check says so, instead of an empty table
  or_none <- function(d) if (nrow(d) == 0) data.frame(result = "none found") else d
  output$multiple <- renderTable(or_none(check$checks$multiple[check$checks$multiple$source == input$source, ]))
  output$duplicates <- renderTable(or_none(
    check$checks$duplicates[check$checks$duplicates$side %in% c("FARM", input$source), ]
  ))
  output$conflicts <- renderTable(or_none(id_link_conflicts(rv$links)))
  output$offsets <- renderTable(or_none(check$checks$offsets %||% data.frame()))
  output$summary <- renderTable({
    rv$links |>
      dplyr::summarise(status = if (any(status != "auto")) status[status != "auto"][1] else "auto",
                       .by = c(source, wk, state)) |>
      dplyr::count(source, state, status) |>
      tidyr::pivot_wider(names_from = status, values_from = n, values_fill = 0)
  })
  output$recent <- renderTable({
    l <- rv$links[rv$links$status != "auto", ]
    l <- l[order(l$checked_on, decreasing = TRUE), c("source", "state", "farm_id", "other_id", "rule", "status", "checked_on", "note")]
    utils::head(l, 50)
  })
}

shinyApp(ui, server)
