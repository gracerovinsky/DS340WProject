# app.R  --  interactive demo for the DS340W delay-recovery project
# Run from the repo root (after scripts 01-04):
#   Rscript -e 'shiny::runApp(launch.browser = TRUE)'
# Works offline: no web fonts or external files are loaded.
suppressPackageStartupMessages({ library(shiny); library(data.table) })
source("config.R"); source("R/utils.R")

need_files <- file.path(OUT_DIR, c("models.rds", "test_sample_for_demo.rds"))
if (!all(file.exists(need_files)))
  stop("Missing ", paste(basename(need_files[!file.exists(need_files)]), collapse = ", "), " in ", OUT_DIR,
       ". Set DS340_DATA_DIR and run scripts 01-04 first.")
M  <- readRDS(need_files[1])
TS <- readRDS(need_files[2])
airports <- M$airports
has_xgb  <- requireNamespace("xgboost", quietly = TRUE)
use_m    <- intersect(c("baseline_logit", "expanded_logit", if (has_xgb) c("baseline_xgb", "expanded_xgb")), names(M$models))
rg <- if (!is.null(M$ranges)) M$ranges else list(tmp_c = c(-25, 40), wnd_ms = c(0, 25), vis_km = c(0.2, 16), traffic_rel = c(0, 5))
clampv <- function(x, r) min(max(x, r[1]), r[2])
hour_n <- if (!is.null(M$hour_n)) setNames(M$hour_n$N, M$hour_n$pred_hour) else NULL
labels <- c(baseline_logit = "Baseline: delay, turnaround, time", expanded_logit = "Expanded: + weather, traffic",
            baseline_xgb = "Baseline XGBoost", expanded_xgb = "Expanded XGBoost")
typ <- M$typical_weather
med <- setNames(M$med_traffic$med_traffic, as.character(M$med_traffic$airport))
read_res <- function(f) { p <- file.path(RESULTS_DIR, f); if (file.exists(p)) fread(p) else data.table(note = paste(f, "not found")) }
rnd <- function(dt) dt[, lapply(.SD, function(z) if (!is.numeric(z)) z else if (all(is.na(z) | z == round(z))) as.integer(z) else round(z, 4))]
pct <- function(x) sprintf("%.0f%%", 100 * x)

predict_all <- function(nd) {
  nd <- prep_features(nd, airports)
  sapply(use_m, function(m) predict_model(M$models[[m]], m, nd, M$feats, airports), simplify = FALSE)
}
status_of <- function(p) if (p >= 0.6) list(txt = "ON TIME LIKELY", col = "#3ddc84") else
  if (p >= 0.4) list(txt = "TOSS-UP", col = "#ffd23f") else list(txt = "LIKELY DELAYED", col = "#ff6b5b")

presets <- list(   # clamped to the 2019 training range; winter storm also moves the date to January
  clear = list(lab = "☀️ Clear",        temp = 18, wind = 3,  vis = 16),
  fog   = list(lab = "☁️ Fog",      temp = 10, wind = 1,  vis = 0.4),
  storm = list(lab = "❄️ Winter storm", temp = -4, wind = 12, vis = 2.5, date = "2022-01-14"),
  typ   = list(lab = "⛅ Typical",            temp = round(typ$tmp_c), wind = round(typ$wnd_ms), vis = round(typ$vis_km)))

# ---- small SVG widgets ------------------------------------------------------
gauge_svg <- function(p) {
  cx <- 150; cy <- 140; r <- 110
  pt <- function(f, rr = r) c(cx + rr * cos(pi * (1 - f)), cy - rr * sin(pi * (1 - f)))
  arc <- function(f0, f1, col) { a <- pt(f0); b <- pt(f1)
    sprintf('<path d="M %.1f %.1f A %d %d 0 0 1 %.1f %.1f" stroke="%s" stroke-width="22" fill="none"/>', a[1], a[2], r, r, b[1], b[2], col) }
  n <- pt(p, r - 28)
  HTML(paste0('<svg viewBox="0 0 300 175" width="100%" style="max-width:320px" aria-label="Probability gauge">',
    arc(0, .4, "#ff6b5b"), arc(.4, .6, "#ffd23f"), arc(.6, 1, "#3ddc84"),
    sprintf('<line x1="%d" y1="%d" x2="%.1f" y2="%.1f" stroke="#f3f1ec" stroke-width="5" stroke-linecap="round"/>', cx, cy, n[1], n[2]),
    sprintf('<circle cx="%d" cy="%d" r="9" fill="#f3f1ec"/>', cx, cy),
    sprintf('<text x="%d" y="%d" text-anchor="middle" font-size="34" font-weight="700" fill="#f3f1ec" font-family="system-ui">%s</text>', cx, cy + 32, pct(p)),
    '</svg>'))
}
timeline_svg <- function(delay, turn) {
  W <- 640; x0 <- 12; x1 <- W - 12; tmax <- max(turn + 15, delay) + 25
  X <- function(t) x0 + (x1 - x0) * t / tmax
  ground <- turn + 15 - delay
  col <- if (ground >= 40) "#3ddc84" else if (ground >= 20) "#ffd23f" else "#ff6b5b"
  lab <- function(t, txt, y, anchor = "middle") sprintf('<text x="%.0f" y="%d" font-size="13" fill="#3a4660" text-anchor="%s" font-family="system-ui">%s</text>', X(t), y, anchor, txt)
  tick <- function(t, c = "#14213d") sprintf('<line x1="%.0f" y1="44" x2="%.0f" y2="64" stroke="%s" stroke-width="2"/>', X(t), X(t), c)
  band <- if (ground > 0) sprintf('<rect x="%.0f" y="46" width="%.0f" height="16" rx="4" fill="%s" opacity=".85"/>', X(delay), X(turn + 15) - X(delay), col) else ""
  HTML(paste0('<svg viewBox="0 0 ', W, ' 112" width="100%" aria-label="Turnaround timeline">',
    sprintf('<line x1="%d" y1="54" x2="%d" y2="54" stroke="#c9c3b6" stroke-width="4" stroke-linecap="round"/>', x0, x1), band,
    tick(0), tick(turn), tick(turn + 15, "#8a94a8"),
    sprintf('<text x="%.0f" y="42" font-size="22" text-anchor="middle">✈️</text>', X(delay)),
    lab(0, "scheduled arrival", 86, "start"), lab(delay, sprintf("landed +%d min", delay), 14),
    lab(turn, sprintf("scheduled departure +%d", turn), 86, if (X(turn) > W - 120) "end" else "middle"),
    lab(turn + 15, sprintf("on-time limit +%d", turn + 15), 104, if (X(turn + 15) > W - 90) "end" else "middle"),
    '</svg>'))
}

css <- "
body { background:#f3f1ec; font-family: system-ui, -apple-system, 'Segoe UI', sans-serif; color:#1b2333; }
.navbar-default { background:#14213d; border:none; }
.navbar-default .navbar-brand, .navbar-default .navbar-nav>li>a { color:#f3f1ec !important; }
.navbar-default .navbar-nav>.active>a { background:#e07a2f !important; color:#14213d !important; font-weight:600; }
.cardx { background:#fff; border-radius:14px; padding:18px 20px; margin-bottom:16px; box-shadow:0 1px 3px rgba(20,33,61,.08); }
.cardx h4 { margin-top:0; font-weight:700; color:#14213d; }
.eyebrow { font-size:11px; letter-spacing:2px; text-transform:uppercase; color:#a84b14; font-weight:700; margin-bottom:6px; }
.board { background:#0f1a2e; border-radius:14px; padding:18px 22px; color:#f3f1ec; margin-bottom:16px; }
.board .mono { font-family: 'SF Mono', Menlo, Consolas, monospace; letter-spacing:1px; }
.board .lbl { color:#8fa3c4; font-size:11px; letter-spacing:2px; }
.board .val { font-size:20px; font-weight:700; color:#ffd23f; }
.status { font-size:30px; font-weight:800; letter-spacing:2px; }
.note { font-size:12px; color:#6b7385; }
.chip { display:inline-block; background:#f3f1ec; border-radius:999px; padding:8px 14px; margin:4px 6px 4px 0; font-size:14px; }
.up { color:#1e8449; font-weight:700; } .down { color:#c0392b; font-weight:700; }
.btn-wx { border-radius:999px; margin:3px 4px 3px 0; background:#f3f1ec; border:1px solid #ddd6c8; }
.btn-big { font-size:20px; padding:14px 22px; border-radius:12px; margin-right:10px; font-weight:700; }
.score { font-size:40px; font-weight:800; color:#14213d; line-height:1; }
.banner { border-radius:10px; padding:8px 12px; font-size:13px; margin-bottom:14px; }
.flightcard { font-size:18px; line-height:1.7; }
.flightcard b { color:#14213d; }
.mbar { height:10px; background:#e8e4da; border-radius:6px; overflow:hidden; margin:3px 0 10px; }
.mbar > div { height:10px; background:#1f4e79; }
"

ui <- navbarPage(
  "✈️ Will this aircraft recover?", header = tags$head(tags$style(HTML(css))),
  tabPanel("Predict",
    fluidRow(
      column(4,
        div(class = "cardx", div(class = "eyebrow", "The flight"),
          selectInput("airport", "Connection airport", airports, selected = "ATL"),
          dateInput("date", "Date", value = "2022-07-15", min = "2019-01-01", max = "2022-12-31"),
          sliderInput("hour", "Local hour it lands", 0, 23, 17, step = 1, ticks = FALSE),
          sliderInput("delay", "How late it lands (min)", 15, 240, 45, step = 5, ticks = FALSE),
          sliderInput("turn", "Scheduled turnaround (min)", 30, 360, 75, step = 5, ticks = FALSE)),
        div(class = "cardx", div(class = "eyebrow", "Weather at landing"),
          div(lapply(names(presets), function(k) actionButton(paste0("pre_", k), presets[[k]]$lab, class = "btn-wx btn-sm"))),
          br(),
          sliderInput("temp", "Temperature (°C)", floor(rg$tmp_c[1]), ceiling(rg$tmp_c[2]), clampv(18, rg$tmp_c), ticks = FALSE),
          sliderInput("wind", "Wind (m/s)", 0, ceiling(rg$wnd_ms[2]), clampv(3, c(0, rg$wnd_ms[2])), ticks = FALSE),
          sliderInput("vis", "Visibility (km)", 0.2, 16, 16, step = 0.2, ticks = FALSE),
          div(class = "note", "Ranges cover the middle 98% of 2019 training conditions.")),
        div(class = "cardx", div(class = "eyebrow", "Airport traffic"),
          numericInput("moves", "Scheduled arrivals + departures in the next 60 min", value = 60, min = 0, step = 5))),
      column(8,
        div(class = "banner", style = "background:#e6edf6;border-left:4px solid #1f4e79",
            strong("Hypothetical scenario. "), "Model estimates for conditions you choose, learned from 2019 flights. ",
            "They show associations, not what would happen if you changed the weather."),
        uiOutput("board"),
        div(class = "cardx", div(class = "eyebrow", "The turnaround"), uiOutput("timeline")),
        fluidRow(
          column(7, div(class = "cardx", div(class = "eyebrow", "What would change the odds? (model what-ifs)"), uiOutput("whatif"))),
          column(5, div(class = "cardx", div(class = "eyebrow", "All four models"), uiOutput("models")))),
        div(class = "cardx", div(class = "eyebrow", "How the odds fall as the delay grows"), plotOutput("curve", height = "280px"))))),
  tabPanel("Beat the model \U0001F3AE",
    fluidRow(
      column(8,
        div(class = "banner", style = "background:#e8f5ec;border-left:4px solid #1e8449",
            strong("Real flights. "), "Each card is a held-out 2020–2022 connection the models never saw. ",
            "Guess first, then see the model’s call and what really happened."),
        div(class = "cardx",
          fluidRow(
            column(3, selectInput("g_ap", "Airport", c("Any", airports))),
            column(3, selectInput("g_yr", "Year", c("Any", sort(unique(TS$pred_year))))),
            column(3, selectInput("g_cat", "Visibility", c("Any", "VFR", "MVFR", "IFR", "LIFR"))),
            column(3, br(), actionButton("g_new", "✈️ New flight", class = "btn-primary btn-block")))),
        uiOutput("g_card"),
        uiOutput("g_buttons"),
        uiOutput("g_reveal")),
      column(4,
        div(class = "cardx", style = "text-align:center",
          div(class = "eyebrow", "Scoreboard"), uiOutput("g_score"),
          br(), actionButton("g_reset", "Reset score", class = "btn-sm")),
        div(class = "cardx", div(class = "eyebrow", "Check many flights at once"),
          p(class = "note", "Expanded model, ‘recover’ if P ≥ 0.5, on every held-out connection matching the filters."),
          actionButton("g_batch", "Run check", class = "btn-sm"), br(), br(), uiOutput("g_batch_out"))))),
  tabPanel("Results",
    fluidRow(
      column(4, selectInput("fig", "Figure", c(
        "Calibration intercept and slope"     = "calibration_drift.png",
        "Calibration (reliability diagrams)"  = "reliability.png",
        "What the model learned"              = "effects.png",
        "COVID shift: observed vs predicted"  = "calibration_by_year.png",
        "Frozen 2019 vs retrained yearly"     = "frozen_vs_retrained.png",
        "Brier score by year"                 = "brier_by_year.png",
        "Weather/traffic value by condition"  = "delta_brier_by_condition.png",
        "Recovery by airport and visibility"  = "recovery_by_airport_and_visibility.png")))),
    div(class = "cardx", imageOutput("figure", height = "auto")),
    div(class = "cardx", h4("Held-out metrics by year"), tableOutput("t_year")),
    div(class = "cardx", h4("Brier differences (95% day-bootstrap CI; negative = second model better)"), tableOutput("t_boot")),
    div(class = "cardx", h4("Calibration by test year (intercept 0 and slope 1 are ideal)"), tableOutput("t_cal")),
    div(class = "cardx", h4("Sensitivity analyses"), tableOutput("t_sens")),
    div(class = "cardx", h4("Model choice check inside 2019 (no test data)"), tableOutput("t_val")),
    div(class = "cardx", h4("Frozen 2019 model vs retrained on previous year"), tableOutput("t_rt"))),
  tabPanel("Data pipeline",
    div(class = "cardx", h4("Connection funnel: rows remaining after each step"), tableOutput("t_funnel")),
    div(class = "cardx", h4("Weather data quality by airport (NOAA Global Hourly, 2019–2022)"), tableOutput("t_wx")),
    div(class = "cardx", h4("Leave-one-airport-out (train on 5 airports, test on the 6th)"), tableOutput("t_loao"))),
  tabPanel("About",
    div(class = "cardx",
      h4("Predicting Aircraft Delay Recovery at Major U.S. Hubs"),
      p("Grace Rovinsky and Nurnayli Qistina Mohd Harith, DS340W, Penn State, Fall 2026."),
      p(strong("Question: "), "when an aircraft lands at least 15 minutes late, will its next departure leave less than 15 minutes late? ",
        "Do weather and scheduled traffic improve that prediction, and does the model stay reliable across airports, conditions and years?"),
      p(strong("Data: "), "BTS on-time performance via Kaggle (robikscube, 2019–2022, 23.5 M flights); NOAA Global Hourly weather for ",
        "ATL, ORD, DEN, SFO, JFK, SEA; OpenFlights airport time zones."),
      p(strong("Models: "), "trained on 2019 only; tested on 2020, 2021 and 2022 separately."),
      p(strong("Caveat: "), "BTS records the aircraft that actually flew, so some ‘next flights’ reflect swaps made after the delay."),
      p(strong("AI use: "), "AI assistance (Claude) was used for code drafting, debugging and planning; all outputs were run and checked by the team.")))
)

server <- function(input, output, session) {
  # ---------------- Predict ----------------
  for (k in names(presets)) local({
    kk <- k
    observeEvent(input[[paste0("pre_", kk)]], {
      pr <- presets[[kk]]
      updateSliderInput(session, "temp", value = clampv(pr$temp, rg$tmp_c))
      updateSliderInput(session, "wind", value = clampv(pr$wind, c(0, rg$wnd_ms[2])))
      updateSliderInput(session, "vis",  value = pr$vis)
      if (!is.null(pr$date)) updateDateInput(session, "date", value = pr$date)
    })
  })
  observeEvent(input$airport, updateNumericInput(session, "moves", value = round(med[[input$airport]])))

  inputs_ok <- reactive(is.numeric(input$moves) && !is.na(input$moves) && input$moves >= 0 && !is.null(input$date) && !is.na(input$date))
  row <- reactive({
    validate(need(is.numeric(input$moves) && !is.na(input$moves) && input$moves >= 0,
                  "Enter the number of scheduled arrivals + departures in the next 60 minutes (0 or more)."),
             need(!is.null(input$date) && !is.na(input$date), "Choose a date."))
    data.table(airport = input$airport, pred_date = as.IDate(input$date), pred_hour = input$hour,
               arr_delay_h = input$delay / 60, turn_h = input$turn / 60, tmp_c = input$temp,
               wnd_ms = input$wind, vis_km = input$vis, traffic_rel = input$moves / med[[input$airport]])
  })
  preds <- reactive(predict_all(row()))

  output$board <- renderUI({
    pe <- preds()$expanded_logit; st <- status_of(pe); ground <- input$turn + 15 - input$delay
    warn <- c(
      if (!is.null(hour_n) && (is.na(hour_n[as.character(input$hour)]) || hour_n[as.character(input$hour)] < 1000))
        sprintf("Few 2019 training flights landed at %02d:00: treat this estimate with caution.", input$hour),
      if (!is.null(M$ranges) && (row()$traffic_rel < rg$traffic_rel[1] || row()$traffic_rel > rg$traffic_rel[2]))
        "This traffic level is outside the 2019 training range.")
    div(class = "board",
      fluidRow(
        column(7,
          div(class = "lbl mono", sprintf("%s  ·  %s  ·  LANDS %02d:00", input$airport, toupper(format(input$date, "%a %d %b %Y")), input$hour)),
          br(),
          fluidRow(
            column(4, div(class = "lbl", "LANDED"), div(class = "val mono", sprintf("+%d MIN", input$delay))),
            column(4, div(class = "lbl", "TURNAROUND"), div(class = "val mono", sprintf("%d MIN", input$turn))),
            column(4, div(class = "lbl", "GROUND TIME*"), div(class = "val mono", sprintf("%d MIN", max(ground, 0))))),
          br(),
          div(class = "lbl", "NEXT DEPARTURE"),
          div(class = "status mono", style = sprintf("color:%s", st$col), st$txt),
          div(style = "color:#8fa3c4;font-size:12px;margin-top:6px",
              "*Time on the ground before the on-time limit (scheduled departure + 15 min). Probability from the expanded model."),
          if (length(warn)) div(style = "color:#ffd23f;font-size:13px;margin-top:8px", HTML(paste("⚠️", warn, collapse = "<br>")))),
        column(5, style = "text-align:center", gauge_svg(pe),
          div(class = "lbl", "CHANCE THE NEXT FLIGHT LEAVES < 15 MIN LATE"))))
  })

  output$timeline <- renderUI({
    req(inputs_ok()); ground <- input$turn + 15 - input$delay
    tagList(timeline_svg(input$delay, input$turn),
      p(class = "note", if (ground > 0)
        sprintf("The aircraft has %d minutes on the ground to be unloaded, cleaned, fuelled and boarded before the on-time limit.", ground)
        else "The aircraft landed after the on-time limit for its next flight, so that flight cannot leave within 15 minutes of schedule."))
  })

  output$whatif <- renderUI({
    req(inputs_ok())
    base <- preds()$expanded_logit; r0 <- row()
    alt <- list(
      "Turnaround 30 min longer"   = { x <- copy(r0); x[, turn_h := turn_h + .5]; x },
      "Landed 15 min less late"    = { x <- copy(r0); x[, arr_delay_h := max(arr_delay_h - .25, .25)]; x },
      "Morning arrival (08:00)"    = { x <- copy(r0); x[, pred_hour := 8]; x },
      "Clear weather"              = { x <- copy(r0); x[, `:=`(tmp_c = clampv(18, rg$tmp_c), wnd_ms = 3, vis_km = 16)]; x },
      "Quieter airport (half the traffic)" = { x <- copy(r0); x[, traffic_rel := traffic_rel / 2]; x })
    chips <- lapply(names(alt), function(nm) {
      p1 <- predict_all(alt[[nm]])$expanded_logit; d <- 100 * (p1 - base)
      div(class = "chip", nm, " → ", strong(pct(p1)), " ",
          span(class = if (d >= 0.5) "up" else if (d <= -0.5) "down" else "", sprintf("(%+.0f pts)", d)))
    })
    tagList(chips, p(class = "note", style = "margin-top:8px", "Each chip changes one input and keeps the rest. These are model associations, not causal effects."))
  })

  output$models <- renderUI({
    p <- preds()
    tagList(lapply(names(p), function(m) tagList(
      div(style = "display:flex;justify-content:space-between;font-size:13px", span(labels[[m]]), strong(pct(p[[m]]))),
      div(class = "mbar", div(style = sprintf("width:%.0f%%;background:%s", 100 * p[[m]],
                                               if (grepl("expanded", m)) "#e07a2f" else "#1f4e79"))))))
  })

  output$curve <- renderPlot({
    req(inputs_ok())
    dl <- seq(15, 240, 5); base <- row()[rep(1, length(dl))]; base[, arr_delay_h := dl / 60]
    pc <- predict_all(base)
    cols <- c(baseline_logit = "#1f4e79", expanded_logit = "#e07a2f", baseline_xgb = "#9fb6d1", expanded_xgb = "#f2c19b")
    par(mar = c(4.2, 4.2, 1, 1), bg = "white", family = "sans")
    plot(NA, xlim = range(dl), ylim = c(0, 1), xlab = "How late it lands (min)", ylab = "P(next flight < 15 min late)", bty = "l", las = 1)
    abline(h = 0.5, lty = 3, col = "grey70"); abline(v = input$turn + 15, lty = 3, col = "grey70")
    for (m in rev(names(pc))) lines(dl, pc[[m]], lwd = if (grepl("logit", m)) 3.5 else 2, col = cols[[m]])
    points(input$delay, preds()$expanded_logit, pch = 21, cex = 2.4, bg = "#14213d", col = "white", lwd = 2)
    legend("topright", unname(labels[names(pc)]), col = cols[names(pc)], lwd = 3, bty = "n", cex = .85)
    text(input$turn + 15, 0.97, "on-time limit", pos = 4, cex = .8, col = "grey40")
  })

  # ---------------- Beat the model ----------------
  pool <- reactive({
    s <- TS
    if (input$g_ap != "Any")  s <- s[airport == input$g_ap]
    if (input$g_yr != "Any")  s <- s[pred_year == as.integer(input$g_yr)]
    if (input$g_cat != "Any") s <- s[flight_cat == input$g_cat]
    s
  })
  g <- reactiveValues(cur = NULL, guess = NULL, n = 0, you = 0, model = 0)
  new_flight <- function() {
    s <- pool(); g$guess <- NULL
    if (!nrow(s)) { g$cur <- NULL; return() }
    x <- prep_features(s[sample.int(nrow(s), 1)], airports)
    x[, p := predict_model(M$models$expanded_logit, "", x)]
    g$cur <- x
  }
  observeEvent(input$g_new, new_flight())
  observeEvent(list(input$g_ap, input$g_yr, input$g_cat), new_flight(), ignoreInit = FALSE)
  observeEvent(input$g_reset, { g$n <- 0; g$you <- 0; g$model <- 0 })
  score_guess <- function(guess) {
    if (is.null(g$cur) || !is.null(g$guess)) return()
    g$guess <- guess; act <- g$cur$recovered == 1
    g$n <- g$n + 1; g$you <- g$you + (guess == act); g$model <- g$model + ((g$cur$p >= .5) == act)
  }
  observeEvent(input$g_yes, score_guess(TRUE))
  observeEvent(input$g_no,  score_guess(FALSE))

  output$g_card <- renderUI({
    x <- g$cur
    if (is.null(x)) return(div(class = "cardx", "No held-out connections match these filters. Try ‘Any’."))
    ground <- x$sched_turnaround + 15 - x$ArrDelay
    div(class = "cardx flightcard",
      div(class = "eyebrow", sprintf("%s · %s", x$airport, format(x$pred_date, "%a %d %b %Y"))),
      HTML(sprintf(paste0("Lands at <b>%02d:00</b>, <b>%d min late</b>, with a <b>%d-min</b> scheduled turnaround ",
                          "(<b>%d min</b> of ground time before the on-time limit).<br>",
                          "Weather: <b>%s</b>, visibility %.1f km, wind %.0f m/s, %.0f°C. ",
                          "Scheduled movements in the next hour: <b>%d</b>."),
                   as.integer(x$pred_hour), as.integer(x$ArrDelay), as.integer(x$sched_turnaround), as.integer(max(ground, 0)),
                   x$flight_cat, x$vis_km, x$wnd_ms, x$tmp_c, as.integer(x$traffic_next))),
      div(style = "font-size:22px;margin-top:10px;font-weight:700;color:#14213d", "Will its next flight leave less than 15 minutes late?"))
  })
  output$g_buttons <- renderUI({
    if (is.null(g$cur) || !is.null(g$guess)) return(NULL)
    div(style = "margin-bottom:16px",
      actionButton("g_yes", "✅ It recovers", class = "btn-success btn-big"),
      actionButton("g_no", "⏰ It stays late", class = "btn-danger btn-big"))
  })
  output$g_reveal <- renderUI({
    x <- g$cur; if (is.null(x) || is.null(g$guess)) return(NULL)
    act <- x$recovered == 1; mcall <- x$p >= .5
    mark <- function(ok) if (ok) span(class = "up", "✓ right") else span(class = "down", "✗ wrong")
    div(class = "board",
      div(class = "lbl", "WHAT ACTUALLY HAPPENED"),
      div(class = "status mono", style = sprintf("color:%s", if (act) "#3ddc84" else "#ff6b5b"),
          if (act) "RECOVERED" else "STAYED LATE"),
      br(),
      fluidRow(
        column(6, div(class = "lbl", "YOU SAID"), div(class = "val", if (g$guess) "recovers" else "stays late"), mark(g$guess == act)),
        column(6, div(class = "lbl", "MODEL SAID"), div(class = "val", sprintf("%s (%s)", if (mcall) "recovers" else "stays late", pct(x$p))), mark(mcall == act))),
      br(), actionButton("g_new2", "Next flight →", class = "btn-warning"))
  })
  observeEvent(input$g_new2, new_flight())
  output$g_score <- renderUI({
    fluidRow(
      column(6, div(class = "lbl", style = "color:#6b7385", "YOU"), div(class = "score", sprintf("%d/%d", g$you, g$n))),
      column(6, div(class = "lbl", style = "color:#6b7385", "MODEL"), div(class = "score", style = "color:#e07a2f", sprintf("%d/%d", g$model, g$n))))
  })
  batch <- eventReactive(input$g_batch, {
    s <- pool(); if (!nrow(s)) return(NULL)
    s <- prep_features(s, airports); s[, p := predict_model(M$models$expanded_logit, "", s)]; s
  })
  output$g_batch_out <- renderUI({
    s <- batch(); if (is.null(s)) return(p("No connections match these filters."))
    tagList(
      div(class = "score", style = "font-size:30px", sprintf("%.1f%%", 100 * mean((s$p >= .5) == (s$recovered == 1)))),
      p(class = "note", sprintf("correct on %s connections. Always guessing the more common outcome would score %.1f%%.",
                                format(nrow(s), big.mark = ","), 100 * max(mean(s$recovered), 1 - mean(s$recovered)))))
  })

  # ---------------- Results / pipeline ----------------
  output$figure <- renderImage({
    f <- file.path(FIG_DIR, input$fig)
    validate(need(file.exists(f), paste("Figure not found:", input$fig, "- run scripts/04_models.R")))
    list(src = f, contentType = "image/png", width = "100%", alt = input$fig)
  }, deleteFile = FALSE)
  output$t_year   <- renderTable(rnd(read_res("metrics_by_year.csv")), digits = 4)
  output$t_boot   <- renderTable(rnd(read_res("bootstrap_brier_delta_by_year.csv")), digits = 4)
  output$t_rt     <- renderTable(rnd(read_res("frozen_vs_retrained.csv")), digits = 4)
  output$t_cal    <- renderTable(rnd(read_res("calibration_by_year.csv")), digits = 3)
  output$t_sens   <- renderTable(rnd(read_res("sensitivity.csv")), digits = 4)
  output$t_val    <- renderTable(rnd(read_res("validation_2019_q4.csv")), digits = 4)
  output$t_funnel <- renderTable(rnd(read_res("connection_funnel.csv")))
  output$t_wx     <- renderTable(rnd(read_res("weather_quality_by_airport.csv")), digits = 1)
  output$t_loao   <- renderTable(rnd(read_res("leave_one_airport_out.csv")), digits = 4)
}

shinyApp(ui, server)
