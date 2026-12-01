# 03_build_connections.R
# Build aircraft connections at every study airport, recovery labels, weather and traffic features.
# Output: <OUT_DIR>/connections.rds  +  results/connection_funnel.csv (+ summaries)
#
# connections.rds also keeps, for SENSITIVITY analyses only (never used as predictors):
#   next_cancelled  : the aircraft's next flight was cancelled (excluded from the main cohort)
#   stable_rotation : the inbound->outbound flight-number pair is the usual one that month
#                     (guards against aircraft swaps decided after the delay; see README)
#   *_l10 columns   : weather from observations at least WX_LAG_MIN minutes before prediction time
source("config.R"); source("R/utils.R")

f  <- readRDS(file.path(OUT_DIR, "flights_clean.rds"))
wx <- readRDS(file.path(OUT_DIR, "weather_clean.rds"))
tzmap <- get_airport_tz(DATA_DIR)

# ---- 1. aircraft sequences, built ONCE from ALL flights (incl. cancelled/diverted) ----
setorder(f, Tail_Number, order_time, CRSDepTime)
f[, `:=`(nxt_airline  = shift(Operating_Airline, 1L, type = "lead"),
         nxt_origin   = shift(Origin,            1L, type = "lead"),
         nxt_dep_utc  = shift(dep_utc,           1L, type = "lead"),
         nxt_depdelay = shift(DepDelay,          1L, type = "lead"),
         nxt_cancel   = shift(Cancelled,         1L, type = "lead"),
         nxt_unknown  = shift(time_unknown,      1L, type = "lead"),
         nxt_fltnum   = shift(Flight_Number_Operating_Airline, 1L, type = "lead")),
  by = Tail_Number]

build_airport <- function(ap) {
  ap_tz <- tzmap$tz[tzmap$iata == ap]; stopifnot(length(ap_tz) == 1)
  wxa <- wx[airport == ap]
  if (!nrow(wxa)) { warning("no weather for ", ap, ": skipped"); return(NULL) }
  setorder(wxa, wx_sec)
  funnel <- list()
  # funnel counts the MAIN cohort only (rows whose next flight operated)
  step <- function(label, d) {
    n <- if ("next_cancelled" %in% names(d)) sum(!d$next_cancelled) else nrow(d)
    funnel[[length(funnel) + 1]] <<- data.table(airport = ap, step = label, n = n); d }

  # scheduled traffic at this airport (all scheduled movements, incl. later-cancelled)
  ev <- sort(c(f[Dest == ap & !is.na(arr_utc), arr_utc], f[Origin == ap & !is.na(dep_utc), dep_utc]))
  cov_end <- local_to_utc(max(f$FlightDate) + 1L, 0L, ap_tz)       # end of loaded data (local midnight)

  c0 <- step("flights arriving at airport", f[Dest == ap])
  c0 <- step("operated, arrival delay known", c0[!Cancelled & !Diverted & !is.na(ArrDelay)])
  c0 <- step("valid timestamps", c0[!time_unknown & !arr_inconsistent])
  c0 <- step("aircraft has a next flight", c0[!is.na(nxt_origin) & !nxt_unknown])
  c0 <- step("next flight leaves same airport, same airline", c0[nxt_origin == Dest & nxt_airline == Operating_Airline])
  c0[, sched_turnaround := (nxt_dep_utc - arr_utc) / 60]
  c0 <- step(sprintf("scheduled turnaround %d-%d min", MIN_TURN, MAX_TURN),
             c0[sched_turnaround >= MIN_TURN & sched_turnaround <= MAX_TURN])

  # usual rotation: share of days in the month this inbound flight number was followed by this outbound
  # flight number (computed over ALL connections, delayed or not). Sensitivity cohort only.
  c0[, ym := format(FlightDate, "%Y-%m")]
  c0[, in_days := .N, by = .(Operating_Airline, Flight_Number_Operating_Airline, Origin, ym)]
  c0[, pair_days := .N, by = .(Operating_Airline, Flight_Number_Operating_Airline, Origin, nxt_fltnum, ym)]
  c0[, rot_share := pair_days / in_days]
  c0[, stable_rotation := in_days >= ROT_MIN_DAYS & rot_share >= ROT_MIN_SHARE]

  # prediction time = actual arrival; label
  c0[, pred_sec := arr_utc + ArrDelay * 60]
  c0[, time_remaining := (nxt_dep_utc - pred_sec) / 60]
  c0 <- step("arrival delay >= threshold (eligible)", c0[ArrDelay >= DELAY_THRESH])
  n_next_cancel <- c0[nxt_cancel == TRUE, .N]
  c0[, next_cancelled := nxt_cancel %in% TRUE]
  c0[, recovered := fifelse(next_cancelled | is.na(nxt_depdelay), NA_integer_, as.integer(nxt_depdelay < DELAY_THRESH))]
  # keep cancelled-next rows (flagged) for the sensitivity analysis; drop other undefined labels
  c0 <- step("next flight operated (label defined)", c0[next_cancelled | !is.na(recovered)])

  # traffic feature + coverage
  w_sec <- TRAFFIC_WIN_MIN * 60
  c0[, traffic_next := findInterval(pred_sec + w_sec, ev) - findInterval(pred_sec, ev)]
  c0 <- step("traffic window inside loaded data", c0[(pred_sec + w_sec) <= cov_end])

  # weather: latest observation at or before prediction time, max age
  idx <- findInterval(c0$pred_sec, wxa$wx_sec); idx[idx == 0L] <- NA_integer_
  age <- (c0$pred_sec - wxa$wx_sec[idx]) / 60
  ok  <- !is.na(idx) & age <= WX_MAX_AGE_MIN
  c0[, wx_age_min := fifelse(ok, age, NA_real_)]
  for (v in c("tmp_c", "wnd_ms", "vis_km", "ceil_m", "flight_cat")) { val <- wxa[[v]][idx]; val[!ok] <- NA; set(c0, j = v, value = val) }
  # sensitivity: weather that was at least WX_LAG_MIN old (allows for report publication delay)
  idx2 <- findInterval(c0$pred_sec - WX_LAG_MIN * 60, wxa$wx_sec); idx2[idx2 == 0L] <- NA_integer_
  ok2  <- !is.na(idx2) & (c0$pred_sec - wxa$wx_sec[idx2]) / 60 <= WX_MAX_AGE_MIN
  for (v in c("tmp_c", "wnd_ms", "vis_km")) { val <- wxa[[v]][idx2]; val[!ok2] <- NA; set(c0, j = paste0(v, "_l10"), value = val) }
  c0 <- step("weather observation within max age", c0[!is.na(wx_age_min)])
  c0 <- step("complete weather (temp, wind, visibility)", c0[!is.na(tmp_c) & !is.na(wnd_ms) & !is.na(vis_km)])

  # modelling columns
  loc <- as.POSIXlt(.POSIXct(c0$pred_sec, tz = ap_tz))
  c0[, `:=`(airport = ap, prev_origin = Origin,
            pred_date = as.Date(format(.POSIXct(pred_sec, tz = ap_tz), "%Y-%m-%d")),
            pred_year = loc$year + 1900L, pred_hour = loc$hour,
            arr_delay_h = ArrDelay / 60, turn_h = sched_turnaround / 60)]
  keep <- c("airport", "FlightDate", "Operating_Airline", "Tail_Number", "prev_origin", "ArrDelay", "sched_turnaround",
            "time_remaining", "recovered", "pred_date", "pred_year", "pred_hour", "arr_delay_h", "turn_h",
            "tmp_c", "wnd_ms", "vis_km", "ceil_m", "flight_cat", "traffic_next", "wx_age_min",
            "next_cancelled", "stable_rotation", "rot_share", "tmp_c_l10", "wnd_ms_l10", "vis_km_l10",
            "Flight_Number_Operating_Airline", "nxt_fltnum")
  list(conn = c0[, ..keep], funnel = rbindlist(funnel), next_cancelled = data.table(airport = ap, n = n_next_cancel))
}

res <- lapply(names(AIRPORTS), function(ap) { message("Building ", ap); build_airport(ap) })
res <- Filter(Negate(is.null), res)
conn   <- rbindlist(lapply(res, `[[`, "conn"))
funnel <- rbindlist(lapply(res, `[[`, "funnel"))
saveRDS(conn, file.path(OUT_DIR, "connections.rds"))
main <- conn[next_cancelled == FALSE]

funnel[, step := factor(step, levels = unique(step))]
fw <- dcast(funnel, step ~ airport, value.var = "n"); fwrite(fw, file.path(RESULTS_DIR, "connection_funnel.csv"))
cat("\n--- Connection funnel (rows remaining after each step) ---\n"); print(fw)
nc <- rbindlist(lapply(res, `[[`, "next_cancelled")); fwrite(nc, file.path(RESULTS_DIR, "eligible_next_flight_cancelled.csv"))
cat("\nEligible connections whose NEXT flight was cancelled (excluded from main analysis):\n"); print(nc)

cat("\nFinal modelling rows (main cohort):", format(nrow(main), big.mark = ","),
    "  + next-flight-cancelled rows kept for sensitivity:", format(sum(conn$next_cancelled), big.mark = ","), "\n")
cat("Share of main-cohort connections on a stable (usual) rotation:", round(mean(main$stable_rotation), 3), "\n")
cat("\nRecovery rate by airport and year:\n")
print(dcast(main[, .(rate = round(mean(recovered), 3)), by = .(airport, pred_year)], airport ~ pred_year, value.var = "rate"))
cat("\nConnections by airport and flight category (low-visibility coverage):\n")
print(dcast(main[, .N, by = .(airport, flight_cat)], airport ~ flight_cat, value.var = "N", fill = 0))
fwrite(main[, .(n = .N, recovery_rate = mean(recovered)), by = .(airport, pred_year, flight_cat)][order(airport, pred_year, flight_cat)],
       file.path(RESULTS_DIR, "recovery_by_airport_year_weather.csv"))
