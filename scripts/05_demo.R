# 05_demo.R  --  terminal backup for the live demo (use app.R for the interactive version)
#  What-if: Rscript scripts/05_demo.R airport=SFO date=2022-07-15 hour=17 arr_delay=45 turnaround=75 temp=10 wind=1 vis=0.4
#  Replay : Rscript scripts/05_demo.R replay=10          # random held-out 2020-2022 connections: prediction vs. what happened
source("config.R"); source("R/utils.R")
suppressPackageStartupMessages(library(data.table))
M <- readRDS(file.path(OUT_DIR, "models.rds")); airports <- M$airports
use_m <- names(M$models)[!grepl("xgb", names(M$models)) | requireNamespace("xgboost", quietly = TRUE)]
args <- commandArgs(trailingOnly = TRUE)
kv <- setNames(sub(".*=", "", args), sub("=.*", "", args))
g  <- function(k, default) if (!is.na(kv[k])) as.numeric(kv[k]) else default
add_preds <- function(nd) {
  nd <- prep_features(nd, airports)
  for (m in use_m) set(nd, j = paste0("p_", m), value = round(predict_model(M$models[[m]], m, nd, M$feats, airports), 3))
  nd
}

if (!is.na(kv["replay"])) {
  s <- readRDS(file.path(OUT_DIR, "test_sample_for_demo.rds"))
  s <- add_preds(s[sample.int(nrow(s), as.integer(kv["replay"]))])
  s[, correct := ifelse((p_expanded_logit >= .5) == (recovered == 1), "yes", "no")]
  print(s[, c("pred_date", "airport", "pred_hour", "ArrDelay", "sched_turnaround", "flight_cat",
              grep("^p_", names(s), value = TRUE), "recovered", "correct"), with = FALSE])
  cat("(recovered: 1 = next departure < 15 min late; correct uses the expanded model at P >= 0.5)\n")
} else {
  ap <- if (!is.na(kv["airport"])) toupper(kv["airport"]) else "ATL"; stopifnot(ap %in% airports)
  med <- M$med_traffic[airport == ap]$med_traffic
  dt  <- if (!is.na(kv["date"])) as.IDate(kv["date"]) else as.IDate("2022-07-15")
  nd <- data.table(airport = ap, pred_date = dt, pred_hour = g("hour", 17), arr_delay_h = g("arr_delay", 45) / 60,
                   turn_h = g("turnaround", 75) / 60, tmp_c = g("temp", M$typical_weather$tmp_c),
                   wnd_ms = g("wind", M$typical_weather$wnd_ms), vis_km = g("vis", 16),
                   traffic_rel = g("movements", med) / med)
  out <- add_preds(nd)
  cat(sprintf("%s on %s at %02d:00: aircraft arrives %g min late with %g min scheduled turnaround; visibility %g km.\n",
              ap, format(dt), g("hour", 17), g("arr_delay", 45), g("turnaround", 75), g("vis", 16)))
  for (m in use_m) cat(sprintf("  %-15s P(recovery) = %5.1f%%\n", m, 100 * out[[paste0("p_", m)]]))
  cat("(probability the next departure leaves < 15 min late)\n")
}
