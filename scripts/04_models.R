# 04_models.R
# Does weather + scheduled traffic improve prediction of aircraft delay recovery, and is the model
# reliable across airports, operating conditions and years?
#
#   linear_logit   : airport + arrival delay + scheduled turnaround (straight lines; Week-9 style reference)
#   baseline_logit : airport + smooth(arrival delay) + smooth(turnaround) + hour + day of week + month
#   weather_logit  : baseline + smooth(temperature, wind, visibility)          (separates weather ...)
#   traffic_logit  : baseline + smooth(relative scheduled traffic)             (... from traffic)
#   expanded_logit : baseline + weather + traffic
#   baseline_xgb / expanded_xgb : gradient boosting on the same information (if xgboost is installed)
#
# Train on TRAIN_YEARS (2019); test on each of TEST_YEARS (2020-2022) separately.
# Outputs: results/*.csv, figures/*.png, <OUT_DIR>/models.rds, <OUT_DIR>/test_sample_for_demo.rds
source("config.R"); source("R/utils.R")
set.seed(SEED)
t0 <- proc.time()

d_all <- readRDS(file.path(OUT_DIR, "connections.rds"))
if (!all(c("next_cancelled", "stable_rotation", "tmp_c_l10") %in% names(d_all)))
  stop("connections.rds was made by an older script 03. Rerun: Rscript scripts/03_build_connections.R")
airports <- sort(unique(as.character(d_all$airport)))
d_all <- prep_features(d_all, airports)

# traffic relative to the airport's typical (2019 median) scheduled traffic, so hubs of different size compare
med_tr <- d_all[next_cancelled == FALSE & pred_year %in% TRAIN_YEARS, .(med_traffic = max(median(traffic_next), 1)), by = airport]
d_all[med_tr, on = "airport", traffic_rel := traffic_next / i.med_traffic]
d  <- d_all[next_cancelled == FALSE]               # MAIN cohort: next flight operated
tr <- d[pred_year %in% TRAIN_YEARS]; te <- d[pred_year %in% TEST_YEARS]
cat("Airports:", paste(airports, collapse = ", "), "\nTrain rows:", nrow(tr), " Test rows:", nrow(te), "\n")
stopifnot(nrow(tr) > 100, nrow(te) > 100, length(unique(tr$recovered)) == 2)

# ---- model definitions ---------------------------------------------------
f_linear   <- recovered ~ airport + arr_delay_h + turn_h
f_baseline <- recovered ~ airport + ns(arr_delay_h, df = 5) + ns(turn_h, df = 4) + hour_f + dow_f + month_f
f_weather  <- update(f_baseline, . ~ . + ns(tmp_c, df = 3) + ns(wnd_ms, df = 3) +
                       ns(vis_km, knots = c(1.6, 4.8, 8), Boundary.knots = c(0, 16)))   # FAA LIFR/IFR/MVFR cut-offs
f_traffic  <- update(f_baseline, . ~ . + ns(traffic_rel, df = 3))
f_expanded <- update(f_weather,  . ~ . + ns(traffic_rel, df = 3))
formulas <- list(linear_logit = f_linear, baseline_logit = f_baseline, weather_logit = f_weather,
                 traffic_logit = f_traffic, expanded_logit = f_expanded)
fit_glm  <- function(f, dat) slim_glm(glm(f, data = dat, family = binomial()))

models <- lapply(formulas, fit_glm, dat = tr)
sink(file.path(RESULTS_DIR, "logit_coefficients.txt"))
for (nm in names(formulas)) { cat("\n====", nm, "====\n"); print(summary(glm(formulas[[nm]], data = tr, family = binomial()))) }
sink()

# likelihood-ratio test on training data: do the weather/traffic terms add anything once time is known?
lrt <- anova(glm(f_baseline, data = tr, family = binomial()), glm(f_expanded, data = tr, family = binomial()), test = "Chisq")
capture.output(print(lrt), file = file.path(RESULTS_DIR, "lrt_baseline_vs_expanded.txt"))

base_x <- c("arr_delay_h", "turn_h", "pred_hour", "dow_n", "month_n")
full_x <- c(base_x, "tmp_c", "wnd_ms", "vis_km", "traffic_rel")
feats  <- list(baseline_xgb = base_x, expanded_xgb = full_x)
have_xgb <- requireNamespace("xgboost", quietly = TRUE)
fit_xgb <- function(x, dat) xgboost::xgb.train(
  params = list(objective = "binary:logistic", max_depth = 5, eta = 0.05, subsample = 0.8, colsample_bytree = 0.8, nthread = 4),
  data = xgboost::xgb.DMatrix(design_matrix(dat, x, airports), label = dat$recovered), nrounds = 400, verbose = 0)
if (have_xgb) { models$baseline_xgb <- fit_xgb(base_x, tr); models$expanded_xgb <- fit_xgb(full_x, tr) } else
  message("xgboost not installed: skipping gradient-boosting models")

for (nm in names(models)) te[, (nm) := predict_model(models[[nm]], nm, te, feats, airports)]
te[, constant := mean(tr$recovered)]
model_names <- c("constant", names(models))

# ---- 1. overall metrics: by year, and by airport ---------------------------
mt <- function(s, extra) rbindlist(lapply(model_names, function(m) c(extra, list(model = m), metrics_row(s[[m]], s$recovered))))
res_year <- rbindlist(lapply(TEST_YEARS, function(yr) mt(te[pred_year == yr], list(year = yr))))
res_ap   <- rbindlist(lapply(airports,   function(a)  mt(te[airport == a],    list(airport = a))))
fwrite(res_year, file.path(RESULTS_DIR, "metrics_by_year.csv")); fwrite(res_ap, file.path(RESULTS_DIR, "metrics_by_airport.csv"))
r4 <- function(x) x[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 4) else z)]
cat("\n--- Metrics by test year (mean_pred vs base_rate = calibration in the large) ---\n"); print(r4(res_year))
cat("\n--- Metrics by airport (all test years) ---\n"); print(r4(res_ap))

# ---- 2. day-level bootstrap of Brier differences ---------------------------
boot_delta <- function(s, m_base, m_exp, B = N_BOOT) {
  s <- copy(s); s[, `:=`(se_b = (get(m_base) - recovered)^2, se_e = (get(m_exp) - recovered)^2)]
  a <- s[, .(n = .N, sb = sum(se_b), se = sum(se_e)), by = pred_date]      # resample whole DAYS
  dl <- replicate(B, { i <- sample.int(nrow(a), replace = TRUE); (sum(a$se[i]) - sum(a$sb[i])) / sum(a$n[i]) })
  c(delta = (sum(a$se) - sum(a$sb)) / sum(a$n), lo = unname(quantile(dl, .025)), hi = unname(quantile(dl, .975)))
}
comparisons <- list(c("baseline_logit", "expanded_logit"), c("baseline_logit", "weather_logit"),
                    c("baseline_logit", "traffic_logit"), c("linear_logit", "baseline_logit"))
if (have_xgb) comparisons <- c(comparisons, list(c("baseline_xgb", "expanded_xgb")))
bt <- rbindlist(lapply(comparisons, function(cmp) rbindlist(lapply(c(as.list(TEST_YEARS), "ALL"), function(yr) {
  s <- if (identical(yr, "ALL")) te else te[pred_year == yr]
  data.table(comparison = paste(cmp[2], "minus", cmp[1]), year = as.character(yr), t(boot_delta(s, cmp[1], cmp[2])))
}))))
fwrite(bt, file.path(RESULTS_DIR, "bootstrap_brier_delta_by_year.csv"))
cat("\n--- Brier differences with 95% day-bootstrap CI (negative = second model better) ---\n"); print(r4(bt))

# ---- 3. performance across operating conditions (test years pooled) ------
qq <- quantile(tr$traffic_rel, c(.25, .5, .75))
te[, traffic_q := cut(traffic_rel, c(-Inf, qq, Inf), labels = c("Q1 low", "Q2", "Q3", "Q4 high"))]
te[, hour_bin  := cut(pred_hour, c(-1, 5, 11, 17, 23), labels = c("00-05", "06-11", "12-17", "18-23"))]
te[, delay_bin := cut(ArrDelay, c(14, 30, 60, 120, Inf), labels = c("15-30", "31-60", "61-120", ">120"))]
sub_tab <- function(var) rbindlist(lapply(levels(droplevels(factor(te[[var]]))), function(l) {
  s <- te[as.character(get(var)) == l]; if (nrow(s) < 50) return(NULL)
  b <- boot_delta(s, "baseline_logit", "expanded_logit", B = 300)
  data.table(variable = var, level = l, n = nrow(s), recovery_rate = round(mean(s$recovered), 3),
             brier_baseline = round(brier(s$baseline_logit, s$recovered), 4), brier_expanded = round(brier(s$expanded_logit, s$recovered), 4),
             auc_baseline = round(auc_roc(s$baseline_logit, s$recovered), 3), auc_expanded = round(auc_roc(s$expanded_logit, s$recovered), 3),
             delta_brier = round(b["delta"], 4), ci_lo = round(b["lo"], 4), ci_hi = round(b["hi"], 4))
}))
sub <- rbindlist(lapply(c("airport", "flight_cat", "traffic_q", "hour_bin", "delay_bin"), sub_tab))
fwrite(sub, file.path(RESULTS_DIR, "performance_by_condition.csv"))
cat("\n--- Expanded vs baseline logit by operating condition ---\n"); print(sub)

# ---- 4. leave-one-airport-out: does the model transfer to an unseen airport? ----
f_noap <- function(f) update(f, . ~ . - airport)
loao <- rbindlist(lapply(airports, function(a) {
  trn <- tr[airport != a]; tst <- te[airport == a]
  if (nrow(tst) < 50 || nrow(trn) < 100) return(NULL)
  tst[, `:=`(baseline_logit = predict_model(fit_glm(f_noap(f_baseline), trn), "", tst),
             expanded_logit = predict_model(fit_glm(f_noap(f_expanded), trn), "", tst))]
  b <- boot_delta(tst, "baseline_logit", "expanded_logit", B = 300)
  data.table(held_out_airport = a, n = nrow(tst),
             auc_baseline = round(auc_roc(tst$baseline_logit, tst$recovered), 3), auc_expanded = round(auc_roc(tst$expanded_logit, tst$recovered), 3),
             brier_baseline = round(brier(tst$baseline_logit, tst$recovered), 4),
             brier_expanded = round(brier(tst$expanded_logit, tst$recovered), 4), delta_brier = round(b["delta"], 4),
             ci_lo = round(b["lo"], 4), ci_hi = round(b["hi"], 4))
}))
fwrite(loao, file.path(RESULTS_DIR, "leave_one_airport_out.csv")); cat("\n--- Leave-one-airport-out ---\n"); print(loao)

# ---- 4b. calibration, measured separately from discrimination -----------------
# intercept (calibration-in-the-large): 0 = right on average; > 0 = model UNDER-predicts recovery.
# slope: 1 = ideal; < 1 = predictions too extreme (overconfident); > 1 = too timid.
# Evaluation only: nothing here changes any prediction. 95% CIs are cluster-robust by day.
robust_vcov <- function(X, y, mu, cl) {
  w <- mu * (1 - mu); B <- solve(crossprod(X, X * w)); U <- X * (y - mu)
  B %*% crossprod(rowsum(U, cl)) %*% B
}
calib <- function(p, y, cl) {
  lp <- qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6)); cl <- as.integer(factor(cl))
  f1 <- suppressWarnings(glm(y ~ 1, offset = lp, family = binomial(), start = 0)); a <- unname(coef(f1)[1])
  sa <- sqrt(robust_vcov(matrix(1, length(y)), y, fitted(f1), cl)[1, 1])
  f2 <- suppressWarnings(glm(y ~ lp, family = binomial(), start = c(0, 1))); b <- unname(coef(f2)[2])
  sb <- sqrt(robust_vcov(cbind(1, lp), y, fitted(f2), cl)[2, 2])
  bins <- cut(p, unique(quantile(p, 0:10 / 10)), include.lowest = TRUE)
  ece  <- sum(tapply(seq_along(p), bins, function(i) length(i) * abs(mean(y[i]) - mean(p[i])))) / length(p)
  data.table(cal_intercept = a, int_lo = a - 1.96 * sa, int_hi = a + 1.96 * sa,
             cal_slope = b, slope_lo = b - 1.96 * sb, slope_hi = b + 1.96 * sb, ece = ece)
}
cal_models <- setdiff(model_names, "constant")
cal_year <- rbindlist(lapply(c(as.list(TEST_YEARS), "ALL"), function(yr) {
  s <- if (identical(yr, "ALL")) te else te[pred_year == yr]
  rbindlist(lapply(cal_models, function(m) data.table(year = as.character(yr), model = m, n = nrow(s), calib(s[[m]], s$recovered, s$pred_date))))
}))
cal_ap <- rbindlist(lapply(airports, function(a) {
  s <- te[airport == a]
  rbindlist(lapply(intersect(c("baseline_logit", "expanded_logit", "expanded_xgb"), cal_models), function(m)
    data.table(airport = a, model = m, n = nrow(s), calib(s[[m]], s$recovered, s$pred_date))))
}))
fwrite(cal_year, file.path(RESULTS_DIR, "calibration_by_year.csv")); fwrite(cal_ap, file.path(RESULTS_DIR, "calibration_by_airport.csv"))
cat("\n--- Calibration by test year (intercept 0 and slope 1 are ideal; 95% CI clustered by day) ---\n"); print(r4(cal_year))
cat("\n--- Calibration by airport (all test years) ---\n"); print(r4(cal_ap))

# ---- 4c. sensitivity analyses (questions a reviewer will ask) -----------------
sens_row <- function(label, s, pb, pe) {
  s <- copy(s); s[, `:=`(baseline_logit = pb, expanded_logit = pe)]
  b <- boot_delta(s, "baseline_logit", "expanded_logit", B = 300); ce <- calib(pe, s$recovered, s$pred_date)
  data.table(analysis = label, n = nrow(s), recovery_rate = mean(s$recovered),
             brier_baseline = brier(pb, s$recovered), brier_expanded = brier(pe, s$recovered),
             delta = b[["delta"]], delta_lo = b[["lo"]], delta_hi = b[["hi"]],
             auc_baseline = auc_roc(pb, s$recovered), auc_expanded = auc_roc(pe, s$recovered),
             cal_intercept_expanded = ce$cal_intercept, cal_slope_expanded = ce$cal_slope)
}
sens <- list(sens_row("main analysis", te, te$baseline_logit, te$expanded_logit))
# (a) a cancelled next flight counts as NOT recovered (models refit on 2019 with the same rule)
dc <- copy(d_all); dc[next_cancelled == TRUE, recovered := 0L]
trc <- dc[pred_year %in% TRAIN_YEARS]; tec <- dc[pred_year %in% TEST_YEARS]
sens[[2]] <- sens_row("cancelled next flight = not recovered", tec,
                      predict_model(fit_glm(f_baseline, trc), "", tec), predict_model(fit_glm(f_expanded, trc), "", tec))
# (b) only connections on the usual (stable) rotation: limits aircraft swaps decided after the delay
ts <- te[stable_rotation == TRUE]
sens[[3]] <- sens_row(sprintf("stable rotations only (%.0f%% of test rows)", 100 * nrow(ts) / nrow(te)), ts, ts$baseline_logit, ts$expanded_logit)
# (c) weather only from observations at least WX_LAG_MIN old (publication delay); expanded model refit
lag_it <- function(x) { x <- copy(x)[!is.na(tmp_c_l10) & !is.na(wnd_ms_l10) & !is.na(vis_km_l10)]
  x[, `:=`(tmp_c = tmp_c_l10, wnd_ms = wnd_ms_l10, vis_km = pmin(vis_km_l10, 16))]; x }
trl <- lag_it(tr); tel <- lag_it(te)
sens[[4]] <- sens_row(sprintf("weather at least %d min old", WX_LAG_MIN), tel, tel$baseline_logit,
                      predict_model(fit_glm(f_expanded, trl), "", tel))
sens <- rbindlist(sens)
fwrite(sens, file.path(RESULTS_DIR, "sensitivity.csv"))
cat("\n--- Sensitivity analyses (delta = Brier expanded - baseline, 95% day-bootstrap CI) ---\n"); print(r4(sens))

# ---- 4d. model choice justified inside 2019 only (never using the test years) --------
# train Jan-Sep 2019, validate Oct-Dec 2019. Month terms dropped here (Oct-Dec unseen in Jan-Sep).
v_tr <- tr[month_n <= 9]; v_va <- tr[month_n >= 10]
val <- rbindlist(lapply(names(formulas), function(m) {
  f <- if (m == "linear_logit") formulas[[m]] else update(formulas[[m]], . ~ . - month_f)
  p <- predict_model(fit_glm(f, v_tr), "", v_va)
  data.table(model = m, n_valid = nrow(v_va), brier = brier(p, v_va$recovered), auc = auc_roc(p, v_va$recovered),
             calib(p, v_va$recovered, v_va$pred_date)[, .(cal_intercept, cal_slope)])
}))
fwrite(val, file.path(RESULTS_DIR, "validation_2019_q4.csv"))
cat("\n--- Model choice check inside 2019 (train Jan-Sep, validate Oct-Dec; no test data) ---\n"); print(r4(val))

# ---- 5. reliability over time: frozen 2019 model vs retraining on the previous year ----
retrain_years <- intersect(TEST_YEARS, (min(TEST_YEARS) + 1):max(TEST_YEARS))
rt <- rbindlist(lapply(retrain_years, function(yr) {
  trn <- d[pred_year == yr - 1]; tst <- te[pred_year == yr]
  rbindlist(lapply(c("baseline_logit", "expanded_logit"), function(m) {
    p_new <- predict_model(fit_glm(formulas[[m]], trn), m, tst)
    rbind(data.table(year = yr, model = m, training = paste0("frozen (", paste(TRAIN_YEARS, collapse = ","), ")"), t(unlist(metrics_row(tst[[m]], tst$recovered)))),
          data.table(year = yr, model = m, training = paste0("retrained (", yr - 1, ")"), t(unlist(metrics_row(p_new, tst$recovered)))))
  }))
}))
fwrite(rt, file.path(RESULTS_DIR, "frozen_vs_retrained.csv"))
cat("\n--- Frozen 2019 model vs retrained on previous year ---\n"); print(r4(rt))

# ---- 6. figures -------------------------------------------------------------
pal <- c(linear_logit = "grey55", baseline_logit = "#1f4e79", expanded_logit = "#c0392b")

# (a) reliability diagrams by test year
png(file.path(FIG_DIR, "reliability.png"), width = 1800, height = 650, res = 150)
par(mfrow = c(1, length(TEST_YEARS)), mar = c(4, 4, 3, 1))
for (yr in TEST_YEARS) {
  s <- te[pred_year == yr]
  plot(0:1, 0:1, type = "l", lty = 2, col = "grey60", xlab = "Predicted P(recovery)", ylab = "Observed recovery rate", main = yr)
  for (m in names(pal)) {
    b <- cut(s[[m]], unique(quantile(s[[m]], 0:10 / 10)), include.lowest = TRUE)
    pts <- s[, .(x = mean(get(m)), y = mean(recovered)), by = .(bin = b)][order(x)]
    lines(pts$x, pts$y, col = pal[m], lwd = 2); points(pts$x, pts$y, col = pal[m], pch = 16)
  }
  if (yr == TEST_YEARS[1]) legend("topleft", c("linear (Week 9)", "baseline + time", "expanded (+ weather, traffic)"),
                                  col = pal, lwd = 2, pch = 16, bty = "n", cex = .85)
}
dev.off()

# (a2) calibration intercept and slope by year, with 95% CIs
png(file.path(FIG_DIR, "calibration_drift.png"), width = 1600, height = 650, res = 150)
par(mfrow = c(1, 2), mar = c(4, 4.5, 3, 1))
cm <- intersect(c("baseline_logit", "expanded_logit", "expanded_xgb"), cal_models); cc <- c("#1f4e79", "#c0392b", "#e67e22")[seq_along(cm)]
cy <- cal_year[year != "ALL"]; yy <- as.numeric(cy$year)
for (k in 1:2) {
  v <- c("cal_intercept", "cal_slope")[k]; lo <- c("int_lo", "slope_lo")[k]; hi <- c("int_hi", "slope_hi")[k]
  plot(NA, xlim = range(TEST_YEARS) + c(-.3, .3), ylim = range(c(cy[model %in% cm][[lo]], cy[model %in% cm][[hi]], k - 1)),
       xaxt = "n", xlab = "Test year", ylab = c("Calibration intercept (0 = ideal)", "Calibration slope (1 = ideal)")[k],
       main = c("> 0: model under-predicts recovery", "< 1: predictions too extreme")[k])
  axis(1, TEST_YEARS); abline(h = k - 1, lty = 2, col = "grey50")
  for (j in seq_along(cm)) { z <- cy[model == cm[j]]; x <- as.numeric(z$year) + (j - 2) * 0.12
    segments(x, z[[lo]], x, z[[hi]], col = cc[j], lwd = 2); points(x, z[[v]], pch = 16, col = cc[j]) }
  if (k == 1) legend("topright", cm, col = cc, pch = 16, bty = "n", cex = .8)
}
dev.off()

# (b) predicted vs observed recovery rate by year: the COVID shift
png(file.path(FIG_DIR, "calibration_by_year.png"), width = 1100, height = 700, res = 150)
yrs <- sort(unique(d$pred_year))
obs <- d[, .(obs = mean(recovered)), by = pred_year][order(pred_year)]$obs
pall <- prep_features(d, airports); pred19 <- sapply(yrs, function(y) mean(predict_model(models$expanded_logit, "", pall[pred_year == y])))
barplot(rbind(obs, pred19), beside = TRUE, names.arg = yrs, col = c("grey35", "#c0392b"), ylim = c(0, max(obs, pred19) * 1.25),
        ylab = "Recovery rate", main = "Observed vs predicted by the 2019-trained model")
legend("topright", c("observed", "predicted (2019 model)"), fill = c("grey35", "#c0392b"), bty = "n")
dev.off()

# (c) Brier difference by condition with bootstrap CI
png(file.path(FIG_DIR, "delta_brier_by_condition.png"), width = 1500, height = 1100, res = 150)
sub[, lab := paste0(variable, ": ", level)]; yy <- rev(seq_len(nrow(sub)))
par(mar = c(4, 12, 2, 1))
plot(sub$delta_brier, yy, xlim = range(c(sub$ci_lo, sub$ci_hi, 0)), yaxt = "n", pch = 16, ylab = "",
     xlab = "Brier(expanded) - Brier(baseline)   (<0 = weather/traffic helps)")
segments(sub$ci_lo, yy, sub$ci_hi, yy); abline(v = 0, lty = 2); axis(2, yy, sub$lab, las = 1, cex.axis = .7)
dev.off()

# (d) Brier by year for every model
png(file.path(FIG_DIR, "brier_by_year.png"), width = 1200, height = 700, res = 150)
show_m <- intersect(c("constant", "linear_logit", "baseline_logit", "expanded_logit", "baseline_xgb", "expanded_xgb"), model_names)
mat <- sapply(show_m, function(m) res_year[model == m]$brier)
barplot(t(mat), beside = TRUE, names.arg = TEST_YEARS, legend.text = show_m, col = gray.colors(length(show_m), .2, .9),
        args.legend = list(x = "topright", bty = "n", cex = .7), ylab = "Brier score (lower = better)", main = "Held-out performance by year")
dev.off()

# (e) frozen vs retrained
png(file.path(FIG_DIR, "frozen_vs_retrained.png"), width = 1100, height = 700, res = 150)
rr <- rt[model == "expanded_logit"]
barplot(matrix(rr$brier, nrow = 2), beside = TRUE, names.arg = unique(rr$year), col = c("#c0392b", "#1f4e79"),
        ylim = c(0, max(rr$brier) * 1.25), ylab = "Brier score (lower = better)", main = "Expanded model: frozen 2019 vs retrained yearly")
legend("topright", c("frozen (2019)", "retrained on previous year"), fill = c("#c0392b", "#1f4e79"), bty = "n")
dev.off()

# (f) what the model learned: effect curves (ATL, weekday 14:00 in July, typical weather)
png(file.path(FIG_DIR, "effects.png"), width = 1800, height = 650, res = 150)
par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
typ <- tr[, lapply(.SD, median), .SDcols = c("tmp_c", "wnd_ms", "vis_km", "traffic_rel")]
mk <- function(dt) { for (nm in names(typ)) if (!nm %in% names(dt)) dt[, (nm) := typ[[nm]]]; dt }
dl <- seq(15, 180, 5)
plot(NA, xlim = range(dl), ylim = 0:1, xlab = "Incoming arrival delay (min)", ylab = "P(recovery)", main = "Delay and scheduled turnaround")
for (k in seq_along(c(45, 75, 120))) { tt <- c(45, 75, 120)[k]
  g <- prep_features(mk(data.table(airport = airports[1], pred_date = as.IDate("2019-07-17"), pred_hour = 14, arr_delay_h = dl / 60, turn_h = tt / 60)), airports)
  lines(dl, predict_model(models$expanded_logit, "", g), lwd = 2, col = c("#c0392b", "#e67e22", "#1f4e79")[k]) }
legend("topright", paste(c(45, 75, 120), "min turnaround"), col = c("#c0392b", "#e67e22", "#1f4e79"), lwd = 2, bty = "n")
hrs <- 0:23
g <- prep_features(mk(data.table(airport = airports[1], pred_date = as.IDate("2019-07-17"), pred_hour = hrs, arr_delay_h = 0.5, turn_h = 1.25)), airports)
n_hr <- tr[, .N, by = pred_hour][match(hrs, pred_hour)]$N; n_hr[is.na(n_hr)] <- 0
thin <- n_hr < 1000                                                  # few training connections: unreliable estimate
ph <- predict_model(models$expanded_logit, "", g)
plot(hrs, ph, type = "l", col = "grey70", ylim = 0:1, xlab = "Local hour of arrival", ylab = "P(recovery)",
     main = "Time of day (30 min late, 75 min turn)")
points(hrs, ph, pch = 16, col = ifelse(thin, "grey70", "#1f4e79"))
if (any(thin)) legend("bottomleft", "grey: < 1,000 training connections", pch = 16, col = "grey70", bty = "n", cex = .8)
vv <- seq(0.2, 16, 0.2)
g <- prep_features(mk(data.table(airport = airports[1], pred_date = as.IDate("2019-07-17"), pred_hour = 14, arr_delay_h = 0.5, turn_h = 1.25, vis_km = vv)), airports)
plot(vv, predict_model(models$expanded_logit, "", g), type = "l", lwd = 2, col = "#c0392b", ylim = 0:1,
     xlab = "Visibility (km)", ylab = "P(recovery)", main = "Visibility (30 min late, 75 min turn)")
abline(v = c(1.6, 4.8, 8), lty = 3, col = "grey50"); text(c(0.8, 3.2, 6.4), 0.05, c("LIFR", "IFR", "MVFR"), cex = .8, col = "grey40")
dev.off()

# (g) recovery by airport and visibility category
png(file.path(FIG_DIR, "recovery_by_airport_and_visibility.png"), width = 1200, height = 700, res = 150)
rv <- d[, .(rate = mean(recovered), n = .N), by = .(airport, flight_cat)][n >= 30]
cats <- c("VFR", "MVFR", "IFR", "LIFR")
mat <- sapply(cats, function(cc) sapply(airports, function(a) { z <- rv[airport == a & flight_cat == cc]$rate; if (length(z)) z else NA_real_ }))
barplot(t(mat), beside = TRUE, names.arg = airports, legend.text = cats, args.legend = list(x = "topright", bty = "n"),
        ylab = "Recovery rate", main = "Delay recovery by airport and visibility category")
dev.off()

# ---- 7. save for the demo -------------------------------------------------
ranges <- lapply(tr[, .(tmp_c, wnd_ms, vis_km, traffic_rel)], function(x) unname(quantile(x, c(.01, .99), na.rm = TRUE)))
saveRDS(list(models = models, feats = feats, airports = airports, med_traffic = med_tr, typical_weather = typ,
             train_years = TRAIN_YEARS, ranges = ranges, hour_n = tr[, .N, by = pred_hour]), file.path(OUT_DIR, "models.rds"))
writeLines(capture.output(sessionInfo()), file.path(RESULTS_DIR, "session_info.txt"))
keep <- c("pred_date", "pred_year", "pred_hour", "airport", "Operating_Airline", "Tail_Number", "prev_origin", "ArrDelay",
          "sched_turnaround", "arr_delay_h", "turn_h", "tmp_c", "wnd_ms", "vis_km", "traffic_next", "traffic_rel",
          "flight_cat", "recovered")
saveRDS(te[, intersect(keep, names(te)), with = FALSE], file.path(OUT_DIR, "test_sample_for_demo.rds"))
el <- (proc.time() - t0)[["elapsed"]]
cat(sprintf("\nDone in %.1f minutes. See results/ and figures/\n", el / 60))
writeLines(sprintf("04_models.R elapsed: %.1f min on %s", el / 60, Sys.info()[["nodename"]]), file.path(RESULTS_DIR, "runtime_04_models.txt"))
