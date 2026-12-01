library(data.table)
set.seed(340)

# One row per eligible connection. Needed columns:
#   recovered (0/1), delay, turnaround, airport, hour (0-23), date (Date), year, month
dt <- copy(connections)
TARGET <- 0.70                      

dt[, hour_bin := cut(hour, c(-1, 5, 11, 17, 23),
                     labels = c("00-05", "06-11", "12-17", "18-23"))]
dt[, airport := relevel(factor(airport), ref = "ATL")]
f <- recovered ~ delay + turnaround + airport + hour_bin

##Static model: trained on 2019 only
m19 <- glm(f, data = dt[year == 2019], family = binomial)

results <- list(); by_hour <- list()
for (y in 2020:2022) {
  calib <- dt[year == y & month <= 3]     # first quarter: used ONLY to recalibrate
  eval  <- dt[year == y & month >  3]     # Apr-Dec: used to evaluate every method
  
  eval[, lp := predict(m19, newdata = eval, type = "link")]
  calib[, lp := predict(m19, newdata = calib, type = "link")]
  
#recalibrate the 2019 model's log-odds (intercept + slope) on Q1
  cal <- glm(recovered ~ lp, data = calib, family = binomial)
  #retrain from scratch on the previous year
  mprev <- glm(f, data = dt[year == y - 1], family = binomial)
  
  eval[, p_static  := plogis(lp)]
  eval[, p_recal   := predict(cal, newdata = eval, type = "response")]
  eval[, p_retrain := predict(mprev, newdata = eval, type = "response")]
  
  by_day <- split(eval, eval$date)
  for (pc in c("p_static", "p_recal", "p_retrain")) {
    safe <- eval[get(pc) >= TARGET]
    # day-level bootstrap CI for achieved recovery among "safe" connections
    est <- replicate(300, {
      s <- rbindlist(by_day[sample(length(by_day), replace = TRUE)])
      mean(s[get(pc) >= TARGET]$recovered)
    })
    results[[paste(y, pc)]] <- data.table(
      year = y, method = pc, nominal = TARGET,
      n_safe = nrow(safe), share_safe = nrow(safe) / nrow(eval),
      achieved = mean(safe$recovered),
      gap = mean(safe$recovered) - TARGET,
      ci_lo = quantile(est, .025), ci_hi = quantile(est, .975),
      brier = mean((eval[[pc]] - eval$recovered)^2))
  }

  by_hour[[as.character(y)]] <- eval[p_static >= TARGET,
                                     .(year = y, n = .N, achieved = mean(recovered)), by = hour_bin]
}

res <- rbindlist(results)
print(res[, .(year, method, n_safe, achieved = round(achieved, 3),
              gap = round(gap, 3), ci_lo = round(ci_lo, 3), ci_hi = round(ci_hi, 3),
              brier = round(brier, 4))])
print(rbindlist(by_hour)[order(year, hour_bin)])

fwrite(res, "decision_reliability_results.csv")
