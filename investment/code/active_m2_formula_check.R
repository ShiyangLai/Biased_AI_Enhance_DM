# ==============================================================================
# active_m2_formula_check.R — recomputes the shipped pre/post active M2 values
# from the participants' portfolio weights and the daily returns, documenting
# the exact units (SI §2.4).
#
# Formula (upstream/compute_active_m2_bonus.py, and the R re-scoring in
# table_performance_models.R and wave_favored_ai_type.R):
#   active M2 = [mean(a) / sd(a)] x sd(r_SPY) x sqrt(252)
# with a = daily portfolio return minus the SPY daily return, and both SDs
# taken over the participant's daily rows. The first factor is the daily
# information ratio; sqrt(252) annualizes that ratio, while sd(r_SPY) stays on
# the daily scale. The value is therefore 1/sqrt(252) (about 1/15.9) of an M2
# computed with an annualized SPY volatility; the rescaling is a constant, so
# no test, p-value or standardized effect depends on it.
#
# Window: the 15 calendar days from eval_start through eval_start + 14. On
# weekends and US market holidays prices are carried forward, so every
# non-crypto return (SPY included) is exactly 0 on those rows while BTC and
# ETH carry real returns.
#
# Inputs: active_m2_treatment_data.csv, participant_portfolios.csv, daily_returns.csv
#   setwd("investment/code"); source("_setup.R"); source("active_m2_formula_check.R")
# ==============================================================================
local({
  rd <- function(f) read.csv(file.path(DATA_DIR, f), check.names = FALSE, stringsAsFactors = FALSE)
  ASSETS <- c("SHY","IEF","LQD","GLD","VNQ","SPY","XLF","XLE","XLI","XLP","XLU","AAPL","MSFT","AMZN","GOOGL",
              "NVDA","TSLA","SHOP","SNOW","PLTR","DKNG","RIVN","CRSP","BTC","ETH")
  ret <- rd("daily_returns.csv"); ret$Date <- as.Date(ret$Date)
  m <- rd("active_m2_treatment_data.csv"); m$eval_start <- as.Date(m$eval_start)
  d <- merge(m, rd("participant_portfolios.csv"), by = "participantId")
  parts <- function(w, R) { w <- ifelse(is.na(w), 0, w); w <- w / sum(w)
    a <- as.numeric(R %*% w) - R[, "SPY"]; c(ir = mean(a) / sd(a), sm = sd(R[, "SPY"])) }
  res <- t(sapply(seq_len(nrow(d)), function(i) {
    R <- as.matrix(ret[ret$Date >= d$eval_start[i] & ret$Date <= d$eval_start[i] + 14, ASSETS])
    pr <- parts(as.numeric(d[i, paste0("pre_w_",  ASSETS)]), R)
    po <- parts(as.numeric(d[i, paste0("post_w_", ASSETS)]), R)
    c(pre = unname(pr["ir"] * pr["sm"]), post = unname(po["ir"] * po["sm"]),
      rows = nrow(R), spy_zero = sum(R[, "SPY"] == 0)) }))
  chk <- function(shipped, base) { ok <- is.finite(shipped) & is.finite(base)
    c(n = sum(ok), sqrt252 = max(abs(shipped[ok] - base[ok] * sqrt(252))),
      x252 = max(abs(shipped[ok] - base[ok] * 252))) }
  cat("\n=== Active M2 recomputed from weights: max |shipped - recomputed| ===\n")
  print(rbind(pre  = chk(d$pre_active_m2_ann,  res[, "pre"]),
              post = chk(d$post_active_m2_ann, res[, "post"])), digits = 3)
  cat("(column sqrt252 = the formula above; x252 = annualizing sd(r_SPY) as well)\n")
  cat("\ncalendar-day rows per window:\n"); print(table(res[, "rows"]))
  cat("rows per window with SPY return exactly 0 (weekends / market holidays):\n"); print(table(res[, "spy_zero"]))
})
