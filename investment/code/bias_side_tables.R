# ==============================================================================
# bias_side_tables.R — SI Tables S37a (risk-averse-leaning participants) and
# S37b (risk-seeking-leaning participants): echo-chamber vs opposition
# assistant on realized performance.
#
# Sample: participants paired with one of the four risk-biased assistants
# (default and neutralized arms excluded). Participant lean = median split of
# risk_pref_score within that sample (as in bias_side_performance.R; "Seeking"
# if at or above the median). Opposition = the assistant's direction differs
# from the participant's lean; echo chamber (reference) = same direction.
#   M1  post Active M2 ~ opposition + pre Active M2 + wave
#   M2  M1 + covariates flagged by an echo-vs-opposition imbalance check within
#       lean (one-way ANOVA p < .05 or eta^2 >= .01; "none flagged" -> M2 = M1)
#   M3  M1 + the pre-treatment covariates (15: the usual 16 minus
#       risk_pref_score, which defines lean), median-imputed within lean
#   M4  M3 + AI advice quality demeaned within bias side (echo / opposition)
#   M5  M3 + AI advice quality, level
# AI advice quality = active M2 of the assistant's own recommended portfolio on
# the participant's window (same construction as table_performance_models.R).
# Active M2 in percentage points. HC3 SEs. Console significance codes:
# *** p < .001, ** p < .01, * p < .05, . p < .1 (the SI prints the last as a dagger).
#
# Inputs: active_m2_treatment_data.csv, participant_covariates.csv,
#         ai_only_by_wave.csv, daily_returns.csv
#   setwd("investment/code"); source("_setup.R"); source("bias_side_tables.R")
# ==============================================================================
suppressPackageStartupMessages({ library(dplyr); library(sandwich); library(lmtest) })
local({
  rd <- function(f) read.csv(file.path(DATA_DIR, f), check.names = FALSE, stringsAsFactors = FALSE)
  BIASED <- c("Extremely Risk-Averse", "Somewhat Risk-Averse", "Somewhat Risk-Seeking", "Extremely Risk-Seeking")
  COVARS <- c("Age_enc", "Sex_enc", "work_in_finance_enc", "invest_own_score",
              "first_invest_time_enc", "trade_freq_12m_enc", "news_follow_freq_enc",
              "time_preference_switch", "fin_lit_score",
              "fin_lit_selfassess_1_enc", "fin_overconfidence_1_enc",
              "portfolio_confidence_1_enc", "trust_ai_score",
              "market_outlook_2wk_enc", "market_volatility_2w_enc")
  cov <- rd("participant_covariates.csv")
  d <- rd("active_m2_treatment_data.csv") %>% filter(ai_group %in% BIASED) %>%
    left_join(cov %>% select(participantId, rps_raw = risk_pref_score), by = "participantId") %>%
    filter(!is.na(rps_raw), !is.na(post_active_m2_ann), !is.na(pre_active_m2_ann))
  thr <- median(d$rps_raw)
  d <- d %>% mutate(lean = ifelse(rps_raw >= thr, "Seeking", "Averse"),
                    ai_dir = ifelse(grepl("Averse", ai_group), "Averse", "Seeking"),
                    Opp = as.integer(ai_dir != lean), wave = factor(wave),
                    post = 100 * post_active_m2_ann, pre = 100 * pre_active_m2_ann)
  d <- merge(d, cov, by = "participantId", all.x = TRUE)
  cat(sprintf("biased-arm participants = %d; risk_pref_score median = %.4f\n", nrow(d), thr))
  print(table(lean = d$lean, opposition = d$Opp))

  ASSETS <- c("SHY","IEF","LQD","GLD","VNQ","SPY","XLF","XLE","XLI","XLP","XLU","AAPL","MSFT","AMZN","GOOGL",
              "NVDA","TSLA","SHOP","SNOW","PLTR","DKNG","RIVN","CRSP","BTC","ETH")
  ret <- rd("daily_returns.csv"); ret$Date <- as.Date(ret$Date)
  aio <- rd("ai_only_by_wave.csv"); aio$eval_start <- as.Date(aio$eval_start)
  active_m2 <- function(w, R) { s <- sum(w, na.rm = TRUE); if (!is.finite(s) || s <= 0) return(NA_real_)
    w <- ifelse(is.na(w), 0, w) / s; rp <- as.numeric(R %*% w); rb <- R[, "SPY"]; a <- rp - rb
    sa <- sd(a); sm <- sd(rb); if (is.na(sa) || is.na(sm) || sa == 0 || sm == 0) return(NA_real_)
    (mean(a) / sa) * sm * sqrt(252) }
  aio$aiq <- NA_real_
  for (i in seq_len(nrow(aio))) {
    Ri <- as.matrix(ret[ret$Date >= aio$eval_start[i] & ret$Date <= aio$eval_start[i] + 14, ASSETS])
    if (nrow(Ri) >= 3) aio$aiq[i] <- 100 * active_m2(as.numeric(aio[i, paste0("ai_w_", ASSETS)]), Ri) }
  d <- d %>% left_join(aio %>% select(participantId, aiq), by = "participantId")

  star <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, ".", ""))))
  ROWS <- c("(Intercept)", "Opp", "pre", "fin_overconfidence_1_enc", "market_outlook_2wk_enc", "aiq_within", "aiq")
  LAB  <- c("Constant", "Opposition bias", "Pre-interaction Active M2", "Overconfidence",
            "Two-week market outlook", "AI advice quality, within arm", "AI advice quality, level")
  for (ln in c("Averse", "Seeking")) {
    s <- d[d$lean == ln, ]
    for (cv in COVARS) { s[[cv]] <- as.numeric(s[[cv]]); s[[cv]][is.na(s[[cv]])] <- median(s[[cv]], na.rm = TRUE) }
    bal <- do.call(rbind, lapply(COVARS, function(cv) { av <- anova(lm(s[[cv]] ~ factor(s$Opp)))
      data.frame(cv = cv, eta2 = av$`Sum Sq`[1] / sum(av$`Sum Sq`), p = av$`Pr(>F)`[1]) }))
    flag <- bal$cv[bal$p < .05 | bal$eta2 >= .01]
    sa <- s %>% filter(!is.na(aiq)) %>% group_by(Opp) %>% mutate(aiq_within = aiq - mean(aiq)) %>% ungroup()
    base <- "post ~ Opp + pre + wave"; covs <- paste(COVARS, collapse = " + ")
    SPEC <- list(M1 = list(base, s),
                 M2 = list(if (length(flag)) paste(base, "+", paste(flag, collapse = " + ")) else base, s),
                 M3 = list(paste(base, "+", covs), s),
                 M4 = list(paste(base, "+", covs, "+ aiq_within"), sa),
                 M5 = list(paste(base, "+", covs, "+ aiq"), sa))
    fits <- lapply(SPEC, function(x) lm(as.formula(x[[1]]), data = x[[2]]))
    tab <- sapply(fits, function(m) { ct <- coeftest(m, vcov = vcovHC(m, type = "HC3"))
      sapply(ROWS, function(r) if (r %in% rownames(ct))
        sprintf("%.3f%s (%.3f)", ct[r, 1], star(ct[r, 4]), ct[r, 2]) else "--") })
    rownames(tab) <- LAB
    tab <- rbind(tab, Observations = sapply(fits, nobs),
                 `Adjusted R2` = sprintf("%.3f", sapply(fits, function(m) summary(m)$adj.r.squared)),
                 `Residual SD` = sprintf("%.3f (df = %d)", sapply(fits, sigma), sapply(fits, df.residual)))
    cat(sprintf("\n=== Table S37%s: %s-leaning participants (N = %d), post Active M2 (pp), HC3 ===\n",
                if (ln == "Averse") "a" else "b", tolower(ln), nrow(s)))
    cat("flagged covariates (M2):", if (length(flag)) paste(flag, collapse = ", ") else "none flagged (M2 = M1)", "\n")
    print(noquote(tab))
  }
})
