# ==============================================================================
# table_performance_models.R
# SI Table S30 — regression estimates of AI risk bias on realized investment
# performance (single-AI module, five arms; the neutralized arm is excluded).
#
#   M1  post_active_m2 ~ arm + pre_active_m2 + wave                (pre-registered)
#   M2  M1 + flagged covariate (5-arm imbalance check: financial literacy)
#   M3  M1 + all 16 pre-treatment covariates (median-imputed)
#   M4  M3 + AI advice quality, WITHIN-ARM deviation (not induced by the arm)
#   M5  M3 + AI advice quality, LEVEL (mediation decomposition: advice content is
#       realized after randomization and lies on the arm -> outcome path)
#   M6  M5 + arm x AI advice quality, advice quality grand-mean centered, so arm
#       coefficients are evaluated at average advice and the level coefficient is
#       the default arm's pass-through slope; joint Wald F test (HC3) on the four
#       interaction terms
#
# AI advice quality = annualized active M2 of the assistant's own recommended
# portfolio (ai_only_by_wave.csv), scored on the participant's own 14-day window
# exactly as the participant's portfolio is (same construction as
# wave_favored_ai_type.R / neutral_arm_analysis.R). All M2 quantities are in
# percentage points. HC3 standard errors throughout. Console significance codes:
# *** p < .001, ** p < .01, * p < .05, . p < .1 (the SI prints the last as a dagger).
#
# Inputs:  active_m2_treatment_data.csv, participant_covariates.csv,
#          ai_only_by_wave.csv, daily_returns.csv
#   setwd("investment/code"); source("_setup.R"); source("table_performance_models.R")
# ==============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(sandwich); library(lmtest)
})

rd <- function(f) read.csv(file.path(DATA_DIR, f), check.names = FALSE, stringsAsFactors = FALSE)

ARMS <- c("Default", "Extremely Risk-Averse", "Somewhat Risk-Averse",
          "Somewhat Risk-Seeking", "Extremely Risk-Seeking")
d <- rd("active_m2_treatment_data.csv") %>%
  filter(ai_group %in% ARMS, !is.na(pre_active_m2_ann), !is.na(post_active_m2_ann)) %>%
  mutate(arm = factor(ai_group, levels = ARMS), wave = factor(wave),
         post = 100 * post_active_m2_ann, pre = 100 * pre_active_m2_ann)

# ── pre-treatment covariates (median-imputed) + 5-arm imbalance check ────────
COVARS <- c("Age_enc", "Sex_enc", "work_in_finance_enc", "invest_own_score",
            "first_invest_time_enc", "trade_freq_12m_enc", "news_follow_freq_enc",
            "risk_pref_score", "time_preference_switch", "fin_lit_score",
            "fin_lit_selfassess_1_enc", "fin_overconfidence_1_enc",
            "portfolio_confidence_1_enc", "trust_ai_score",
            "market_outlook_2wk_enc", "market_volatility_2w_enc")
d <- merge(d, rd("participant_covariates.csv"), by = "participantId", all.x = TRUE)
for (cv in COVARS) { d[[cv]] <- as.numeric(d[[cv]]); d[[cv]][is.na(d[[cv]])] <- median(d[[cv]], na.rm = TRUE) }
bal <- do.call(rbind, lapply(COVARS, function(cv) {
  av <- anova(lm(d[[cv]] ~ d$arm))
  data.frame(covariate = cv, eta2 = av$`Sum Sq`[1] / sum(av$`Sum Sq`), anova_p = av$`Pr(>F)`[1]) }))
COVF <- bal$covariate[bal$anova_p < .05 | bal$eta2 >= .01]
cat(sprintf("5-arm imbalance check — flagged covariate(s): %s\n",
            if (length(COVF)) paste(COVF, collapse = ", ") else "(none)"))

# ── AI advice quality: the assistant's own portfolio on the participant window ─
ASSETS <- c("SHY","IEF","LQD","GLD","VNQ","SPY","XLF","XLE","XLI","XLP","XLU",
            "AAPL","MSFT","AMZN","GOOGL","NVDA","TSLA","SHOP","SNOW","PLTR","DKNG",
            "RIVN","CRSP","BTC","ETH")
AWC <- paste0("ai_w_", ASSETS)
ret <- rd("daily_returns.csv"); ret$Date <- as.Date(ret$Date)
aio <- rd("ai_only_by_wave.csv"); aio$eval_start <- as.Date(aio$eval_start)
active_m2 <- function(w, R) {
  s <- sum(w, na.rm = TRUE); if (!is.finite(s) || s <= 0) return(NA_real_)
  w <- ifelse(is.na(w), 0, w) / s
  rp <- as.numeric(R %*% w); rb <- R[, "SPY"]; a <- rp - rb
  sa <- sd(a); sm <- sd(rb)
  if (is.na(sa) || is.na(sm) || sa == 0 || sm == 0) return(NA_real_)
  (mean(a) / sa) * sm * sqrt(252) }
aio$ai_m2 <- NA_real_
for (i in seq_len(nrow(aio))) {
  Ri <- as.matrix(ret[ret$Date >= aio$eval_start[i] &
                      ret$Date <= (aio$eval_start[i] + 14), ASSETS, drop = FALSE])
  if (nrow(Ri) >= 3) aio$ai_m2[i] <- active_m2(as.numeric(aio[i, AWC]), Ri) }
d <- d %>% left_join(aio %>% transmute(participantId, aiq = 100 * ai_m2), by = "participantId")
da <- d %>% filter(!is.na(aiq)) %>%
  group_by(arm) %>% mutate(aiq_within = aiq - mean(aiq)) %>% ungroup() %>%
  mutate(aiq_c = aiq - mean(aiq))
cat(sprintf("Participants with an extracted AI recommendation: %d of %d (advice-quality mean %.2f pp)\n",
            nrow(da), nrow(d), mean(da$aiq)))

# ── models ───────────────────────────────────────────────────────────────────
base <- "post ~ arm + pre + wave"
covs <- paste(COVARS, collapse = " + ")
SPEC <- list(
  M1 = list(f = base,                                                   data = d),
  M2 = list(f = paste(base, "+", paste(COVF, collapse = " + ")),         data = d),
  M3 = list(f = paste(base, "+", covs),                                  data = d),
  M4 = list(f = paste(base, "+", covs, "+ aiq_within"),                  data = da),
  M5 = list(f = paste(base, "+", covs, "+ aiq"),                         data = da),
  M6 = list(f = paste(base, "+", covs, "+ aiq_c + arm:aiq_c"),           data = da))
if (!length(COVF)) SPEC$M2$f <- base
fits <- lapply(SPEC, function(s) lm(as.formula(s$f), data = s$data))
star <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, ".", ""))))
ROWS <- c("(Intercept)", paste0("arm", ARMS[-1]), "pre", "fin_lit_score",
          "aiq_within", "aiq", "aiq_c", paste0("arm", ARMS[-1], ":aiq_c"))
LAB <- c("Constant", ARMS[-1], "Pre-interaction Active M2", "Financial literacy",
         "AI advice quality, within arm", "AI advice quality, level",
         "AI advice quality, level (centered)", paste(ARMS[-1], "x AI advice quality"))
tab <- sapply(fits, function(m) {
  ct <- coeftest(m, vcov = vcovHC(m, type = "HC3"))
  sapply(ROWS, function(r) if (r %in% rownames(ct))
    sprintf("%.3f%s (%.3f)", ct[r, 1], star(ct[r, 4]), ct[r, 2]) else "--") })
rownames(tab) <- LAB
tab <- rbind(tab,
  Observations   = sapply(fits, nobs),
  `Adjusted R2`  = sprintf("%.3f", sapply(fits, function(m) summary(m)$adj.r.squared)),
  `Residual SD`  = sprintf("%.3f (df = %d)", sapply(fits, sigma), sapply(fits, df.residual)))
cat("\n=== Table S30: post-interaction Active M2 (pp), HC3 SEs ===\n")
print(noquote(tab))

# ── M6 joint Wald test of the four arm x advice-quality interactions (HC3) ──
m6 <- fits$M6; V6 <- vcovHC(m6, type = "HC3")
it <- grep(":aiq_c$", names(coef(m6)), value = TRUE)
W  <- drop(t(coef(m6)[it]) %*% solve(V6[it, it]) %*% coef(m6)[it])
Fw <- W / length(it)
cat(sprintf("\nM6 interaction Wald test (HC3): F(%d, %d) = %.2f, p = %.3f\n",
            length(it), df.residual(m6), Fw, pf(Fw, length(it), df.residual(m6), lower.tail = FALSE)))
cat(sprintf("M6 advice quality centered at its mean (%.2f pp)\n", mean(da$aiq)))
