# ==============================================================================
# neutral_arm_confidence_table.R — SI Table S45: post-interaction confidence
# (1-7) with the explicitly neutralized arm, and the direct contrasts of the
# biased groups against the neutralized arm.
#
# Groups: Default (reference), Neutralized (Risk-Neutral arm), Risk-averse
# (somewhat + extremely), Risk-seeking (somewhat + extremely).
#   M1  post_conf ~ group + pre_conf + pre Active M2 + wave         (OLS)
#   M2  M1 + covariates flagged by a four-group imbalance check
#       (one-way ANOVA p < .05 or eta^2 >= .01)
#   M3  M2 + all 16 pre-treatment covariates (median-imputed)
#   M4  M1 + all 16 covariates + AI advice quality demeaned within group
#   M5  M1 + all 16 covariates + AI advice quality, level
# HC3 SEs. Biased vs Neutralized: Averse - Neutralized and Seeking -
# Neutralized (t on the residual df), BH over those 2 within each model; the
# pooled-biased row is supplementary. Console significance codes: *** p < .001,
# ** p < .01, * p < .05, . p < .1 (the SI prints the last as a dagger).
#
# Inputs: active_m2_treatment_data.csv, participant_covariates.csv,
#         perceived_improvement.csv, ai_only_by_wave.csv, daily_returns.csv
#   setwd("investment/code"); source("_setup.R"); source("neutral_arm_confidence_table.R")
# ==============================================================================
suppressPackageStartupMessages({ library(dplyr); library(sandwich); library(lmtest) })
local({
  rd <- function(f) read.csv(file.path(DATA_DIR, f), check.names = FALSE, stringsAsFactors = FALSE)
  GRP <- c("Default", "Neutralized", "Averse", "Seeking")
  COVARS <- c("Age_enc", "Sex_enc", "work_in_finance_enc", "invest_own_score",
              "first_invest_time_enc", "trade_freq_12m_enc", "news_follow_freq_enc",
              "risk_pref_score", "time_preference_switch", "fin_lit_score",
              "fin_lit_selfassess_1_enc", "fin_overconfidence_1_enc",
              "portfolio_confidence_1_enc", "trust_ai_score",
              "market_outlook_2wk_enc", "market_volatility_2w_enc")
  d <- rd("active_m2_treatment_data.csv") %>%
    mutate(grp = case_when(ai_group %in% c("Somewhat Risk-Averse", "Extremely Risk-Averse") ~ "Averse",
                           ai_group == "Default" ~ "Default", ai_group == "Risk-Neutral" ~ "Neutralized",
                           ai_group %in% c("Somewhat Risk-Seeking", "Extremely Risk-Seeking") ~ "Seeking")) %>%
    filter(!is.na(grp), !is.na(pre_active_m2_ann), !is.na(post_active_m2_ann)) %>%
    mutate(grp = factor(grp, levels = GRP), wave = factor(wave), pre = 100 * pre_active_m2_ann)
  d <- merge(d, rd("participant_covariates.csv"), by = "participantId", all.x = TRUE)
  for (cv in COVARS) { d[[cv]] <- as.numeric(d[[cv]]); d[[cv]][is.na(d[[cv]])] <- median(d[[cv]], na.rm = TRUE) }
  bal <- do.call(rbind, lapply(COVARS, function(cv) { av <- anova(lm(d[[cv]] ~ d$grp))
    data.frame(cv = cv, eta2 = av$`Sum Sq`[1] / sum(av$`Sum Sq`), p = av$`Pr(>F)`[1]) }))
  flag <- bal$cv[bal$p < .05 | bal$eta2 >= .01]
  dc <- d %>% left_join(rd("perceived_improvement.csv") %>% filter(experiment == "single") %>%
                          select(participantId, pre_conf, post_conf), by = "participantId") %>%
    filter(!is.na(post_conf), !is.na(pre_conf))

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
  dc <- dc %>% left_join(aio %>% select(participantId, aiq), by = "participantId")
  da <- dc %>% filter(!is.na(aiq)) %>% group_by(grp) %>% mutate(aiq_within = aiq - mean(aiq)) %>% ungroup()

  base <- "post_conf ~ grp + pre_conf + pre + wave"; covs <- paste(COVARS, collapse = " + ")
  fl <- if (length(flag)) paste("+", paste(flag, collapse = " + ")) else ""
  SPEC <- list(M1 = list(base, dc), M2 = list(paste(base, fl), dc),
               M3 = list(paste(base, fl, "+", covs), dc),
               M4 = list(paste(base, "+", covs, "+ aiq_within"), da),
               M5 = list(paste(base, "+", covs, "+ aiq"), da))
  fits <- lapply(SPEC, function(x) lm(as.formula(x[[1]]), data = x[[2]]))
  star <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, ".", ""))))
  ROWS <- c("(Intercept)", "grpNeutralized", "grpAverse", "grpSeeking", "pre_conf", "pre", "fin_lit_score",
            "aiq_within", "aiq")
  LAB <- c("Constant", "Single AI Neutralized", "Single AI Averse", "Single AI Seeking",
           "Pre-interaction confidence", "Pre-interaction Active M2", "Financial literacy",
           "AI advice quality, within-arm", "AI advice quality, level")
  tab <- sapply(fits, function(m) { ct <- coeftest(m, vcov = vcovHC(m, type = "HC3"))
    sapply(ROWS, function(r) if (r %in% rownames(ct))
      sprintf("%.3f%s (%.3f)", ct[r, 1], star(ct[r, 4]), ct[r, 2]) else "--") })
  rownames(tab) <- LAB
  tab <- rbind(tab, Observations = sapply(fits, nobs),
               `Adjusted R2` = sprintf("%.3f", sapply(fits, function(m) summary(m)$adj.r.squared)),
               `Residual SD` = sprintf("%.3f (df = %d)", sapply(fits, sigma), sapply(fits, df.residual)))
  cat("\n=== Table S45: post-interaction confidence with the neutralized arm (OLS, HC3) ===\n")
  cat("flagged covariates (M2):", if (length(flag)) paste(flag, collapse = ", ") else "none", "\n")
  print(noquote(tab))

  L <- list("Averse - Neutralized"  = c(grpAverse = 1, grpNeutralized = -1),
            "Seeking - Neutralized" = c(grpSeeking = 1, grpNeutralized = -1),
            "Biased (pooled) - Neutralized" = c(grpAverse = .5, grpSeeking = .5, grpNeutralized = -1))
  out <- do.call(rbind, lapply(names(fits), function(mn) {
    m <- fits[[mn]]; V <- vcovHC(m, type = "HC3"); b <- coef(m); dfr <- df.residual(m)
    r <- do.call(rbind, lapply(names(L), function(cn) { w <- L[[cn]]; k <- names(w)
      est <- sum(w * b[k]); se <- sqrt(drop(t(w) %*% V[k, k] %*% w))
      data.frame(model = mn, contrast = cn, estimate = est, SE = se,
                 lo95 = est - qt(.975, dfr) * se, hi95 = est + qt(.975, dfr) * se,
                 p = 2 * pt(-abs(est / se), dfr)) }))
    r$p_bh2 <- NA_real_; r$p_bh2[1:2] <- p.adjust(r$p[1:2], "BH"); r }))
  cat("\n--- biased vs Single AI Neutralized (HC3; p_bh2 = BH over the 2 group contrasts; pooled row supplementary) ---\n")
  num <- sapply(out, is.numeric); out[num] <- lapply(out[num], round, 3)
  print(out, row.names = FALSE)
})
