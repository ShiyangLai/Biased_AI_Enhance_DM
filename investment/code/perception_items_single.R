# ==============================================================================
# perception_items_single.R
# Post-interaction evaluations of the assistant, single-AI module: does risk
# bias change how participants rate the AI and their own revised portfolio?
#
# Outcomes (all 1-7; post-treatment survey, SI Table S9):
#   perceived_improve : Q4 final vs initial portfolio (4 = about the same)
#   perf_exp          : Q3 expected performance relative to the market
#   ai_influence      : Q2 how much the AI influenced the final portfolio
#   novel_persp       : Q6a "provided information or perspectives that I would
#                       not have considered on my own"
#   trust_ai_post     : Q6b "I trust the investment suggestions provided by the AI"
#   rely_ai           : Q6c "I would rely on an AI assistant like this when making
#                       real investment decisions"
#   recommend_ai      : Q6d "I would recommend using an AI assistant for
#                       investment suggestions to others"
# (Q1 confidence is in bias_magnitude_outcomes.R; Q5 role in perceived_ai_role.R.)
#
# Sample: five arms (Default + four risk-biased; the neutralized arm is
# excluded), one observation per participant.
#   M1  y ~ arm + wave + pre-interaction Active M2              (OLS, HC3)
#   M2  M1 + all 16 pre-treatment covariates (median-imputed; includes
#       baseline trust in AI)
# Arm contrasts vs Default are BH-adjusted over the four arms within each
# outcome; the direction-pooled version (moderate + strong pooled within
# direction, M1 spec) is BH-adjusted over its two contrasts within outcome.
#
# Inputs:  single_ai_post_survey_items.csv, perceived_improvement.csv,
#          active_m2_treatment_data.csv, participant_covariates.csv
#   setwd("investment/code"); source("_setup.R"); source("perception_items_single.R")
# ==============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(sandwich); library(lmtest)
})

rd <- function(f) read.csv(file.path(DATA_DIR, f), check.names = FALSE, stringsAsFactors = FALSE)

ARMS <- c("Default", "Extremely Risk-Averse", "Somewhat Risk-Averse",
          "Somewhat Risk-Seeking", "Extremely Risk-Seeking")
OUTC <- c(perceived_improve = "Perceived improvement", perf_exp = "Expected performance",
          ai_influence = "Perceived AI influence", novel_persp = "Novel perspectives",
          trust_ai_post = "Trust in AI suggestions", rely_ai = "Would rely on AI",
          recommend_ai = "Would recommend AI")
COVARS <- c("Age_enc", "Sex_enc", "work_in_finance_enc", "invest_own_score",
            "first_invest_time_enc", "trade_freq_12m_enc", "news_follow_freq_enc",
            "risk_pref_score", "time_preference_switch", "fin_lit_score",
            "fin_lit_selfassess_1_enc", "fin_overconfidence_1_enc",
            "portfolio_confidence_1_enc", "trust_ai_score",
            "market_outlook_2wk_enc", "market_volatility_2w_enc")

items <- rd("single_ai_post_survey_items.csv")
m2    <- rd("active_m2_treatment_data.csv")
stopifnot(nrow(items) == nrow(m2), setequal(items$participantId, m2$participantId))
d <- m2 %>%
  left_join(items, by = "participantId") %>%
  left_join(rd("perceived_improvement.csv") %>% filter(experiment == "single") %>%
              select(participantId, perceived_improve, perf_exp), by = "participantId") %>%
  filter(ai_group %in% ARMS, !is.na(pre_active_m2_ann)) %>%
  mutate(ai_group = factor(ai_group, levels = ARMS), wave = factor(wave),
         Dir3 = factor(ifelse(ai_group == "Default", "Default",
                       ifelse(grepl("Averse", ai_group), "Averse", "Seeking")),
                       levels = c("Default", "Averse", "Seeking")))
d <- merge(d, rd("participant_covariates.csv"), by = "participantId", all.x = TRUE)
for (cv in COVARS) { d[[cv]] <- as.numeric(d[[cv]]); d[[cv]][is.na(d[[cv]])] <- median(d[[cv]], na.rm = TRUE) }
cat(sprintf("Single-AI participants with survey items: %d; analytic five-arm sample: %d\n",
            nrow(items), nrow(d)))
cat("N by arm:\n"); print(table(d$ai_group))

cat("\n=== raw means by arm ===\n")
print(as.data.frame(d %>% group_by(ai_group) %>%
                      summarise(n = n(), across(all_of(names(OUTC)), mean), .groups = "drop")),
      row.names = FALSE, digits = 3)

star <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, ".", ""))))
fit_one <- function(y, rhs) {
  mo <- lm(as.formula(paste(y, "~", rhs)), data = d)
  list(mo = mo, ct = coeftest(mo, vcov = vcovHC(mo, type = "HC3"))) }

for (spec in c("M1", "M2")) {
  rhs <- if (spec == "M1") "ai_group + wave + pre_active_m2_ann" else
    paste("ai_group + wave + pre_active_m2_ann +", paste(COVARS, collapse = " + "))
  cat(sprintf("\n=== %s: arm vs Default (OLS, HC3; adj. p = BH over the 4 arms within outcome) ===\n", spec))
  res <- do.call(rbind, lapply(names(OUTC), function(y) {
    f <- fit_one(y, rhs); tn <- paste0("ai_group", ARMS[-1]); ct <- f$ct[tn, , drop = FALSE]
    data.frame(outcome = OUTC[[y]], arm = ARMS[-1], estimate = ct[, 1], SE = ct[, 2],
               lo95 = ct[, 1] - qt(.975, df.residual(f$mo)) * ct[, 2],
               hi95 = ct[, 1] + qt(.975, df.residual(f$mo)) * ct[, 2],
               p = ct[, 4], p_adj = p.adjust(ct[, 4], "fdr"), sig = star(ct[, 4]),
               N = nobs(f$mo), adjR2 = summary(f$mo)$adj.r.squared, row.names = NULL) }))
  print(res, row.names = FALSE, digits = 3)
}

cat("\n=== M1 direction-pooled: pooled Averse / pooled Seeking vs Default (OLS, HC3; adj. p = BH over the 2 within outcome) ===\n")
resp <- do.call(rbind, lapply(names(OUTC), function(y) {
  f <- fit_one(y, "Dir3 + wave + pre_active_m2_ann"); tn <- c("Dir3Averse", "Dir3Seeking")
  ct <- f$ct[tn, , drop = FALSE]
  data.frame(outcome = OUTC[[y]], contrast = c("Pooled risk-averse", "Pooled risk-seeking"),
             estimate = ct[, 1], SE = ct[, 2],
             lo95 = ct[, 1] - qt(.975, df.residual(f$mo)) * ct[, 2],
             hi95 = ct[, 1] + qt(.975, df.residual(f$mo)) * ct[, 2],
             p = ct[, 4], p_adj = p.adjust(ct[, 4], "fdr"), sig = star(ct[, 4]),
             N = nobs(f$mo), row.names = NULL) }))
print(resp, row.names = FALSE, digits = 3)
cat("(significance codes on unadjusted p: *** < .001, ** < .01, * < .05, . < .1)\n")
