tau <- 0.1            # minimum change to count as persuasion/backfire

labeled <- single_ai_processed_ %>%
  mutate(
    ## Direction of AI advantage before the exchange
    ai_ahead   = AICorrectness - PrePerformance,     # >0 → AI better; <0 → participant better
    
    ## Change in participant accuracy
    delta      = PostPerformance - PrePerformance,   # >0 → improved; <0 → worsened
    
    category = case_when(
      ai_ahead  >=  tau & delta  >=  tau  ~ "Positive persuasion",
      ai_ahead  <=  -tau & delta  <= -tau  ~ "Negative persuasion",
      ai_ahead  <= -tau & delta  >=  tau  ~ "Positive backfire",
      ai_ahead  >= tau & delta  <= -tau  ~ "Negative backfire",
      TRUE                              ~ "No shift"              # ties or small moves
    )
  )

## Proportion of each outcome in Biased vs Non-Biased groups
props <- labeled %>%
  dplyr::filter(category != "No shift") %>%      # focus on the four substantive outcomes
  count(BiasedType, category) %>%
  group_by(BiasedType) %>%
  mutate(prop = n / sum(n)) %>%
  pivot_wider(names_from = category,
              values_from = prop,
              values_fill = 0)

print(props, digits = 3)

temp <- labeled %>%                                    # ‘labeled’ already has the four outcomes
  mutate(
    # individual outcome flags
    pos_backfire    = category == "Positive backfire",
    neg_backfire    = category == "Negative backfire",
    pos_persuasion  = category == "Positive persuasion",
    neg_persuasion  = category == "Negative persuasion",
    
    # combined flags
    pos = pos_backfire | pos_persuasion,   # any “helpful” shift
    neg = neg_backfire | neg_persuasion,    # any “harmful” shift
    
    backfire = pos_backfire | neg_backfire,
    persuasion = pos_persuasion | neg_persuasion
  )

temp <- temp %>% 
  mutate(UID = factor(UID),               # <- critical
         NID = factor(NID))

fe_fit <- feglm(
  neg_persuasion ~ BiasedType + PrePerformance | NID,       # “| NID” adds headline fixed effects
  family  = binomial(),
  cluster = ~ UID,                       # cluster-robust VCOV at participant level
  data    = temp
)

summary(fe_fit)

tidy(fe_fit, conf.int = TRUE)

# =============================================================================
# Table S16: all six revision categories, pooled Biased vs Default.
# Built from single_ai_processed directly: when run via run_all.R, earlier
# scripts redefine single_ai_processed_$BiasedType as a three-level stance
# factor, so the pooled contrast is reconstructed here. Same tau and category
# rules as above; neutralized arm excluded; evaluations with a coded assistant
# judgment only (AICorrectness not missing; 2,441 of 2,442).
# Conditional logit with headline fixed effects, participant-clustered SEs.
# ORs and Wald 95% CIs are exp(b) and exp(b +/- 1.96 SE); SEs are on the
# log-odds scale. Base rate = share of the 2,441 evaluations in the category;
# N differs across columns because headlines with no outcome variation are
# dropped by feglm.
# =============================================================================
s16_outcomes <- c(pos_persuasion = "Positive persuasion", neg_persuasion = "Negative persuasion",
                  pos_backfire   = "Positive backfire",   neg_backfire   = "Negative backfire",
                  pos            = "Any helpful shift",   neg            = "Any harmful shift")
s16_data <- single_ai_processed %>%
  dplyr::filter(AIStanceLabel_S != "Neutral", !is.na(AICorrectness)) %>%
  mutate(
    BiasedType = factor(ifelse(AIStanceLabel_S == "Default", "Non-Biased", "Biased"),
                        levels = c("Non-Biased", "Biased")),
    ai_ahead = AICorrectness - PrePerformance,
    delta    = PostPerformance - PrePerformance,
    category = case_when(
      ai_ahead  >=  tau & delta  >=  tau  ~ "Positive persuasion",
      ai_ahead  <=  -tau & delta  <= -tau  ~ "Negative persuasion",
      ai_ahead  <= -tau & delta  >=  tau  ~ "Positive backfire",
      ai_ahead  >= tau & delta  <= -tau  ~ "Negative backfire",
      TRUE                              ~ "No shift"),
    pos_persuasion = as.integer(category == "Positive persuasion"),
    neg_persuasion = as.integer(category == "Negative persuasion"),
    pos_backfire   = as.integer(category == "Positive backfire"),
    neg_backfire   = as.integer(category == "Negative backfire"),
    pos = as.integer(pos_persuasion | pos_backfire),   # any helpful shift
    neg = as.integer(neg_persuasion | neg_backfire),   # any harmful shift
    UID = factor(UID), NID = factor(NID))

s16_term <- function(ct, term) {
  b <- ct[term, 1]; se <- ct[term, 2]
  c(OR = exp(b), SE = se, CI_lower = exp(b - 1.96 * se), CI_upper = exp(b + 1.96 * se), p = ct[term, 4])
}
table_s16 <- do.call(rbind, lapply(names(s16_outcomes), function(y) {
  m  <- feglm(as.formula(paste(y, "~ BiasedType + PrePerformance | NID")),
              family = binomial(), cluster = ~ UID, data = s16_data, notes = FALSE)
  ct <- coeftable(m)
  b  <- s16_term(ct, "BiasedTypeBiased"); pre <- s16_term(ct, "PrePerformance")
  data.frame(outcome = s16_outcomes[[y]],
             Biased_OR = b[["OR"]], Biased_SE = b[["SE"]], Biased_CI_lower = b[["CI_lower"]],
             Biased_CI_upper = b[["CI_upper"]], Biased_p = b[["p"]],
             Pre_OR = pre[["OR"]], Pre_SE = pre[["SE"]], Pre_CI_lower = pre[["CI_lower"]],
             Pre_CI_upper = pre[["CI_upper"]], Pre_p = pre[["p"]],
             base_rate = mean(s16_data[[y]]), N = nobs(m),
             pseudo_R2 = as.numeric(r2(m, "pr2"))[1])
}))
cat("\n=== Table S16: odds of each revision category, Biased vs Default ===\n")
print(table_s16, digits = 3, row.names = FALSE)
