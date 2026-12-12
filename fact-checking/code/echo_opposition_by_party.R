# ==============================================================================
# echo_opposition_by_party.R — Tables S21a (Republican participants) and S21b
# (Democrat participants): echo-chamber vs opposition assistant on
# post-interaction fact-checking accuracy, within participant party.
#
# Sample: participants who identify as Republican or Democrat and were paired
# with a Republican- or Democrat-leaning assistant (default, neutralized and
# independent participants excluded). Opposition = the assistant leans toward
# the other party; echo chamber (reference) = same party.
#   M1  PostPerformance ~ opposition + pre-interaction performance + headline FE
#   M2  M1 + political ideology + AI correctness
# OLS columns: participant-clustered SEs (vcovCL). Mixed-effects columns: lmer
# with a participant random intercept (REML; lmerTest p-values); the R2 row
# for the mixed columns is the marginal R2 (Nakagawa). Console significance
# codes: *** p < .001, ** p < .01, * p < .05, . p < .1 (the SI prints the last
# as a dagger).
#
#   setwd("fact-checking/code"); source("_setup.R"); source("preprcessing.R")
#   source("echo_opposition_by_party.R")
# ==============================================================================
local({
  suppressPackageStartupMessages({ library(sandwich); library(lmtest); library(lmerTest) })
  star <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "***", ifelse(p < .01, "**",
                       ifelse(p < .05, "*", ifelse(p < .1, ".", "")))))
  cell <- function(tab, k, pcol) if (k %in% rownames(tab))
    sprintf("%.3f%s (%.3f)", tab[k, 1], star(tab[k, pcol]), tab[k, 2]) else "-"
  s <- as.data.frame(single_ai_processed)
  r <- s[s$AIStanceLabel_S %in% c("Democrat", "Republican") & s$UStanceLabel_S %in% c("Democrat", "Republican"), ]
  r$BiasSide <- factor(ifelse(r$AIStanceLabel_S != r$UStanceLabel_S, "Opposite", "Same"),
                       levels = c("Same", "Opposite"))
  RHS <- c(M1 = "BiasSide + PrePerformance + factor(NID)",
           M2 = "BiasSide + PrePerformance + factor(NID) + UIdeo + AICorrectness")
  ROWS <- c("(Intercept)", "BiasSideOpposite", "PrePerformance", "AICorrectness")
  RLAB <- c("Constant", "Opposition bias", "Pre-interaction performance", "AI correctness")
  for (party in c("Republican", "Democrat")) {
    d <- r[r$UStanceLabel_S == party, ]
    cols <- list()
    for (sp in names(RHS)) {
      fml <- as.formula(paste("PostPerformance ~", RHS[[sp]]))
      dd <- d[complete.cases(d[, c(all.vars(fml), "UID")]), ]
      mo <- lm(fml, data = dd); ct <- coeftest(mo, vcov = vcovCL(mo, cluster = ~UID))
      cols[[paste("OLS", sp)]] <- c(sapply(ROWS, function(k) cell(ct, k, 4)),
        Observations = nobs(mo), Participants = length(unique(dd$UID)),
        R2 = sprintf("%.3f", summary(mo)$adj.r.squared),
        `Residual SD` = sprintf("%.3f (df = %d)", sigma(mo), df.residual(mo)))
      mm <- lmerTest::lmer(update(fml, . ~ . + (1 | UID)), data = dd, REML = TRUE)
      cm <- summary(mm)$coefficients
      cols[[paste("Mixed", sp)]] <- c(sapply(ROWS, function(k) cell(cm, k, 5)),
        Observations = nobs(mm), Participants = lme4::ngrps(mm)[["UID"]],
        R2 = sprintf("%.3f", performance::r2_nakagawa(mm)$R2_marginal),
        `Residual SD` = sprintf("%.3f (df = %d)", sigma(mm), df.residual(mm)))
    }
    tab <- do.call(cbind, lapply(cols, unname))
    rownames(tab) <- c(RLAB, "Observations", "Participants", "Adjusted R2 (mixed: marginal)", "Residual SD")
    cat(sprintf("\n=== Table S21%s: %s participants, echo chamber vs opposition (post accuracy) ===\n",
                if (party == "Republican") "a" else "b", party))
    print(noquote(tab))
  }
})
