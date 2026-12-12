# ==============================================================================
# mde_power.R — post-design minimum detectable effect (MDE), Study 3, for the
# power statement in the main text (minimum detectable g = 0.67).
#
# Two-sample t test, two-sided alpha = .05, power = .80, solved exactly from
# the noncentral t, comparing the biased student-weeks of each arm with the
# default student-weeks of the 312-week primary sample (unadjusted, ignoring
# the student clustering). The same method gives the Study 1 and Study 2 MDEs
# (fact-checking/code/mde_power.R, investment/code/mde_power.R).
#
# Input: bm_student_week.csv
#   setwd("education/code"); source("_setup.R"); source("mde_power.R")
# ==============================================================================
local({
  mde_d <- function(n1, n2, power = 0.80, alpha = 0.05) {
    df <- n1 + n2 - 2; tc <- qt(1 - alpha / 2, df); k <- sqrt(n1 * n2 / (n1 + n2))
    pw <- function(d) pt(tc, df, ncp = d * k, lower.tail = FALSE) + pt(-tc, df, ncp = d * k)
    uniroot(function(d) pw(d) - power, c(1e-4, 5), tol = 1e-10)$root
  }
  bm <- read.csv(file.path(DATA_DIR, "bm_student_week.csv"), stringsAsFactors = FALSE)
  n <- table(bm$policy)
  cat(sprintf("\n=== Study 3 MDE (80%% power, two-sided alpha = .05; %d student-weeks) ===\n", nrow(bm)))
  print(n)
  for (a in c("NOVELTY_BIASED", "RELIABILITY_BIASED"))
    cat(sprintf("%s (%d weeks) vs DEFAULT (%d weeks): minimum detectable d = %.3f\n",
                a, n[[a]], n[["DEFAULT"]], mde_d(n[[a]], n[["DEFAULT"]])))
})
