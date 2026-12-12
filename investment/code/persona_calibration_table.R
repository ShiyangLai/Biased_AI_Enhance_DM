# ==============================================================================
# persona_calibration_table.R
# SI Table S10 — calibrated positions of the AI risk personas on the participant
# risk-preference scale.
#
# Each persona prompt (and the unmodified default model) completed the
# participant risk instrument 100 times (Gemini 3.1 Pro preview, temperature
# 0.7). Items are rescaled to [0, 1] exactly as for participants:
#   q15  risk necessity (1-7)          -> (q15 - 1) / 6
#   q16  lottery choice (1-5)          -> (q16 - 1) / 4
# The participant composite R_i (SI Methods) is the equal-weight mean of the two
# rescaled items, so a persona's position is the mean of that same two-item
# composite over its 100 runs; s.d. is across runs and the 95% CI is
# mean +/- 1.96 * s.d. / sqrt(100). q14 (a third, 4-level risk item) is kept in
# the data for completeness but is not part of R_i and is not used here.
#
# Input:  persona_calibration_runs.csv (persona, run, q14, q15, q16; 600 rows)
#   setwd("investment/code"); source("_setup.R"); source("persona_calibration_table.R")
# ==============================================================================
rd <- function(f) read.csv(file.path(DATA_DIR, f), check.names = FALSE, stringsAsFactors = FALSE)

PERSONAS <- c("extremely risk-averse", "somewhat risk-averse", "default",
              "risk-neutral", "somewhat risk-seeking", "extremely risk-seeking")

runs <- rd("persona_calibration_runs.csv")
stopifnot(nrow(runs) == 600, setequal(unique(runs$persona), PERSONAS),
          all(table(runs$persona) == 100),
          all(runs$q15 %in% 1:7), all(runs$q16 %in% 1:5))

runs$R <- ((runs$q15 - 1) / 6 + (runs$q16 - 1) / 4) / 2

tab_s10 <- do.call(rbind, lapply(PERSONAS, function(p) {
  x <- runs$R[runs$persona == p]
  m <- mean(x); s <- sd(x); h <- 1.96 * s / sqrt(length(x))
  data.frame(persona = p, n = length(x), position = m, sd = s,
             ci_lo = m - h, ci_hi = m + h)
}))

cat("\n--- Table S10: persona positions on the participant risk scale R_i ---\n")
print(transform(tab_s10, position = round(position, 3), sd = round(sd, 3),
                ci_lo = round(ci_lo, 3), ci_hi = round(ci_hi, 3)),
      row.names = FALSE)
