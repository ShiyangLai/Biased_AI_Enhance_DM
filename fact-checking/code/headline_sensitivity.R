# ==============================================================================
# headline_sensitivity.R — headline sensitivity of the primary accuracy
# estimates (SI §1.8).
#
#   (a) Tables S14 and S18 re-estimated on the 15 True/False headlines only,
#       excluding the 3 headlines whose fact-check verdict is "Unsure"
#       (NID 1, 5, 18).
#   (b) Leave one headline out over all 18 headlines: for each primary
#       contrast, the min / max estimate, the largest p, and the number of the
#       18 refits with p < .05 (raw and BH-adjusted).
#
# Specifications follow Tables S14 / S18 (and wave_robustness.R):
#   M1: PostPerformance ~ arm + headline FE + PrePerformance
#   M2: M1 + UIdeo + UStanceLabel + AICorrectness
#   OLS with participant-clustered SEs (vcovCL). BH families: S14, the 4
#   partisan arms vs default (p_bh); S18, the 3 pairwise contrasts (p_bh, the
#   main-text family) and the 2 contrasts vs default (p_fdr2).
#
# Expected output: all 18 headlines, S18 M1 strong vs default 0.045, adj. p =
#   0.0045. (a) 2,029 rows / 814 participants; S18 M1 strong vs default 0.052
#   [0.020, 0.085], adj. p = 0.005 (M2 0.041, adj. p = 0.028); S14 M1 strong
#   Republican 0.064, somewhat Republican 0.064, strong Democrat 0.041,
#   somewhat Democrat -0.008. (b) S18 M1 strong vs default 0.027-0.056, p < .05
#   in 17 of 18 refits, largest p = 0.055 (dropping NID 12).
#
#   setwd("fact-checking/code"); source("_setup.R"); source("preprcessing.R")
#   source("headline_sensitivity.R")
# ==============================================================================
suppressPackageStartupMessages({ library(dplyr); library(sandwich); library(lmtest) })
source("study1_frame.R")
local({
  UNSURE <- sort(unique(s1$NID[s1$Truth == "unsure"]))
  stopifnot(identical(as.integer(UNSURE), c(1L, 5L, 18L)))

  COV <- c(M1 = "factor(NID) + PrePerformance",
           M2 = "factor(NID) + PrePerformance + UIdeo + UStanceLabel + AICorrectness")
  ARMS <- c("Strong Republican", "Somewhat Republican", "Somewhat Democrat", "Strong Democrat")

  fit_ols <- function(x, spec, dd) {
    f <- as.formula(paste("PostPerformance ~", x, "+", COV[[spec]]))
    dd <- dd[complete.cases(dd[, unique(c(all.vars(f), "UID"))]), ]
    m <- lm(f, data = dd); list(m = m, dd = dd, V = vcovCL(m, cluster = dd$UID))
  }
  s14_tab <- function(F) {       # each partisan arm vs default, BH over the 4
    tn <- paste0("StanceGroup", ARMS); ct <- coeftest(F$m, vcov = F$V)[tn, , drop = FALSE]
    q <- qt(.975, F$m$df.residual)
    data.frame(contrast = paste(ARMS, "- Default"), est = ct[, 1], se = ct[, 2], lo = ct[, 1] - q * ct[, 2],
               hi = ct[, 1] + q * ct[, 2], p = ct[, 4], p_bh = p.adjust(ct[, 4], "fdr"), p_fdr2 = NA,
               row.names = NULL)
  }
  s18_tab <- function(F) {       # pairwise via s1_pairwise (study1_frame.R)
    t18 <- s1_pairwise(coef(F$m), F$V, df = F$m$df.residual)
    names(t18)[names(t18) == "p_fdr3"] <- "p_bh"; t18
  }
  meta <- function(F) data.frame(rows = nrow(F$dd), participants = length(unique(F$dd$UID)),
                                 headlines = length(unique(F$dd$NID)))
  run_set <- function(dd, label) {
    out <- list()
    for (spec in c("M1", "M2")) {
      F <- fit_ols("StanceGroup", spec, dd)
      out[[length(out) + 1]] <- cbind(set = label, table = "S14", spec = spec, meta(F), s14_tab(F))
      F <- fit_ols("BiasedCat", spec, dd)
      out[[length(out) + 1]] <- cbind(set = label, table = "S18", spec = spec, meta(F), s18_tab(F))
    }
    do.call(rbind, out)
  }
  r4 <- function(x) { x[] <- lapply(x, function(v) if (is.numeric(v)) round(v, 4) else v); x }
  KEYC <- function(x) x[x$contrast %in% c(paste(ARMS, "- Default"), "Moderate - Default", "Strong - Default"), ]

  base <- run_set(s1, "All 18 headlines")

  # ---- (a) exclude the 3 Unsure headlines -------------------------------------
  tf <- s1[!s1$NID %in% UNSURE, ]
  hs_true_false <- run_set(tf, "15 True/False headlines")
  cat(sprintf("Dropping Unsure headlines (NID %s): %d rows / %d participants remain\n",
              paste(UNSURE, collapse = ", "), nrow(tf), length(unique(tf$UID))))
  cat("Participants by number of Unsure headlines seen:\n"); print(table(tapply(s1$NID %in% UNSURE, s1$UID, sum)))

  # ---- (b) leave one headline out ---------------------------------------------
  loho <- do.call(rbind, lapply(sort(unique(s1$NID)), function(h)
    cbind(dropped = h, truth = unique(s1$Truth[s1$NID == h]), run_set(s1[s1$NID != h, ], paste("drop NID", h)))))
  loho_sum <- loho %>% group_by(table, spec, contrast) %>%
    summarise(est_min = min(est), drop_at_min = dropped[which.min(est)], est_max = max(est),
              drop_at_max = dropped[which.max(est)], p_max = max(p), drop_at_pmax = dropped[which.max(p)],
              p_bh_max = max(p_bh), n_p_lt_05 = sum(p < .05), n_bh_lt_05 = sum(p_bh < .05), .groups = "drop") %>%
    as.data.frame()
  loho_sum <- merge(base[, c("table", "spec", "contrast", "est", "p", "p_bh")], loho_sum,
                    by = c("table", "spec", "contrast"))
  names(loho_sum)[4:6] <- c("est_all18", "p_all18", "p_bh_all18")

  cat("\n=== All 18 headlines (published specification) ===\n"); print(r4(KEYC(base)), row.names = FALSE)
  cat("\n=== (a) 15 True/False headlines (Unsure headlines excluded) ===\n"); print(r4(KEYC(hs_true_false)), row.names = FALSE)
  cat("\n=== (b) Leave one headline out: summary over 18 refits ===\n"); print(r4(KEYC(loho_sum)), row.names = FALSE)

  assign("headline_sensitivity_results", list(all18 = base, true_false = hs_true_false,
         loho_refits = loho, loho_summary = loho_sum), envir = globalenv())
})
