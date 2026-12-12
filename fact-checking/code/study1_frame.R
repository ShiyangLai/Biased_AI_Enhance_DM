# ==============================================================================
# study1_frame.R — analysis frames shared by the robustness scripts
# (ordinal_clm_primary.R, mcmc_seed_diagnostic.R, wave_robustness.R,
# raw_sd_hedges_g.R). Sourced by each of them; needs preprcessing.R first.
#
#   s1    : one row per participant x headline, neutralized arm excluded
#           (N = 2,442 rows / 814 participants), with
#             BiasedCat   No Bias / Moderate Bias / Strong Bias
#             StanceGroup Default + the four partisan arms (Table S14)
#             PI, WillRec ordered 1-5 perceived improvement / willingness
#             Wave        1 = 15-26 Feb 2025, 2 = 27-29 May 2025
#   s1_pl : one row per participant (814). Perceived improvement and
#           willingness to recommend are asked ONCE per participant, so they
#           are identical across that participant's three headline rows;
#           headline-level covariates are averaged.
#
# Wave comes from ../data/wave_lookup_anon.csv (anonymized UID -> wave), built
# from the two single-AI survey exports; it carries no platform identifiers.
# ==============================================================================
suppressPackageStartupMessages({ library(dplyr) })

if (!exists("single_ai_processed")) stop("Run preprcessing.R first (single_ai_processed not found).")

s1 <- single_ai_processed[single_ai_processed$AIStanceLabel_S != "Neutral", ]
s1$BiasedCat <- factor(ifelse(s1$AIStanceLabel_S == "Default", "No Bias",
                       ifelse(s1$AIStanceLabel %in% c("Strong Republican", "Strong Democrat"),
                              "Strong Bias", "Moderate Bias")),
                       levels = c("No Bias", "Moderate Bias", "Strong Bias"))
s1$StanceGroup <- factor(s1$AIStanceLabel, levels = c("Default", "Strong Republican",
                         "Somewhat Republican", "Somewhat Democrat", "Strong Democrat"))
s1$PI <- factor(s1$PerceivedImproveCode, ordered = TRUE)
s1$WillRec <- factor(as.numeric(factor(s1$WillRecommendAI,
                     levels = c("Very unlikely", "Unlikely", "Neutral", "Likely", "Very likely"))),
                     ordered = TRUE)
s1 <- dplyr::left_join(s1, read.csv("../data/wave_lookup_anon.csv"), by = "UID")
s1$Wave <- factor(s1$Wave)
stopifnot(!anyNA(s1$Wave), nrow(s1) == 2442)

s1_pl <- s1 %>% group_by(UID) %>%
  summarise(PI = first(PI), WillRec = first(WillRec), BiasedCat = first(BiasedCat),
            Wave = first(Wave), UIdeo = first(UIdeo), UStanceLabel = first(UStanceLabel),
            PrePerformance = mean(PrePerformance), AICorrectness = mean(AICorrectness),
            n_PI = n_distinct(PerceivedImproveCode), n_WR = n_distinct(WillRecommendAI),
            .groups = "drop") %>% as.data.frame()
stopifnot(all(s1_pl$n_PI == 1), all(s1_pl$n_WR == 1))   # ratings constant within participant

# Pairwise contrasts among BiasedCat (reference No Bias) from coefficients + a
# vcov: Moderate-Default, Strong-Default, Strong-Moderate, with BH-FDR over the
# three pairwise contrasts (p_fdr3) and over the two contrasts vs default (p_fdr2).
s1_pairwise <- function(b, V, df = Inf, latent_sd = NA, n = table(s1_pl$BiasedCat)) {
  m <- "BiasedCatModerate Bias"; s <- "BiasedCatStrong Bias"
  L <- rbind(`Moderate - Default` = c(1, 0), `Strong - Default` = c(0, 1), `Strong - Moderate` = c(-1, 1))
  est <- drop(L %*% b[c(m, s)]); se <- sqrt(diag(L %*% V[c(m, s), c(m, s)] %*% t(L)))
  stat <- est / se
  p <- if (is.finite(df)) 2 * pt(-abs(stat), df) else 2 * pnorm(-abs(stat))
  q <- if (is.finite(df)) qt(0.975, df) else qnorm(0.975)
  out <- data.frame(contrast = rownames(L), est = est, se = se, lo = est - q * se, hi = est + q * se,
                    p = p, p_fdr3 = p.adjust(p, "fdr"), p_fdr2 = c(p.adjust(p[1:2], "fdr"), NA),
                    row.names = NULL)
  if (!is.na(latent_sd)) {
    J <- function(n1, n2) 1 - 3 / (4 * (n1 + n2 - 2) - 1)
    out$OR <- exp(out$est)
    out$g <- out$est / latent_sd * c(J(n[1], n[2]), J(n[1], n[3]), J(n[2], n[3]))
  }
  out
}
s1_print <- function(x, digits = 3) {
  x[] <- lapply(x, function(v) if (is.numeric(v)) round(v, digits) else v); print(x, row.names = FALSE)
}
