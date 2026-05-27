
# =============================================================================
# CS7DS3 — Changepoint Detection for Chess ACPL
# Companion script to chess_analysis.R
# =============================================================================
# Tests whether there is a statistically detectable changepoint in ACPL
# around 1996 (Deep Blue) using the strucchange package.
#
# PREREQUISITES:
#   1. Run chess_analysis.R first (for df_long and the d:/College/Statistical Modelling/Assignment 3/figures/ directory)
#   2. Install strucchange if not already: install.packages("strucchange")
#
# RUNTIME: < 30 seconds
# =============================================================================

# ─── 0. PACKAGES ─────────────────────────────────────────────────────────────
library(tidyverse)
library(strucchange)
library(lme4)
library(splines)

# ─── Custom theme (same as main script) ─────────────────────────────────────
theme_chess <- theme_minimal(base_size = 12) +
  theme(
    text             = element_text(family = "serif"),
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(colour = "grey40", size = 10),
    panel.grid.minor = element_blank(),
    legend.position  = "bottom"
  )

col_pre  <- "#2166ac"
col_post <- "#b2182b"

# =============================================================================
# 1. LOAD DATA
# =============================================================================

df_raw <- read.csv("d:/College/Statistical Modelling/Assignment 3/chess_analysis.csv",
                    stringsAsFactors = FALSE)

df_long <- df_raw %>%
  pivot_longer(
    cols      = c(White.ACPL, Black.ACPL),
    names_to  = "Colour",
    values_to = "ACPL"
  ) %>%
  mutate(
    Player   = ifelse(Colour == "White.ACPL", White.Player, Black.Player),
    NumMoves = ifelse(Colour == "White.ACPL", White.Num.Moves, Black.Num.Moves),
    Colour   = ifelse(Colour == "White.ACPL", "White", "Black"),
    Era      = factor(ifelse(Year >= 1996, "Post-Engine", "Pre-Engine"),
                      levels = c("Pre-Engine", "Post-Engine")),
    Year_d   = (Year - mean(Year)) / 10,
    logACPL  = log(ACPL)
  )

df_long$Player <- as.factor(df_long$Player)
df_long$Colour <- as.factor(df_long$Colour)

cat("Data loaded:", nrow(df_long), "observations\n")

# =============================================================================
# 2. AGGREGATE TO YEARLY TIME SERIES
# =============================================================================
# Changepoint detection works on a time series, so aggregate to yearly means.

yearly <- df_long %>%
  group_by(Year) %>%
  summarise(
    mean_logACPL = mean(logACPL),
    mean_ACPL    = mean(ACPL),
    sd_ACPL      = sd(ACPL),
    n            = n(),
    .groups      = "drop"
  ) %>%
  arrange(Year)

cat("Yearly series:", nrow(yearly), "time points\n")
cat("Year range:", range(yearly$Year), "\n")

# =============================================================================
# 3. STRUCCHANGE: CUSUM AND SUPF TESTS
# =============================================================================

cat("\n===== STRUCTURAL BREAK TESTS =====\n")

# ─── 3.1 OLS-CUSUM test ────────────────────────────────────────────────────
# Tests H0: no structural change in a linear regression of logACPL on Year
# The CUSUM process should stay within its critical boundaries under H0

ocus <- efp(mean_logACPL ~ Year, data = yearly, type = "OLS-CUSUM")

cat("\nOLS-CUSUM test:\n")
sctest_cusum <- sctest(ocus)
print(sctest_cusum)

# ─── 3.2 supF test (Andrews / Quandt) ──────────────────────────────────────
# Tests for a single unknown break date in a linear regression
# This is the most powerful test for detecting a shift at an unknown point

cat("\nsupF test (Andrews, 1993):\n")
sctest_supF <- sctest(mean_logACPL ~ Year, data = yearly,
                       type = "supF", from = 0.15, to = 0.85)
print(sctest_supF)

# ─── 3.3 Breakpoint estimation (BIC-based) ─────────────────────────────────
# Estimate optimal number of breakpoints using BIC
cat("\n--- Breakpoint estimation (Bai-Perron) ---\n")
bp <- breakpoints(mean_logACPL ~ Year, data = yearly, h = 0.15)
cat("BIC-selected number of breakpoints:", bp$breakpoints, "\n")
print(summary(bp))

# What does BIC say about 0, 1, 2, 3 breakpoints?
cat("\nBIC for different numbers of breakpoints:\n")
print(summary(bp)$RSS)

# If breakpoints were found, where are they?
if (!all(is.na(bp$breakpoints))) {
  bp_dates <- yearly$Year[bp$breakpoints]
  cat("\nEstimated breakpoint year(s):", bp_dates, "\n")
} else {
  cat("\nBIC selects 0 breakpoints — no structural break detected.\n")
}

# =============================================================================
# 4. SENSITIVITY: TEST WITH FIXED BREAK AT 1996
# =============================================================================

cat("\n===== FIXED-BREAK TEST AT 1996 =====\n")

# Chow test: does a regression with a break at 1996 fit significantly better?
yearly$post1996 <- as.numeric(yearly$Year >= 1996)
yearly$Year_post <- pmax(yearly$Year - 1996, 0)

model_null <- lm(mean_logACPL ~ Year, data = yearly)
model_break <- lm(mean_logACPL ~ Year + post1996 + Year_post, data = yearly)

cat("\nChow-type F-test (fixed break at 1996):\n")
chow <- anova(model_null, model_break)
print(chow)

cat("\nF-statistic:", chow$F[2], "\n")
cat("p-value:", chow$`Pr(>F)`[2], "\n")

if (chow$`Pr(>F)`[2] > 0.05) {
  cat("→ NOT significant at α = 0.05: no evidence of structural break at 1996\n")
} else {
  cat("→ Significant at α = 0.05: evidence of structural break at 1996\n")
}

# =============================================================================
# 5. SENSITIVITY: SCAN ACROSS CANDIDATE THRESHOLDS (1990–2005)
# =============================================================================

cat("\n===== SENSITIVITY: SCANNING THRESHOLDS 1990–2005 =====\n")

threshold_results <- data.frame(Threshold = integer(), F_stat = numeric(),
                                 p_value = numeric())

for (yr in 1990:2005) {
  yearly$post_thr <- as.numeric(yearly$Year >= yr)
  yearly$Year_post_thr <- pmax(yearly$Year - yr, 0)

  m_null <- lm(mean_logACPL ~ Year, data = yearly)
  m_break <- lm(mean_logACPL ~ Year + post_thr + Year_post_thr, data = yearly)

  a <- anova(m_null, m_break)
  threshold_results <- rbind(threshold_results,
                              data.frame(Threshold = yr,
                                         F_stat = a$F[2],
                                         p_value = a$`Pr(>F)`[2]))
}

cat("\nResults across thresholds:\n")
print(threshold_results)

cat("\nMinimum p-value:", min(threshold_results$p_value),
    "at year", threshold_results$Threshold[which.min(threshold_results$p_value)], "\n")

# =============================================================================
# 6. FIGURES
# =============================================================================

# ─── 6.1 CUSUM process plot ────────────────────────────────────────────────
pdf("d:/College/Statistical Modelling/Assignment 3/figures/fig_cusum.pdf",
    width = 10, height = 6)
plot(ocus, main = "OLS-CUSUM Process for log(ACPL) ~ Year",
     xlab = "Fraction of data", ylab = "Empirical fluctuation process")
abline(v = (which(yearly$Year == 1996)) / nrow(yearly),
       col = col_post, lty = 2)
text(x = (which(yearly$Year == 1996)) / nrow(yearly), y = 0.8,
     labels = "1996", col = col_post, pos = 4, cex = 0.9)
dev.off()

# ─── 6.2 BIC plot for number of breakpoints ────────────────────────────────
pdf("d:/College/Statistical Modelling/Assignment 3/figures/fig_breakpoints_bic.pdf",
    width = 9, height = 6)
plot(bp, main = "BIC for Number of Structural Breakpoints",
     xlab = "Number of breakpoints")
dev.off()

# ─── 6.3 Threshold sensitivity plot ────────────────────────────────────────
fig_threshold <- ggplot(threshold_results, aes(x = Threshold, y = p_value)) +
  geom_hline(yintercept = 0.05, linetype = "dashed", colour = col_post,
             linewidth = 0.7) +
  annotate("text", x = 2004, y = 0.07, label = "α = 0.05",
           colour = col_post, size = 3.5) +
  geom_line(colour = col_pre, linewidth = 1) +
  geom_point(colour = col_pre, size = 2.5) +
  geom_vline(xintercept = 1996, linetype = "dotted", colour = "grey40") +
  annotate("text", x = 1996, y = max(threshold_results$p_value) * 0.95,
           label = "Deep Blue\n(1996)", hjust = 1.1, size = 3, colour = "grey40") +
  labs(title = "Structural Break Test: Sensitivity to Threshold Year",
       subtitle = "Chow-type F-test p-value for break at each candidate year",
       x = "Candidate break year", y = "p-value") +
  theme_chess

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_threshold_sensitivity.pdf",
       fig_threshold, width = 9, height = 6, dpi = 300)

# ─── 6.4 Fitted model with and without break ──────────────────────────────
yearly$fit_null <- predict(model_null)
yearly$fit_break <- predict(model_break)

fig_break_fit <- ggplot(yearly, aes(x = Year)) +
  geom_point(aes(y = mean_logACPL, colour = factor(post1996)),
             size = 2.5, alpha = 0.7) +
  geom_line(aes(y = fit_null), colour = "black", linewidth = 1,
            linetype = "dashed") +
  geom_line(aes(y = fit_break), colour = col_post, linewidth = 1) +
  geom_vline(xintercept = 1996, linetype = "dotted", colour = "grey40") +
  scale_colour_manual(values = c("0" = col_pre, "1" = col_post),
                      labels = c("Pre-Engine", "Post-Engine")) +
  labs(title = "Yearly Mean log(ACPL): Continuous vs Break Model",
       subtitle = "Dashed = linear trend only | Solid red = piecewise model with break at 1996",
       x = "Year", y = "Mean log(ACPL)", colour = "Era") +
  theme_chess

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_break_fit.pdf",
       fig_break_fit, width = 10, height = 6, dpi = 300)

# =============================================================================
# 7. SUMMARY
# =============================================================================

cat("\n══════════════════════════════════════════════════════════\n")
cat("  CHANGEPOINT ANALYSIS SUMMARY\n")
cat("══════════════════════════════════════════════════════════\n")
cat("\n1. OLS-CUSUM test p-value:", sctest_cusum$p.value, "\n")
cat("2. supF test p-value:", sctest_supF$p.value, "\n")
cat("3. BIC-optimal breakpoints:", ifelse(all(is.na(bp$breakpoints)),
    "NONE (0 breakpoints selected)", paste(yearly$Year[bp$breakpoints])), "\n")
cat("4. Chow test at 1996 p-value:", chow$`Pr(>F)`[2], "\n")
cat("5. Threshold scan: minimum p =", min(threshold_results$p_value),
    "at year", threshold_results$Threshold[which.min(threshold_results$p_value)], "\n")

cat("\nINTERPRETATION:\n")
if (chow$`Pr(>F)`[2] > 0.05) {
  cat("No significant structural break detected at 1996.\n")
  cat("This supports the LRT finding (p=0.52): the improvement is GRADUAL,\n")
  cat("already captured by the smooth GAM trend, not a discrete engine-era jump.\n")
} else {
  cat("Significant structural break detected at 1996.\n")
  cat("This would suggest a discrete shift beyond the smooth trend.\n")
}

cat("\nAll changepoint figures saved to d:/College/Statistical Modelling/Assignment 3/figures/ directory\n")
cat("══════════════════════════════════════════════════════════\n")
