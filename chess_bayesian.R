# =============================================================================
# CS7DS3 — Bayesian Analysis of Chess World Championship ACPL
# Companion script to chess_analysis.R
# =============================================================================
# This script fits Bayesian mixed-effects models using brms (Stan backend)
# and produces posterior diagnostics, density plots, and credible intervals.
#
# PREREQUISITES:
#   1. Run chess_analysis.R first (it creates df_long and the d:/College/Statistical Modelling/Assignment 3/figures/ directory)
#   2. Install brms if not already: install.packages("brms")
#   3. brms requires a C++ compiler (Rtools on Windows, Xcode CLI on Mac)
#
# RUNTIME: ~3–8 minutes depending on your machine (Stan compilation + sampling)
# =============================================================================

# ─── 0. PACKAGES ─────────────────────────────────────────────────────────────
library(tidyverse)
library(brms)
library(bayesplot)
library(lme4)       # for comparison with frequentist models
library(splines)    # ns() for spline basis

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
# 1. LOAD DATA (same pipeline as chess_analysis.R)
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

cat("Data loaded:", nrow(df_long), "observations,",
    nlevels(df_long$Player), "players\n")

# =============================================================================
# 2. BAYESIAN MODEL B1: Linear trend + Player RE (weakly informative priors)
# =============================================================================
# This is the Bayesian analogue of m2a from chess_analysis.R:
#   logACPL ~ Year_c + Colour + (1 | Player)
#
# Prior specification following White (Regression slides 19-28):
#   β ~ Normal(0, 5)          — weakly informative for log-scale coefficients
#   σ ~ Half-Cauchy(0, 2)     — weakly informative for residual SD
#   σ_Player ~ Half-Cauchy(0, 1) — weakly informative for player SD

cat("\n===== FITTING B1: Bayesian linear trend + Player RE =====\n")
cat("(This may take 2-3 minutes for Stan compilation + sampling...)\n")

b1_priors <- c(
  prior(normal(0, 5),      class = "Intercept"),
  prior(normal(0, 1),      class = "b"),         # Year_d and Colour coefficients
  prior(cauchy(0, 2),       class = "sigma"),
  prior(cauchy(0, 1),       class = "sd")         # Player random effect SD
)

b1 <- brm(
  logACPL ~ Year_d + Colour + (1 | Player),
  data    = df_long,
  family  = gaussian(),
  prior   = b1_priors,
  chains  = 4,
  iter    = 4000,
  warmup  = 1000,
  cores   = 4,
  seed    = 42,
  control = list(adapt_delta = 0.95),
  file    = "d:/College/Statistical Modelling/Assignment 3/brms_b1_cache"
)

cat("\n--- B1 Summary ---\n")
print(summary(b1))

# =============================================================================
# 3. BAYESIAN MODEL B2: Spline trend + Player RE
# =============================================================================
# Bayesian analogue of m2c: logACPL ~ ns(Year, df=5) + Colour + (1 | Player)

cat("\n===== FITTING B2: Bayesian spline trend + Player RE =====\n")

b2_priors <- c(
  prior(normal(0, 5),      class = "Intercept"),
  prior(normal(0, 5),      class = "b"),         # spline + Colour coefficients
  prior(cauchy(0, 2),       class = "sigma"),
  prior(cauchy(0, 1),       class = "sd")
)

b2 <- brm(
  logACPL ~ ns(Year, df = 5) + Colour + (1 | Player),
  data    = df_long,
  family  = gaussian(),
  prior   = b2_priors,
  chains  = 4,
  iter    = 4000,
  warmup  = 1000,
  cores   = 4,
  seed    = 42,
  control = list(adapt_delta = 0.95),
  file    = "d:/College/Statistical Modelling/Assignment 3/brms_b2_cache"
)

cat("\n--- B2 Summary ---\n")
print(summary(b2))

# =============================================================================
# 4. BAYESIAN MODEL B3: Year × Era interaction + Player RE
# =============================================================================
# Bayesian analogue of m3: logACPL ~ Year_c * Era + Colour + (1 | Player)

cat("\n===== FITTING B3: Bayesian Year × Era interaction =====\n")

b3_priors <- c(
  prior(normal(0, 5),      class = "Intercept"),
  prior(normal(0, 1),      class = "b"),
  prior(cauchy(0, 2),       class = "sigma"),
  prior(cauchy(0, 1),       class = "sd")
)

b3 <- brm(
  logACPL ~ Year_d * Era + Colour + (1 | Player),
  data    = df_long,
  family  = gaussian(),
  prior   = b3_priors,
  chains  = 4,
  iter    = 4000,
  warmup  = 1000,
  cores   = 4,
  seed    = 42,
  control = list(adapt_delta = 0.95),
  file    = "d:/College/Statistical Modelling/Assignment 3/brms_b3_cache"
)

cat("\n--- B3 Summary ---\n")
print(summary(b3))

# =============================================================================
# 5. POSTERIOR DIAGNOSTICS
# =============================================================================

# ─── 5.1 Trace plots (MCMC convergence check) ──────────────────────────────
cat("\n===== MCMC DIAGNOSTICS =====\n")

# Trace + density for B2 (best model)
fig_trace <- mcmc_trace(b2, pars = c("b_Intercept", "b_ColourWhite", "sigma", "sd_Player__Intercept"),
                        facet_args = list(ncol = 1)) +
  ggtitle("MCMC Trace Plots — B2 (Bayesian Spline + Player RE)") +
  theme_chess

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_bayes_trace.pdf",
       fig_trace, width = 10, height = 10, dpi = 300)

# ─── 5.2 Rhat and effective sample size ────────────────────────────────────
cat("\nR-hat values for B2 (should be < 1.01):\n")
rhat_vals <- brms::rhat(b2)
print(summary(rhat_vals))

cat("\nEffective sample size ratios for B2:\n")
neff_vals <- brms::neff_ratio(b2)
print(summary(neff_vals))

# =============================================================================
# 6. POSTERIOR DENSITY PLOTS
# =============================================================================

# ─── 6.1 Key parameter posteriors (B2) ─────────────────────────────────────
posterior_b2 <- as_draws_df(b2)

fig_posterior <- mcmc_areas(b2,
                            pars = c("b_Intercept", "b_ColourWhite", "sigma",
                                     "sd_Player__Intercept"),
                            prob = 0.95, prob_outer = 0.99) +
  ggtitle("Posterior Distributions — B2 (Bayesian Spline + Player RE)",
          subtitle = "Shaded region = 95% credible interval") +
  theme_chess

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_bayes_posterior.pdf",
       fig_posterior, width = 10, height = 7, dpi = 300)

# ─── 6.2 Era effect posterior (B3) — key for Q3 ───────────────────────────
# Extract the Era coefficient posterior
era_post <- as_draws_df(b3)$b_EraPostMEngine
interaction_post <- as_draws_df(b3)$`b_Year_d:EraPostMEngine`

era_df <- data.frame(
  Parameter = c(rep("Era (Post-Engine)", length(era_post)),
                rep("Year × Era interaction", length(interaction_post))),
  Value = c(era_post, interaction_post)
)

fig_era_posterior <- ggplot(era_df, aes(x = Value, fill = Parameter)) +
  geom_density(alpha = 0.6, colour = NA) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  facet_wrap(~Parameter, scales = "free", ncol = 1) +
  scale_fill_manual(values = c(col_post, col_pre)) +
  labs(title = "Posterior Densities for Engine-Era Effects (B3)",
       subtitle = "Vertical dashed line = zero (no effect) | Substantial overlap with zero",
       x = "Coefficient value (log-ACPL scale)", y = "Posterior density") +
  theme_chess +
  theme(legend.position = "none")

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_bayes_era_posterior.pdf",
       fig_era_posterior, width = 9, height = 7, dpi = 300)

# ─── 6.3 Probability that Era effect is negative (= improvement) ──────────
cat("\n===== ERA EFFECT (BAYESIAN) =====\n")
cat("Posterior mean of Era coefficient:", mean(era_post), "\n")
cat("95% credible interval:", quantile(era_post, c(0.025, 0.975)), "\n")
cat("P(Era < 0):", mean(era_post < 0), "\n")
cat("P(Interaction < 0):", mean(interaction_post < 0), "\n")

# =============================================================================
# 7. PLAYER RANDOM EFFECTS — BAYESIAN SHRINKAGE
# =============================================================================

# Extract player-level random effects from B2
player_re <- ranef(b2)$Player[, , "Intercept"]
player_bayes <- data.frame(
  Player   = rownames(ranef(b2)$Player),
  Estimate = player_re[, "Estimate"],
  Lower    = player_re[, "Q2.5"],
  Upper    = player_re[, "Q97.5"]
)
player_bayes <- player_bayes %>% arrange(Estimate)
player_bayes$Player <- factor(player_bayes$Player, levels = player_bayes$Player)

# Compare Bayesian credible intervals to frequentist CIs
# Get frequentist estimates
m2c_freq <- lmer(logACPL ~ ns(Year, df = 5) + Colour + (1 | Player), data = df_long)
freq_re <- ranef(m2c_freq, condVar = TRUE)$Player
freq_pv <- attr(freq_re, "postVar")
freq_df <- data.frame(
  Player    = rownames(freq_re),
  Freq_Est  = freq_re[, 1],
  Freq_SE   = sqrt(freq_pv[1, 1, ])
)

comparison <- merge(player_bayes, freq_df, by = "Player")
comparison <- comparison %>% arrange(Estimate)
comparison$Player <- factor(comparison$Player, levels = comparison$Player)

fig_comparison <- ggplot(comparison, aes(y = Player)) +
  geom_errorbar(aes(xmin = Lower, xmax = Upper), colour = col_post,
                 width = 0, linewidth = 0.6, alpha = 0.7) +
  geom_point(aes(x = Estimate), colour = col_post, size = 2) +
  geom_errorbar(aes(xmin = Freq_Est - 1.96 * Freq_SE,
                       xmax = Freq_Est + 1.96 * Freq_SE),
                 colour = col_pre, width = 0, linewidth = 0.6,
                 alpha = 0.7, linetype = "dashed") +
  geom_point(aes(x = Freq_Est), colour = col_pre, size = 1.5, shape = 4) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  labs(title = "Player Random Effects: Bayesian (red) vs Frequentist (blue)",
       subtitle = "Solid = 95% credible interval (brms) | Dashed = 95% CI (lme4)",
       x = "Random intercept (log-ACPL scale)", y = NULL) +
  theme_chess +
  theme(axis.text.y = element_text(size = 6))

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_bayes_freq_comparison.pdf",
       fig_comparison, width = 10, height = 14, dpi = 300)

# =============================================================================
# 8. MODEL COMPARISON VIA LOO-CV (WAIC / LOO)
# =============================================================================

cat("\n===== BAYESIAN MODEL COMPARISON (LOO-CV) =====\n")

loo_b1 <- loo(b1)
loo_b2 <- loo(b2)
loo_b3 <- loo(b3)

cat("\n--- LOO comparison ---\n")
loo_comp <- loo_compare(loo_b1, loo_b2, loo_b3)
print(loo_comp)

# WAIC as alternative
waic_b1 <- waic(b1)
waic_b2 <- waic(b2)
waic_b3 <- waic(b3)

cat("\n--- WAIC values ---\n")
cat("B1 (Linear):", waic_b1$estimates["waic", "Estimate"], "\n")
cat("B2 (Spline):", waic_b2$estimates["waic", "Estimate"], "\n")
cat("B3 (Era):   ", waic_b3$estimates["waic", "Estimate"], "\n")

# =============================================================================
# 9. POSTERIOR PREDICTIVE CHECK
# =============================================================================

fig_pp_check <- pp_check(b2, ndraws = 100) +
  ggtitle("Posterior Predictive Check — B2",
          subtitle = "Dark line = observed | Light lines = 100 posterior draws") +
  theme_chess

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_bayes_pp_check.pdf",
       fig_pp_check, width = 9, height = 6, dpi = 300)

# =============================================================================
# 10. SUMMARY TABLE
# =============================================================================

cat("\n══════════════════════════════════════════════════════════\n")
cat("  BAYESIAN ANALYSIS SUMMARY\n")
cat("══════════════════════════════════════════════════════════\n")

cat("\nTop 5 best players (lowest Bayesian RE):\n")
print(head(player_bayes %>% select(Player, Estimate, Lower, Upper), 5))

cat("\nTop 5 worst players (highest Bayesian RE):\n")
print(tail(player_bayes %>% select(Player, Estimate, Lower, Upper), 5))

cat("\nEra effect posterior summary:\n")
cat("  Mean:", mean(era_post), "\n")
cat("  95% CI:", quantile(era_post, c(0.025, 0.975)), "\n")
cat("  P(coefficient < 0):", mean(era_post < 0), "\n")

cat("\nAll Bayesian figures saved to d:/College/Statistical Modelling/Assignment 3/figures/ directory\n")
cat("══════════════════════════════════════════════════════════\n")
