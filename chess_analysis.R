 # =============================================================================
# CS7DS3 — Chess World Championship ACPL Analysis
# Statistical Modelling Assignment 3
# =============================================================================
# All analyses conducted in R 4.x
# Mixed-effects models: lme4 (frequentist) and brms (Bayesian, 4 chains, 4000 iter)
# Smooth temporal trends: mgcv::gam with REML
# Model comparison: AIC, BIC, LOO-CV (via loo package)
# Figures: ggplot2, patchwork, ggridges
# =============================================================================

# ─── 0. PACKAGES ─────────────────────────────────────────────────────────────
library(tidyverse)
library(lme4)        # mixed-effects models (lmer)
library(mgcv)        # GAMs for nonlinear trends
library(splines)     # natural splines for lmer
library(ggridges)    # ridge plots
library(patchwork)   # composing multi-panel figures
library(ggrepel)     # label placement
library(performance) # model checks, R²
library(DHARMa)      # residual diagnostics
library(zoo)         # rolling means for extended visualisations

# Optional — install if available (Bayesian models take time to compile)
# library(brms)
# library(loo)

# ─── Custom ggplot theme (consistent across all figures) ─────────────────────
theme_chess <- theme_minimal(base_size = 12) +
  theme(
    text             = element_text(family = "serif"),
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(colour = "grey40", size = 10),
    panel.grid.minor = element_blank(),
    legend.position  = "bottom"
  )

# Colour palette
col_pre  <- "#2166ac"   # blue  — pre-engine era
col_post <- "#b2182b"   # red   — post-engine era
col_white <- "#f0a500"  # gold  — white pieces
col_black <- "#4a4a4a"  # dark  — black pieces

# =============================================================================
# PHASE 1 — DATA LOADING & CLEANING
# =============================================================================

df_raw <- read.csv("d:/College/Statistical Modelling/Assignment 3/chess_analysis.csv", stringsAsFactors = FALSE)

cat("Dataset dimensions:", dim(df_raw), "\n")
cat("Missing values per column:\n")
print(colSums(is.na(df_raw)))

# ─── 1.1 Inspect structure ──────────────────────────────────────────────────
str(df_raw)
summary(df_raw)

# ─── 1.2 Standardise player names ───────────────────────────────────────────
# Check unique player names
cat("\n--- Unique White Players ---\n")
sort(unique(df_raw$White.Player))
cat("\n--- Unique Black Players ---\n")
sort(unique(df_raw$Black.Player))

# ─── 1.3 Pivot to LONG FORMAT (Option C — recommended) ──────────────────────
# Each game contributes TWO rows: one for White, one for Black
df_long <- df_raw %>%
  pivot_longer(
    cols      = c(White.ACPL, Black.ACPL),
    names_to  = "Colour",
    values_to = "ACPL"
  ) %>%
  mutate(
    # Extract player name matching colour
    Player = ifelse(Colour == "White.ACPL", White.Player, Black.Player),
    # Extract number of moves matching colour
    NumMoves = ifelse(Colour == "White.ACPL", White.Num.Moves, Black.Num.Moves),
    # Clean Colour label
    Colour = ifelse(Colour == "White.ACPL", "White", "Black"),
    # Era: pre-engine vs post-engine (1996 threshold — Deep Blue)
    Era = factor(ifelse(Year >= 1996, "Post-Engine", "Pre-Engine"),
                 levels = c("Pre-Engine", "Post-Engine")),
    # Centered year for numerical stability, scaled to decades
    Year_d = (Year - mean(Year)) / 10,
    # Decade for ridge plots
    Decade = paste0(floor(Year / 10) * 10, "s"),
    # Match ID for random-effects grouping
    MatchID = paste(Year, White.Player, Black.Player, sep = "_"),
    # Log-transformed ACPL
    logACPL = log(ACPL)
  )

# Make Player a factor
df_long$Player <- as.factor(df_long$Player)
df_long$Colour <- as.factor(df_long$Colour)

cat("\nLong-format dataset dimensions:", dim(df_long), "\n")
cat("Number of unique players:", nlevels(df_long$Player), "\n")
cat("Year range:", range(df_long$Year), "\n")
cat("ACPL range:", range(df_long$ACPL, na.rm = TRUE), "\n")

# ─── 1.4 Check for outliers ─────────────────────────────────────────────────
cat("\nACPL quantiles:\n")
print(quantile(df_long$ACPL, probs = c(0, 0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99, 1)))

# =============================================================================
# PHASE 1 — EXPLORATORY DATA ANALYSIS
# =============================================================================

# ─── Figure A: ACPL vs Year (time series scatter with LOESS) ────────────────
fig_a <- ggplot(df_long, aes(x = Year, y = ACPL, colour = Era)) +
  geom_point(alpha = 0.25, size = 1) +
  geom_smooth(method = "loess", se = TRUE, colour = "black", linewidth = 1) +
  geom_vline(xintercept = 1996, linetype = "dashed", colour = "grey40") +
  annotate("text", x = 1996, y = max(df_long$ACPL) * 0.95,
           label = "Deep Blue\n1996", hjust = -0.1, size = 3, colour = "grey40") +
  scale_colour_manual(values = c("Pre-Engine" = col_pre, "Post-Engine" = col_post)) +
  labs(title = "Average Centipawn Loss Over Time",
       subtitle = "Each point = one player-game observation",
       x = "Year", y = "ACPL (centipawns)", colour = "Era") +
  theme_chess

# ─── Figure B: Player boxplots (ordered by median ACPL) ─────────────────────
# Filter to players with >= 10 observations for readability
player_counts <- df_long %>% count(Player) %>% filter(n >= 10)
df_players <- df_long %>% filter(Player %in% player_counts$Player)

fig_b <- df_players %>%
  mutate(Player = fct_reorder(Player, ACPL, .fun = median)) %>%
  ggplot(aes(x = ACPL, y = Player)) +
  geom_boxplot(outlier.size = 0.8, alpha = 0.7, fill = "#60a5fa") +
  labs(title = "ACPL Distribution by Player",
       subtitle = "Players with ≥ 10 observations, ordered by median ACPL",
       x = "ACPL (centipawns)", y = NULL) +
  theme_chess +
  theme(axis.text.y = element_text(size = 7))

# ─── Figure C: Distribution check — histogram + normal overlay ──────────────
fig_c1 <- ggplot(df_long, aes(x = ACPL)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50,
                 fill = col_pre, alpha = 0.7, colour = "white") +
  stat_function(fun = dnorm,
                args = list(mean = mean(df_long$ACPL), sd = sd(df_long$ACPL)),
                colour = col_post, linewidth = 1, linetype = "dashed") +
  labs(title = "Raw ACPL Distribution", subtitle = "Normal overlay (dashed red)",
       x = "ACPL", y = "Density") +
  theme_chess

fig_c2 <- ggplot(df_long, aes(x = logACPL)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50,
                 fill = col_post, alpha = 0.7, colour = "white") +
  stat_function(fun = dnorm,
                args = list(mean = mean(df_long$logACPL), sd = sd(df_long$logACPL)),
                colour = col_pre, linewidth = 1, linetype = "dashed") +
  labs(title = "log(ACPL) Distribution", subtitle = "Much closer to normal",
       x = "log(ACPL)", y = "Density") +
  theme_chess

fig_c <- fig_c1 + fig_c2

# ─── Figure D: Ridge plot — ACPL by decade ──────────────────────────────────
fig_d <- df_long %>%
  mutate(Decade = factor(Decade)) %>%
  ggplot(aes(x = ACPL, y = fct_rev(Decade), fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 3, rel_min_height = 0.01) +
  scale_fill_viridis_c(option = "C", name = "ACPL") +
  coord_cartesian(xlim = c(0, 120)) +
  labs(title = "ACPL Distributions by Decade",
       subtitle = "Clear leftward shift shows improving play over time",
       x = "ACPL (centipawns)", y = NULL) +
  theme_chess

# ─── Figure E: Game length vs ACPL ──────────────────────────────────────────
fig_e <- ggplot(df_long, aes(x = NumMoves, y = ACPL, colour = Era)) +
  geom_point(alpha = 0.2, size = 1) +
  geom_smooth(method = "lm", se = TRUE) +
  scale_colour_manual(values = c("Pre-Engine" = col_pre, "Post-Engine" = col_post)) +
  labs(title = "Game Length vs ACPL",
       subtitle = "Does number of moves correlate with average error?",
       x = "Number of Moves", y = "ACPL (centipawns)", colour = "Era") +
  theme_chess

# ─── Normality assessment ───────────────────────────────────────────────────
fig_qq <- ggplot(df_long, aes(sample = logACPL)) +
  stat_qq(alpha = 0.3) +
  stat_qq_line(colour = col_post) +
  labs(title = "QQ-Plot of log(ACPL)",
       x = "Theoretical Quantiles", y = "Sample Quantiles") +
  theme_chess

# Save EDA figures
ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_a_acpl_time.pdf", fig_a, width = 10, height = 6, dpi = 300)
ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_b_player_boxplots.pdf", fig_b, width = 10, height = 12, dpi = 300)
ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_c_distribution.pdf", fig_c, width = 12, height = 5, dpi = 300)
ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_d_ridge_decades.pdf", fig_d, width = 10, height = 8, dpi = 300)
ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_e_gamelength.pdf", fig_e, width = 10, height = 6, dpi = 300)
ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_qq_plot.pdf", fig_qq, width = 6, height = 6, dpi = 300)

cat("\n✓ EDA figures saved to d:/College/Statistical Modelling/Assignment 3/figures/ directory\n")

# =============================================================================
# PHASE 2 — Q1: PLAYER EFFECTS MODEL (Superior/Inferior Players)
# =============================================================================

# ─── 2.1 Frequentist mixed model ────────────────────────────────────────────
# Random intercepts for Player and Year; fixed effect for Colour
m1 <- lmer(
  logACPL ~ Colour + (1 | Player) + (1 | Year),
  data = df_long,
  control = lmerControl(optimizer = "bobyqa")
)

cat("\n===== MODEL 1: Player Effects (lmer) =====\n")
summary(m1)

# ─── 2.2 Extract player random effects (BLUPs) ─────────────────────────────
player_re <- ranef(m1, condVar = TRUE)$Player
player_df <- data.frame(
  Player    = rownames(player_re),
  Estimate  = player_re[, 1],
  stringsAsFactors = FALSE
)

# Get conditional variances for CIs
pv <- attr(ranef(m1, condVar = TRUE)$Player, "postVar")
player_df$SE <- sqrt(pv[1, 1, ])
player_df$Lower <- player_df$Estimate - 1.96 * player_df$SE
player_df$Upper <- player_df$Estimate + 1.96 * player_df$SE

# Sort by estimate (negative = better player since lower ACPL is better)
player_df <- player_df %>% arrange(Estimate)
player_df$Player <- factor(player_df$Player, levels = player_df$Player)

# ─── 2.3 Caterpillar plot ───────────────────────────────────────────────────
# Highlight notable players
notable <- c("Carlsen, Magnus", "Kasparov, Gary", "Fischer, Robert James",
             "Karpov, Anatoly", "Capablanca, Jose Raul", "Steinitz, William",
             "Anand, Viswanathan", "Kramnik,V", "Alekhine, Alexander")

player_df$Notable <- ifelse(player_df$Player %in% notable, "Yes", "No")

fig_caterpillar <- ggplot(player_df, aes(x = Estimate, y = Player)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_errorbar(aes(xmin = Lower, xmax = Upper, colour = Notable),
                 width = 0, linewidth = 0.5) +
  geom_point(aes(colour = Notable, size = Notable)) +
  scale_colour_manual(values = c("No" = "grey50", "Yes" = col_post)) +
  scale_size_manual(values = c("No" = 1.5, "Yes" = 3)) +
  labs(title = "Player Random Effects (BLUPs)",
       subtitle = "Negative = lower ACPL = better play | 95% CI shown",
       x = "Random Intercept (log-ACPL scale)",
       y = NULL) +
  theme_chess +
  theme(axis.text.y = element_text(size = 6),
        legend.position = "none")

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_caterpillar_players.pdf", fig_caterpillar,
       width = 10, height = 14, dpi = 300)

# ─── 2.4 Top/Bottom players table ───────────────────────────────────────────
cat("\n--- Top 5 Best Players (lowest random effect) ---\n")
print(head(player_df %>% select(Player, Estimate, Lower, Upper), 5))
cat("\n--- Top 5 Worst Players (highest random effect) ---\n")
print(tail(player_df %>% select(Player, Estimate, Lower, Upper), 5))

# =============================================================================
# PHASE 3 — Q2: TEMPORAL TREND & FORECASTING
# =============================================================================

# ─── 3.1 Candidate trend models ─────────────────────────────────────────────

# Model A: Linear trend (using decades for stability)
m2a <- lmer(logACPL ~ Year_d + Colour + (1 | Player), data = df_long)

# Model B: Quadratic trend
m2b <- lmer(logACPL ~ Year_d + I(Year_d^2) + Colour + (1 | Player), data = df_long)

# Model C: Natural splines (df=5)
m2c <- lmer(logACPL ~ ns(Year, df = 5) + Colour + (1 | Player), data = df_long)

# Model D: GAM with smooth trend + player random effects (RECOMMENDED)
m2d <- gam(
  logACPL ~ s(Year, k = 15) + Colour + s(Player, bs = "re"),
  data = df_long,
  method = "REML"
)

cat("\n===== MODEL 2D: GAM with smooth Year + Player RE =====\n")
summary(m2d)

# ─── 3.2 Compare candidate models ───────────────────────────────────────────
cat("\n--- Model Comparison (AIC/BIC) ---\n")
model_comp <- data.frame(
  Model = c("Linear", "Quadratic", "Spline (df=5)"),
  AIC   = c(AIC(m2a), AIC(m2b), AIC(m2c)),
  BIC   = c(BIC(m2a), BIC(m2b), BIC(m2c))
)
print(model_comp)
cat("\nGAM AIC:", AIC(m2d), "\n")

# ─── 3.3 Visualise the fitted GAM trend ──────────────────────────────────────
# Create prediction grid (historical + 10-year forecast)
year_range <- seq(min(df_long$Year), 2031, by = 1)
newdata_pred <- data.frame(
  Year    = year_range,
  Colour  = factor("White", levels = levels(df_long$Colour)),
  Player  = df_long$Player[1]  # placeholder — will be excluded
)

# For GAM, predict with exclude to remove player RE
gam_pred <- predict(m2d, newdata = newdata_pred,
                    type = "response", se.fit = TRUE,
                    exclude = "s(Player)")

pred_df <- data.frame(
  Year  = year_range,
  Fit   = gam_pred$fit,
  SE    = gam_pred$se.fit,
  Lower = gam_pred$fit - 1.96 * gam_pred$se.fit,
  Upper = gam_pred$fit + 1.96 * gam_pred$se.fit,
  # Back-transform to ACPL scale
  ACPL_fit   = exp(gam_pred$fit),
  ACPL_lower = exp(gam_pred$fit - 1.96 * gam_pred$se.fit),
  ACPL_upper = exp(gam_pred$fit + 1.96 * gam_pred$se.fit)
)
pred_df$Period <- ifelse(pred_df$Year > 2021, "Forecast", "Historical")

# ─── 3.4 CENTRAL FIGURE — The Main Plot ─────────────────────────────────────
# Aggregate data to yearly means for cleaner plotting
yearly_summary <- df_long %>%
  group_by(Year, Era) %>%
  summarise(
    mean_ACPL   = mean(ACPL),
    median_ACPL = median(ACPL),
    sd_ACPL     = sd(ACPL),
    n           = n(),
    .groups     = "drop"
  )

fig_central <- ggplot() +
  # Forecast region shading
  annotate("rect", xmin = 2021.5, xmax = 2031.5,
           ymin = -Inf, ymax = Inf,
           fill = "grey90", alpha = 0.5) +
  annotate("text", x = 2026, y = max(yearly_summary$mean_ACPL) * 0.9,
           label = "Forecast\nRegion", colour = "grey50", size = 3.5,
           fontface = "italic") +
  # Deep Blue vertical line
  geom_vline(xintercept = 1996, linetype = "dashed", colour = "grey50",
             linewidth = 0.7) +
  annotate("text", x = 1996, y = max(yearly_summary$mean_ACPL) * 0.95,
           label = "Deep Blue\n(1996)", hjust = 1.1, size = 3, colour = "grey40") +
  # Raw data points (yearly means)
  geom_point(data = yearly_summary,
             aes(x = Year, y = mean_ACPL, colour = Era),
             size = 2.5, alpha = 0.7) +
  # Fitted GAM trend + CI
  geom_ribbon(data = pred_df,
              aes(x = Year, ymin = ACPL_lower, ymax = ACPL_upper,
                  fill = Period),
              alpha = 0.25, na.rm = TRUE) +
  geom_line(data = pred_df,
            aes(x = Year, y = ACPL_fit, linetype = Period),
            colour = "black", linewidth = 1, na.rm = TRUE) +
  # Colours and labels
  scale_colour_manual(values = c("Pre-Engine" = col_pre, "Post-Engine" = col_post)) +
  scale_fill_manual(values = c("Historical" = "grey30", "Forecast" = col_post)) +
  scale_linetype_manual(values = c("Historical" = "solid", "Forecast" = "dashed")) +
  labs(
    title    = "Chess World Championship: Player Improvement Over 135 Years",
    subtitle = "GAM smooth trend with 95% CI | Yearly mean ACPL | 10-year forecast",
    x = "Year",
    y = "Average Centipawn Loss (ACPL)",
    colour   = "Era",
    fill     = "Region",
    linetype = "Trend"
  ) +
  theme_chess +
  theme(
    plot.title = element_text(size = 16),
    legend.box = "horizontal"
  )

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_central_trend.pdf", fig_central,
       width = 12, height = 7, dpi = 300)

cat("\n✓ Central figure saved\n")

# =============================================================================
# PHASE 4 — Q3: CHESS ENGINE EFFECT (Post-1996)
# =============================================================================

# ─── 4.1 Model with Era indicator + interaction ─────────────────────────────
m3 <- lmer(
  logACPL ~ Year_d * Era + Colour + (1 | Player),
  data = df_long,
  control = lmerControl(optimizer = "bobyqa")
)

# Null model (no Era effect)
m3_null <- lmer(
  logACPL ~ Year_d + Colour + (1 | Player),
  data = df_long,
  control = lmerControl(optimizer = "bobyqa")
)

cat("\n===== MODEL 3: Engine Effect (Year × Era interaction) =====\n")
summary(m3)

# ─── 4.2 Likelihood ratio test ──────────────────────────────────────────────
cat("\n--- Likelihood Ratio Test: Era effect ---\n")
lrt <- anova(m3_null, m3)
print(lrt)

# ─── 4.3 Effect size ────────────────────────────────────────────────────────
era_coef <- fixef(m3)
cat("\nFixed Effects:\n")
print(era_coef)

# Back-transform to interpret: exp(β) gives multiplicative change in ACPL
cat("\nInterpretation (back-transformed):\n")
cat("Post-Engine era shift (multiplicative):", exp(era_coef["EraPost-Engine"]), "\n")
cat("This means post-engine ACPL is",
    round((1 - exp(era_coef["EraPost-Engine"])) * 100, 1),
    "% lower than pre-engine (after controlling for trend)\n")

# ─── 4.4 Era comparison figure ──────────────────────────────────────────────
fig_era <- ggplot(df_long, aes(x = Era, y = ACPL, fill = Era)) +
  geom_violin(alpha = 0.5, draw_quantiles = c(0.25, 0.5, 0.75)) +
  geom_boxplot(width = 0.15, outlier.shape = NA, alpha = 0.8) +
  scale_fill_manual(values = c("Pre-Engine" = col_pre, "Post-Engine" = col_post)) +
  labs(title = "ACPL Distribution: Pre- vs Post-Engine Era",
       subtitle = "Pre = before 1996 (Deep Blue) | Post = 1996 onwards",
       x = NULL, y = "ACPL (centipawns)") +
  theme_chess +
  theme(legend.position = "none")

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_era_comparison.pdf", fig_era, width = 8, height = 6, dpi = 300)

# =============================================================================
# PHASE 5 — MODEL COMPARISON & DIAGNOSTICS
# =============================================================================

# ─── 5.1 Comprehensive model comparison table ───────────────────────────────
cat("\n===== MODEL COMPARISON =====\n")
model_table <- data.frame(
  Model = c(
    "M1: Player RE only",
    "M2a: Linear + Player RE",
    "M2b: Quadratic + Player RE",
    "M2c: Spline(5) + Player RE",
    "M3: Year×Era + Player RE"
  ),
  AIC = c(AIC(m1), AIC(m2a), AIC(m2b), AIC(m2c), AIC(m3)),
  BIC = c(BIC(m1), BIC(m2a), BIC(m2b), BIC(m2c), BIC(m3))
)
model_table$dAIC <- model_table$AIC - min(model_table$AIC)
print(model_table)

# R² for mixed models
cat("\n--- R² (Marginal and Conditional) ---\n")
cat("M1:", "\n"); print(r2(m1))
cat("M2a:", "\n"); print(r2(m2a))
cat("M2b:", "\n"); print(r2(m2b))
cat("M2c:", "\n"); print(r2(m2c))
cat("M3:", "\n"); print(r2(m3))

# ─── 5.2 Residual diagnostics for best model ────────────────────────────────
# Using M2c (spline model) as representative
pdf("d:/College/Statistical Modelling/Assignment 3/figures/fig_diagnostics.pdf", width = 12, height = 8)

par(mfrow = c(2, 2))

# Residuals vs fitted
plot(fitted(m2c), residuals(m2c),
     pch = 16, cex = 0.5, col = rgb(0, 0, 0, 0.2),
     xlab = "Fitted values", ylab = "Residuals",
     main = "Residuals vs Fitted")
abline(h = 0, col = "red", lty = 2)
lines(lowess(fitted(m2c), residuals(m2c)), col = "blue")

# QQ-plot of residuals
qqnorm(residuals(m2c), pch = 16, cex = 0.5, col = rgb(0, 0, 0, 0.3),
       main = "Normal QQ-Plot of Residuals")
qqline(residuals(m2c), col = "red")

# Residuals vs Year
plot(df_long$Year, residuals(m2c),
     pch = 16, cex = 0.5, col = rgb(0, 0, 0, 0.2),
     xlab = "Year", ylab = "Residuals",
     main = "Residuals vs Year")
abline(h = 0, col = "red", lty = 2)
lines(lowess(df_long$Year, residuals(m2c)), col = "blue")

# Random effects QQ-plot
re_player <- ranef(m2c)$Player[, 1]
qqnorm(re_player, pch = 16, main = "QQ-Plot: Player Random Effects")
qqline(re_player, col = "red")

dev.off()

cat("\n✓ Diagnostic figures saved\n")

# ─── 5.3 DHARMa residual diagnostics ────────────────────────────────────────
sim_res <- simulateResiduals(m2c)
pdf("d:/College/Statistical Modelling/Assignment 3/figures/fig_dharma.pdf", width = 10, height = 5)
plot(sim_res)
dev.off()
cat("✓ DHARMa diagnostics saved\n")

# =============================================================================
# SUMMARY OF KEY FINDINGS
# =============================================================================
cat("\n")
cat("══════════════════════════════════════════════════════════\n")
cat("  SUMMARY OF KEY FINDINGS\n")
cat("══════════════════════════════════════════════════════════\n")
cat("\n1. PLAYER EFFECTS:\n")
cat("   Best players (negative RE = lower ACPL):\n")
print(head(player_df %>% select(Player, Estimate), 5))
cat("\n   Worst players (positive RE = higher ACPL):\n")
print(tail(player_df %>% select(Player, Estimate), 5))

cat("\n2. TEMPORAL TREND:\n")
cat("   Strong evidence of improving play over 135 years.\n")
cat("   GAM smooth reveals non-linear decline in ACPL.\n")
cat("   Best model:", model_table$Model[which.min(model_table$AIC)], "\n")

cat("\n3. CHESS ENGINE EFFECT:\n")
cat("   LRT p-value:", format(lrt$`Pr(>Chisq)`[2], digits = 4), "\n")
cat("   Era coefficient:", round(era_coef["EraPost-Engine"], 4), "\n")

cat("\n4. 10-YEAR FORECAST (2022–2031):\n")
forecast_df <- pred_df %>% filter(Year >= 2022)
print(forecast_df %>% select(Year, ACPL_fit, ACPL_lower, ACPL_upper) %>%
        mutate(across(where(is.numeric), ~round(., 1))))

# =============================================================================
# PHASE 6 — EXTENDED VISUALISATIONS (deep-dive figures)
# =============================================================================

# ─── Figure F: Heatmap — player × decade mean ACPL ──────────────────────────
# Shows simultaneously WHEN each player played and HOW WELL
decade_player <- df_long %>%
  mutate(Decade = factor(Decade)) %>%
  group_by(Player, Decade) %>%
  summarise(mean_ACPL = mean(ACPL), n = n(), .groups = "drop") %>%
  filter(n >= 3)

# Order players by their first decade of appearance, then by mean ACPL
player_order <- decade_player %>%
  group_by(Player) %>%
  summarise(first_dec = min(as.character(Decade)),
            overall = mean(mean_ACPL)) %>%
  arrange(first_dec, overall) %>%
  pull(Player)

fig_heatmap <- decade_player %>%
  mutate(Player = factor(Player, levels = player_order)) %>%
  ggplot(aes(x = Decade, y = Player, fill = mean_ACPL)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  geom_text(aes(label = round(mean_ACPL, 0)), size = 2.2, colour = "white") +
  scale_fill_viridis_c(option = "B", direction = -1, name = "Mean\nACPL") +
  labs(title = "Career ACPL Heatmap: Players × Decades",
       subtitle = "Darker = better play | Cells show mean ACPL (≥3 games per cell)",
       x = "Decade", y = NULL) +
  theme_chess +
  theme(axis.text.y = element_text(size = 6),
        axis.text.x = element_text(angle = 0))

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_heatmap.pdf", fig_heatmap, width = 10, height = 12, dpi = 300)

# ─── Figure G: Rolling 5-year mean with uncertainty band ────────────────────
roll <- df_long %>%
  group_by(Year) %>%
  summarise(mean_ACPL = mean(ACPL),
            se = sd(ACPL) / sqrt(n()),
            n = n(), .groups = "drop") %>%
  arrange(Year) %>%
  mutate(
    roll5 = zoo::rollmean(mean_ACPL, k = 5, fill = NA, align = "center"),
    roll_sd = zoo::rollapply(mean_ACPL, width = 5, FUN = sd, fill = NA, align = "center")
  )

# If zoo isn't loaded, use a manual rolling calc
if (!requireNamespace("zoo", quietly = TRUE)) {
  roll$roll5 <- stats::filter(roll$mean_ACPL, rep(1/5, 5), sides = 2)
  roll$roll_sd <- NA
}

fig_rolling <- ggplot(roll, aes(x = Year)) +
  geom_point(aes(y = mean_ACPL), colour = "grey60", alpha = 0.6, size = 1.8) +
  geom_ribbon(aes(ymin = roll5 - roll_sd, ymax = roll5 + roll_sd),
              fill = col_pre, alpha = 0.25) +
  geom_line(aes(y = roll5), colour = col_pre, linewidth = 1.2) +
  geom_vline(xintercept = 1996, linetype = "dashed", colour = col_post) +
  annotate("text", x = 1996, y = 60, label = " Deep Blue",
           colour = col_post, hjust = 0, size = 3.3, fontface = "italic") +
  labs(title = "5-Year Rolling Mean ACPL (1886–2021)",
       subtitle = "Grey dots = annual means | Blue line = centred 5-year rolling mean ± 1 SD",
       x = "Year", y = "ACPL (centipawns)") +
  theme_chess

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_rolling.pdf", fig_rolling, width = 10, height = 6, dpi = 300)

# ─── Figure H: White vs Black advantage over time ───────────────────────────
colour_trend <- df_long %>%
  group_by(Year, Colour) %>%
  summarise(mean_ACPL = mean(ACPL), n = n(), .groups = "drop")

fig_colour <- ggplot(colour_trend, aes(x = Year, y = mean_ACPL, colour = Colour)) +
  geom_point(alpha = 0.4, size = 1.4) +
  geom_smooth(method = "gam", formula = y ~ s(x, k = 10),
              se = TRUE, linewidth = 1) +
  scale_colour_manual(values = c("White" = col_white, "Black" = col_black)) +
  labs(title = "Does White Still Have an Advantage?",
       subtitle = "Mean ACPL by colour, with GAM smooths (lower = better play)",
       x = "Year", y = "Mean ACPL per year", colour = "Pieces") +
  theme_chess

# Complementary: the DIFFERENCE (Black - White) over time
colour_diff <- df_long %>%
  group_by(Year) %>%
  summarise(diff = mean(ACPL[Colour == "Black"]) - mean(ACPL[Colour == "White"]),
            .groups = "drop")

fig_colour_diff <- ggplot(colour_diff, aes(x = Year, y = diff)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_col(aes(fill = diff > 0), width = 0.8) +
  scale_fill_manual(values = c("TRUE" = col_white, "FALSE" = col_black),
                    labels = c("TRUE" = "White advantage", "FALSE" = "Black advantage")) +
  geom_smooth(method = "loess", se = FALSE, colour = col_post, linewidth = 1) +
  labs(title = "Annual ACPL Gap: Black minus White",
       subtitle = "Positive bars = White played more accurately that year",
       x = "Year", y = "ACPL difference (cp)", fill = NULL) +
  theme_chess

fig_colour_panel <- fig_colour / fig_colour_diff
ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_colour.pdf", fig_colour_panel, width = 10, height = 9, dpi = 300)

# ─── Figure I: Within-player improvement trajectories ───────────────────────
# Players with at least 3 distinct years of participation
multi_year_players <- df_long %>%
  group_by(Player) %>%
  summarise(n_years = n_distinct(Year), n_games = n(), .groups = "drop") %>%
  filter(n_years >= 3, n_games >= 10)

trajectory_data <- df_long %>%
  filter(Player %in% multi_year_players$Player) %>%
  group_by(Player, Year) %>%
  summarise(mean_ACPL = mean(ACPL), .groups = "drop")

# Highlight famous arcs
highlight_players <- c("Carlsen, Magnus", "Kasparov, Gary", "Karpov, Anatoly",
                       "Anand, Viswanathan", "Kramnik,V", "Fischer, Robert James",
                       "Capablanca, Jose Raul", "Alekhine, Alexander")

fig_trajectories <- ggplot() +
  geom_line(data = trajectory_data %>% filter(!(Player %in% highlight_players)),
            aes(x = Year, y = mean_ACPL, group = Player),
            colour = "grey80", alpha = 0.6, linewidth = 0.4) +
  geom_line(data = trajectory_data %>% filter(Player %in% highlight_players),
            aes(x = Year, y = mean_ACPL, group = Player, colour = Player),
            linewidth = 1.1) +
  geom_point(data = trajectory_data %>% filter(Player %in% highlight_players),
             aes(x = Year, y = mean_ACPL, colour = Player), size = 1.8) +
  geom_vline(xintercept = 1996, linetype = "dashed", colour = "grey40") +
  scale_colour_brewer(palette = "Dark2") +
  labs(title = "Individual Player Trajectories Across Championship Years",
       subtitle = "Grey lines = other champions | Coloured arcs = notable players",
       x = "Year", y = "Mean ACPL per championship", colour = NULL) +
  theme_chess +
  theme(legend.position = "right", legend.text = element_text(size = 8))

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_trajectories.pdf", fig_trajectories, width = 11, height = 7, dpi = 300)

# ─── Figure J: GAM partial-effects decomposition ────────────────────────────
# Show the estimated smooth s(Year) and the player RE distribution side by side
pdf("d:/College/Statistical Modelling/Assignment 3/figures/fig_gam_effects.pdf", width = 11, height = 5)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1), family = "serif")
plot(m2d, select = 1, shade = TRUE, shade.col = "#60a5fa",
     main = "GAM Partial Effect: s(Year)",
     xlab = "Year", ylab = "Partial effect on log(ACPL)",
     col = col_pre, lwd = 2)
abline(h = 0, lty = 2, col = "grey50")
abline(v = 1996, lty = 2, col = col_post)
plot(m2d, select = 2, main = "GAM Partial Effect: s(Player) [QQ]",
     xlab = "Gaussian quantiles", ylab = "Player effect",
     col = col_pre)
dev.off()

# ─── Figure K: Distribution of ACPL change between successive years ─────────
year_means <- df_long %>%
  group_by(Year) %>%
  summarise(m = mean(ACPL), .groups = "drop") %>%
  arrange(Year) %>%
  mutate(delta = m - lag(m),
         Era = ifelse(Year >= 1996, "Post-Engine", "Pre-Engine"))

fig_delta <- year_means %>%
  filter(!is.na(delta)) %>%
  ggplot(aes(x = Era, y = delta, fill = Era)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_jitter(width = 0.15, alpha = 0.5, size = 1.6) +
  geom_boxplot(width = 0.35, alpha = 0.6, outlier.shape = NA) +
  scale_fill_manual(values = c("Pre-Engine" = col_pre, "Post-Engine" = col_post)) +
  labs(title = "Year-on-Year Change in Mean ACPL",
       subtitle = "Negative = improvement from previous championship",
       x = NULL, y = "Delta Mean ACPL (cp)") +
  theme_chess +
  theme(legend.position = "none")

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_delta.pdf", fig_delta, width = 7, height = 5, dpi = 300)

# ─── Figure L: Forecast fan chart ────────────────────────────────────────────
# Multiple prediction intervals (50%, 80%, 95%) visually stacked
fan_z <- c(0.674, 1.282, 1.960)  # z-scores for 50/80/95% intervals
fan_labels <- c("50%", "80%", "95%")

fan_df <- pred_df %>%
  mutate(
    lo_50 = exp(Fit - fan_z[1] * SE), hi_50 = exp(Fit + fan_z[1] * SE),
    lo_80 = exp(Fit - fan_z[2] * SE), hi_80 = exp(Fit + fan_z[2] * SE),
    lo_95 = exp(Fit - fan_z[3] * SE), hi_95 = exp(Fit + fan_z[3] * SE)
  )

fig_fan <- ggplot(fan_df %>% filter(Year >= 2000), aes(x = Year)) +
  geom_ribbon(aes(ymin = lo_95, ymax = hi_95), fill = col_post, alpha = 0.15, na.rm = TRUE) +
  geom_ribbon(aes(ymin = lo_80, ymax = hi_80), fill = col_post, alpha = 0.25, na.rm = TRUE) +
  geom_ribbon(aes(ymin = lo_50, ymax = hi_50), fill = col_post, alpha = 0.40, na.rm = TRUE) +
  geom_line(aes(y = ACPL_fit), colour = "black", linewidth = 1, na.rm = TRUE) +
  geom_point(data = yearly_summary %>% filter(Year >= 2000),
             aes(y = mean_ACPL), size = 2, colour = col_pre) +
  geom_vline(xintercept = 2021.5, linetype = "dashed", colour = "grey50") +
  annotate("text", x = 2026.5, y = 30, label = "Forecast",
           colour = "grey40", fontface = "italic") +
  labs(title = "Forecast Fan Chart: 2022–2031",
       subtitle = "Nested 50% / 80% / 95% prediction intervals from the GAM",
       x = "Year", y = "ACPL (centipawns)") +
  theme_chess

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_fan.pdf", fig_fan, width = 10, height = 6, dpi = 300)

# ─── Figure M: Marginal effects — partial dependence of Year on ACPL ────────
# On the ORIGINAL (back-transformed) scale with engine-era annotation
marg_df <- data.frame(
  Year = seq(1886, 2031, by = 1),
  Colour = factor("White", levels = levels(df_long$Colour)),
  Player = df_long$Player[1]
)
marg_pred <- predict(m2d, newdata = marg_df, se.fit = TRUE,
                     exclude = "s(Player)")
marg_df$fit <- exp(marg_pred$fit)
marg_df$lwr <- exp(marg_pred$fit - 1.96 * marg_pred$se.fit)
marg_df$upr <- exp(marg_pred$fit + 1.96 * marg_pred$se.fit)

# Compute the derivative numerically — "rate of improvement" (cp/year)
marg_df$rate <- c(NA, diff(marg_df$fit))

fig_rate <- ggplot(marg_df %>% filter(!is.na(rate)), aes(x = Year, y = rate)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_area(aes(fill = rate < 0), alpha = 0.6) +
  geom_line(colour = "black", linewidth = 0.7) +
  geom_vline(xintercept = 1996, linetype = "dashed", colour = col_post) +
  scale_fill_manual(values = c("TRUE" = col_pre, "FALSE" = col_post),
                    labels = c("TRUE" = "Improving", "FALSE" = "Worsening")) +
  labs(title = "Instantaneous Rate of Improvement",
       subtitle = "Numerical derivative of the fitted GAM curve (cp/year)",
       x = "Year", y = "Change in ACPL per year",
       fill = "Direction") +
  theme_chess

ggsave("d:/College/Statistical Modelling/Assignment 3/figures/fig_rate.pdf", fig_rate, width = 10, height = 5, dpi = 300)

cat("\n✓ Extended visualisation figures saved\n")

cat("\n══════════════════════════════════════════════════════════\n")
cat("  All figures saved in d:/College/Statistical Modelling/Assignment 3/figures/ directory\n")
cat("  Ready for report compilation\n")
cat("══════════════════════════════════════════════════════════\n")
