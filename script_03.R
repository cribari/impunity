# =====================================================================
# Reproducibility Script
#
# Article:
# Cross-Country Variation in Impunity: Relative Performance and
# Institutional Responsiveness
#
# Authors:
# Francisco Cribari-Neto, Tatiene C. Souza, Márcia A. F. Reis
#
# ---------------------------------------------------------------------
# Purpose
# ---------------------------------------------------------------------
# This script reproduces the main descriptive statistics, visual
# summaries, and variable-dispersion beta regression results reported
# in the article, including:
# - Correlation matrix
# - Descriptive statistics (including skewness and excess kurtosis)
# - Top 10 countries with highest and lowest impunity
# - Distribution of impunity scores by continent
# - Violin plots (overall and by continent)
# - Beta regression model fit (all powers and interactions created in R)
# - Goodness-of-fit statistics
# - Observed versus predicted values
# - Impunity gaps (Delta_t) and conditional percentiles (pbeta_t, PIT)
#
# ---------------------------------------------------------------------
# Data
# ---------------------------------------------------------------------
# Dataset file:
# data_impunity_03.csv
#
# Variables (base indicators only; AM, powers, and interactions are
# constructed directly in this script):
# Country   -- country name
# ISO3      -- ISO3 code
# continent -- continent label
# IMP       -- Impunity Index (1 - WJP Rule of Law Index, 2026)
# IEF       -- Adjusted Index of Economic Freedom (2026; 2022 Ukraine)
# GDP       -- GDP per capita in thousands of current US dollars (2024)
# GINI      -- Gini coefficient on [0, 1] (latest available year)
# HDI       -- Human Development Index (2023)
# HEALTH    -- Health expenditure as % of GDP (2023; 2021 Ukraine)
# EDI       -- Economist Intelligence Unit Democracy Index (2024)
# PFI       -- World Press Freedom Index (2024)
# OOP       -- Out-of-pocket health expenditure as % of current health
#              expenditure (2023; 2021 Ukraine)
# NORDIC    -- Nordic countries indicator (Denmark, Finland, Norway,
#              Sweden)
#
# Software:
# R statistical computing environment (https://www.r-project.org/)
# Required packages: dplyr, ggplot2, patchwork, betareg, moments
# =====================================================================

# ---------------------------------------------------------------------
# remove all existing objects
# ---------------------------------------------------------------------

rm(list = ls())

# ---------------------------------------------------------------------
# load required packages (install if necessary)
# ---------------------------------------------------------------------

if (!require("dplyr"))     install.packages("dplyr")
if (!require("ggplot2"))   install.packages("ggplot2")
if (!require("patchwork")) install.packages("patchwork")
if (!require("betareg"))   install.packages("betareg")
if (!require("moments"))   install.packages("moments")

library(dplyr)
library(ggplot2)
library(patchwork)
library(betareg)
library(moments)

# ---------------------------------------------------------------------
# load the data
# ---------------------------------------------------------------------

data_imp <- read.csv(
  "data_impunity_03.csv",
  stringsAsFactors = FALSE
)

# ---------------------------------------------------------------------
# coerce numeric variables and create Americas indicator
# ---------------------------------------------------------------------

numeric_vars <- c("IMP", "IEF", "GDP", "GINI", "HDI", "HEALTH",
                  "EDI", "PFI", "OOP", "NORDIC")

for (v in numeric_vars) {
  if (v %in% names(data_imp)) data_imp[[v]] <- as.numeric(data_imp[[v]])
}

data_imp$AM <- as.integer(data_imp$continent == "Americas")

# ---------------------------------------------------------------------
# ensure the dependent variable values lie in (0, 1)
# ---------------------------------------------------------------------

if (any(data_imp$IMP <= 0 | data_imp$IMP >= 1, na.rm = TRUE)) {
  stop("IMP values must lie in (0, 1).")
}

# =====================================================================
# 1) descriptive statistics
# =====================================================================

vars <- c("IMP", "IEF", "GDP", "HDI", "HEALTH", "EDI", "PFI", "GINI", "OOP")

df_multi <- data_imp[, c("Country", vars)]

correlation_matrix <- round(
  cor(df_multi[vars], use = "pairwise.complete.obs"),
  2
)
correlation_matrix

desc <- data.frame(
  Variable        = vars,
  Mean            = sapply(vars, function(v) mean(df_multi[[v]], na.rm = TRUE)),
  SD              = sapply(vars, function(v) sd(df_multi[[v]], na.rm = TRUE)),
  Min             = sapply(vars, function(v) min(df_multi[[v]], na.rm = TRUE)),
  Q1              = sapply(vars, function(v) quantile(df_multi[[v]], 0.25, na.rm = TRUE)),
  Median          = sapply(vars, function(v) median(df_multi[[v]], na.rm = TRUE)),
  Q3              = sapply(vars, function(v) quantile(df_multi[[v]], 0.75, na.rm = TRUE)),
  Max             = sapply(vars, function(v) max(df_multi[[v]], na.rm = TRUE)),
  Skewness        = sapply(vars, function(v) skewness(df_multi[[v]], na.rm = TRUE)),
  Excess_Kurtosis = sapply(vars, function(v) kurtosis(df_multi[[v]], na.rm = TRUE) - 3)
)

desc <- within(desc, {
  Mean            <- round(Mean, 4)
  SD              <- round(SD, 4)
  Min             <- round(Min, 4)
  Q1              <- round(Q1, 4)
  Median          <- round(Median, 4)
  Q3              <- round(Q3, 4)
  Max             <- round(Max, 4)
  Skewness        <- round(Skewness, 4)
  Excess_Kurtosis <- round(Excess_Kurtosis, 4)
})

desc

# =====================================================================
# 2) top 10 countries with highest and lowest IMP
# =====================================================================

top10_highest_imp <- data_imp %>%
  select(Country, IMP) %>%
  arrange(desc(IMP)) %>%
  mutate(IMP = round(IMP, 4)) %>%
  head(10)

top10_lowest_imp <- data_imp %>%
  select(Country, IMP) %>%
  arrange(IMP) %>%
  mutate(IMP = round(IMP, 4)) %>%
  head(10)

top10_highest_imp
top10_lowest_imp

# =====================================================================
# 3) impunity score by continent (Asia and Oceania grouped)
# =====================================================================

summary_continent <- data_imp %>%
  mutate(
    continent_group = ifelse(continent %in% c("Asia", "Oceania"),
                             "Asia-Oceania",
                             continent)
  ) %>%
  group_by(continent_group) %>%
  summarise(
    Min    = min(IMP, na.rm = TRUE),
    Q1     = quantile(IMP, 0.25, na.rm = TRUE),
    Median = median(IMP, na.rm = TRUE),
    Mean   = mean(IMP, na.rm = TRUE),
    SD     = sd(IMP, na.rm = TRUE),
    Q3     = quantile(IMP, 0.75, na.rm = TRUE),
    Max    = max(IMP, na.rm = TRUE),
    n      = n(),
    .groups = "drop"
  ) %>%
  mutate(across(Min:Max, ~ round(., 4)))

summary_continent

# =====================================================================
# 4) violin plots (overall and by continent)
# =====================================================================

continent_colors <- c(
  "Africa"       = "goldenrod1",
  "Americas"     = "hotpink3",
  "Asia-Oceania" = "cadetblue1",
  "Europe"       = "blueviolet"
)

y_lim <- c(0, 1)

p_general <- ggplot(data_imp, aes(x = "", y = IMP)) +
  geom_violin(fill = "skyblue", color = "black", trim = FALSE) +
  geom_boxplot(width = 0.1, fill = "white", outlier.shape = NA) +
  stat_summary(fun = mean, geom = "point", shape = 21, size = 2,
               color = "black", fill = "red") +
  coord_cartesian(ylim = y_lim) +
  labs(y = "IMP") +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.x = element_blank(),
    axis.text.x  = element_blank(),
    axis.ticks.x = element_blank()
  )

p_continent <- ggplot(
  transform(
    data_imp,
    continent = ifelse(continent %in% c("Asia", "Oceania"),
                       "Asia-Oceania",
                       continent)
  ),
  aes(x = continent, y = IMP, fill = continent)
) +
  geom_violin(trim = FALSE) +
  geom_boxplot(width = 0.1, fill = "white", outlier.shape = NA) +
  stat_summary(fun = mean, geom = "point", shape = 21, size = 2,
               color = "black", fill = "red") +
  scale_fill_manual(values = continent_colors) +
  coord_cartesian(ylim = y_lim) +
  labs(y = "IMP") +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    axis.title.x = element_blank()
  )

p_final <- p_general + p_continent

p_final

# =====================================================================
# 5) beta regression model fit (all powers and interactions created here)
# mean submodel: log-log link
# precision submodel: log link
# =====================================================================

formula_fit1 <- IMP ~
  I(IEF^1.5 * PFI^0.5) +
  I(GDP^2) +
  I(HDI * HEALTH^0.65) +
  EDI +
  I(GINI^1.25 * OOP^0.5) +
  AM +
  NORDIC |
  I(EDI^2) +
  I(IEF * HEALTH^0.5) +
  I(GINI * OOP^2)

fit1 <- betareg(
  formula_fit1,
  data = data_imp,
  link = "loglog",
  link.phi = "log"
)

# Null model used only as the reference for Nagelkerke pseudo-R2.
M_null <- betareg(
  IMP ~ 1 | 1,
  data = data_imp,
  link = "loglog",
  link.phi = "log"
)

summary(fit1)

# =====================================================================
# 6) goodness-of-fit statistics
# =====================================================================

compute_gof <- function(fit, fit_null) {
  AIC_value <- AIC(fit)
  BIC_value <- BIC(fit)
  Pseudo_R2 <- summary(fit)$pseudo.r.squared

  ll0 <- as.numeric(logLik(fit_null))
  ll1 <- as.numeric(logLik(fit))
  N   <- nobs(fit)

  Nagelkerke_R2 <- 1 - exp((2 / N) * (ll0 - ll1))

  phi_values      <- predict(fit, type = "precision")
  Precision_Ratio <- max(phi_values) / min(phi_values)

  round(data.frame(
    AIC             = AIC_value,
    BIC             = BIC_value,
    Pseudo_R2       = Pseudo_R2,
    Nagelkerke_R2   = Nagelkerke_R2,
    Precision_Ratio = Precision_Ratio
  ), 4)
}

gof_fit1 <- compute_gof(fit1, M_null)

gof_fit1

# =====================================================================
# 7) observed versus predicted values (ggplot2)
# =====================================================================

predicted_values <- predict(fit1, type = "response")
fitted_precision <- predict(fit1, type = "precision")

df_obs_pred <- data.frame(
  Observed  = data_imp$IMP,
  Predicted = predicted_values
)

p_obs_pred <- ggplot(df_obs_pred, aes(x = Observed, y = Predicted)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray40") +
  geom_point(shape = 21, size = 2.4, color = "black", fill = "steelblue3", alpha = 0.85) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(
    x = "Observed values",
    y = "Predicted values"
  ) +
  theme_minimal(base_size = 13)

p_obs_pred

# =====================================================================
# 8) impunity gaps (Delta_t) and conditional percentiles (pbeta_t, PIT)
# =====================================================================

impunity_gaps <- data_imp$IMP - predicted_values
pbeta_values  <- pbetar(data_imp$IMP, predicted_values, fitted_precision)

performance_table <- data.frame(
  Country   = data_imp$Country,
  Observed  = round(data_imp$IMP, 4),
  Predicted = round(predicted_values, 4),
  Precision = round(fitted_precision, 2),
  Gap       = round(impunity_gaps, 4),
  pbeta     = round(pbeta_values, 4),
  stringsAsFactors = FALSE
)

performance_by_country <- performance_table[order(performance_table$Country), ]
performance_by_gap     <- performance_table[order(performance_table$Gap), ]
performance_by_pbeta   <- performance_table[order(performance_table$pbeta), ]

performance_by_country
performance_by_gap
performance_by_pbeta
