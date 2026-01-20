###############################################################################
# Project     : Sample Size – HBS
# Component   : Direct estimation and sample size calculation
#
# Objective
# ---------
# Define the complex sampling design of the Household Budget Survey (HBS) and:
#   1. Estimate the national mean per capita consumption.
#   2. Derive design parameters (DEFF, ICC, average cluster size).
#   3. Calculate sample sizes under a household cluster sampling scheme
#      using functions from the survey4sampling package.
#
# This script uses:
# - `srvyr` / `survey` for direct estimation under complex survey designs.
# - `survey4sampling` for sample size calculations consistent with
#   two-stage household sampling designs.
#
# Author(s) : Stalyn Guerrero, Andrés Gutiérrez
# Date      : 2026-01-19
#
# Inputs
# ------
# - data/HBS_HH_Expenses_Updated2026.xlsx
#
# Expected key variables:
# - Cluster        : Primary Sampling Unit (PSU)
# - Stratum        : Sampling stratum
# - final_weight   : Final household weight
# - hh_size        : Household size
# - Total_Expenses : Total household expenditure
# - District       : Geographic analysis domain
#
# Outputs
# -------
# - National mean of per capita consumption
# - Design parameters (DEFF, ICC)
# - Required sample sizes under different scenarios
###############################################################################

########################################
# 1. Environment setup                  #
########################################

# Full environment cleanup to ensure reproducibility
rm(list = ls(all.names = TRUE))
gc()

# Global printing options
options(
  scipen = 999,              # Avoid scientific notation
  digits = 4,                # Decimal precision
  stringsAsFactors = FALSE
)

########################################
# 2. Load libraries                     #
########################################

# Data manipulation
library(dplyr)
library(data.table)
library(stringr)

# Complex survey analysis
library(survey)
library(srvyr)

# Input/output
library(openxlsx)

# Avoid name conflicts
select <- dplyr::select

########################################
# 3. Read inputs                        #
########################################

# Read household-level dataset
# One row per household is assumed
set_data <- openxlsx::read.xlsx(
  "data/HBS_HH_Expenses_Updated2026.xlsx"
)

########################################
# 4. Sampling design definition         #
########################################

# Handling strata with a single PSU
# "adjust" is a conservative and commonly used option in official statistics
options(survey.lonely.psu = "adjust")

# Define the sampling design using srvyr
# Stratified cluster design:
#   - PSU     : Cluster
#   - Stratum : Stratum
#   - Weight  : final_weight
design_srvyr <- set_data %>%
  # Derive urban/rural domain (if encoded in the stratum)
  mutate(area = substr(Stratum, 2, 2)) %>%
  as_survey_design(
    ids     = Cluster,
    strata  = Stratum,
    weights = final_weight,
    nest    = TRUE
  ) %>%
  # Construct per capita consumption at the household level
  mutate(
    consumo_pc = Total_Expenses / hh_size
  )

# Design summary (basic diagnostic)
summary(design_srvyr)

# Total number of effective PSUs in the sample
n_distinct(paste0(set_data$Stratum, "_", set_data$Cluster))

########################################
# 5. National estimation                #
########################################

# Direct estimation of national mean per capita consumption
# The following are reported:
# - Mean
# - Standard error
# - Confidence interval
# - Design effect (DEFF)
media_nacional <- design_srvyr %>%
  summarise(
    consumo_pc_mean = survey_mean(
      consumo_pc,
      vartype = c("se", "ci"),
      deff = TRUE
    ),
    consumo_pc_sd = survey_sd(
      consumo_pc,
      vartype = "se",
      deff = TRUE
    )
  )

media_nacional

########################################
# 6. Design parameters                  #
########################################

# Average cluster size (households per PSU)
m_bar <- set_data %>%
  group_by(Cluster) %>%
  tally() %>%
  pull(n) %>%
  mean()

# Design effect associated with the mean
DEFF <- media_nacional$consumo_pc_mean_deff

# Intraclass correlation coefficient (ICC)
# Standard formula: DEFF = 1 + (m - 1) * rho
ICC <- (DEFF - 1) / (m_bar - 1)

########################################
# 7. Observed precision                 #
########################################

# Relative error (RME / CV of the estimator)
delta <- 1.96 * (
  media_nacional$consumo_pc_mean_se /
    media_nacional$consumo_pc_mean
)

########################################
# 8. Sample size (current scenario)     #
########################################

# Sample size calculation under:
# - Two-stage household sampling design
# - Empirically estimated ICC
# - Observed average cluster size
n_actual <- ss4HHSm(
  N     = 400000,   # Total number of households in the population
  M     = 5000,     # Total number of PSUs in the frame
  rho   = ICC,      # Intraclass correlation
  mu    = as.numeric(media_nacional$consumo_pc_mean),
  sigma = as.numeric(media_nacional$consumo_pc_sd),
  delta = delta,
  conf  = 0.95,
  m     = m_bar
)

n_actual

########################################
# 9. Sensitivity to cluster size        #
########################################

# Sample size evaluation for different PSU sizes (m)
n_actual2 <- ss4HHSm(
  N     = 400000,
  M     = 5000,
  rho   = ICC,
  mu    = as.numeric(media_nacional$consumo_pc_mean),
  sigma = as.numeric(media_nacional$consumo_pc_sd),
  delta = delta,
  conf  = 0.95,
  m     = 10:20
)

n_actual2

########################################
# 10. Alternative precision scenario   #
########################################

# Definition of a target confidence interval width
amplitud <- 1000

# Implied standard error
eegasto <- amplitud / (2 * 1.96)

# Theoretical confidence interval
icgasto <- c(
  media_nacional$consumo_pc_mean - 1.96 * eegasto,
  media_nacional$consumo_pc_mean + 1.96 * eegasto
)

# New target relative error
delta <- 1.96 * eegasto / media_nacional$consumo_pc_mean

########################################
# 11. New required sample size          #
########################################

n_nuevo <- ss4HHSm(
  N     = 400000,
  M     = 5000,
  rho   = ICC,
  mu    = as.numeric(media_nacional$consumo_pc_mean),
  sigma = as.numeric(media_nacional$consumo_pc_sd),
  delta = delta,
  conf  = 0.95,
  m     = 10:20
)

n_nuevo
