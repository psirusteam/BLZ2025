###############################################################################
# Project     : Sample Size – Household Budget Survey (HBS)
# Component   : Direct estimation and sample size calculation
#
# Objective
# ---------
# This script defines the complex sampling design of the Household Budget Survey
# (HBS) and performs the following tasks:
#
# 1. Estimate mean per capita household consumption by District using
#    direct design-based estimators.
# 2. Extract key design parameters, including:
#      - Design effect (DEFF)
#      - Intraclass correlation coefficient (ICC)
#      - Average cluster size (m̄)
# 3. Compute required sample sizes under a two-stage household cluster
#    sampling design, using empirically estimated parameters.
# 4. Evaluate the sensitivity of required sample sizes to changes in
#    cluster size and target precision.
#
# The workflow is fully consistent with official household survey methodology
# and supports survey redesign and planning exercises.
#
# Methods and packages
# --------------------
# - srvyr / survey:
#     Direct estimation under complex survey designs.
# - samplesize4surveys:
#     Sample size formulas for two-stage household sampling.
#
# Authors :  Andrés Gutiérrez, Stalyn Guerrero
# Date    : 2026-01-19
#
# Input
# -----
# - data/HBS_HH_Expenses_Updated2026.xlsx
#
# Required variables
# ------------------
# - Cluster        : Primary Sampling Unit (PSU)
# - Stratum        : Sampling stratum
# - final_weight   : Final household weight
# - hh_size        : Household size
# - Total_Expenses : Total household expenditure
# - District       : Domain of analysis
#
# Outputs
# -------
# - Direct estimates of per capita consumption by District
# - Design parameters (DEFF, ICC, m̄)
# - Required sample sizes under multiple design scenarios
###############################################################################

########################################
# 1. Environment setup                  #
########################################

# Clean the full R environment to ensure reproducibility
rm(list = ls(all.names = TRUE))
gc()

# Global options for numeric output
options(
  scipen = 999,              # Avoid scientific notation
  digits = 4,                # Decimal precision
  stringsAsFactors = FALSE
)

########################################
# 2. Load required libraries            #
########################################

# Data manipulation
library(dplyr)
library(data.table)
library(stringr)
library(tidyr)
library(purrr)

# Complex survey analysis
library(survey)
library(srvyr)
library(samplesize4surveys)

# Input / output utilities
library(openxlsx)

# Avoid masking base functions
select <- dplyr::select

########################################
# 3. Read input data                    #
########################################

# Read household-level HBS data
# One record per household is assumed
set_data <- openxlsx::read.xlsx(
  "data/HBS_HH_Expenses_Updated2026.xlsx"
)

########################################
# 4. Sampling design specification      #
########################################

# Handle strata with a single PSU
# The "adjust" option provides conservative variance estimates and
# is standard practice in official statistics
options(survey.lonely.psu = "adjust")

# Define the complex survey design:
# - Stratified
# - Clustered (PSUs)
# - Weighted
design_srvyr <- set_data %>%
  mutate(
    # Derive area identifier from stratum code if needed
    area = substr(Stratum, 2, 2)
  ) %>%
  as_survey_design(
    ids     = Cluster,        # Primary sampling units
    strata  = Stratum,        # Strata
    weights = final_weight,   # Final household weights
    nest    = TRUE
  ) %>%
  mutate(
    # Per capita household consumption
    consumo_pc = Total_Expenses / hh_size
  )

# Basic diagnostic of the survey design
summary(design_srvyr)

# Count the number of effective PSUs by District
# (useful for later sample size calculations)
set_data %>%
  mutate(id_upms = paste0(Stratum, "_", Cluster)) %>%
  distinct(District, id_upms) %>%
  group_by(District) %>%
  tally()

########################################
# 5. Direct estimation by District      #
########################################

# Direct design-based estimation of per capita consumption by District
# Reported quantities:
# - Mean
# - Standard error
# - Confidence interval
# - Design effect (DEFF)
media_district <- design_srvyr %>%
  group_by(District) %>%
  summarise(
    consumo_pc_mean = survey_mean(consumo_pc, vartype = c("se", "ci"), deff = TRUE),
    consumo_pc_sd = survey_sd(consumo_pc, vartype = "se", deff = TRUE)
  ) %>%
  # Enforce DEFF ≥ 1 (theoretical lower bound)
  mutate(consumo_pc_mean_deff = ifelse(
    consumo_pc_mean_deff < 1,
    mean(consumo_pc_mean_deff),
    consumo_pc_mean_deff
  ))

# Inspect confidence interval widths
media_district %>%
  transmute(District, A = consumo_pc_mean_upp - consumo_pc_mean_low) %>%
  data.frame()

########################################
# 6. Design parameters                  #
########################################

# Average cluster size (households per PSU)
m_bar <- set_data %>%
  group_by(Cluster) %>%
  tally() %>%
  pull(n) %>%
  mean()

m_bar

# Derive design parameters by District
# ICC is computed from the standard DEFF relationship:
#   DEFF = 1 + (m̄ - 1) * ICC
design_params_district <- media_district %>%
  transmute(
    District,
    consumo_pc_mean,
    consumo_pc_mean_deff,
    consumo_pc_sd,
    
    # Intraclass correlation coefficient
    ICC = (consumo_pc_mean_deff - 1) / (m_bar - 1),
    
    # Observed relative error
    delta = 1.96 * consumo_pc_mean_se / consumo_pc_mean,
    
    # Number of PSUs in the frame (by District)
    N_upms = c(176, 113, 70, 56, 65, 47),
    
    # Population size (households) by District
    N_pob = c(113630, 99105, 54152, 46342, 45310, 38944)
  )

########################################
# 7. Sample size – observed precision   #
########################################

# Compute required sample size under:
# - Two-stage household cluster sampling
# - Empirically estimated ICC
# - Observed precision levels
n_district <- design_params_district %>%
  rowwise() %>%
  mutate(
    n_required = list(
      ss4HHSm(
        N     = N_pob,                    # Total households
        M     = N_upms,                   # Total PSUs
        rho   = ICC,                      # Intraclass correlation
        mu    = as.numeric(consumo_pc_mean),
        sigma = as.numeric(consumo_pc_sd),
        delta = delta,                    # Observed relative error
        conf  = 0.95,
        m     = m_bar                     # Average cluster size
      )
    )
  ) %>%
  ungroup()

# Expand list-column into a flat table
n_district <- n_district %>% unnest(cols = n_required)

# Total PSUs required across all Districts
sum(n_district$PSUinSample)

########################################
# 8. Sensitivity to cluster size        #
########################################

# Evaluate sample size requirements for alternative PSU sizes (m = 10–20)
n_district2 <- design_params_district %>%
  rowwise() %>%
  mutate(
    n_required = list(
      ss4HHSm(
        N     = N_pob,
        M     = N_upms,
        rho   = ICC,
        mu    = as.numeric(consumo_pc_mean),
        sigma = as.numeric(consumo_pc_sd),
        delta = delta,
        conf  = 0.95,
        m     = 10:20
      )
    )
  ) %>%
  ungroup() %>%
  unnest(cols = n_required)

# Split results by cluster size
n_district2 <- n_district2 %>% split(.$HouseholdsPerPSU)

n_district2

# PSU requirements by scenario
n_district2 %>% map_dbl(~ sum(.x$PSUinSample))

########################################
# 9. Alternative precision scenario     #
########################################

# Define a target confidence interval width
amplitud <- 2500

# Corresponding standard error
eegasto <- amplitud / (2 * 1.96)

# Update precision targets
design_params_district <- design_params_district %>%
  mutate(
    li = consumo_pc_mean - 1.96 * eegasto,
    ls = consumo_pc_mean + 1.96 * eegasto,
    delta_new = 1.96 * eegasto / consumo_pc_mean
  )

design_params_district

########################################
# 10. Sample size – target precision    #
########################################

# Required sample size under tighter precision constraints
n_district_actual <- design_params_district %>%
  rowwise() %>%
  mutate(
    n_required = list(
      ss4HHSm(
        N     = N_pob,
        M     = N_upms,
        rho   = ICC,
        mu    = as.numeric(consumo_pc_mean),
        sigma = as.numeric(consumo_pc_sd),
        delta = delta_new,
        conf  = 0.95,
        m     = 10:20
      )
    )
  ) %>%
  ungroup() %>%
  unnest(cols = n_required) %>%
  split(.$HouseholdsPerPSU)

n_district_actual

# PSU requirements under target precision
n_district_actual %>% map_dbl(~ sum(.x$PSUinSample))
