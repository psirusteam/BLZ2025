###############################################################################
# Project     : Sample Size – Household Budget Survey (HBS)
# Component   : Direct estimation and sample size calculation
#
# Objective
# ---------
# This script defines the complex sampling design of the Household Budget Survey
# (HBS) and carries out the following tasks:
#
# 1. Estimate the national mean per capita household consumption using
#    direct design-based estimators.
# 2. Extract key design parameters, including:
#      - Design effect (DEFF)
#      - Intraclass correlation coefficient (ICC)
#      - Average cluster size (m̄)
# 3. Compute required sample sizes under a two-stage household cluster
#    sampling design, using empirically estimated parameters.
#
#
# Methods and packages
# --------------------
# - srvyr / survey:
#     Direct estimation under complex survey designs.
# - samplesize4surveys:
#     Sample size formulas for two-stage household sampling designs.
#
# Authors : Andrés Gutiérrez, Stalyn Guerrero
# Date    : 2026-01-19
#
# Inputs
# ------
# - HBS_HH_Expenses_Updated2026.xlsx
#
# Required variables
# ------------------
# - Cluster        : Primary Sampling Unit (PSU)
# - Stratum        : Sampling stratum
# - final_weight   : Final household expansion factor
# - hh_size        : Household size
# - Total_Expenses : Total household expenditure
# - District       : Geographic domain of analysis
#

########################################
# 1. Environment setup                  #
########################################

# Full cleanup of the R environment to ensure reproducibility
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

# Data manipulation and transformation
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

# Avoid name conflicts
select <- dplyr::select

########################################
# 3. Read input data                    #
########################################

# Read household-level dataset
# One record per household is assumed
set_data <- openxlsx::read.xlsx(
  "data/HBS_HH_Expenses_Updated2026.xlsx"
)

########################################
# 4. Sampling design specification      #
########################################

# Handling strata with a single PSU
# The "adjust" option produces conservative variance estimates and
# is standard practice in official statistics
options(survey.lonely.psu = "adjust")

# Definition of the complex sampling design:
# - Stratified
# - Clustered (PSUs)
# - Weighted
design_srvyr <- set_data %>%
  mutate(
    # Area identifier derived from the stratum code
    area = substr(Stratum, 2, 2)
  ) %>%
  as_survey_design(
    ids     = Cluster,        # PSUs
    strata  = Stratum,        # Strata
    weights = final_weight,   # Final weights
    nest    = TRUE
  ) %>%
  mutate(
    # Household per capita consumption
    consumo_pc = Total_Expenses / hh_size
  )

# Basic diagnostic of the sampling design
summary(design_srvyr)

# Count the effective number of PSUs
# Useful for subsequent sample size calculations
set_data %>%
  mutate(id_upms = paste0(Stratum, "_", Cluster)) %>%
  distinct(id_upms) %>%
  tally()

########################################
# 5. National direct estimation         #
########################################

# Direct estimation of national mean per capita consumption
# The following statistics are reported:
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

# Inspection of confidence interval width
media_nacional %>%
  transmute(A = consumo_pc_mean_upp - consumo_pc_mean_low) %>%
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

# Structural information by district
# (number of PSUs and population size)
design_params_District <- 
  data.frame(
    District = 1:6,
    N_upms = c(176, 113, 70, 56, 65, 47),
    N_pob  = c(113630, 99105, 54152, 46342, 45310, 38944)
  ) %>% 
  mutate(porp = N_pob / sum(N_pob))

# Aggregated urban–rural information
design_params_area <- 
  data.frame(
    District = 1:2,
    N_upms = c(264, 263),
    N_pob  = c(126755, 161057)
  ) %>% 
  mutate(porp = N_pob / sum(N_pob))

# Urban–rural distribution within each district
distribution_District_area <- tibble::tibble(
  District = c(
    "Corozal", "Orange Walk", "Belize",
    "Cayo", "Stann Creek", "Toledo"
  ),
  Urban = c(0.2166, 0.2687, 0.6992, 0.4888, 0.2142, 0.1388),
  Rural = c(0.7833, 0.7312, 0.3007, 0.5111, 0.7857, 0.861)
)

########################################
# 7. National analytical parameters     #
########################################

# Derivation of ICC and observed relative error
# using the standard relationship:
#   DEFF = 1 + (m̄ − 1) · ICC
design_params <- media_nacional %>% 
  transmute(
    consumo_pc_mean,
    consumo_pc_sd,
    N_pob  = sum(c(126755, 161057)),
    N_upms = sum(c(264, 263)),
    ICC    = (consumo_pc_mean_deff - 1) / (m_bar - 1),
    delta  = 1.96 * consumo_pc_mean_se / consumo_pc_mean
  )

########################################
# 8. Higher-precision scenario          #
########################################

# Definition of a target confidence interval width
amplitud <- 1500

# Implied standard error
eegasto <- amplitud / (2 * 1.96)

# Update precision targets
design_params <- design_params %>%
  mutate(
    li = consumo_pc_mean - 1.96 * eegasto,
    ls = consumo_pc_mean + 1.96 * eegasto,
    delta_new = 1.96 * eegasto / consumo_pc_mean
  )

########################################
# 9. Sample size calculation            #
########################################

# Required sample size under the new precision scenario
# and alternative cluster sizes
n_nacional_actual <- design_params %>%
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
  unnest(cols = n_required)

########################################
# 10. Sample allocation                #
########################################

# Selection of a specific cluster size
n_selec <- n_nacional_actual %>%
  filter(HouseholdsPerPSU == 13) %>%
  pull(PSUinSample)

# Proportional allocation by district
tot_fila <- design_params_District %>% 
  mutate(nh = ceiling(n_selec * porp)) %>%
  pull(nh)

# Proportional urban–rural allocation
tot_col <- design_params_area %>%
  mutate(nh = round(sum(tot_fila) * porp)) %>%
  pull(nh)

sum(tot_fila) == sum(tot_col)

# Joint adjustment using IPFP
n_District_area <- IPFP(
  Row.knw = tot_fila,
  Col.knw = tot_col,
  Table   = distribution_District_area[,-1]
)

# Final allocation table
n_District_area <- 
  bind_cols(
    distribution_District_area[,1],
    round(n_District_area[-7, -3])
  )

# Verification of column totals
colSums(n_District_area[,-1])
