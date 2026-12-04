################################################################################.
# Name of file - 02_create-figures.R
# Data release - Annual Dementia PDS Publication
# Original Authors - Alice Byers
# Original Date - March 2021
# Updated by - Jennifer Thom
# Date - November 2023
# Updated by - Abram McCormick
# Date - July 2025
# Written/run on - R Posit
# Version of R - 4.1.2
#
# Description - Create all figures required for summary and report.
################################################################################.

################################################################################.
### 1 - Load environment file, functions and themes----
################################################################################.

library(scales)
library(ggplot2)
library(ggtext)

source(here::here("code", "publication", "00_setup-pub-environment.R"))
walk(dir(here::here("functions"), full.names = TRUE), source)

################################################################################.
### 2 - Read in data ----
################################################################################.

# PDS data (output from 04_rates-and-measures.R)
pds <- read_rds(get_mi_data_path(
  type = "final_data", 
  ext = "rds", 
  fy = fy,
  qt = qt,
  test_output = test_output)) 

# LDP data (output from 03_process_data.R)
ldp <- read_rds(
  get_mi_data_path(
    type = "ldp_data", 
    ext = "rds", 
    fy = fy, 
    qt = qt,
    test_output = test_output))

################################################################################.
### 3 - Referrals, LDP & Wait Times by Geography ----
################################################################################.

# Incidence by Health Board ----
ref_hb <- plot_bar_pub(
  data = pds,
  geog_filter = c("scot", "health_board"),
  measure = "perc_ref")

save_pub_plot(ref_hb, "ref_hb", 6, 7)

# LDP by Health Board ----
ldp_hb <- plot_bar_pub(
  data = pds,
  geog_filter = c("scot", "health_board"),
  measure = "perc_met")

save_pub_plot(ldp_hb, "ldp_hb", 6, 7)
save_pub_plot(ldp_hb, "twitter", 6, 7)

# LDP by Health Board (for summary) ----
summary <- plot_bar_pub(
  data = pds,
  geog_filter = c("scot", "health_board"),
  measure = "perc_met",
  summary = TRUE)

save_pub_plot(summary, "summary", 5, 5)

# LDP by IJB ----
ldp_ijb <- plot_bar_pub(
  data = pds,
  geog_filter = c("scot", "ijb"),
  measure = "perc_met")

save_pub_plot(ldp_ijb, "ldp_ijb", 9, 7)

# Waiting times by HB (Added Aug 2025) ----
wait_hb <- plot_bar_pub(
  data = pds,
  geog_filter = c("scot", "health_board"),
  measure = "diagnosis_to_contact")

save_pub_plot(wait_hb, "wait_hb", 6, 8)

# Waiting times by IJB (Added Aug 2025) ----
wait_ijb <- plot_bar_pub(
  data = pds,
  geog_filter = c("scot", "ijb"),
  measure = "diagnosis_to_contact")

save_pub_plot(wait_ijb, "wait_ijb", 6, 8)

################################################################################.
### 4 - Referrals, LDP & Wait Time Trends ----
################################################################################.

# Referrals trend (Added July 2025) ----
ref_trend <- plot_trend_pub(
  data = pds, 
  measure = "referrals")

save_pub_plot(ref_trend, "ref_trend", 3, 7)

# Rates trend (Added July 2025) ----
rate_trend <- plot_trend_pub(
  data = pds, 
  measure = "rate")

save_pub_plot(rate_trend, "rate_trend", 3, 7)

# Waiting times trend ----
wait_trend <- plot_trend_pub(
  data = pds, 
  measure = "diagnosis_to_contact")

save_pub_plot(wait_trend, "wait_trend", 3, 7)

################################################################################.
### 5 - Referrals & LDP by Demographics ----
################################################################################.

# Referrals by age ----
ref_age <- plot_demog_pub(
  data = ldp,
  demographic = "age",
  measure = "perc_ref"
)

save_pub_plot(ref_age, "ref_age", 3.5, 6.8)

# LDP by age ----
ldp_age <- plot_demog_pub(
  data = ldp,
  demographic = "age",
  measure = "perc_met"
)

save_pub_plot(ldp_age, "ldp_age", 3.5, 6.8)

# Referrals by SIMD ----
ref_simd <- plot_demog_pub(
  data = pds,
  demographic = "simd",
  measure = "perc_ref"
)

save_pub_plot(ref_simd, "ref_simd", 3.5, 6.8)

# LDP by SIMD ----
ldp_simd <- plot_demog_pub(
  data = pds,
  demographic = "simd",
  measure = "perc_met"
)

save_pub_plot(ldp_simd, "ldp_simd", 3.5, 6.8)

# Referrals by sex (Added July 2025) ----
ref_sex <- plot_demog_pub(
  data = pds,
  demographic = "sex",
  measure = "perc_ref"
)

save_pub_plot(ref_sex, "ref_sex", 3.5, 6.8)

# LDP by sex (Added July 2025) ----
ldp_sex <- plot_demog_pub(
  data = pds,
  demographic = "sex",
  measure = "perc_met"
)

save_pub_plot(ldp_sex, "ldp_sex", 3.5, 6.8)

################################ END OF SCRIPT #################################.