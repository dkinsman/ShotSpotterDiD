library(fixest)
library(data.table)
library(plyr)
library(dplyr)
library(xtable)
library(ggplot2)
library(stringr)
library(tidyr)
library(did)
library(lmtest)
library(lubridate)
library(corrplot)

source("covariate_processing.R")

df <- read.csv("../data/clean_updated_RMS.csv") |>
  filter((precinct > 0) &
    (scout_car_area > 0) &
    (scout_car_area %% 100 != 0))

# Data Preprocessing ---------------------------------------------------------------------

df[, "sca"] <- df$scout_car_area
df[, "day"] <- as.Date(df[, "date"])
df[, "year"] <- year(df[, "day"])
df[, "month"] <- month(df[, "day"])

sca_map <- df[, c("sca", "precinct")] |> distinct()

wtreat <- week(as.Date("2021-03-16")) + (2021 - 2016) * 52
wcap <- week(as.Date("2022-09-30")) + (2022 - 2016) * 52
df[, "week"] <- week(df[, "day"]) + (year(df[, "day"]) - 2016) * 52

mtreat <- month(as.Date("2021-03-16")) + (2021 - 2016) * 12
mcap <- month(as.Date("2022-09-30")) + (2022 - 2016) * 12
df[, "month"] <- month(df[, "day"]) + (year(df[, "day"]) - 2016) * 12

# df_to_count <- function(df, covariates = comparison_tab) {
#   dfw[, "week"] <- week(dfw[, "day"]) + (year(dfw[, "day"]) - 2016) * 52
# 
#   dfw <- dfw[dfw$week < wcap, ]
#   dfw <- dfw[dfw$sca %in% comparison_tab$Area, ]
#   dfw_count <- count(dfw, sca, week)
# 
#   dfw_count <- dfw_count |> filter(week >= 111)
#   total_combs <- expand.grid(
#     week = unique(dfw_count$week),
#     sca = unique(dfw_count$sca)
#   )
#   dfw_count <- merge(dfw_count, total_combs, all = T)
#   dfw_count["n"] <- dfw_count$n |> replace_na(0)
# 
#   dfw_count[, "precinct"] <- ifelse(nchar(dfw_count[, "sca"]) < 4,
#     ifelse(substr(dfw_count[, "sca"], 1, 1) == 1,
#       substr(dfw_count[, "sca"], 1, 2),
#       substr(dfw_count[, "sca"], 1, 1)
#     ),
#     substr(dfw_count[, "sca"], 1, 2)
#   )
#   dfw_count[, "treat"] <- ifelse(dfw_count[, "sca"] %in% treated_scas, 1, 0)
#   dfw_count[, "time_to_treat"] <- ifelse(dfw_count[, "treat"] == 1,
#     dfw_count[, "week"] - wtreat, 0
#   )
# 
#   dfw_count <- merge(dfw_count, comparison_tab, by.x = "sca", by.y = "Area")
# 
#   print(sum(dfw_count["n"]))
# 
#   return(dfw_count) # nolint
# }

df_to_count <- function(df, covariates = comparison_tab) {
  dfm <- df
  dfm <- dfm[dfm$month < mcap, ]
  
  dfm_count <- count(dfm, sca, month)
  
  dfm_count <- dfm_count |> filter(month >= 26) 
  total_combs <- expand.grid(
    month = unique(dfm_count$month),
    sca = unique(dfm_count$sca)
  )
  dfm_count <- merge(dfm_count, total_combs, all = T)
  dfm_count["n"] <- dfm_count$n |> replace_na(0)
  
  dfm_count[, "treat"] <- ifelse(dfm_count[, "sca"] %in% treated_scas, 1, 0)
  
  dfm_count[, "precinct"] <- mapvalues(dfm_count$sca, sca_map$sca,
                                       sca_map$precinct,
                                       warn_missing = F
  )
  
  dfm_count[, "time_to_treat"] <- ifelse(dfm_count[, "treat"] == 1,
                                         dfm_count[, "month"] - mtreat, 0
  )
  
  dfm_count <- merge(dfm_count, comparison_tab, by.x = "sca", by.y = "Area")
  print(sum(dfm_count["n"]))
  
  return(dfm_count)
}

dfw <- df |> filter(offense_description %in% c("NON-FATAL SHOOTING"))
dfw_count <- df_to_count(dfw)

# ================================================
#                TWFE FEOLS
# ================================================

mod_twfe <- feols(
  n ~ i(time_to_treat, treat, ref = -1) +
    # percent_black_alone + weighted_income +
    num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    precinct + month,
  cluster = ~precinct,
  weights = ~weighted_pop,
  data = dfw_count
)

tab <- mod_twfe$coeftable
summary(mod_twfe)
iplot(mod_twfe, xlab = "Time to treatment (Months)",
      main = "TWFE Estimates of Gunshot Related Non-fatal Shooting Arrests")
# print(xtable(tab, digits = 3))

# ================================================
#                FEOLS with SSC
# ================================================

# feols function call with small sample correction
ssc_est <- feols(
  n ~ i(time_to_treat, treat, ref = -1) +
     # percent_black_alone + weighted_income +
     num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    precinct + month,
  cluster = ~precinct,
  weights = ~weighted_pop,
  data = dfw_count, ssc = ssc(
    # K.fixef = "nonnested",
    # K.exact = TRUE, K.adj = FALSE
  )
)
etable(mod_twfe, ssc_est)
iplot(ssc_est)

# ================================================
#                PPML
# ================================================

pois_est <- fepois(
  n ~ i(time_to_treat, treat, ref = -1) +
     # percent_black_alone + weighted_income + 
    num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    precinct + month,
  cluster = ~precinct,
  weights = ~weighted_pop, data = dfw_count
)
etable(pois_est)
iplot(pois_est,
  xlab = "Time to treatment (Months)",
  main = "PPML Estimates of Gunshot Related Non-fatal Shooting Arrests"
)

dfw_count[, "time"] <- ifelse(dfw_count[, "month"] >= mtreat,
  1, 0
)
dfw_count[, "did"] <- dfw_count$time * dfw_count$treat

model_did <- fepois(
  n ~ did + 
    # percent_black_alone + weighted_income + 
  num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    time + treat,
  cluster = ~precinct,
  weights = ~weighted_pop,
  data = dfw_count
)
summary(model_did)
