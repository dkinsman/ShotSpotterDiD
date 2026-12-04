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

mtreat <- month(as.Date("2021-03-16")) + (2021 - 2016) * 12
mcap <- month(as.Date("2022-09-30")) + (2022 - 2016) * 12
df[, "month"] <- month(df[, "day"]) + (year(df[, "day"]) - 2016) * 12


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


dfw <- df |> filter(offense_category %in% c("HOMICIDE"))
dfw_count <- df_to_count(dfw)

#================================================
#                TWFE FEOLS
#================================================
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
iplot(mod_twfe,
      xlab = 'Time to treatment (Months)',
      main = 'TWFE Estimates of Homicide Arrests')
# print(xtable(tab, digits = 3))

#================================================
#                FEOLS with SSC
#================================================
# feols function call with small sample correction
ssc_est <- feols(
  n ~ i(time_to_treat, treat, ref = -1) +
    # percent_black_alone + weighted_income +
     num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    precinct + month,
  cluster = ~precinct,
  weights = ~weighted_pop,
  data = dfw_count, ssc = ssc(K.fixef = "nonnested", 
                              K.exact = TRUE, K.adj = FALSE)
)
etable(mod_twfe, ssc_est)

#================================================
#                CALLAWAY & SANT'ANNA
#================================================
# For did package, the treatment must be the time of treatment
dfw_count$treat <- ifelse(dfw_count$treat, mtreat, 0)

cs <- did::att_gt(
  yname = "n", tname = "month", idname = "sca",
  gname = "treat", data = dfw_count,
  xformla = ~ #percent_black_alone + weighted_income + 
  num_house_SNAP +
    weighted_social_vulnerability + red_ratio,
  weightsname = "weighted_pop",
  clustervars = "precinct"
)
# summary(cs)

agg_dyn <- did::aggte(cs, type = "dynamic")
ggdid(agg_dyn)
pretest <- conditional_did_pretest(
  yname = "n", tname = "month", idname = "sca",
  gname = "treat", data = dfw_count,
  xformla = ~ #percent_black_alone + weighted_income + 
  num_house_SNAP +
    weighted_social_vulnerability + red_ratio,
  clustervars = "precinct",
  weightsname = "weighted_pop"
)
summary(pretest)

#================================================
#                ZERO VISUALIZATIONS
#================================================
treated_names <- c(
  `0` = "Control",
  `63` = "Ever Treated"
)

ggplot(dfw_count, aes(x = n, label = n, fill = as.factor(treat))) +
  geom_histogram() +
  stat_bin(
    binwidth = 1, geom = "text", color = "black",
    aes(label = ..count..),
    position = position_stack(vjust = 1)
  ) +
  facet_wrap(~treat, labeller = as_labeller(treated_names)) +
  labs(
    title = "Histogram of monthly homicide arrest counts by control and ever-treated SCAs",
    fill = "Ever Treated"
  )

#================================================
#                PPML
#================================================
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
      xlab = 'Time to treatment (Months)',
      main = 'PPML Estimates of Homicide Arrests')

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

