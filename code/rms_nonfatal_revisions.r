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

df_to_count <- function(df, covariates = comparison_tab) {
  dfw[, "week"] <- week(dfw[, "day"]) + (year(dfw[, "day"]) - 2016) * 52

  dfw <- dfw[dfw$week < wcap, ]
  dfw <- dfw[dfw$sca %in% comparison_tab$Area, ]
  dfw_count <- count(dfw, sca, week)

  dfw_count <- dfw_count |> filter(week >= 111)
  total_combs <- expand.grid(
    week = unique(dfw_count$week),
    sca = unique(dfw_count$sca)
  )
  dfw_count <- merge(dfw_count, total_combs, all = T)
  dfw_count["n"] <- dfw_count$n |> replace_na(0)

  dfw_count[, "precinct"] <- ifelse(nchar(dfw_count[, "sca"]) < 4,
    ifelse(substr(dfw_count[, "sca"], 1, 1) == 1,
      substr(dfw_count[, "sca"], 1, 2),
      substr(dfw_count[, "sca"], 1, 1)
    ),
    substr(dfw_count[, "sca"], 1, 2)
  )
  dfw_count[, "treat"] <- ifelse(dfw_count[, "sca"] %in% treated_scas, 1, 0)
  dfw_count[, "time_to_treat"] <- ifelse(dfw_count[, "treat"] == 1,
    dfw_count[, "week"] - wtreat, 0
  )

  dfw_count <- merge(dfw_count, comparison_tab, by.x = "sca", by.y = "Area")

  print(sum(dfw_count["n"]))

  return(dfw_count) # nolint
}

dfw <- df |> filter(offense_description %in% c("NON-FATAL SHOOTING"))
dfw_count <- df_to_count(dfw)

# ================================================
#                TWFE FEOLS
# ================================================

mod_twfe <- feols(
  n ~ i(time_to_treat, treat, ref = -1) +
    percent_black_alone + weighted_income + num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    precinct + week,
  cluster = ~precinct,
  weights = ~weighted_pop,
  data = dfw_count
)

tab <- mod_twfe$coeftable
summary(mod_twfe)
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
    precinct + week,
  cluster = ~precinct,
  weights = ~weighted_pop,
  data = dfw_count, ssc = ssc(
    K.fixef = "nonnested",
    K.exact = TRUE, K.adj = FALSE
  )
)
etable(mod_twfe, ssc_est)

# ================================================
#                CALLAWAY & SANT'ANNA
# ================================================
# For did package, the treatment must be the time of treatment
dfw_count$treat <- ifelse(dfw_count$treat, wtreat, 0)

cs <- did::att_gt(
  yname = "n", tname = "week", idname = "sca",
  gname = "treat", data = dfw_count,
  xformla = ~ #percent_black_alone + weighted_income +
   num_house_SNAP +
    weighted_social_vulnerability + red_ratio,
  weightsname = "weighted_pop",
  clustervars = c("sca", "precinct"),
  control_group = "nevertreated",
      # xformla = ~ factor(precinct),   # precinct-specific trends, if you want them
              bstrap = TRUE, cband = TRUE, biters = 2000
)

# summary(cs)

agg_dyn <- did::aggte(cs, type = "dynamic", bstrap = TRUE, cband = TRUE, biters = 2000, na.rm = TRUE)
ggdid(agg_dyn)
pretest <- conditional_did_pretest(
  yname = "n", tname = "week", idname = "sca",
  gname = "treat", data = dfw_count,
  xformla = ~ #percent_black_alone + weighted_income + 
  num_house_SNAP +
    weighted_social_vulnerability + red_ratio,
  clustervars = "precinct",
  weightsname = "weighted_pop"
)
summary(pretest)

# ================================================
#                Zeros Visualization
# ================================================
treated_names <- c(
  `0` = "Control",
  `271` = "Ever Treated"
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
    title = "Histogram of weekly non-fatal shooting arrest counts by control and ever-treated SCAs",
    fill = "Ever Treated"
  )

# ================================================
#                CALLAWAY & SANT'ANNA
# ================================================
# For did package, the treatment must be the time of treatment
dfw_count$treat <- ifelse(dfw_count$treat, wtreat, 0)

cs <- did::att_gt(
  yname = "n", tname = "week", idname = "sca",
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
  yname = "n", tname = "week", idname = "sca",
  gname = "treat", data = dfw_count,
  xformla = ~ #percent_black_alone + weighted_income + 
  num_house_SNAP +
    weighted_social_vulnerability + red_ratio,
  clustervars = "precinct",
  weightsname = "weighted_pop"
)
summary(pretest)

# ================================================
#                PPML
# ================================================

pois_est <- fepois(
  n ~ i(time_to_treat, treat, ref = -1) +
    # percent_black_alone + weighted_income + 
    num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    precinct + week,
  cluster = ~precinct,
  weights = ~weighted_pop, data = dfw_count
)
etable(pois_est)
iplot(pois_est,
  xlab = "Time to treatment (Weeks)",
  main = "PPML Estimates of Gunshot Related 911 calls"
)

dfw_count[, "time"] <- ifelse(dfw_count[, "week"] >= wtreat,
  1, 0
)
dfw_count[, "did"] <- dfw_count$time * dfw_count$treat

model_did <- fepois(
  n ~ did + #percent_black_alone + weighted_income + 
  num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    time + treat,
  cluster = ~precinct,
  weights = ~weighted_pop,
  data = dfw_count
)
summary(model_did)
