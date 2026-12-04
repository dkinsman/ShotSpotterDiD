library(fixest)
library(data.table)
library(plyr)
library(dplyr)
library(xtable)
library(ggplot2)
library(stringr)
library(tidyr)
library(did)
library(plm)
library(marginaleffects)
library(didjack)
library(pscl)
library(corrplot)

source("covariate_processing.R")
# source('ss_locations.R')

df <- read.csv("../data/clean_updated_gunshots.csv")

# SCA ---------------------------------------------------------------------
treated_scas <- c(803, 804, 807, 808, 902, 903, 906, 907)


sca <- unique(df[, "sca"])
df[, "day"] <- as.Date(df[, "date"])

wtreat <- week(as.Date("2021-03-16")) + (2021 - 2016) * 52
wcap <- week(as.Date("2022-09-30")) + (2022 - 2016) * 52

df_to_count <- function(dfw) {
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
  dfw_count["n"] <- dfw_count$n %>% replace_na(0)

  dfw_count[, "precinct"] <- ifelse(nchar(dfw_count[, "sca"]) < 4,
    ifelse(substr(dfw_count[, "sca"], 1, 1) == 1,
      substr(dfw_count[, "sca"], 1, 2),
      substr(dfw_count[, "sca"], 1, 1)
    ),
    substr(dfw_count[, "sca"], 1, 2)
  )

  # have the treated column contain the time they were treated.
  dfw_count[, "treat"] <- ifelse(dfw_count[, "sca"] %in% treated_scas,
    1, 0
  )
  dfw_count[, "time_to_treat"] <- ifelse(dfw_count[, "treat"] == 1,
    dfw_count[, "week"] - wtreat, 0
  )

  dfw_count <- merge(dfw_count, comparison_tab, by.x = "sca", by.y = "Area")

  print(sum(dfw_count["n"]))

  return(dfw_count)
}

# SS ----------------------------------------------------------------------

dfw <- df[df$category %in% c("SHOTSPT ", "SHOT SPT"), ]
df_ss <- df_to_count(dfw)

# NON-SS ----------------------------------------------------------------

dfw <- df[df$category %in% c("SHOTS IP", "SHOTS JH"), ]
df_911 <- df_to_count(dfw)
dfw_count <- df_911

# FEOLS with SSC ----------------------------------------------------------

feols_est <- feols(
  n ~ i(time_to_treat, treat, ref = -1) +
     # percent_black_alone + weighted_income +
    num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    precinct + week,
  cluster = ~precinct,
  weights = ~weighted_pop, data = dfw_count
)

iplot(feols_est,
      xlab = "Time to treatment (Weeks)",
      main = "TWFE Estimates of Gunshot Related 911 calls"
)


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
etable(ssc_est, feols_est)

dfw_count[, "time"] <- ifelse(dfw_count[, "week"] >= wtreat,
  1, 0
)
dfw_count[, "did"] <- dfw_count$time * dfw_count$treat

model_did <- feols(
  n ~ did +
    percent_black_alone + weighted_income +
    num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    time + treat,
  cluster = ~precinct,
  weights = ~weighted_pop,
  data = dfw_count,
  ssc = ssc()
)
summary(model_did)


# PPML --------------------------------------------------------------------

pois_est <- fepois(
  n ~ i(time_to_treat, treat, ref = -1) +
     # percent_black_alone + weighted_income +
    num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    precinct + week,
  cluster = ~precinct,
  weights = ~weighted_pop,
  # offset = ~log(weighted_pop),
  data = dfw_count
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
  n ~ did +
    # percent_black_alone + weighted_income +
    num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    time + treat,
  cluster = ~precinct,
  weights = ~weighted_pop,
  # offset = ~log(weighted_pop),
  data = dfw_count
)
summary(model_did)


col_list <- c("num_house_SNAP", "weighted_social_vulnerability", "red_ratio")
dfw_count_corr <- dfw_count |>
  select_if(is.numeric) |>
  select(all_of(col_list))

# Source - https://stackoverflow.com/a/31145812
# Posted by Kevin Ogoro, modified by community. See post 'Timeline' for change history
# Retrieved 2026-11-23, License - CC BY-SA 3.0
sapply(dfw_count_corr, function(y) sum(length(which(is.na(y)))))
# drop_na()
corrplot(cor(dfw_count_corr), method = "number")

