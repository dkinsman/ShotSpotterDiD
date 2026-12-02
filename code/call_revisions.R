sink("call_revisions_output.txt")
format(Sys.Date(), "%c")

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
    # percent_black_alone + weighted_income +
    num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    time + treat,
  cluster = ~precinct,
  weights = ~weighted_pop,
  data = dfw_count,
  ssc = ssc(K.exact = TRUE)
)
summary(model_did)


# CS DID ------------------------------------------------------------------
# For did package, the treatment must be the time of treatment
dfw_count$treat <- ifelse(dfw_count$treat, wtreat, 0)


# feols function call
# feols(n~agg_dynfeols(n~ i(time_to_treat, treat, ref = -1) +
#                        percent_black_alone + weighted_income + num_house_SNAP +
#                        weighted_social_vulnerability + red_ratio|
#                        precinct + week,
#                      cluster = ~precinct,
#                      weights = ~weighted_pop,
#                      data = dfw_count)

cs <- did::att_gt(
  yname = "n", tname = "week", idname = "sca",
  gname = "treat", data = dfw_count,
  xformla = ~ num_house_SNAP +
    # percent_black_alone + weighted_income +
    weighted_social_vulnerability + red_ratio,
  weightsname = "weighted_pop",
  clustervars = "precinct",
  control_group = "nevertreated", # outcome regression, closest to your feols
  bstrap = TRUE, cband = TRUE, biters = 2000
)
# summary(cs)

agg_dyn <- did::aggte(cs, type = "dynamic", bstrap = TRUE)
ggdid(agg_dyn)
pretest <- conditional_did_pretest(
  yname = "n", tname = "week", idname = "sca",
  gname = "treat", data = dfw_count,
  xformla = ~ num_house_SNAP +
    # percent_black_alone + weighted_income +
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
  `1` = "Ever Treated"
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
    title = "Histogram of weekly 911 call counts by control and ever-treated SCAs",
    fill = "Ever Treated"
  )

# PPML --------------------------------------------------------------------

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

#------------------------------------------------
#                Zero-Inflated Negative Binomial
#------------------------------------------------
# model_did <- zeroinfl(
#   n ~ did + percent_black_alone + weighted_income + num_house_SNAP +
#     weighted_social_vulnerability + red_ratio |
#     time + treat,
#   cluster = ~precinct,
#   weights = ~weighted_pop,
#   data = dfw_count, dist = "negbin"
# )
zeroinfl_est <- zeroinfl(
  n ~ i(time_to_treat, treat, ref = -1) +
    # weighted_income +
    # percent_black_alone  +
    weighted_social_vulnerability + red_ratio + num_house_SNAP |
    precinct + week,
  data = dfw_count, dist = "negbin"
)
summary(zeroinfl_est)

zeroinfl_did <- zeroinfl(
  n ~ did +
    # percent_black_alone + weighted_income +
    num_house_SNAP +
    weighted_social_vulnerability + red_ratio |
    time + treat,
  data = dfw_count, dist = "negbin"
)
summary(zeroinfl_did)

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
sink()
