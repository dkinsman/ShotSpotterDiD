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