# CS DID ------------------------------------------------------------------
# # For did package, the treatment must be the time of treatment
dfw_count$treat <- ifelse(dfw_count$treat, wtreat, 0)
# 
# 
# # feols function call
# # feols(n~agg_dynfeols(n~ i(time_to_treat, treat, ref = -1) +
# #                        percent_black_alone + weighted_income + num_house_SNAP +
# #                        weighted_social_vulnerability + red_ratio|
# #                        precinct + week,
# #                      cluster = ~precinct,
# #                      weights = ~weighted_pop,
# #                      data = dfw_count)
# 
cs <- did::att_gt(
  yname = "n", tname = "week", idname = "sca",
  gname = "treat", data = dfw_count,
  xformla = ~ num_house_SNAP +
    # percent_black_alone + weighted_income +
    weighted_social_vulnerability + red_ratio,
  weightsname = "weighted_pop",
  clustervars = "precinct",
  control_group = "nevertreated"
)
# summary(cs)

agg_dyn <- did::aggte(cs, type = "dynamic")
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
     #weighted_income +
     #percent_black_alone  +
    weighted_social_vulnerability + red_ratio + num_house_SNAP |
    precinct + week,
  data = dfw_count, dist = "negbin"
)

summary(zeroinfl_est)

zeroinfl_did <- zeroinfl(
  n ~ did +
    # percent_black_alone + weighted_income +
    time + treat +
    num_house_SNAP +
    weighted_social_vulnerability + red_ratio,
  data = dfw_count, dist = "negbin"
)
summary(zeroinfl_did)
