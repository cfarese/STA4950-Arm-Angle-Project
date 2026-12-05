library(tidyverse)
library(xgboost)
library(mgcv)

# used xgboost instead of glmmTMB
# because glmmTMB just looked like it
# was hanging for some reason and
# i'm familiar enough with xgboost
# that it wasn't too unreasonable
# to use for the xRV model (we still
# used mgcv::bam for the Stuff+ model,
# glmmTMB needed ~56 GB for the smooths)

set.seed(55)

ff <- read_csv("ff_stuff_plus.csv") %>% # loading data
  select(gameid, pitcher, pitcherthrows, batterside, balls, strikes, outs,
         spinrate, relspeed, horzbreak, inducedvertbreak, vertbreak, arm_angle,
         platelocside, platelocheight, initposx, initposy, initposz, run_value) %>%
  drop_na(run_value) %>%
  mutate(pitcher_left = as.integer(pitcherthrows == "L"),   # handedness as 0/1
         batter_left  = as.integer(batterside == "L"))

pitcher_group <- tibble(pitcher = unique(ff$pitcher)) %>% # split pitchers into fifths, train on 4/5ths and test on the final fifth
  mutate(group = sample(rep_len(1:5, n())))
ff <- left_join(ff, pitcher_group, by = "pitcher")

xrv_features <- c("relspeed", "spinrate", "horzbreak", "inducedvertbreak", "vertbreak", "arm_angle",
                  "initposx", "initposy", "initposz", "platelocside", "platelocheight",
                  "balls", "strikes", "outs", "pitcher_left", "batter_left") # xrv features

x <- as.matrix(ff[xrv_features])
ff$xrv <- NA_real_

for (g in 1:5) {
  train <- ff$group != g   # the 4 groups the model learns from
  test  <- ff$group == g   # the 1 group it hasn't seen

  model <- xgb.train(
    params = list(objective = "reg:squarederror", eta = 0.04, max_depth = 5,
                  subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 100),
    data = xgb.DMatrix(x[train, ], label = ff$run_value[train]),
    nrounds = 600
  )
  ff$xrv[test] <- predict(model, x[test, ])   # xRV for pitchers the model hasn't seen
}

stuff_features <- c("spinrate", "relspeed", "horzbreak", "inducedvertbreak") # stuff+ features

ff <- drop_na(ff, all_of(stuff_features)) %>%
  mutate(across(all_of(stuff_features), ~ pmin(pmax(.x, quantile(.x, 0.01)), quantile(.x, 0.99))))  # clamp to 1st-99th percentile so the smooths can't extrapolate at the edges

# Stuff+ model is xRV as a smooth function of each stuff input.
stuff_model <- bam(xrv ~ s(spinrate) + s(relspeed) + s(horzbreak) + s(inducedvertbreak),
                   data = ff, discrete = TRUE)
stuff_runs <- predict(stuff_model)

ff$stuff_plus <- 100 + 10 * (-stuff_runs - mean(-stuff_runs)) / sd(stuff_runs) # 1 sd = 10 points of stuff+

ff %>%
  select(gameid, pitcher, arm_angle, run_value, xrv, stuff_plus) %>%
  write_csv("ff_xrv.csv")

# Compare both fits on the same pitches and use the baseline Stuff+ scale.
ff_arm <- drop_na(ff, arm_angle)
stuff_no_arm <- update(stuff_model, data = ff_arm)
stuff_with_arm <- update(stuff_no_arm, . ~ . + s(arm_angle))
xrv_no_arm <- predict(stuff_no_arm)
xrv_arm <- predict(stuff_with_arm)

ff_arm$stuff_plus_arm_angle <- 10 * (xrv_no_arm - xrv_arm) / sd(stuff_runs)
ff_arm %>%
  group_by(direction = sign(stuff_plus_arm_angle)) %>%
  summarise(pitches = n(), mean_points = mean(stuff_plus_arm_angle), .groups = "drop") %>%
  print()
summary(ff_arm$stuff_plus_arm_angle) %>% print()
