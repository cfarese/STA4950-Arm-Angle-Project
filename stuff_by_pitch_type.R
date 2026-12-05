library(glmmTMB)
library(mgcv)
library(stringi)
library(tidyverse)
library(xgboost)

# Same pipeline as xRV.R + stuff_no_arm_age.R, run separately for each pitch type:
# xgboost xRV -> Stuff+ without arm angle (bam) -> arm angle + age glmmTMB on 2023-2024
# -> predicted vs. actual 2024 -> 2025 Stuff+ change

set.seed(55)

pitch_types <- c("FF", "SI", "FC", "SL", "ST", "CU", "KC", "CH", "FS")  # SV and rarer types have too few pitchers
cache <- "stuff_by_pitch_type.csv"  # xRV + Stuff+ for every pitch, so the plots can be redone without refitting xgboost
out <- "plots/by_pitch_type"
dir.create(out, showWarnings = FALSE)

xrv_features <- c("relspeed", "spinrate", "horzbreak", "inducedvertbreak", "vertbreak", "arm_angle",
                  "initposx", "initposy", "initposz", "platelocside", "platelocheight",
                  "balls", "strikes", "outs", "pitcher_left", "batter_left")  # same as xRV.R
stuff_features <- c("spinrate", "relspeed", "horzbreak", "inducedvertbreak")  # same as xRV.R, no arm angle

if (!file.exists(cache)) {
  pitches <- map_dfr(c("pitches_statcast_23.csv", "pitches_statcast_24.csv", "pitches_statcast_25.csv"),
                     ~ read_csv(.x, col_types = cols(.default = "c"),
                                col_select = c(gameid, pitcher, pitcherthrows, batterside, pitchname, balls, strikes, outs,
                                               spinrate, relspeed, horzbreak, inducedvertbreak, vertbreak, arm_angle,
                                               platelocside, platelocheight, initposx, initposy, initposz, run_value))) %>%
    filter(pitchname %in% pitch_types) %>%
    mutate(across(c(balls:run_value), ~ suppressWarnings(as.numeric(.x))),
           horzbreak = if_else(pitcherthrows == "L", -horzbreak, horzbreak),  # mirror lefties, same as Stuff+.Rmd
           pitcher_left = as.integer(pitcherthrows == "L"),
           batter_left = as.integer(batterside == "L")) %>%
    drop_na(run_value, all_of(stuff_features)) %>%
    filter(relspeed > 60, relspeed < 105, spinrate > 500, spinrate < 3600)  # loose bounds that work for every pitch type

  pitches <- pitches %>%
    left_join(tibble(pitcher = unique(pitches$pitcher)) %>% mutate(group = sample(rep_len(1:5, n()))),
              by = "pitcher")  # split pitchers into fifths, same as xRV.R

  stuff <- map_dfr(pitch_types, function(type) {
    p <- filter(pitches, pitchname == type)
    x <- as.matrix(p[xrv_features])
    p$xrv <- NA_real_
    for (g in 1:5) {  # xRV for each fifth from a model trained on the other four
      model <- xgb.train(
        params = list(objective = "reg:squarederror", eta = 0.04, max_depth = 5,
                      subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 100),
        data = xgb.DMatrix(x[p$group != g, ], label = p$run_value[p$group != g]),
        nrounds = 600
      )
      p$xrv[p$group == g] <- predict(model, x[p$group == g, ])
    }
    p <- mutate(p, across(all_of(stuff_features), ~ pmin(pmax(.x, quantile(.x, 0.01)), quantile(.x, 0.99))))  # clamp within pitch type, same as xRV.R
    stuff_model <- bam(xrv ~ s(spinrate) + s(relspeed) + s(horzbreak) + s(inducedvertbreak),
                       data = p, discrete = TRUE)
    stuff_runs <- predict(stuff_model)
    message(type, " done ", Sys.time())
    p %>%
      mutate(stuff_plus = 100 + 10 * (-stuff_runs - mean(-stuff_runs)) / sd(stuff_runs)) %>%  # scaled within pitch type
      select(gameid, pitcher, pitchname, arm_angle, run_value, xrv, stuff_plus)
  })
  write_csv(stuff, cache)
}

norm <- function(x) gsub("[^a-z]", "", tolower(stri_trans_general(x, "Latin-ASCII")))  # same name key as stuff_no_arm_age.R

birth <- read_csv("research/arm_angle/data/mlb_name_aliases.csv") %>%
  transmute(key = norm(alias), birth_date) %>%
  distinct() %>%
  group_by(key) %>%
  filter(n() == 1) %>%  # drop names shared by two players
  ungroup()

all_pitches <- read_csv(cache) %>%
  mutate(year = as.integer(str_sub(gameid, 1, 4))) %>%
  drop_na(arm_angle, stuff_plus) %>%
  group_by(pitchname, pitcher, year) %>%
  filter(n() >= 150) %>%  # 150+ pitches of that type per season, same as the other scripts
  ungroup() %>%
  mutate(key = norm(sub("^(.*),\\s*(.*)$", "\\2 \\1", pitcher))) %>%
  left_join(birth, by = "key") %>%
  mutate(age = as.numeric(as.Date(paste0(year, "-07-01")) - birth_date) / 365.25) %>%
  drop_na(age)

season_changes <- function(ff) {  # same model and change calculation as stuff_no_arm_age.R
  train <- ff %>% filter(year <= 2024) %>% mutate(pitcher = factor(pitcher))
  m <- glmmTMB(stuff_plus ~ s(arm_angle) + s(age) + (1 + arm_angle | pitcher), data = train, family = gaussian())
  ff %>%
    filter(year %in% 2024:2025) %>%
    group_by(pitcher) %>%
    filter(n_distinct(year) == 2) %>%
    ungroup() %>%
    mutate(pitcher = factor(pitcher, levels = levels(train$pitcher))) %>%
    mutate(pred = predict(m, newdata = ., re.form = NULL)) %>%
    group_by(pitcher, year) %>%
    summarise(actual = mean(stuff_plus), pred = mean(pred), .groups = "drop") %>%
    pivot_wider(names_from = year, values_from = c(actual, pred)) %>%
    mutate(actual_change = actual_2025 - actual_2024, pred_change = pred_2025 - pred_2024)
}

changes <- all_pitches %>%
  group_by(pitchname) %>%
  group_modify(~ season_changes(.x)) %>%
  ungroup() %>%
  mutate(pitchname = factor(pitchname, levels = pitch_types))

results <- changes %>%
  group_by(pitchname) %>%
  summarise(n = n(),
            slope = coef(lm(actual_change ~ pred_change))[2],  # 1 = predicted changes are the right size, 0 = no signal
            slope_low = confint(lm(actual_change ~ pred_change))[2, 1],
            slope_high = confint(lm(actual_change ~ pred_change))[2, 2],
            cor = cor(actual_change, pred_change),
            p_value = cor.test(actual_change, pred_change)$p.value,
            rmse_model = sqrt(mean((actual_change - pred_change)^2)),
            rmse_no_change = sqrt(mean(actual_change^2)),  # baseline: predict no change
            cor_2025 = cor(actual_2025, pred_2025)) %>%  # full 2025 values, like expected_stuff_2025.R
  arrange(desc(cor))

write_csv(results, file.path(out, "results.csv"))
print(results, width = Inf)

ggplot(changes, aes(pred_change, actual_change)) +
  geom_point(alpha = 0.4, size = 0.8) +
  geom_abline(linetype = "dashed") +  # perfect prediction
  geom_smooth(method = "lm", se = TRUE, level = 0.95) +
  facet_wrap(~ pitchname, scales = "free") +
  labs(x = "Predicted Stuff+ change 2024 -> 2025", y = "Actual Stuff+ change",
       title = "Stuff+ without arm angle, + age - by pitch type")
ggsave(file.path(out, "changes_all_types.png"), width = 10, height = 9)

ggplot(results, aes(slope, fct_reorder(pitchname, slope))) +
  geom_vline(xintercept = c(0, 1), linetype = c("solid", "dashed"), colour = "grey40") +  # 0 = no signal, 1 = right size
  geom_errorbar(aes(xmin = slope_low, xmax = slope_high), width = 0.2, orientation = "y") +
  geom_point(aes(size = n)) +
  labs(x = "Calibration slope, actual vs. predicted change (95% CI)", y = NULL, size = "Pitchers",
       title = "Which pitch types does the arm angle + age model predict?",
       subtitle = "Slope above 0 = predicted Stuff+ changes show up in 2025")
ggsave(file.path(out, "slope_by_type.png"), width = 7, height = 5)

for (type in levels(changes$pitchname)) {  # one plot per pitch type, same style as stuff_no_arm_age.R
  d <- filter(changes, pitchname == type)
  r <- filter(results, pitchname == type)
  ggplot(d, aes(pred_change, actual_change)) +
    geom_point(alpha = 0.6) +
    geom_abline(linetype = "dashed") +
    geom_smooth(method = "lm", se = TRUE, level = 0.95) +
    labs(x = "Predicted Stuff+ change 2024 -> 2025", y = "Actual Stuff+ change",
         title = sprintf("Stuff+ without arm angle, + age - %s", type),
         subtitle = sprintf("n = %d, slope = %.2f (95%% CI %.2f to %.2f), cor = %.2f (p = %.3f)",
                            r$n, r$slope, r$slope_low, r$slope_high, r$cor, r$p_value))
  ggsave(file.path(out, sprintf("changes_%s.png", type)), width = 6, height = 5)
}
