library(glmmTMB)
library(tidyverse)

ff <- read_csv("ff_xrv.csv") %>%  # four-seamers with Stuff+ (from xRV.R)
  mutate(year = as.integer(str_sub(gameid, 1, 4))) %>%
  select(pitcher, year, arm_angle, stuff_plus) %>%
  drop_na() %>%
  group_by(pitcher, year) %>%
  filter(n() >= 150) %>%  # 150+ pitch filter
  ungroup() %>%
  mutate(pitcher = factor(pitcher))  # getting pitcher as a factor for the random effect

m <- glmmTMB(stuff_plus ~ s(arm_angle) + (1 + arm_angle | pitcher), data = ff, family = gaussian())

seasons <- ff %>%  # one row for each pitcher-season
  group_by(pitcher, year) %>%
  summarise(n = n(), arm_mean = mean(arm_angle), arm_sd = sd(arm_angle), .groups = "drop") %>%
  mutate(cap = pmin(5, 2 * arm_sd))  # largest move allowed is 2 SD OR at most 5 degrees, whichever is smaller

candidates <- seasons %>%  # every angle to try for each pitcher-season
  rowwise() %>%
  reframe(pitcher, year, arm_mean, arm_angle = c(arm_mean, seq(arm_mean - cap, arm_mean + cap, by = 0.01))) %>%  # his own average first, then every 0.01 degrees within the cap
  mutate(stuff = predict(m, newdata = ., re.form = NULL))  # predicted Stuff+ for that pitcher at that angle (his own level, slope and the shared curve)

recommendations <- candidates %>%
  group_by(pitcher, year) %>%
  summarise(arm_mean = first(arm_mean), best_angle = arm_angle[which.max(stuff)],  # angle with the highest predicted Stuff+
            gain = 0.33 * (max(stuff) - first(stuff)), .groups = "drop") %>%  # Stuff+ gained vs. staying at his average, shrunk by the 2024 -> 2025 calibration slope from stuff_no_arm_age.R
  mutate(shift = best_angle - arm_mean) %>%  # degrees to move (negative = lower)
  left_join(select(seasons, pitcher, year, n), by = c("pitcher", "year")) %>%
  select(pitcher, year, n, arm_mean, best_angle, shift, gain) %>%
  arrange(desc(gain))  # biggest gains first

head(recommendations, 20)
