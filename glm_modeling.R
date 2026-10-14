setwd(getwd())

library(glmmTMB)
library(tidyverse)

ff <- read_csv("ff_xrv.csv") %>%
  mutate(year = as.integer(str_sub(gameid, 1, 4))) %>%
  select(pitcher, year, arm_angle, stuff_plus) %>%
  drop_na()

fits <- ff %>%
  group_by(pitcher, year) %>%
  filter(n() >= 150, sd(arm_angle) >= 1) %>%     # enough pitches AND enough spread
  nest() %>%
  mutate(
    n        = map_int(data, nrow),
    arm_mean = map_dbl(data, ~ mean(.x$arm_angle)),
    arm_sd   = map_dbl(data, ~ sd(.x$arm_angle)),
    fit      = map(data, ~ glm(stuff_plus ~ arm_angle, data = .x, family = gaussian())),
    co       = map(fit, ~ broom::tidy(.x) %>% filter(term == "arm_angle"))
  ) %>%
  unnest(co) %>%
  ungroup() %>%
  mutate(
    p_adj   = p.adjust(p.value, method = "fdr"),   # ~2,000 models, so adjust
    shift   = sign(estimate) * pmin(5, 1.5 * arm_sd),    # stay inside this pitcher's own range
    gain    = abs(estimate) * abs(shift),
    ci_lo   = estimate - 1.96 * std.error,
    ci_hi   = estimate + 1.96 * std.error
  ) %>%
  select(pitcher, year, n, arm_mean, arm_sd, slope = estimate, ci_lo, ci_hi, p_adj, shift, gain)


# Actionable recommendations only
recs <- fits %>% filter(p_adj < 0.05) %>% arrange(desc(gain))
head(recs, 20)

# ---- Pooled model with a random intercept per pitcher ------------------------------
# (1 | pitcher) only makes sense across pitchers, so this is one model for everyone.
# arm_c = degrees from the pitcher's own average that season, so the slope is the
# within-pitcher effect and the random intercept soaks up pitcher quality.
pooled <- ff %>%
  group_by(pitcher, year) %>%
  filter(n() >= 150, sd(arm_angle) >= 1) %>%
  mutate(arm_c = arm_angle - mean(arm_angle)) %>%
  ungroup()

m_pooled <- glmmTMB(stuff_plus ~ arm_c + (1 | pitcher), data = pooled, family = gaussian())
summary(m_pooled)

# Compare with the per-pitcher-year glm slopes
fits %>% summarise(mean_slope = mean(slope), weighted_mean = weighted.mean(slope, n), share_neg = mean(slope < 0))
