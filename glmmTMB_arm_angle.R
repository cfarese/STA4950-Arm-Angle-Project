setwd(getwd())

library(glmmTMB)
library(tidyverse)

ff <- read_csv("ff_xrv.csv") %>%
  mutate(year = as.integer(str_sub(gameid, 1, 4))) %>%
  select(pitcher, year, arm_angle, stuff_plus) %>%
  drop_na() %>%
  group_by(pitcher, year) %>%
  filter(n() >= 150, sd(arm_angle) >= 1) %>% # over 150 pitches thrown
  ungroup() %>%
  mutate(pitcher = factor(pitcher))

m <- glmmTMB(stuff_plus ~ s(arm_angle, k = 8) + (1 + arm_angle | pitcher), data = ff, family = gaussian())

# Each pitcher's curve = the shared curve + his own tilt (his random slope on arm_angle).
# His random intercept moves the curve up or down and cancels in every gain, so it's ignored.
# The shared curve is read off one pitcher (re.form = NULL keeps the curved part of s(), which
# glmmTMB stores as a random effect) with that pitcher's own intercept + tilt taken back out.
re    <- ranef(m, condVar = TRUE)$cond$pitcher
tilt  <- setNames(re[["arm_angle"]], rownames(re))            # degrees -> Stuff+ per degree
tilt_se <- setNames(sqrt(attr(re, "condVar")[2, 2, ]), rownames(re))   # uncertainty in each pitcher's own tilt
p0    <- levels(ff$pitcher)[1]
curve <- tibble(arm_angle = seq(floor(min(ff$arm_angle)), ceiling(max(ff$arm_angle)), by = 0.01))
curve$shared <- predict(m, newdata = mutate(curve, pitcher = factor(p0, levels = levels(ff$pitcher))), re.form = NULL) -
  re[p0, "(Intercept)"] - tilt[[p0]] * curve$arm_angle
shared_at <- function(x) approx(curve$arm_angle, curve$shared, xout = x)$y

# Per pitcher-season: best angle inside his own range (5th-95th percentile, within 2 SD / 5 degrees of his average)
recs <- ff %>%
  group_by(pitcher, year) %>%
  summarise(n = n(), arm_mean = mean(arm_angle), arm_sd = sd(arm_angle),
            lo = max(arm_mean - min(5, 2 * arm_sd)),
            hi = min(arm_mean + min(5, 2 * arm_sd)),
            .groups = "drop") %>%
  mutate(
    tilt       = tilt[as.character(pitcher)],
    best_angle = pmap_dbl(list(lo, hi, tilt), function(lo, hi, tilt) {
      i <- curve$arm_angle >= lo & curve$arm_angle <= hi
      curve$arm_angle[i][which.max(curve$shared[i] + tilt * curve$arm_angle[i])]
    }),
    shift = best_angle - arm_mean,
    gain  = (shared_at(best_angle) + tilt * best_angle) - (shared_at(arm_mean) + tilt * arm_mean),
    # Moving by `shift` changes his Stuff+ by gain; the only piece with pitcher-specific uncertainty is
    # his tilt, which gets multiplied by the size of the move. (The shared curve is estimated from all
    # 615k pitches and treated as known.)
    se    = abs(shift) * tilt_se[as.character(pitcher)],
    ci_lo = gain - 1.96 * se,
    ci_hi = gain + 1.96 * se,
    p     = 2 * pnorm(-abs(gain) / se),
    p_adj = p.adjust(p, method = "fdr")
  ) %>%
  select(pitcher, year, n, arm_mean, arm_sd, tilt, best_angle, shift, gain, ci_lo, ci_hi, p_adj) %>%
  arrange(desc(gain))

recs %>% filter(str_detect(pitcher, "Skenes"), year == 2024)
head(recs, 20)
