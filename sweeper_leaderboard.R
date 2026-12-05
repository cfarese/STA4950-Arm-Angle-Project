library(glmmTMB)
library(tidyverse)

# Same recommendation method as glmmTMB_arm_angle.R, applied to sweepers (Stuff+ from stuff_by_pitch_type.R).
# Fit on 2023-2024, recommend from each pitcher's 2024 season, then look at what happened in 2025.
st <- read_csv("stuff_by_pitch_type.csv") %>%
  filter(pitchname == "ST") %>%
  mutate(year = as.integer(str_sub(gameid, 1, 4))) %>%
  select(pitcher, year, arm_angle, stuff_plus) %>%
  drop_na() %>%
  group_by(pitcher, year) %>%
  filter(n() >= 150) %>%  # 150+ pitch filter
  ungroup()

train <- st %>% filter(year <= 2024) %>% mutate(pitcher = factor(pitcher))
m <- glmmTMB(stuff_plus ~ s(arm_angle) + (1 + arm_angle | pitcher), data = train, family = gaussian())

seasons <- st %>%
  group_by(pitcher) %>%
  filter(all(2024:2025 %in% year)) %>%  # 150+ sweepers in both 2024 and 2025
  group_by(pitcher, year) %>%
  summarise(n = n(), arm_mean = mean(arm_angle), arm_sd = sd(arm_angle), stuff = mean(stuff_plus), .groups = "drop")

candidates <- seasons %>%
  filter(year == 2024) %>%
  mutate(cap = pmin(5, 2 * arm_sd)) %>%  # same cap as glmmTMB_arm_angle.R
  rowwise() %>%
  reframe(pitcher, arm_mean, arm_angle = c(arm_mean, seq(arm_mean - cap, arm_mean + cap, by = 0.01))) %>%
  mutate(pitcher = factor(pitcher, levels = levels(train$pitcher)),
         stuff = predict(m, newdata = ., re.form = NULL))

recommendations <- candidates %>%
  group_by(pitcher) %>%
  summarise(arm_2024 = first(arm_mean), best_angle = arm_angle[which.max(stuff)],
            gain = max(stuff) - first(stuff), .groups = "drop") %>%  # model gain, not shrunk (FF's 0.33 doesn't apply to ST)
  mutate(pitcher = as.character(pitcher), shift = best_angle - arm_2024) %>%
  left_join(seasons %>% filter(year == 2024) %>% select(pitcher, stuff_2024 = stuff), by = "pitcher") %>%
  left_join(seasons %>% filter(year == 2025) %>% select(pitcher, arm_2025 = arm_mean, stuff_2025 = stuff), by = "pitcher") %>%
  mutate(moved = arm_2025 - arm_2024, stuff_change = stuff_2025 - stuff_2024) %>%
  arrange(desc(gain)) %>%
  mutate(rank = row_number(), .before = 1)

teams_2024 <- read_csv("pitches_statcast_24.csv", col_types = cols(.default = "c"),
                       col_select = c(pitcher, pitchname, teambat, hometeam_id, awayteam_id)) %>%
  filter(pitchname == "ST") %>%
  mutate(team_2024 = if_else(teambat == "1", awayteam_id, hometeam_id)) %>%  # home batting -> away team pitching
  count(pitcher, team_2024) %>%
  group_by(pitcher) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%  # team he threw the most sweepers for
  ungroup() %>%
  select(pitcher, team_2024)
recommendations <- left_join(recommendations, teams_2024, by = "pitcher")

at_angle <- function(angle) {  # model Stuff+ for each pitcher at a given season-average arm angle
  predict(m, newdata = tibble(pitcher = factor(recommendations$pitcher, levels = levels(train$pitcher)),
                              arm_angle = angle), re.form = NULL)
}
recommendations <- mutate(recommendations, pred_change = at_angle(arm_2025) - at_angle(arm_2024))  # predicted from his actual move

write_csv(recommendations, "plots/sweeper_arm_angle_leaderboard.csv")
top <- head(recommendations, 5)
print(top, width = Inf)

na_or <- function(x, fmt) if_else(is.na(x), "—", sprintf(fmt, x))
cells <- top %>%
  mutate(y = -rank,
         Pitcher = sprintf("%d.  %s", rank, sub("^(.*),\\s*(.*)$", "\\2 \\1", pitcher)),
         Rec = sprintf("%.1f° → %.1f°  (%+.1f°)", arm_2024, best_angle, shift),
         Gain = sprintf("%+.1f", gain),
         Moved = na_or(moved, "%+.1f°"),
         Actual = na_or(stuff_change, "%+.1f"),
         good = !is.na(stuff_change) & stuff_change > 0)
cols <- tibble(x = c(0.3, 3.3, 5.4, 7.0, 8.5),
               header = c("Pitcher", "2024 arm angle → recommended", "Predicted\nStuff+ gain",
                          "2025 actual\nangle move", "2025 actual\nStuff+ Δ"))
plot <- ggplot(cells) +
  geom_tile(aes(x = 4.6, y = y), height = 0.92, width = 9.6,
            fill = rep(c("#F3F6FA", "white"), length.out = nrow(cells))) +
  geom_text(data = cols, aes(x, 0, label = header), hjust = c(0, rep(0.5, 4)),
            fontface = "bold", size = 3.6, lineheight = 0.9, colour = "grey30") +
  geom_text(aes(0.3, y, label = Pitcher), hjust = 0, size = 4.2, fontface = "bold") +
  geom_text(aes(3.3, y, label = Rec), size = 4) +
  geom_label(aes(5.4, y, label = Gain), size = 4.4, fontface = "bold", fill = "#256797",
             colour = "white", label.padding = unit(0.3, "lines")) +
  geom_text(aes(7.0, y, label = Moved), size = 4) +
  geom_text(aes(8.5, y, label = Actual, colour = good), size = 4, fontface = "bold") +
  scale_colour_manual(values = c(`TRUE` = "#2E7D32", `FALSE` = "#B23A2E"), guide = "none") +
  coord_cartesian(xlim = c(-0.2, 9.4), ylim = c(-5.6, 0.6), expand = FALSE) +
  labs(title = "Sweeper Stuff+ arm angle leaderboard, 2024 → 2025",
       subtitle = sprintf("glmmTMB fit on 2023–24 • move capped at min(5°, 2 SD) • %d pitchers with 150+ sweepers in 2024 and 2025",
                          nrow(recommendations))) +
  theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 15, margin = margin(b = 4)),
        plot.subtitle = element_text(colour = "grey40", margin = margin(b = 10)),
        plot.margin = margin(14, 14, 14, 14), plot.background = element_rect(fill = "white", colour = NA))
ggsave("plots/sweeper_arm_angle_leaderboard.png", plot, width = 10, height = 4.2, dpi = 180)
