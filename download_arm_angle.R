# Pitch-by-pitch arm angle + run value, 2023-2025, from Baseball Savant.

# ---- Setup -------------------------------------------------------------------
# baseballr < 2.0.0 renamed Savant's columns by position and fails with
# "Can't assign N names to an M column data.table". 2.0.0 fixed that.
if (!requireNamespace("baseballr", quietly = TRUE) ||
    packageVersion("baseballr") < "2.0.0") {
  install.packages("baseballr")
}
for (pkg in c("dplyr", "readr")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}
library(dplyr)

years      <- 2023:2025
output_dir <- "statcast_data"
dir.create(output_dir, showWarnings = FALSE)

# ---- Player names (Chadwick register: MLBAM id -> "First Last") --------------
players <- baseballr::chadwick_player_lu() |>
  filter(!is.na(key_mlbam)) |>
  distinct(key_mlbam, .keep_all = TRUE) |>
  transmute(id = key_mlbam, name = paste(name_first, name_last))

# ---- Pull one day ------------------------------------------------------------
# One day at a time: Savant caps each request at 25,000 rows, and a full week
# of MLB games (~30,000 pitches) gets silently cut off.
# Returns the day's pitches, an empty tibble if there were no games, or NULL if
# Savant kept failing (it throttles after many requests in a row).
pull_day <- function(date, tries = 4) {
  for (i in seq_len(tries)) {
    df <- tryCatch(
      suppressMessages(suppressWarnings(
        baseballr::statcast_search(date, date, player_type = "pitcher")
      )),
      error = function(e) {
        message(date, ": attempt ", i, " failed (", conditionMessage(e), ")")
        NULL
      }
    )
    if (!is.null(df)) break
    Sys.sleep(30 * i)   # back off: 30s, 60s, 90s
  }
  if (is.null(df)) return(NULL)
  if (nrow(df) == 0 || !"arm_angle" %in% names(df)) return(tibble::tibble())

  df |>
    filter(game_type != "S") |>   # drop spring training
    left_join(rename(players, batter_name = name), by = c("batter" = "id")) |>
    left_join(rename(players, pitcher_name = name), by = c("pitcher" = "id")) |>
    transmute(
      game_date,
      inning,
      outs = outs_when_up,
      count = paste(balls, strikes, sep = "-"),
      pitch_number,
      batter_name,
      pitcher_name,
      arm_angle,
      # Savant's run expectancy change, from the BATTING team's perspective
      # (flip the sign for pitcher run value).
      run_value = delta_run_exp
    )
}

# ---- Scrape each season, one file per season ---------------------------------
for (yr in years) {
  dates <- seq(as.Date(paste0(yr, "-03-15")), min(as.Date(paste0(yr, "-11-05")), Sys.Date()), by = "day")

  # Each day is saved to its own file the moment it downloads, so nothing is
  # lost if R stops. Re-running the script skips days already on disk.
  day_dir <- file.path(output_dir, "days")
  dir.create(day_dir, showWarnings = FALSE)
  failed <- character()
  for (d in as.character(dates)) {
    day_file <- file.path(day_dir, paste0(d, ".csv"))
    if (file.exists(day_file)) next
    Sys.sleep(2)   # be polite to Savant
    day <- pull_day(d)
    if (is.null(day)) {
      failed <- c(failed, d)
      next
    }
    if (nrow(day) == 0) next   # no games that day
    readr::write_csv(day, day_file)
    message(d, ": saved ", nrow(day), " pitches")
  }
  if (length(failed) > 0) {
    message("\n*** ", yr, ": ", length(failed), " day(s) FAILED and are missing: ",
            paste(failed, collapse = ", "),
            "\n*** Re-run the script to fill them in.\n")
  }

  season <- list.files(day_dir, pattern = paste0("^", yr), full.names = TRUE) |>
    lapply(readr::read_csv, show_col_types = FALSE) |>
    bind_rows()

  readr::write_csv(season, file.path(output_dir, paste0("statcast_", yr, ".csv")))
  message(yr, " done: ", nrow(season), " pitches")
}

# ---- Combine -----------------------------------------------------------------
all_years <- file.path(output_dir, paste0("statcast_", years, ".csv")) |>
  lapply(readr::read_csv, show_col_types = FALSE) |>
  bind_rows()
readr::write_csv(all_years, file.path(output_dir, "statcast_2023_2025.csv"))
message("Done: ", nrow(all_years), " pitches")
