# xRV: expected run value of each four-seam fastball, predicted from the pitch itself
# (velocity, spin, break, arm angle, release point, location) plus count, outs and handedness.
# Stuff+ is then trained on xRV using stuff-only inputs.
#
# Every prediction is out-of-fold by pitcher: a pitcher is only ever scored by a model that
# never saw any of his pitches.

library(data.table)
library(xgboost)

set.seed(55)

ff <- fread("ff_stuff_plus.csv", select = c(
  "gameid", "pitcher", "pitcherthrows", "batterside", "balls", "strikes", "outs",
  "spinrate", "relspeed", "horzbreak", "inducedvertbreak", "vertbreak", "arm_angle",
  "platelocside", "platelocheight", "initposx", "initposy", "initposz", "run_value"
))
ff <- ff[!is.na(run_value)]
ff[, `:=`(p_left = as.integer(pitcherthrows == "L"), b_left = as.integer(batterside == "L"))]

K <- 5
pitchers <- unique(ff$pitcher)
ff[, fold := setNames(sample(rep_len(1:K, length(pitchers))), pitchers)[pitcher]]

params <- list(objective = "reg:squarederror", eta = 0.04, max_depth = 5,
               subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 100)

# Out-of-fold predictions of `target` from `features` (rounds picked by grouped CV).
oof <- function(d, target, features) {
  folds <- lapply(1:K, function(k) which(d$fold == k))
  X <- as.matrix(d[, ..features])
  y <- d[[target]]
  cv <- xgb.cv(params, xgb.DMatrix(X, label = y), nrounds = 800, folds = folds,
               early_stopping_rounds = 30, verbose = 0)
  nr <- cv$early_stop$best_iteration
  p <- numeric(nrow(d))
  for (k in 1:K) {
    tr <- which(d$fold != k)
    m  <- xgb.train(params, xgb.DMatrix(X[tr, ], label = y[tr]), nrounds = nr)
    p[folds[[k]]] <- predict(m, X[folds[[k]], ])
  }
  cat(sprintf("%-8s rounds=%3d  out-of-fold R2 = %.4f\n", target, nr, cor(p, y)^2))
  p
}

# ---- xRV: the pitch + count + matchup -> delta_run_exp --------------------------
xrv_feat <- c("relspeed", "spinrate", "horzbreak", "inducedvertbreak", "vertbreak", "arm_angle",
              "initposx", "initposy", "initposz", "platelocside", "platelocheight",
              "balls", "strikes", "outs", "p_left", "b_left")
ff[, xrv := oof(ff, "run_value", xrv_feat)]

# ---- Stuff+: stuff-only inputs -> xRV, scaled to mean 100, sd 10 -----------------
stuff_feat <- c("spinrate", "relspeed", "horzbreak", "inducedvertbreak", "arm_angle")
ff <- ff[complete.cases(ff[, ..stuff_feat])]
p <- oof(ff, "xrv", stuff_feat)
ff[, stuff_plus := 100 + 10 * (-p - mean(-p)) / sd(p)]   # lower predicted runs = better

fwrite(ff[, .(gameid, pitcher, arm_angle, run_value, xrv, stuff_plus)], "ff_xrv.csv")
