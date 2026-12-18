###############################################################################
# NFL Win Probability Model - Version 2
#
# Builds on the original logistic regression model with:
#   1. Time-adjusted score and spread features (diff_time_ratio, spread_time)
#   2. Timeouts remaining for both teams
#   3. Whether the possessing team receives the 2nd-half kickoff
#   4. Curved (nonlinear) effects with a GAM, and a gradient-boosted model
#   5. Honest evaluation: train/test split by GAME, Brier score, log loss,
#      calibration, and late-game performance
#   6. More training data (2010-2019 instead of 2018-2019)
#
# Every model is scored on the SAME held-out set of 2018-2019 games so the
# comparison is apples to apples.
###############################################################################

########## Setup ##########
pkgs <- c("tidyverse", "nflfastR", "mgcv", "xgboost")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

library(tidyverse)
library(nflfastR)
library(mgcv)
library(xgboost)

set.seed(42)          # makes the random train/test split reproducible
options(scipen = 999)

pbp_raw <- load_pbp(2010:2019)   # 10 seasons instead of 2

# Keep only the columns we use; 10 seasons x ~370 columns is a lot of memory
pbp_raw <- pbp_raw %>%
  select(game_id, season, play_type, posteam, home_team, away_team, result,
         spread_line, qtr, down, ydstogo, yardline_100, game_seconds_remaining,
         score_differential, posteam_timeouts_remaining, defteam_timeouts_remaining)
gc()

########## Data preparation ##########

# Who received the opening kickoff? On kickoff plays nflfastR lists the
# RECEIVING team as posteam. The other team receives the 2nd-half kickoff.
opening_receiver <- pbp_raw %>%
  filter(play_type == "kickoff", qtr == 1) %>%
  group_by(game_id) %>%
  dplyr::slice(1) %>%
  ungroup() %>%
  select(game_id, opening_receiver = posteam)

pbp <- pbp_raw %>%
  left_join(opening_receiver, by = "game_id") %>%
  mutate(
    # same outcome definition as the original script
    winteam   = case_when(result > 0 ~ home_team,
                          result < 0 ~ away_team,
                          TRUE       ~ "tie"),
    poswins   = ifelse(winteam == posteam, "PosWins", "PosLoses"),
    win       = as.integer(poswins == "PosWins"),     # 0/1 version for metrics

    # nflfastR's spread_line is POSITIVE when the home team is favored,
    # so posspread is positive when the team with the ball is favored
    posspread = ifelse(posteam == home_team, spread_line, -1 * spread_line),

    # NEW 1: time-adjusted features
    elapsed_share   = (3600 - game_seconds_remaining) / 3600,
    diff_time_ratio = score_differential * exp(4 * elapsed_share),  # lead matters more late
    spread_time     = posspread * exp(-4 * elapsed_share),          # spread matters less late

    # NEW 2: 2nd-half kickoff (only matters in the 1st half)
    second_half_receiver = ifelse(opening_receiver == home_team, away_team, home_team),
    receive_2h_ko = as.integer(qtr <= 2 & posteam == second_half_receiver),

    home = as.integer(posteam == home_team)
  ) %>%
  drop_na(yardline_100, game_seconds_remaining, down, ydstogo, posspread,
          score_differential, posteam_timeouts_remaining,
          defteam_timeouts_remaining, receive_2h_ko) %>%
  filter(qtr != 5, result != 0) %>%             # no overtime, no ties
  mutate(down    = as_factor(down),
         poswins = fct_relevel(as_factor(poswins), "PosLoses"))
rm(pbp_raw, opening_receiver)

########## Train / test split BY GAME ##########
# The test set is 20% of 2018-2019 games, never seen by any model.
# Splitting by game keeps every play of a game on the same side of the split,
# so the model can't "peek" at a game's outcome from its other plays.

recent_games <- pbp %>% filter(season %in% 2018:2019) %>% distinct(game_id) %>% pull()
test_games   <- sample(recent_games, size = round(0.2 * length(recent_games)))

test        <- pbp %>% filter(game_id %in% test_games)
train_small <- pbp %>% filter(season %in% 2018:2019, !game_id %in% test_games)  # like the original
train_big   <- pbp %>% filter(!game_id %in% test_games)                          # 2010-2019

cat("Training plays (2018-19):", nrow(train_small),
    "\nTraining plays (2010-19):", nrow(train_big),
    "\nTest plays:", nrow(test), "from", length(test_games), "games\n")

########## Evaluation helper ##########
# accuracy : % of plays where the favored team (p > 0.5) won   (higher = better)
# brier    : mean squared error of the probabilities           (lower = better)
# log_loss : penalizes confident wrong predictions heavily      (lower = better)
# brier_last5 : Brier score in the final 5 minutes, where win probability matters most

evaluate <- function(model_name, p, df = test) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  y <- df$win
  late <- df$game_seconds_remaining <= 300
  tibble(model       = model_name,
         accuracy    = mean((p > 0.5) == y),
         brier       = mean((p - y)^2),
         log_loss    = -mean(y * log(p) + (1 - y) * log(1 - p)),
         brier_last5 = mean((p[late] - y[late])^2))
}

########## Model 1: the original model (baseline) ##########
f_original <- poswins ~ yardline_100 + game_seconds_remaining + down +
  ydstogo + posspread + score_differential

mod1 <- glm(f_original, data = train_small, family = "binomial")
p_mod1 <- predict(mod1, newdata = test, type = "response")

########## Model 2: logistic regression with the new features ##########
f_new <- poswins ~ yardline_100 + game_seconds_remaining + down + ydstogo +
  score_differential + diff_time_ratio + spread_time +
  posteam_timeouts_remaining + defteam_timeouts_remaining + receive_2h_ko

mod2 <- glm(f_new, data = train_small, family = "binomial")
summary(mod2)
p_mod2 <- predict(mod2, newdata = test, type = "response")

# same model, 10 seasons of data
mod2_big <- glm(f_new, data = train_big, family = "binomial")
p_mod2_big <- predict(mod2_big, newdata = test, type = "response")

########## Model 3: GAM (lets effects curve) ##########
# s() = smooth curve for one variable
# te() = smooth surface for two variables together, so the effect of the
#        score can change depending on how much time is left
f_gam <- poswins ~ down + s(yardline_100) + s(ydstogo, k = 5) +
  te(score_differential, game_seconds_remaining) + s(spread_time) +
  posteam_timeouts_remaining + defteam_timeouts_remaining + receive_2h_ko

mod3 <- bam(f_gam, data = train_big, family = "binomial", discrete = TRUE)
p_mod3 <- predict(mod3, newdata = test, type = "response")

########## Model 4: gradient boosting (xgboost) ##########
features <- c("yardline_100", "game_seconds_remaining", "down", "ydstogo",
              "score_differential", "diff_time_ratio", "spread_time",
              "posteam_timeouts_remaining", "defteam_timeouts_remaining",
              "receive_2h_ko", "home")

to_matrix <- function(df) {
  df %>% select(all_of(features)) %>%
    mutate(down = as.numeric(as.character(down))) %>%
    as.matrix()
}

# Hold out 10% of training games to decide when to stop adding trees
train_games <- unique(train_big$game_id)
val_games   <- sample(train_games, size = round(0.1 * length(train_games)))
xgb_fit_df  <- train_big %>% filter(!game_id %in% val_games)
xgb_val_df  <- train_big %>% filter(game_id %in% val_games)

dtrain <- xgb.DMatrix(to_matrix(xgb_fit_df), label = xgb_fit_df$win)
dval   <- xgb.DMatrix(to_matrix(xgb_val_df), label = xgb_val_df$win)

# Monotone constraints keep the model sensible: a bigger lead or a bigger
# spread advantage can never LOWER win probability (1 = increasing, 0 = free)
monotone <- c(0, 0, 0, 0, 1, 1, 1, 0, 0, 0, 0)

params <- list(objective = "binary:logistic", eval_metric = "logloss",
               eta = 0.05, max_depth = 5, subsample = 0.8,
               colsample_bytree = 0.8, min_child_weight = 50,
               monotone_constraints = paste0("(", paste(monotone, collapse = ","), ")"))

# (xgboost renamed "watchlist" to "evals" in version 2, so pick whichever fits)
xgb_args <- list(params = params, data = dtrain, nrounds = 2000,
                 early_stopping_rounds = 50, verbose = 0)
eval_arg <- if (packageVersion("xgboost") >= "2.0.0") "evals" else "watchlist"
xgb_args[[eval_arg]] <- list(val = dval)
mod4 <- do.call(xgb.train, xgb_args)   # predict() automatically uses the best round
p_mod4 <- predict(mod4, xgb.DMatrix(to_matrix(test)))

xgb.importance(model = mod4)   # which variables the model leans on

########## Results ##########
results <- bind_rows(
  evaluate("1. Original logistic (2018-19)", p_mod1),
  evaluate("2. New-features logistic (2018-19)", p_mod2),
  evaluate("2b. New-features logistic (2010-19)", p_mod2_big),
  evaluate("3. GAM (2010-19)", p_mod3),
  evaluate("4. xgboost (2010-19)", p_mod4)
)
print(results %>% mutate(across(where(is.numeric), ~ round(.x, 4))))

########## Are the improvements real, or luck? ##########
# The test set is ~100 games, so small differences could be noise. Resample
# the test GAMES 500 times and see how often each model beats the original.
# If the 95% interval for the Brier improvement stays above 0, it's real.
test_preds <- test %>%
  transmute(game_id, win, late = game_seconds_remaining <= 300,
            m1 = p_mod1, m2 = p_mod2, m2b = p_mod2_big, m3 = p_mod3, m4 = p_mod4)
game_ids <- unique(test_preds$game_id)

boot <- map_dfr(1:500, function(i) {
  picked <- tibble(game_id = sample(game_ids, replace = TRUE))
  d <- inner_join(picked, test_preds, by = "game_id", relationship = "many-to-many")
  brier <- function(p, y) mean((p - y)^2)
  tibble(model = c("2", "2b", "3", "4"),
         all_plays = brier(d$m1, d$win) - c(brier(d$m2, d$win), brier(d$m2b, d$win),
                                            brier(d$m3, d$win), brier(d$m4, d$win)),
         last5 = with(d[d$late, ], brier(m1, win) - c(brier(m2, win), brier(m2b, win),
                                                       brier(m3, win), brier(m4, win))))
})

boot %>%
  pivot_longer(c(all_plays, last5), names_to = "plays") %>%
  group_by(model, plays) %>%
  summarize(improvement = mean(value),           # positive = better than original
            lower_95 = quantile(value, 0.025),
            upper_95 = quantile(value, 0.975),
            pct_better = mean(value > 0), .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 4))) %>%
  print()

########## Calibration plot ##########
# Group plays by predicted probability and check how often they actually won.
# A well-calibrated model sits on the dashed diagonal.
calib <- bind_rows(
  tibble(model = "1. Original logistic", p = p_mod1, win = test$win),
  tibble(model = "2b. New-features logistic", p = p_mod2_big, win = test$win),
  tibble(model = "3. GAM", p = p_mod3, win = test$win),
  tibble(model = "4. xgboost", p = p_mod4, win = test$win)
) %>%
  mutate(bin = round(p * 20) / 20) %>%
  group_by(model, bin) %>%
  summarize(actual = mean(win), n = n(), .groups = "drop")

calib_plot <- ggplot(calib, aes(bin, actual)) +
  geom_abline(linetype = "dashed", color = "grey50") +
  geom_point(aes(size = n), alpha = 0.7) +
  facet_wrap(~ model) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  theme_bw() +
  labs(x = "Predicted win probability", y = "Actual win rate",
       size = "Plays", title = "Calibration on held-out games")
print(calib_plot)

########## Game chart: Texans at Saints, Week 1 2019 ##########
# Fit the final models on ALL data for charting, then compare the original
# model to the GAM. (Use the models above, not these, when judging accuracy.)
gameid  <- "2019_01_HOU_NO"
game_df <- pbp %>% filter(game_id == gameid)

mod1_all <- glm(f_original, data = pbp %>% filter(season %in% 2018:2019), family = "binomial")
mod3_all <- bam(f_gam, data = pbp, family = "binomial", discrete = TRUE)

game_df <- game_df %>%
  mutate(Original = predict(mod1_all, newdata = game_df, type = "response"),
         GAM      = predict(mod3_all, newdata = game_df, type = "response")) %>%
  pivot_longer(c(Original, GAM), names_to = "model", values_to = "prob_pos") %>%
  mutate(prob_home = ifelse(posteam == home_team, prob_pos, 1 - prob_pos))

homeid <- unique(game_df$home_team)
awayid <- unique(game_df$away_team)

game_plot <- ggplot(game_df, aes(game_seconds_remaining, prob_home, color = model)) +
  annotate("rect", xmin = 0, xmax = 3600, ymin = 0.5, ymax = 1, fill = "#D3BC8D", alpha = 0.6) +
  annotate("rect", xmin = 0, xmax = 3600, ymin = 0, ymax = 0.5, fill = "#A71930", alpha = 0.4) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = c(900, 1800, 2700), color = "grey30", linetype = "dotted") +
  scale_x_reverse(breaks = seq(0, 3600, by = 450)) +
  scale_color_manual(values = c(Original = "grey20", GAM = "#0B5FFF")) +
  ylim(0, 1) +
  annotate("label", x = 3500, y = .95, label = homeid) +
  annotate("label", x = 3500, y = .05, label = awayid) +
  theme_bw() +
  labs(x = "Game Time Remaining (seconds)", y = "Home Team Win Probability",
       color = "Model", title = paste(awayid, "at", homeid, "- Week 1, 2019"))
print(game_plot)
