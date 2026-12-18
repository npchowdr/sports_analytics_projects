#SPORT CUSTOMER RETENTION - ENGAGEMENT & INTERPRETATION MODEL
#
# New business focus (changed from the class model):
#   Class model:  "Can we PREDICT who renews?" (random forest, accuracy)
#   This model:   "Which in-season BEHAVIORS signal a season ticket holder won't renew,
#                  and HOW MUCH does each matter?" (logistic regression, odds ratios)
#   Users: the service / retention team, who can act during the season, before renewal.
#
# Same customer base as class: personal & business STMs, comp accounts and acct_id 0 removed.
# Seasons modeled: 2019, 2021, 2022 (2018 has no attendance/resale data; 2023 has no next season).

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(randomForest)

# Use the object from class, or read the Excel file directly
if (!exists("New_Retention_Dataset")) {
  New_Retention_Dataset <- read_excel("New_Retention_Dataset.xlsx")
}
out_dir <- "figures"
dir.create(out_dir, showWarnings = FALSE)

# Chart styling (one look for every figure)
ink <- "#0b0b0b"; ink2 <- "#52514e"; muted <- "#898781"; grid_col <- "#e1e0d9"
season_cols <- c("2019" = "#2a78d6", "2021" = "#eb6834", "2022" = "#1baf7a")
theme_ret <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", color = ink, size = 14),
        plot.subtitle = element_text(color = ink2, size = 10.5),
        plot.caption = element_text(color = muted, size = 8.5, hjust = 0),
        axis.text = element_text(color = ink2), axis.title = element_text(color = ink2),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(color = grid_col, linewidth = 0.3),
        legend.position = "top", legend.justification = "left",
        plot.background = element_rect(fill = "#fcfcfb", color = NA))
save_fig <- function(p, name, w = 8, h = 5) ggsave(file.path(out_dir, name), p, width = w, height = h, dpi = 200)

# ---------------------------------------------------------------------------
# Step 1: Clean (same filters as class)
# ---------------------------------------------------------------------------
stm <- New_Retention_Dataset %>%
  distinct() %>%
  filter(acct_id != "0", FLAG_Comp != 1, Flag_Personal_or_Business_STM == 1) %>%
  # Engagement columns can arrive as text (blank / "NA" for 2018) - make them numeric
  mutate(across(c(Non_Resale_Num_Games, Non_Resale_Scanned_Games, Resale_Num_Resold_Games,
                  Resale_Total_Original_Cost, Resale_Total_Resale_Revenue, Resale_Markup),
                ~ suppressWarnings(as.numeric(as.character(.x)))),
         # Flag_PSL is stored as TRUE/FALSE text in the Excel file
         Flag_PSL = case_when(toupper(as.character(Flag_PSL)) %in% c("TRUE", "1") ~ 1,
                              toupper(as.character(Flag_PSL)) %in% c("FALSE", "0") ~ 0,
                              TRUE ~ NA_real_))

mode_chr <- function(x) {
  x <- x[!is.na(x) & x != ""]
  if (length(x) == 0) return(NA_character_)
  names(which.max(table(x)))
}

# ---------------------------------------------------------------------------
# Step 2: One row per account-season, with ENGAGEMENT variables
#   show_rate    = share of games the holder kept that they actually scanned into
#   resale_share = share of all their games they resold
#   markup       = resale revenue / original cost for the games they resold
# ---------------------------------------------------------------------------
acct <- stm %>%
  group_by(acct_id, season_year) %>%
  summarise(
    seats        = sum(num_seats, na.rm = TRUE),
    kept         = sum(Non_Resale_Num_Games, na.rm = TRUE),
    scanned      = sum(Non_Resale_Scanned_Games, na.rm = TRUE),
    resold       = sum(Resale_Num_Resold_Games, na.rm = TRUE),
    resale_rev   = sum(Resale_Total_Resale_Revenue, na.rm = TRUE),
    resale_cost  = sum(Resale_Total_Original_Cost, na.rm = TRUE),
    psl          = if (all(is.na(Flag_PSL))) NA_real_ else max(Flag_PSL, na.rm = TRUE),
    rookie       = max(Flag_Rookie_in_Current_Year, na.rm = TRUE),
    level        = mode_chr(Stadium_Level),
    seat_class   = mode_chr(Class),
    prior_win_pct = first(Win_Pct),   # NOTE: Win_Pct in this file is the PRIOR season's record
    .groups = "drop")

# Renewal label: account appears again in the next season of the sequence (2020 skipped)
season_order <- c(2018, 2019, 2021, 2022, 2023)
acct <- acct %>%
  mutate(idx = match(season_year, season_order)) %>%
  group_by(acct_id) %>% arrange(idx, .by_group = TRUE) %>%
  mutate(renewed = as.integer(!is.na(lead(idx)) & lead(idx) == idx + 1)) %>%
  ungroup()

# Renewal rate for every season with a known next season (used in Figure 1)
season_summary <- acct %>%
  filter(season_year != 2023) %>%
  group_by(season_year) %>%
  summarise(holders = n(), renewal_rate = mean(renewed), prior_win_pct = first(prior_win_pct), .groups = "drop")
print(season_summary)

# Modeling set: seasons with engagement data and a known outcome
m <- acct %>%
  filter(season_year %in% c(2019, 2021, 2022), !is.na(level), !is.na(psl)) %>%
  mutate(
    total_games  = kept + resold,
    show_rate    = if_else(kept > 0, scanned / kept, NA_real_),
    resale_share = if_else(total_games > 0, resold / total_games, NA_real_),
    markup       = if_else(resale_cost > 0, resale_rev / resale_cost, NA_real_),
    season       = factor(season_year),
    attendance   = factor(case_when(
      kept == 0        ~ "Used no games",
      show_rate < 0.50 ~ "Under 50%",
      show_rate < 0.75 ~ "50-74%",
      show_rate < 1    ~ "75-99%",
      TRUE             ~ "Every game"),
      levels = c("Every game", "75-99%", "50-74%", "Under 50%", "Used no games")),
    resale = factor(case_when(
      is.na(resale_share) | resale_share == 0 ~ "None",
      resale_share <= 0.25 ~ "1-25%",
      resale_share <= 0.50 ~ "26-50%",
      TRUE                 ~ "Over 50%"),
      levels = c("None", "1-25%", "26-50%", "Over 50%")),
    resale_profit = factor(case_when(
      is.na(markup)  ~ "Did not resell",
      markup < 1     ~ "Resold at a loss",
      TRUE           ~ "Resold at a profit"),
      levels = c("Did not resell", "Resold at a loss", "Resold at a profit")),
    seats_grp  = factor(cut(seats, c(0, 2, 4, 8, Inf), labels = c("1-2", "3-4", "5-8", "9+"))),
    level      = factor(level, levels = c("Field", "Lower", "Middle", "Upper")),
    level      = droplevels(level),
    psl        = factor(if_else(psl == 1, "PSL owner", "No PSL"), levels = c("PSL owner", "No PSL")),
    tenure     = factor(if_else(rookie == 1, "First-year", "Returning"), levels = c("Returning", "First-year")),
    seat_class = factor(seat_class))

cat("\nModeling rows:", nrow(m), " overall renewal:", round(mean(m$renewed), 3), "\n")
print(table(m$season, m$attendance))

# ---------------------------------------------------------------------------
# Step 3: DESCRIPTIVE RESULTS
# ---------------------------------------------------------------------------

# Figure 1: renewal rate by season, labeled with the record fans saw before renewing
f1 <- season_summary %>%
  mutate(label_season = paste0(season_year, if_else(season_year == 2019, "\n(renew for 2021)", "")),
         win_lab = paste0("Prior-season\nrecord\n", sprintf("%.3f", prior_win_pct)))
p1 <- ggplot(f1, aes(x = factor(season_year), y = renewal_rate)) +
  geom_col(width = 0.6, fill = "#2a78d6") +
  geom_text(aes(label = percent(renewal_rate, accuracy = 0.1)), vjust = -0.5, color = ink, fontface = "bold") +
  geom_text(aes(y = 0.05, label = win_lab), color = "white", size = 3.6, vjust = 0, lineheight = 0.9) +
  scale_y_continuous(labels = percent, limits = c(0, 1.05), expand = c(0, 0)) +
  scale_x_discrete(labels = c("2018 to 2019", "2019 to 2021", "2021 to 2022", "2022 to 2023")) +
  labs(title = "Renewal rate swings by season, and not in step with winning",
       subtitle = "Share of season ticket holders who renewed for the next season",
       x = NULL, y = "Renewal rate",
       caption = "Win % in the dataset is the record from the season before, i.e., the record fans knew when deciding to renew.\n2020 is excluded (pandemic), so 2019 holders are counted as renewed if they returned for 2021.") +
  theme_ret
save_fig(p1, "fig1_renewal_by_season.png")

# Figure 2: attendance vs renewal - pooled vs within each season (Simpson's paradox)
att_lvls <- c("Under 50%", "50-74%", "75-99%", "Every game")
att_season <- m %>% filter(attendance %in% att_lvls) %>%
  group_by(season, attendance) %>% summarise(rate = mean(renewed), n = n(), .groups = "drop")
att_pooled <- m %>% filter(attendance %in% att_lvls) %>%
  group_by(attendance) %>% summarise(rate = mean(renewed), n = n(), .groups = "drop") %>%
  mutate(season = "All seasons pooled")
att_plot <- bind_rows(att_season %>% mutate(season = as.character(season)), att_pooled) %>%
  mutate(attendance = factor(attendance, levels = att_lvls),
         season = factor(season, levels = c("2019", "2021", "2022", "All seasons pooled")))
p2 <- ggplot(att_plot, aes(attendance, rate, color = season, group = season, linetype = season)) +
  geom_line(linewidth = 1) + geom_point(size = 3) +
  geom_text(data = filter(att_plot, attendance == "Every game"),
            aes(label = season), hjust = -0.15, size = 3.3, show.legend = FALSE) +
  scale_color_manual(values = c(season_cols, "All seasons pooled" = ink)) +
  scale_linetype_manual(values = c("2019" = "solid", "2021" = "solid", "2022" = "solid", "All seasons pooled" = "22")) +
  scale_y_continuous(labels = percent) +
  scale_x_discrete(expand = expansion(add = c(0.3, 1.4))) +
  labs(title = "Pooled data says attending more lowers renewal. Each season says the opposite.",
       subtitle = "Renewal rate by share of kept games attended. The dashed pooled line slopes down;\nwithin 2019 and 2021 it slopes up, and 2022 is nearly flat at a very high level.",
       x = "Share of kept games attended (scanned)", y = "Renewal rate", color = NULL, linetype = NULL,
       caption = "2022 had both the lowest attendance and the highest renewal, which drags the pooled line down. Holders who resold every game are excluded here.") +
  theme_ret
save_fig(p2, "fig2_attendance_paradox.png", w = 9, h = 5.5)

# Figure 3: resale behavior vs renewal, by season
res_plot <- m %>% group_by(season, resale) %>% summarise(rate = mean(renewed), n = n(), .groups = "drop")
p3 <- ggplot(res_plot, aes(resale, rate, fill = season)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.72) +
  geom_text(aes(label = percent(rate, accuracy = 1)), position = position_dodge(width = 0.78),
            vjust = -0.4, size = 3, color = ink2) +
  scale_fill_manual(values = season_cols) +
  scale_y_continuous(labels = percent, limits = c(0, 1.05), expand = c(0, 0)) +
  labs(title = "The more games a holder resells, the less likely they renew",
       subtitle = "Renewal rate by share of the holder's games resold on the secondary market",
       x = "Share of games resold", y = "Renewal rate", fill = "Season") +
  theme_ret
save_fig(p3, "fig3_resale_vs_renewal.png")

# Figure 4: seat level x PSL
lvl_plot <- m %>% group_by(level, psl) %>% summarise(rate = mean(renewed), n = n(), .groups = "drop") %>%
  complete(level, psl)   # keeps an empty slot where a group does not exist
p4 <- ggplot(lvl_plot, aes(level, rate, fill = psl)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.72) +
  geom_text(aes(label = percent(rate, accuracy = 1)), position = position_dodge(width = 0.78),
            vjust = -0.4, size = 3.2, color = ink2, na.rm = TRUE) +
  scale_fill_manual(values = c("PSL owner" = "#2a78d6", "No PSL" = "#eb6834")) +
  scale_y_continuous(labels = percent, limits = c(0, 1.05), expand = c(0, 0)) +
  labs(title = "PSL owners renew about 15 points more than non-owners",
       subtitle = "Renewal rate by stadium level and personal seat license (PSL) ownership, 2019-2022 seasons",
       x = "Stadium level", y = "Renewal rate", fill = NULL,
       caption = "Every Middle-level season ticket holder owns a PSL, so there is no 'No PSL' bar there. Upper level without a PSL is the weakest group.") +
  theme_ret
save_fig(p4, "fig4_level_psl.png", w = 8.5)

# Figure 5: first-year vs returning holders
ten_plot <- m %>% group_by(season, tenure) %>% summarise(rate = mean(renewed), n = n(), .groups = "drop")
p5 <- ggplot(ten_plot, aes(season, rate, fill = tenure)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.72) +
  geom_text(aes(label = percent(rate, accuracy = 1)), position = position_dodge(width = 0.78),
            vjust = -0.4, size = 3.2, color = ink2) +
  scale_fill_manual(values = c("Returning" = "#2a78d6", "First-year" = "#eb6834")) +
  scale_y_continuous(labels = percent, limits = c(0, 1.05), expand = c(0, 0)) +
  scale_x_discrete(labels = c("2019 to 2021", "2021 to 2022", "2022 to 2023")) +
  labs(title = "First-year holders renew less than returning holders every season",
       x = NULL, y = "Renewal rate", fill = NULL) +
  theme_ret
save_fig(p5, "fig5_first_year.png")

# ---------------------------------------------------------------------------
# Step 4: INTERPRETATION MODEL - logistic regression
# ---------------------------------------------------------------------------
# 4a. The paradox in model form: attendance alone vs. attendance + season
glm_pooled <- glm(renewed ~ attendance, data = m, family = binomial)
glm_season <- glm(renewed ~ attendance + season, data = m, family = binomial)

# 4b. Full engagement model (season included as a control)
# (resale_profit tested separately below: it overlaps with resale share and adds nothing)
glm_full <- glm(renewed ~ attendance + resale + psl + level + seat_class +
                  seats_grp + tenure + season, data = m, family = binomial)
summary(glm_full)

or_table <- function(fit) {
  est <- coef(summary(fit))
  ci  <- confint.default(fit)[rownames(est), , drop = FALSE]
  data.frame(term = rownames(est), odds_ratio = exp(est[, 1]),
             lo = exp(ci[, 1]), hi = exp(ci[, 2]), p = est[, 4], row.names = NULL) %>%
    filter(term != "(Intercept)")
}
or_pooled <- or_table(glm_pooled); or_season <- or_table(glm_season); or_full <- or_table(glm_full)
print(or_pooled, digits = 3); print(or_season, digits = 3); print(or_full, digits = 3)

# Does resale PROFIT matter beyond how much is resold? (resellers only)
glm_profit <- glm(renewed ~ resale + resale_profit + season, data = filter(m, resale != "None"), family = binomial)
print(or_table(glm_profit), digits = 3)

# Predicted renewal for a typical holder, by attendance, at each season (for the write-up)
typical <- expand.grid(attendance = levels(m$attendance), season = levels(m$season),
                       resale = "None", psl = "PSL owner", level = "Field", seat_class = "GA",
                       seats_grp = "1-2", tenure = "Returning")
typical$p_renew <- predict(glm_full, typical, type = "response")
print(tidyr::pivot_wider(typical[, c("attendance", "season", "p_renew")], names_from = season, values_from = p_renew), digits = 3)
write.csv(or_full, file.path(out_dir, "odds_ratios_full_model.csv"), row.names = FALSE)

# Figure 6: odds ratios (forest plot)
pretty_term <- function(t) {
  t %>% sub("^attendance", "Attendance: ", .) %>% sub("^resale_profit", "Resale outcome: ", .) %>%
    sub("^resale", "Resale share: ", .) %>% sub("^pslNo PSL", "No PSL (vs PSL owner)", .) %>%
    sub("^level", "Level: ", .) %>% sub("^seat_class", "Seat class: ", .) %>%
    sub("^seats_grp", "Seats: ", .) %>% sub("^tenureFirst-year", "First-year holder", .) %>%
    sub("^season", "Season: ", .)
}
or_plot <- or_full %>% filter(!grepl("^season", term)) %>%
  mutate(label = pretty_term(term),
         direction = if_else(odds_ratio < 1, "Lower odds of renewing", "Higher odds of renewing"),
         label = factor(label, levels = rev(label)))
p6 <- ggplot(or_plot, aes(odds_ratio, label, color = direction)) +
  geom_vline(xintercept = 1, color = muted, linewidth = 0.4) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, linewidth = 0.8) +
  geom_point(size = 3) +
  scale_x_log10(breaks = c(0.25, 0.5, 0.75, 1, 1.5, 2, 3)) +
  scale_color_manual(values = c("Lower odds of renewing" = "#eb6834", "Higher odds of renewing" = "#2a78d6")) +
  labs(title = "What moves the odds of renewing, holding everything else equal",
       subtitle = "Odds ratios from logistic regression with season as a control.\nBelow 1 = less likely to renew. Lines show 95% confidence intervals.",
       x = "Odds ratio (log scale)", y = NULL, color = NULL,
       caption = "Reference groups: attended every game, resold none, PSL owner, Field level, Club seats, 1-2 seats, returning holder.") +
  theme_ret + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(color = grid_col, linewidth = 0.3))
save_fig(p6, "fig6_odds_ratios.png", w = 9, h = 6.5)

# ---------------------------------------------------------------------------
# Step 5: COMPARISON WITH THE CLASS MODEL
# Class random forest rebuilt as in CustomerRetention2.R (random 70/30 split, na.omit),
# then scored the same way as the new logistic model.
# ---------------------------------------------------------------------------
auc_fn <- function(y, p) {               # probability a random renewer outranks a random churner
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
metrics <- function(y, p, thr = 0.5) {
  pred <- as.integer(p >= thr)
  c(accuracy = mean(pred == y),
    no_info_rate = max(mean(y), 1 - mean(y)),
    churners_caught = sum(pred == 0 & y == 0) / sum(y == 0),
    balanced_acc = (sum(pred == 0 & y == 0) / sum(y == 0) + sum(pred == 1 & y == 1) / sum(y == 1)) / 2,
    auc = auc_fn(y, p))
}

# 5a. Class build
cls <- stm %>%
  mutate(season_acct_id = paste0(season_year, "_", acct_id)) %>%
  group_by(season_acct_id) %>%
  summarise(season_year = first(season_year), acct_id = first(acct_id),
            total_num_seats = sum(num_seats, na.rm = TRUE),
            Most_Frequent_Class = mode_chr(Class),
            Most_Frequent_Stadium_Classification = mode_chr(Classification),
            Most_Frequent_Stadium_Level = mode_chr(Stadium_Level),
            Most_Frequent_Stadium_Side = mode_chr(Stadium_Side),
            Most_Frequent_Field_View = mode_chr(Field_View),
            total_num_non_resale = sum(Non_Resale_Num_Games, na.rm = TRUE),
            total_num_non_resale_scanned = sum(Non_Resale_Scanned_Games, na.rm = TRUE),
            avg_resale_markup = if (all(is.na(Resale_Markup))) NA_real_ else mean(Resale_Markup, na.rm = TRUE),
            Win_Pct = first(Win_Pct), Playoff_Appearance = first(Playoff_Appearance),
            Playoff_Win = first(Playoff_Win), Hwin_Pct = first(Hwin_Pct), .groups = "drop") %>%
  left_join(acct %>% select(acct_id, season_year, renewed), by = c("acct_id", "season_year")) %>%
  filter(season_year != 2023) %>%
  mutate(across(starts_with("Most_Frequent"), as.factor), Retained = factor(renewed)) %>%
  na.omit()
cat("\nClass model rows after na.omit:", nrow(cls), " seasons kept:", paste(sort(unique(cls$season_year)), collapse = ", "), "\n")

set.seed(42)
idx <- sample(seq_len(nrow(cls)), 0.7 * nrow(cls))
cls_train <- cls[idx, ]; cls_test <- cls[-idx, ]
rf <- randomForest(Retained ~ total_num_seats + Most_Frequent_Class + Most_Frequent_Stadium_Classification +
                     Most_Frequent_Stadium_Level + Most_Frequent_Stadium_Side + Most_Frequent_Field_View +
                     total_num_non_resale + total_num_non_resale_scanned + avg_resale_markup +
                     Win_Pct + Playoff_Appearance + Playoff_Win + Hwin_Pct,
                   data = cls_train, ntree = 500, importance = TRUE)
rf_p <- predict(rf, cls_test, type = "prob")[, "1"]
rf_metrics <- metrics(as.integer(as.character(cls_test$Retained)), rf_p)

# 5b. New logistic model, same kind of random split
set.seed(42)
idx2 <- sample(seq_len(nrow(m)), 0.7 * nrow(m))
glm_tr <- glm(formula(glm_full), data = m[idx2, ], family = binomial)
glm_p  <- predict(glm_tr, m[-idx2, ], type = "response")
glm_metrics <- metrics(m$renewed[-idx2], glm_p)

comparison <- rbind(`Class random forest` = rf_metrics, `New logistic model` = glm_metrics)
print(round(comparison, 3))
write.csv(round(comparison, 3), file.path(out_dir, "model_comparison.csv"))

# What the random forest says matters (permutation importance)
print(round(importance(rf, type = 1), 1))
