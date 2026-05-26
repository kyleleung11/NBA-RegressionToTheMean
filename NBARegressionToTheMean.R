# importing libraries
library(dplyr)
library(ggplot2)
library(lme4)
# dataset link: https://www.kaggle.com/datasets/mexwell/nba-shots
# dataset containing all shots from 2004 NBA season
nba_2004 <- read.csv("/Users/24kylel/Downloads/NBA_2004_Shots.csv")
colnames(nba_2004)

# dataset containing all shots from 2024 NBA season
nba_2024 <- read.csv("/Users/24kylel/Downloads/NBA_2024_Shots.csv")
colnames(nba_2024)

# keep player id, player name, position, shot made/missed, team name, shot type
cleaned_nba_2004 <- nba_2004[, c(4, 5, 6, 8, 14, 16)]
# keep player id, player name, position, shot made/missed, team name, shot type
cleaned_nba_2024 <- nba_2024[, c(4, 5, 6, 8, 14, 16)]

# filter to only keep 3 point field goal attempts
nba_2004_threes <- cleaned_nba_2004 |>
  filter(SHOT_TYPE == "3PT Field Goal")
dim(nba_2004_threes)
View(nba_2024_threes)
# filter to only keep 3 point field goal attempts
nba_2024_threes <- cleaned_nba_2024 |>
  filter(SHOT_TYPE == "3PT Field Goal")
dim(nba_2024_threes)
# create summary only showing player id, player name, # of attempts, and 3 point %
summary_2004 <- nba_2004_threes |>
  dplyr::group_by(PLAYER_ID, PLAYER_NAME) |>
  dplyr::summarize(attempts = n(), three_pt_percent = mean(SHOT_MADE)) |>
  dplyr::arrange(desc(three_pt_percent))
summary_2004
dim(summary_2004)
# create summary only showing player id, player name, # of attempts, and 3 point %
summary_2024 <- nba_2024_threes |>
  dplyr::group_by(PLAYER_ID, PLAYER_NAME) |>
  dplyr::summarize(attempts = n(), three_pt_percent = mean(SHOT_MADE)) |>
  dplyr::arrange(desc(three_pt_percent))
head(summary_2024)
dim(summary_2024)
# create LMER model
fit_shooter_2004 <- lme4::lmer(SHOT_MADE ~ (1 | PLAYER_ID), data = nba_2004_threes)
summary(fit_shooter_2004)

# create LMER model
fit_shooter_2024 <- lme4::lmer(SHOT_MADE ~ (1 | PLAYER_ID), data = nba_2024_threes)
summary(fit_shooter_2024)

# extract signal variance, noise variance, and population mean
var_shooter2004 <- as.data.frame(lme4::VarCorr(fit_shooter_2004))
var_signal2004 <- var_shooter2004$vcov[1]
var_signal2004
var_noise2004 <- var_shooter2004$vcov[2]
var_noise2004
mean_pop2004 <- mean(summary_2004$three_pt_percent)
mean_pop2004
# calculate population standard deviation(in true talent)
sd_truetalent_2004 <- sqrt(var_signal2004)
sd_truetalent_2004

# extract signal variance, noise variance, and population mean
var_shooter2024 <- as.data.frame(lme4::VarCorr(fit_shooter_2024))
var_signal2024 <- var_shooter2024$vcov[1]
var_signal2024
var_noise2024 <- var_shooter2024$vcov[2]
var_noise2024
mean_pop2024 <- mean(summary_2024$three_pt_percent)
mean_pop2024
# calculate population standard deviation(in true talent)
sd_truetalent_2024 <- sqrt(var_signal2024)
sd_truetalent_2024

# regression to the mean on 2004 season
shooter_summary_regressed2004 <- summary_2004 |>
  dplyr::mutate(shooting_pct_regressed = ((attempts / var_noise2004) * three_pt_percent + (1 / var_signal2004) * mean_pop2004) / (( attempts / var_noise2004) + (1 / var_signal2004)),
                residual = three_pt_percent - shooting_pct_regressed)
mean(shooter_summary_regressed2004$shooting_pct_regressed)
arranged_shooter_summary2004 <- shooter_summary_regressed2004 |>
  dplyr::arrange(desc(shooting_pct_regressed)) |>
  head(10)
arranged_shooter_summary2004
residuals_2004_descend <- shooter_summary_regressed2004 |>
  dplyr::arrange(desc(residual)) |>
  head(10)
residuals_2004_descend
residuals_2004_ascend <- shooter_summary_regressed2004 |>
  dplyr::arrange((residual)) |>
  head(10)
residuals_2004_ascend

# plot of estimated true talent vs. observed performance, with bigger points meaning more attempts
ggplot(shooter_summary_regressed2004, aes(x = three_pt_percent, y = shooting_pct_regressed, size = attempts)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  labs(title = "3PT Percentage Regressed to the Mean in 2004", x = "Observed 3PT%", 
       y = "Regressed 3PT%", size = "3PA")

# regression to the mean on 2024 season
shooter_summary_regressed2024 <- summary_2024 |>
  dplyr::mutate(shooting_pct_regressed = ((attempts / var_noise2024) * three_pt_percent + (1 / var_signal2024) * mean_pop2024) / (( attempts / var_noise2024) + (1 / var_signal2024)),
                residual = three_pt_percent - shooting_pct_regressed)
mean(shooter_summary_regressed2024$shooting_pct_regressed)
arranged_shooter_summary2024 <- shooter_summary_regressed2024 |>
  dplyr::arrange(desc(shooting_pct_regressed)) |>
  head(10)
arranged_shooter_summary2024
residuals_2024_descend <- shooter_summary_regressed2024 |>
  dplyr::arrange(desc(residual)) |>
  head(10)
residuals_2024_descend
residuals_2024_ascend <- shooter_summary_regressed2024 |>
  dplyr::arrange((residual)) |>
  head(10)
residuals_2024_ascend

# plot of estimated true talent vs. observed performance, with bigger points meaning more attempts
ggplot(shooter_summary_regressed2024, aes(x = three_pt_percent, y = shooting_pct_regressed, size = attempts)) +
  geom_point(color = "red", alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") + ylim(0.24, 0.40) + 
  labs(title = "3PT Percentage Regressed to the Mean in 2024", x = "Observed 3PT%", 
       y = "Regressed 3PT%", size = "3PA")

# combining 2004 and 2024 data
combined <- rbind(shooter_summary_regressed2004 |> mutate(season = 2004),
  shooter_summary_regressed2024 |> mutate(season = 2024))

# plot of estimated true talent vs. observed performance with both 2004 and 2024 season
ggplot(combined, aes(x = three_pt_percent,
                     y = shooting_pct_regressed,
                     color = factor(season),
                     size = attempts)) +
  geom_point(alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) + 
  scale_color_manual(values = c("blue", "red")) + 
  labs(
    title = "3PT Percentage Regressed to the Mean in 2004 and 2024",
    x = "Observed 3PT%",
    y = "Regressed 3PT%",
    color = "Season",
    size = "3PA") + theme(plot.title = element_text(size = 12))

nba_2004_bigs <- nba_2004_threes |>
  filter(POSITION == "PF" | POSITION =="C")
summary_2004_bigs <- nba_2004_bigs |>
  dplyr::group_by(PLAYER_ID, PLAYER_NAME) |>
  dplyr::summarize(attempts = n(), three_pt_percent = mean(SHOT_MADE)) |>
  dplyr::arrange(desc(three_pt_percent))
fit_bigs_2004 <- lme4::lmer(SHOT_MADE ~ (1 | PLAYER_ID), data = nba_2004_bigs)
var_shooter2004bigs <- as.data.frame(lme4::VarCorr(fit_bigs_2004))
var_signal2004bigs <- var_shooter2004bigs$vcov[1]
var_signal2004bigs

var_noise2004bigs <- var_shooter2004bigs$vcov[2]
var_noise2004bigs
mean_pop2004bigs <- mean(summary_2004_bigs$three_pt_percent)
mean_pop2004bigs
# calculate population standard deviation(in true talent)
sd_truetalent_2004bigs <- sqrt(var_signal2004bigs)
sd_truetalent_2004bigs
bigs_summary_regressed2004 <- summary_2004_bigs |>
  dplyr::mutate(shooting_pct_regressed = ((attempts / var_noise2004bigs) * three_pt_percent + (1 / var_signal2004bigs) * mean_pop2004bigs) / (( attempts / var_noise2004bigs) + (1 / var_signal2004bigs)),
                residual = three_pt_percent - shooting_pct_regressed)
ggplot(bigs_summary_regressed2004, aes(x = three_pt_percent, y = shooting_pct_regressed, size = attempts)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  labs(title = "Bigs 3PT Percentage Regressed to the Mean in 2004", x = "Observed 3PT%", 
       y = "Regressed 3PT%", size = "3PA")



nba_2024_bigs <- nba_2024_threes |>
  filter(POSITION == "PF" | POSITION =="C")
summary_2024_bigs <- nba_2024_bigs |>
  dplyr::group_by(PLAYER_ID, PLAYER_NAME) |>
  dplyr::summarize(attempts = n(), three_pt_percent = mean(SHOT_MADE)) |>
  dplyr::arrange(desc(three_pt_percent))
fit_bigs_2024 <- lme4::lmer(SHOT_MADE ~ (1 | PLAYER_ID), data = nba_2024_bigs)
var_shooter2024bigs <- as.data.frame(lme4::VarCorr(fit_bigs_2024))
var_signal2024bigs <- var_shooter2024bigs$vcov[1]
var_signal2024bigs
var_noise2024bigs <- var_shooter2024bigs$vcov[2]
var_noise2024bigs
mean_pop2024bigs <- mean(summary_2024_bigs$three_pt_percent)
mean_pop2024bigs
# calculate population standard deviation(in true talent)
sd_truetalent_2024bigs <- sqrt(var_signal2024bigs)
sd_truetalent_2024bigs
bigs_summary_regressed2024 <- summary_2024_bigs |>
  dplyr::mutate(shooting_pct_regressed = ((attempts / var_noise2024bigs) * three_pt_percent + (1 / var_signal2024bigs) * mean_pop2024bigs) / (( attempts / var_noise2024bigs) + (1 / var_signal2024bigs)),
                residual = three_pt_percent - shooting_pct_regressed)
ggplot(bigs_summary_regressed2024, aes(x = three_pt_percent, y = shooting_pct_regressed, size = attempts)) +
  geom_point(color = "red", alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") + ylim(0.15, 0.37) + 
  labs(title = "Bigs 3PT Percentage Regressed to the Mean in 2024", x = "Observed 3PT%", 
       y = "Regressed 3PT%", size = "3PA")
