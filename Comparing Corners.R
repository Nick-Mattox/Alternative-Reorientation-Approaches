library(ggplot2)
library(rstatix)
library(dplyr)
library(lsr)

Orient_8_dat <- read.csv("/path/to/Reorientation AB 8 Trials.csv")
Orient_12_dat <- read.csv("/path/to/Reorientation ABCD 12 Trials.csv")

# Descriptives for 8 Trial Data -------------------------------------------
Orient_8_summary_stats <- function(Orient_8_dat, variable) {
  stats <- Orient_8_dat %>%
    summarise(
      M = round(mean({{ variable }}, na.rm = TRUE), 2),
      SD = round(sd({{ variable }}, na.rm = TRUE), 2),
      Min = round(min({{ variable }}, na.rm = TRUE), 2),
      Max = round(max({{ variable }}, na.rm = TRUE), 2)
    )
  return(stats)
}

# Correct Responses
A_8_Correct <- Orient_8_summary_stats(Orient_8_dat, Corner_A_Correct)
A_8_Correct_M <- mean(Orient_8_dat$Corner_A_Correct, na.rm = TRUE) 
A_8_Correct_SD <- sd(Orient_8_dat$Corner_A_Correct, na.rm = TRUE) 
B_8_Correct <- Orient_8_summary_stats(Orient_8_dat, Corner_B_Correct)
B_8_Correct_M <- mean(Orient_8_dat$Corner_B_Correct, na.rm = TRUE) 
B_8_Correct_SD <- sd(Orient_8_dat$Corner_B_Correct, na.rm = TRUE) 

# Diagonal Errors 
A_8_DI <- Orient_8_summary_stats(Orient_8_dat, Corner_A_DI)
A_8_DI_M <- mean(Orient_8_dat$Corner_A_DI, na.rm = TRUE) 
A_8_DI_SD <- sd(Orient_8_dat$Corner_A_DI, na.rm = TRUE) 
B_8_DI <- Orient_8_summary_stats(Orient_8_dat, Corner_B_DI)
B_8_DI_M <- mean(Orient_8_dat$Corner_B_DI, na.rm = TRUE) 
B_8_DI_SD <- sd(Orient_8_dat$Corner_B_DI, na.rm = TRUE) 

# Near Errors 
A_8_N <- Orient_8_summary_stats(Orient_8_dat, Corner_A_N)
A_8_N_M <- mean(Orient_8_dat$Corner_A_N, na.rm = TRUE) 
A_8_N_SD <- sd(Orient_8_dat$Corner_A_N, na.rm = TRUE) 
B_8_N <- Orient_8_summary_stats(Orient_8_dat, Corner_B_N)
B_8_N_M <- mean(Orient_8_dat$Corner_B_N, na.rm = TRUE) 
B_8_N_SD <- sd(Orient_8_dat$Corner_B_N, na.rm = TRUE) 

# Far Errors 
A_8_F <- Orient_8_summary_stats(Orient_8_dat, Corner_A_F)
A_8_F_M <- mean(Orient_8_dat$Corner_A_F, na.rm = TRUE) 
A_8_F_SD <- sd(Orient_8_dat$Corner_A_F, na.rm = TRUE) 
B_8_F <- Orient_8_summary_stats(Orient_8_dat, Corner_B_F)
B_8_F_M <- mean(Orient_8_dat$Corner_B_F, na.rm = TRUE) 
B_8_F_SD <- sd(Orient_8_dat$Corner_B_F, na.rm = TRUE) 

# Geometric 
A_8_Geo <- Orient_8_summary_stats(Orient_8_dat, Corner_A_Geo)
A_8_Geo_M <- mean(Orient_8_dat$Corner_A_Geo, na.rm = TRUE) 
A_8_Geo_SD <- sd(Orient_8_dat$Corner_A_Geo, na.rm = TRUE) 
B_8_Geo <- Orient_8_summary_stats(Orient_8_dat, Corner_B_Geo)
B_8_Geo_M <- mean(Orient_8_dat$Corner_B_Geo, na.rm = TRUE) 
B_8_Geo_SD <- sd(Orient_8_dat$Corner_B_Geo, na.rm = TRUE) 

# Featural
A_8_Feat <- Orient_8_summary_stats(Orient_8_dat, Corner_A_Feat)
A_8_Feat_M <- mean(Orient_8_dat$Corner_A_Feat, na.rm = TRUE) 
A_8_Feat_SD <- sd(Orient_8_dat$Corner_A_Feat, na.rm = TRUE) 
B_8_Feat <- Orient_8_summary_stats(Orient_8_dat, Corner_B_Feat)
B_8_Feat_M <- mean(Orient_8_dat$Corner_B_Feat, na.rm = TRUE) 
B_8_Feat_SD <- sd(Orient_8_dat$Corner_B_Feat, na.rm = TRUE) 

# Checking for Significant Differences ------------------------------------
# Correct Corners
AB_8_Correct_t <- t.test(Orient_8_dat$Corner_A_Correct, Orient_8_dat$Corner_B_Correct) # not significant
AB_8_Correct_D <- cohensD(Orient_8_dat$Corner_A_Correct, Orient_8_dat$Corner_B_Correct)

# Diagonal Corners
AB_8_DI_t <- t.test(Orient_8_dat$Corner_A_DI, Orient_8_dat$Corner_B_DI) # not significant
AB_8_DI_D <- cohensD(Orient_8_dat$Corner_A_DI, Orient_8_dat$Corner_B_DI)

# Near Corners
AB_8_N_t <- t.test(Orient_8_dat$Corner_A_N, Orient_8_dat$Corner_B_N) # not significant
AB_8_N_D <- cohensD(Orient_8_dat$Corner_A_N, Orient_8_dat$Corner_B_N)

# Far Corners
AB_8_F_t <- t.test(Orient_8_dat$Corner_A_F, Orient_8_dat$Corner_B_F) # not significant
AB_8_F_D <- cohensD(Orient_8_dat$Corner_A_F, Orient_8_dat$Corner_B_F)

# Geometric Corners
AB_8_Geo_t <- t.test(Orient_8_dat$Corner_A_Geo, Orient_8_dat$Corner_B_Geo) # not significant
AB_8_Geo_D <- cohensD(Orient_8_dat$Corner_A_Geo, Orient_8_dat$Corner_B_Geo)

# Featural Corners
AB_8_Feat_t <- t.test(Orient_8_dat$Corner_A_Feat, Orient_8_dat$Corner_B_Feat) # not significant
AB_8_Feat_D <- cohensD(Orient_8_dat$Corner_A_Feat, Orient_8_dat$Corner_B_Feat)


# Plotting Correct Corner A vs Corner B -----------------------------------
AB_8_Correct_dat <- data.frame(
  AB_8_Correct = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_8_dat$Corner_A_Correct, na.rm = TRUE), 
           mean(Orient_8_dat$Corner_B_Correct, na.rm = TRUE)),
  SD = c(sd(Orient_8_dat$Corner_A_Correct, na.rm = TRUE), 
         sd(Orient_8_dat$Corner_B_Correct, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_8_Correct_dat, aes(x = AB_8_Correct, y = Mean, fill = AB_8_Correct)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "8 Trials, A and B", y = "Mean Correct Responses", 
       title = "Mean Correct Responses for Corner A and B, 8 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Diagonal Corner A vs Corner B -----------------------------------
AB_8_DI_dat <- data.frame(
  AB_8_DI = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_8_dat$Corner_A_DI, na.rm = TRUE), 
           mean(Orient_8_dat$Corner_B_DI, na.rm = TRUE)),
  SD = c(sd(Orient_8_dat$Corner_A_DI, na.rm = TRUE), 
         sd(Orient_8_dat$Corner_B_DI, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_8_DI_dat, aes(x = AB_8_DI, y = Mean, fill = AB_8_DI)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "8 Trials, A and B", y = "Mean DI Errors", 
       title = "Mean Diagonal Errors for Corner A and B, 8 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Near Corner A vs Corner B -----------------------------------
AB_8_N_dat <- data.frame(
  AB_8_N = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_8_dat$Corner_A_N, na.rm = TRUE), 
           mean(Orient_8_dat$Corner_B_N, na.rm = TRUE)),
  SD = c(sd(Orient_8_dat$Corner_A_N, na.rm = TRUE), 
         sd(Orient_8_dat$Corner_B_N, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_8_N_dat, aes(x = AB_8_N, y = Mean, fill = AB_8_N)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "8 Trials, A and B", y = "Mean N Errors", 
       title = "Mean Near Errors for Corner A and B, 8 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Far Corner A vs Corner B -----------------------------------
AB_8_F_dat <- data.frame(
  AB_8_F = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_8_dat$Corner_A_F, na.rm = TRUE), 
           mean(Orient_8_dat$Corner_B_F, na.rm = TRUE)),
  SD = c(sd(Orient_8_dat$Corner_A_F, na.rm = TRUE), 
         sd(Orient_8_dat$Corner_B_F, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_8_F_dat, aes(x = AB_8_F, y = Mean, fill = AB_8_F)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "8 Trials, A and B", y = "Mean Far Errors", 
       title = "Mean Far Errors for Corner A and B, 8 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Geo Corner A vs Corner B -----------------------------------
AB_8_Geo_dat <- data.frame(
  AB_8_Geo = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_8_dat$Corner_A_Geo, na.rm = TRUE), 
           mean(Orient_8_dat$Corner_B_Geo, na.rm = TRUE)),
  SD = c(sd(Orient_8_dat$Corner_A_Geo, na.rm = TRUE), 
         sd(Orient_8_dat$Corner_B_Geo, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_8_Geo_dat, aes(x = AB_8_Geo, y = Mean, fill = AB_8_Geo)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "8 Trials, A and B", y = "Mean Geometric Responses", 
       title = "Mean Geometric Responses for Corner A and B, 8 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Feat Corner A vs Corner B -----------------------------------
AB_8_Feat_dat <- data.frame(
  AB_8_Feat = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_8_dat$Corner_A_Feat, na.rm = TRUE), 
           mean(Orient_8_dat$Corner_B_Feat, na.rm = TRUE)),
  SD = c(sd(Orient_8_dat$Corner_A_Feat, na.rm = TRUE), 
         sd(Orient_8_dat$Corner_B_Feat, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_8_Feat_dat, aes(x = AB_8_Feat, y = Mean, fill = AB_8_Feat)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "8 Trials, A and B", y = "Mean Landmark Responses", 
       title = "Mean Landmark Responses for Corner A and B, 8 Trials") +
  theme_minimal() +
  theme(legend.position = "none")