library(ggplot2)
library(rstatix)
library(dplyr)
library(lsr)

Orient_12_dat <- read.csv("/path/to/Reorientation ABCD 12 Trials.csv")
Orient_12_dat_Complete <- subset(Orient_12_dat, Reorientation_Total_Trials = 8) # n = 82

# Descriptives for 12 Trial Data -------------------------------------------
Orient_12_summary_stats <- function(Orient_12_dat_Complete, variable) {
  stats <- Orient_12_dat_Complete %>%
    summarise(
      M = round(mean({{ variable }}, na.rm = TRUE), 2),
      SD = round(sd({{ variable }}, na.rm = TRUE), 2),
      Min = round(min({{ variable }}, na.rm = TRUE), 2),
      Max = round(max({{ variable }}, na.rm = TRUE), 2)
    )
  return(stats)
}

# Correct_Percent Responses
A_12_Correct_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_A_Correct_Percent)
A_12_Correct_Percent_M <- mean(Orient_12_dat_Complete$Corner_A_Correct_Percent, na.rm = TRUE) 
A_12_Correct_Percent_SD <- sd(Orient_12_dat_Complete$Corner_A_Correct_Percent, na.rm = TRUE) 
B_12_Correct_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_B_Correct_Percent)
B_12_Correct_Percent_M <- mean(Orient_12_dat_Complete$Corner_B_Correct_Percent, na.rm = TRUE) 
B_12_Correct_Percent_SD <- sd(Orient_12_dat_Complete$Corner_B_Correct_Percent, na.rm = TRUE) 
C_12_Correct_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_C_Correct_Percent)
C_12_Correct_Percent_M <- mean(Orient_12_dat_Complete$Corner_C_Correct_Percent, na.rm = TRUE) 
C_12_Correct_Percent_SD <- sd(Orient_12_dat_Complete$Corner_C_Correct_Percent, na.rm = TRUE) 
D_12_Correct_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_D_Correct_Percent)
D_12_Correct_Percent_M <- mean(Orient_12_dat_Complete$Corner_D_Correct_Percent, na.rm = TRUE) 
D_12_Correct_Percent_SD <- sd(Orient_12_dat_Complete$Corner_D_Correct_Percent, na.rm = TRUE) 

# Diagonal_Percent Errors 
A_12_DI <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_A_Diagonal_Percent)
A_12_DI_M <- mean(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, na.rm = TRUE) 
A_12_DI_SD <- sd(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, na.rm = TRUE) 
B_12_DI <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_B_Diagonal_Percent)
B_12_DI_M <- mean(Orient_12_dat_Complete$Corner_B_Diagonal_Percent, na.rm = TRUE) 
B_12_DI_SD <- sd(Orient_12_dat_Complete$Corner_B_Diagonal_Percent, na.rm = TRUE) 
C_12_DI <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_C_Diagonal_Percent)
C_12_DI_M <- mean(Orient_12_dat_Complete$Corner_C_Diagonal_Percent, na.rm = TRUE) 
C_12_DI_SD <- sd(Orient_12_dat_Complete$Corner_C_Diagonal_Percent, na.rm = TRUE) 
D_12_DI <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_D_Diagonal_Percent)
D_12_DI_M <- mean(Orient_12_dat_Complete$Corner_D_Diagonal_Percent, na.rm = TRUE) 
D_12_DI_SD <- sd(Orient_12_dat_Complete$Corner_D_Diagonal_Percent, na.rm = TRUE) 

# Near_Percent Errors 
A_12_N <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_A_Near_Percent)
A_12_N_M <- mean(Orient_12_dat_Complete$Corner_A_N, na.rm = TRUE) 
A_12_N_SD <- sd(Orient_12_dat_Complete$Corner_A_N, na.rm = TRUE) 
B_12_N <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_B_Near_Percent)
B_12_N_M <- mean(Orient_12_dat_Complete$Corner_B_N, na.rm = TRUE) 
B_12_N_SD <- sd(Orient_12_dat_Complete$Corner_B_N, na.rm = TRUE) 
C_12_N <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_C_Near_Percent)
C_12_N_M <- mean(Orient_12_dat_Complete$Corner_C_N, na.rm = TRUE) 
C_12_N_SD <- sd(Orient_12_dat_Complete$Corner_C_N, na.rm = TRUE) 
D_12_N <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_D_Near_Percent)
D_12_N_M <- mean(Orient_12_dat_Complete$Corner_D_N, na.rm = TRUE) 
D_12_N_SD <- sd(Orient_12_dat_Complete$Corner_D_N, na.rm = TRUE) 

# Far_Percent Errors 
A_12_F <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_A_Far_Percent)
A_12_F_M <- mean(Orient_12_dat_Complete$Corner_A_Far, na.rm = TRUE) 
A_12_F_SD <- sd(Orient_12_dat_Complete$Corner_A_F, na.rm = TRUE) 
B_12_F <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_B_Far_Percent)
B_12_F_M <- mean(Orient_12_dat_Complete$Corner_B_F, na.rm = TRUE) 
B_12_F_SD <- sd(Orient_12_dat_Complete$Corner_B_F, na.rm = TRUE) 
C_12_F <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_C_Far_Percent)
C_12_F_M <- mean(Orient_12_dat_Complete$Corner_C_F, na.rm = TRUE) 
C_12_F_SD <- sd(Orient_12_dat_Complete$Corner_C_F, na.rm = TRUE) 
D_12_F <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_D_Far_Percent)
D_12_F_M <- mean(Orient_12_dat_Complete$Corner_D_F, na.rm = TRUE) 
D_12_F_SD <- sd(Orient_12_dat_Complete$Corner_D_F, na.rm = TRUE) 

# Geo_Percent 
A_12_Geo_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_A_Geo_Percent)
A_12_Geo_Percent_M <- mean(Orient_12_dat_Complete$Corner_A_Geo_Percent, na.rm = TRUE) 
A_12_Geo_Percent_SD <- sd(Orient_12_dat_Complete$Corner_A_Geo_Percent, na.rm = TRUE) 
B_12_Geo_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_B_Geo_Percent)
B_12_Geo_Percent_M <- mean(Orient_12_dat_Complete$Corner_B_Geo_Percent, na.rm = TRUE) 
B_12_Geo_Percent_SD <- sd(Orient_12_dat_Complete$Corner_B_Geo_Percent, na.rm = TRUE) 
C_12_Geo_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_C_Geo_Percent)
C_12_Geo_Percent_M <- mean(Orient_12_dat_Complete$Corner_C_Geo_Percent, na.rm = TRUE) 
C_12_Geo_Percent_SD <- sd(Orient_12_dat_Complete$Corner_C_Geo_Percent, na.rm = TRUE) 
D_12_Geo_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_D_Geo_Percent)
D_12_Geo_Percent_M <- mean(Orient_12_dat_Complete$Corner_D_Geo_Percent, na.rm = TRUE) 
D_12_Geo_Percent_SD <- sd(Orient_12_dat_Complete$Corner_D_Geo_Percent, na.rm = TRUE) 

# Feat_Percent
A_12_Feat_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_A_Feat_Percent)
A_12_Feat_Percent_M <- mean(Orient_12_dat_Complete$Corner_A_Feat_Percent, na.rm = TRUE) 
A_12_Feat_Percent_SD <- sd(Orient_12_dat_Complete$Corner_A_Feat_Percent, na.rm = TRUE) 
B_12_Feat_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_B_Feat_Percent)
B_12_Feat_Percent_M <- mean(Orient_12_dat_Complete$Corner_B_Feat_Percent, na.rm = TRUE) 
B_12_Feat_Percent_SD <- sd(Orient_12_dat_Complete$Corner_B_Feat_Percent, na.rm = TRUE) 
C_12_Feat_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_C_Feat_Percent)
C_12_Feat_Percent_M <- mean(Orient_12_dat_Complete$Corner_C_Feat_Percent, na.rm = TRUE) 
C_12_Feat_Percent_SD <- sd(Orient_12_dat_Complete$Corner_C_Feat_Percent, na.rm = TRUE) 
D_12_Feat_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Corner_D_Feat_Percent)
D_12_Feat_Percent_M <- mean(Orient_12_dat_Complete$Corner_D_Feat_Percent, na.rm = TRUE) 
D_12_Feat_Percent_SD <- sd(Orient_12_dat_Complete$Corner_D_Feat_Percent, na.rm = TRUE) 

# Checking for Significant Differences ------------------------------------
# Keep in mind that Corners A and B have 4 trials each while Corners C and D only have 2 each 
# Correct_Percent Corners
AB_12_Correct_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Correct_Percent, Orient_12_dat_Complete$Corner_B_Correct_Percent) # not significant
AB_12_Correct_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Correct_Percent, Orient_12_dat_Complete$Corner_B_Correct_Percent)

AC_12_Correct_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Correct_Percent, Orient_12_dat_Complete$Corner_C_Correct_Percent) # significant, p < .001*** w/ large effect 
AC_12_Correct_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Correct_Percent, Orient_12_dat_Complete$Corner_C_Correct_Percent) 

AD_12_Correct_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Correct_Percent, Orient_12_dat_Complete$Corner_D_Correct_Percent) # significant, p < .001*** w/ large effect 
AD_12_Correct_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Correct_Percent, Orient_12_dat_Complete$Corner_D_Correct_Percent)

BC_12_Correct_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Correct_Percent, Orient_12_dat_Complete$Corner_C_Correct_Percent) # significant, p < .001*** w/ large effect 
BC_12_Correct_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Correct_Percent, Orient_12_dat_Complete$Corner_C_Correct_Percent) 

BD_12_Correct_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Correct_Percent, Orient_12_dat_Complete$Corner_D_Correct_Percent) # significant, p < .001*** w/ large effect 
BD_12_Correct_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Correct_Percent, Orient_12_dat_Complete$Corner_D_Correct_Percent)

CD_12_Correct_Percent_t <- t.test(Orient_12_dat_Complete$Corner_C_Correct_Percent, Orient_12_dat_Complete$Corner_D_Correct_Percent) # not significant
CD_12_Correct_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_C_Correct_Percent, Orient_12_dat_Complete$Corner_D_Correct_Percent)


# Diagonal_Percent Corners
AB_12_Diagonal_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, Orient_12_dat_Complete$Corner_B_Diagonal_Percent) # not significant
AB_12_Diagonal_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, Orient_12_dat_Complete$Corner_B_Diagonal_Percent)

AC_12_Diagonal_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, Orient_12_dat_Complete$Corner_C_Diagonal_Percent) # significant, p < .001*** w/ medium effect 
AC_12_Diagonal_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, Orient_12_dat_Complete$Corner_C_Diagonal_Percent)

AD_12_Diagonal_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, Orient_12_dat_Complete$Corner_D_Diagonal_Percent) # significant, p = 0.01* w/ small-to-medium effect 
AD_12_Diagonal_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, Orient_12_dat_Complete$Corner_D_Diagonal_Percent)

BC_12_Diagonal_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Diagonal_Percent, Orient_12_dat_Complete$Corner_C_Diagonal_Percent) # significant, p < .001*** w/ large effect 
BC_12_Diagonal_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Diagonal_Percent, Orient_12_dat_Complete$Corner_C_Diagonal_Percent)

BD_12_Diagonal_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Diagonal_Percent, Orient_12_dat_Complete$Corner_D_Diagonal_Percent) # significant, p < .001*** w/ medium effect 
BD_12_Diagonal_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Diagonal_Percent, Orient_12_dat_Complete$Corner_D_Diagonal_Percent)

CD_12_Diagonal_Percent_t <- t.test(Orient_12_dat_Complete$Corner_C_Diagonal_Percent, Orient_12_dat_Complete$Corner_D_Diagonal_Percent) # not significant
CD_12_Diagonal_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_C_Diagonal_Percent, Orient_12_dat_Complete$Corner_D_Diagonal_Percent)

# Near_Percent Corners
AB_12_Near_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Near_Percent, Orient_12_dat_Complete$Corner_B_Near_Percent) # not significant
AB_12_Near_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Near_Percent, Orient_12_dat_Complete$Corner_B_Near_Percent)

AC_12_Near_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Near_Percent, Orient_12_dat_Complete$Corner_C_Near_Percent) # significant, p < .001*** w/ large effect 
AC_12_Near_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Near_Percent, Orient_12_dat_Complete$Corner_C_Near_Percent)

AD_12_Near_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Near_Percent, Orient_12_dat_Complete$Corner_D_Near_Percent) # significant, p < .001*** w/ large effect 
AD_12_Near_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Near_Percent, Orient_12_dat_Complete$Corner_D_Near_Percent)

BC_12_Near_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Near_Percent, Orient_12_dat_Complete$Corner_C_Near_Percent) # significant, p < .001*** w/ large effect 
BC_12_Near_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Near_Percent, Orient_12_dat_Complete$Corner_C_Near_Percent)

BD_12_Near_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Near_Percent, Orient_12_dat_Complete$Corner_D_Near_Percent) # significant, p < .001*** w/ large effect 
BD_12_Near_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Near_Percent, Orient_12_dat_Complete$Corner_D_Near_Percent)

CD_12_Near_Percent_t <- t.test(Orient_12_dat_Complete$Corner_C_Near_Percent, Orient_12_dat_Complete$Corner_D_Near_Percent) # not significant
CD_12_Near_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_C_Near_Percent, Orient_12_dat_Complete$Corner_D_Near_Percent)

# Far_Percent Corners
AB_12_Far_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Far_Percent, Orient_12_dat_Complete$Corner_B_Far_Percent) # not significant
AB_12_Far_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Far_Percent, Orient_12_dat_Complete$Corner_B_Far_Percent)

AC_12_Far_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Far_Percent, Orient_12_dat_Complete$Corner_C_Far_Percent) # not significant
AC_12_Far_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Far_Percent, Orient_12_dat_Complete$Corner_C_Far_Percent)

AD_12_Far_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Far_Percent, Orient_12_dat_Complete$Corner_D_Far_Percent) # significant, p = 0.027 w/ small-to-medium effect 
AD_12_Far_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Far_Percent, Orient_12_dat_Complete$Corner_D_Far_Percent)

BC_12_Far_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Far_Percent, Orient_12_dat_Complete$Corner_C_Far_Percent) # not significant
BC_12_Far_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Far_Percent, Orient_12_dat_Complete$Corner_C_Far_Percent)

BD_12_Far_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Far_Percent, Orient_12_dat_Complete$Corner_D_Far_Percent) # significant, p = 0.014 w/ small-to-medium effect 
BD_12_Far_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Far_Percent, Orient_12_dat_Complete$Corner_D_Far_Percent)

CD_12_Far_Percent_t <- t.test(Orient_12_dat_Complete$Corner_C_Far_Percent, Orient_12_dat_Complete$Corner_D_Far_Percent) # not significant 
CD_12_Far_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_C_Far_Percent, Orient_12_dat_Complete$Corner_D_Far_Percent)

# Geo_Percent
AB_12_Geo_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Geo_Percent, Orient_12_dat_Complete$Corner_B_Geo_Percent) # significant, p < .001*** w/ medium effect 
AB_12_Geo_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Geo_Percent, Orient_12_dat_Complete$Corner_B_Geo_Percent)

AC_12_Geo_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Geo_Percent, Orient_12_dat_Complete$Corner_C_Geo_Percent) # not significant
AC_12_Geo_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Geo_Percent, Orient_12_dat_Complete$Corner_C_Geo_Percent)

AD_12_Geo_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Geo_Percent, Orient_12_dat_Complete$Corner_D_Geo_Percent) # not significant
AD_12_Geo_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Geo_Percent, Orient_12_dat_Complete$Corner_D_Geo_Percent)

BC_12_Geo_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Geo_Percent, Orient_12_dat_Complete$Corner_C_Geo_Percent) # significant, p < .001*** w/ large effect 
BC_12_Geo_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Geo_Percent, Orient_12_dat_Complete$Corner_C_Geo_Percent)

BD_12_Geo_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Geo_Percent, Orient_12_dat_Complete$Corner_D_Geo_Percent) # significant, p < .001*** w/ large effect 
BD_12_Geo_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Geo_Percent, Orient_12_dat_Complete$Corner_D_Geo_Percent)

CD_12_Geo_Percent_t <- t.test(Orient_12_dat_Complete$Corner_C_Geo_Percent, Orient_12_dat_Complete$Corner_D_Geo_Percent) # not significant
CD_12_Geo_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_C_Geo_Percent, Orient_12_dat_Complete$Corner_D_Geo_Percent)

# Feat_Percent
AB_12_Feat_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Feat_Percent, Orient_12_dat_Complete$Corner_B_Feat_Percent) # significant, p = .01 w/ medium effect 
AB_12_Feat_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Feat_Percent, Orient_12_dat_Complete$Corner_B_Feat_Percent)

AC_12_Feat_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Feat_Percent, Orient_12_dat_Complete$Corner_C_Feat_Percent) # not significant
AC_12_Feat_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Feat_Percent, Orient_12_dat_Complete$Corner_C_Feat_Percent)

AD_12_Feat_Percent_t <- t.test(Orient_12_dat_Complete$Corner_A_Feat_Percent, Orient_12_dat_Complete$Corner_D_Feat_Percent) # not significant
AD_12_Feat_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_A_Feat_Percent, Orient_12_dat_Complete$Corner_D_Feat_Percent)

BC_12_Feat_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Feat_Percent, Orient_12_dat_Complete$Corner_C_Feat_Percent) # significant, p = .01 w/ small-to-medium effect 
BC_12_Feat_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Feat_Percent, Orient_12_dat_Complete$Corner_C_Feat_Percent)

BD_12_Feat_Percent_t <- t.test(Orient_12_dat_Complete$Corner_B_Feat_Percent, Orient_12_dat_Complete$Corner_D_Feat_Percent) # significant, p = .00 w/ small-to-medium effect 
BD_12_Feat_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_B_Feat_Percent, Orient_12_dat_Complete$Corner_D_Feat_Percent)

CD_12_Feat_Percent_t <- t.test(Orient_12_dat_Complete$Corner_C_Feat_Percent, Orient_12_dat_Complete$Corner_D_Feat_Percent) # not significant
CD_12_Feat_Percent_D <- cohensD(Orient_12_dat_Complete$Corner_C_Feat_Percent, Orient_12_dat_Complete$Corner_D_Feat_Percent)

# Comparing Based on Walls ------------------------------------------------
# Correct_Percent Responses
Red_12_Correct_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Red_Correct_Percent)
Red_12_Correct_Percent_M <- mean(Orient_12_dat_Complete$Red_Correct_Percent, na.rm = TRUE) 
Red_12_Correct_Percent_SD <- sd(Orient_12_dat_Complete$Red_Correct_Percent, na.rm = TRUE) 
B_12_Correct_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, White_Correct_Percent)
B_12_Correct_Percent_M <- mean(Orient_12_dat_Complete$White_Correct_Percent, na.rm = TRUE) 
B_12_Correct_Percent_SD <- sd(Orient_12_dat_Complete$White_Correct_Percent, na.rm = TRUE) 

# Diagonal_Percent Errors 
Red_12_DI <- Orient_12_summary_stats(Orient_12_dat_Complete, Red_Diagonal_Percent)
Red_12_DI_M <- mean(Orient_12_dat_Complete$Red_Diagonal_Percent, na.rm = TRUE) 
Red_12_DI_SD <- sd(Orient_12_dat_Complete$Red_Diagonal_Percent, na.rm = TRUE) 
B_12_DI <- Orient_12_summary_stats(Orient_12_dat_Complete, White_Diagonal_Percent)
B_12_DI_M <- mean(Orient_12_dat_Complete$White_Diagonal_Percent, na.rm = TRUE) 
B_12_DI_SD <- sd(Orient_12_dat_Complete$White_Diagonal_Percent, na.rm = TRUE) 

# Near_Percent Errors 
Red_12_N <- Orient_12_summary_stats(Orient_12_dat_Complete, Red_Near_Percent)
Red_12_N_M <- mean(Orient_12_dat_Complete$Red_N, na.rm = TRUE) 
Red_12_N_SD <- sd(Orient_12_dat_Complete$Red_N, na.rm = TRUE) 
B_12_N <- Orient_12_summary_stats(Orient_12_dat_Complete, White_Near_Percent)
B_12_N_M <- mean(Orient_12_dat_Complete$White_N, na.rm = TRUE) 
B_12_N_SD <- sd(Orient_12_dat_Complete$White_N, na.rm = TRUE) 

# Far_Percent Errors 
Red_12_F <- Orient_12_summary_stats(Orient_12_dat_Complete, Red_Far_Percent)
Red_12_F_M <- mean(Orient_12_dat_Complete$Red_F, na.rm = TRUE) 
Red_12_F_SD <- sd(Orient_12_dat_Complete$Red_F, na.rm = TRUE) 
B_12_F <- Orient_12_summary_stats(Orient_12_dat_Complete, White_Far_Percent)
B_12_F_M <- mean(Orient_12_dat_Complete$White_F, na.rm = TRUE) 
B_12_F_SD <- sd(Orient_12_dat_Complete$White_F, na.rm = TRUE) 

# Geo_Percentmetric 
Red_12_Geo_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Red_Geo_Percent)
Red_12_Geo_Percent_M <- mean(Orient_12_dat_Complete$Red_Geo_Percent, na.rm = TRUE) 
Red_12_Geo_Percent_SD <- sd(Orient_12_dat_Complete$Red_Geo_Percent, na.rm = TRUE) 
B_12_Geo_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, White_Geo_Percent)
B_12_Geo_Percent_M <- mean(Orient_12_dat_Complete$White_Geo_Percent, na.rm = TRUE) 
B_12_Geo_Percent_SD <- sd(Orient_12_dat_Complete$White_Geo_Percent, na.rm = TRUE) 

# Feat_Percentural
Red_12_Feat_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, Red_Feat_Percent)
Red_12_Feat_Percent_M <- mean(Orient_12_dat_Complete$Red_Feat_Percent, na.rm = TRUE) 
Red_12_Feat_Percent_SD <- sd(Orient_12_dat_Complete$Red_Feat_Percent, na.rm = TRUE) 
B_12_Feat_Percent <- Orient_12_summary_stats(Orient_12_dat_Complete, White_Feat_Percent)
B_12_Feat_Percent_M <- mean(Orient_12_dat_Complete$White_Feat_Percent, na.rm = TRUE) 
B_12_Feat_Percent_SD <- sd(Orient_12_dat_Complete$White_Feat_Percent, na.rm = TRUE) 

# Checking for Significant Differences ------------------------------------
# Keep in mind their are 8 red trials and 4 white trials

# Correct_Percent Corners
Red_White_12_Correct_Percent_t <- t.test(Orient_12_dat_Complete$Red_Correct_Percent, Orient_12_dat_Complete$White_Correct_Percent) # not significant 
Red_White_12_Correct_Percent_D <- cohensD(Orient_12_dat_Complete$Red_Correct_Percent, Orient_12_dat_Complete$White_Correct_Percent)

# Diagonal_Percent Corners
Red_White_12_DI_t <- t.test(Orient_12_dat_Complete$Red_Diagonal_Percent, Orient_12_dat_Complete$White_Diagonal_Percent) # not significant 
Red_White_12_DI_D <- cohensD(Orient_12_dat_Complete$Red_Diagonal_Percent, Orient_12_dat_Complete$White_Diagonal_Percent)

# Near_Percent Corners
Red_White_12_N_t <- t.test(Orient_12_dat_Complete$Red_Near_Percent, Orient_12_dat_Complete$White_Near_Percent) # not significant 
Red_White_12_N_D <- cohensD(Orient_12_dat_Complete$Red_Near_Percent, Orient_12_dat_Complete$White_Near_Percent)

# Far_Percent Corners
Red_White_12_F_t <- t.test(Orient_12_dat_Complete$Red_Far_Percent, Orient_12_dat_Complete$White_Far_Percent) # not significant 
Red_White_12_F_D <- cohensD(Orient_12_dat_Complete$Red_Far_Percent, Orient_12_dat_Complete$White_Far_Percent)

# Geo_Percent 
Red_White_12_Geo_Percent_t <- t.test(Orient_12_dat_Complete$Red_Geo_Percent, Orient_12_dat_Complete$White_Geo_Percent) # significant, p < .001*** w/ medium-to-large effect 
Red_White_12_Geo_Percent_D <- cohensD(Orient_12_dat_Complete$Red_Geo_Percent, Orient_12_dat_Complete$White_Geo_Percent)

# Feat_Percentural 
Red_White_12_Feat_Percent_t <- t.test(Orient_12_dat_Complete$Red_Feat_Percent, Orient_12_dat_Complete$White_Feat_Percent) # significant, p < .001*** w/ large effect 
Red_White_12_Feat_Percent_D <- cohensD(Orient_12_dat_Complete$Red_Feat_Percent, Orient_12_dat_Complete$White_Feat_Percent)

# Plotting Correct_Percent Corner A vs Corner B -----------------------------------
AB_12_Correct_Percent_dat <- data.frame(
  AB_12_Correct_Percent = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Correct_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_B_Correct_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Correct_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_B_Correct_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_12_Correct_Percent_dat, aes(x = AB_12_Correct_Percent, y = Mean, fill = AB_12_Correct_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and B", y = "Mean Correct_Percent Responses", 
       title = "Mean Correct_Percent Responses for Corner A and B, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Diagonal_Percent Corner A vs Corner B -----------------------------------
AB_12_DI_dat <- data.frame(
  AB_12_DI = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_B_Diagonal_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_B_Diagonal_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_12_DI_dat, aes(x = AB_12_DI, y = Mean, fill = AB_12_DI)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and B", y = "Mean DI Errors", 
       title = "Mean Diagonal_Percent Errors for Corner A and B, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Near_Percent Corner A vs Corner B -----------------------------------
AB_12_N_dat <- data.frame(
  AB_12_N = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Near_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_B_Near_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Near_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_B_Near_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_12_N_dat, aes(x = AB_12_N, y = Mean, fill = AB_12_N)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and B", y = "Mean N Errors", 
       title = "Mean Near_Percent Errors for Corner A and B, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Far_Percent Corner A vs Corner B -----------------------------------
AB_12_F_dat <- data.frame(
  AB_12_F = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Far_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_B_Far_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Far_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_B_Far_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_12_F_dat, aes(x = AB_12_F, y = Mean, fill = AB_12_F)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and B", y = "Mean Far_Percent Errors", 
       title = "Mean Far_Percent Errors for Corner A and B, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Geo_Percent Corner A vs Corner B -----------------------------------
AB_12_Geo_Percent_dat <- data.frame(
  AB_12_Geo_Percent = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Geo_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_B_Geo_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Geo_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_B_Geo_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_12_Geo_Percent_dat, aes(x = AB_12_Geo_Percent, y = Mean, fill = AB_12_Geo_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and B", y = "Mean Geo_Percentmetric Responses", 
       title = "Mean Geo_Percentmetric Responses for Corner A and B, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Feat_Percent Corner A vs Corner B -----------------------------------
AB_12_Feat_Percent_dat <- data.frame(
  AB_12_Feat_Percent = c("Corner A", "Corner B"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Feat_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_B_Feat_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Feat_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_B_Feat_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AB_12_Feat_Percent_dat, aes(x = AB_12_Feat_Percent, y = Mean, fill = AB_12_Feat_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and B", y = "Mean Landmark Responses", 
       title = "Mean Landmark Responses for Corner A and B, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Correct_Percent Corner A vs Corner C -----------------------------------
AC_12_Correct_Percent_dat <- data.frame(
  AC_12_Correct_Percent = c("Corner A", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Correct_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Correct_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Correct_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Correct_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AC_12_Correct_Percent_dat, aes(x = AC_12_Correct_Percent, y = Mean, fill = AC_12_Correct_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and C", y = "Mean Correct_Percent Responses", 
       title = "Mean Correct_Percent Responses for Corner A and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Diagonal_Percent Corner A vs Corner C -----------------------------------
AC_12_DI_dat <- data.frame(
  AC_12_DI = c("Corner A", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Diagonal_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Diagonal_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AC_12_DI_dat, aes(x = AC_12_DI, y = Mean, fill = AC_12_DI)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and C", y = "Mean DI Errors", 
       title = "Mean Diagonal_Percent Errors for Corner A and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Near_Percent Corner A vs Corner C -----------------------------------
AC_12_N_dat <- data.frame(
  AC_12_N = c("Corner A", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Near_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Near_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Near_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Near_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AC_12_N_dat, aes(x = AC_12_N, y = Mean, fill = AC_12_N)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and C", y = "Mean N Errors", 
       title = "Mean Near_Percent Errors for Corner A and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Far_Percent Corner A vs Corner C -----------------------------------
AC_12_F_dat <- data.frame(
  AC_12_F = c("Corner A", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Far_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Far_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Far_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Far_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AC_12_F_dat, aes(x = AC_12_F, y = Mean, fill = AC_12_F)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and C", y = "Mean Far_Percent Errors", 
       title = "Mean Far_Percent Errors for Corner A and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Geo_Percent Corner A vs Corner C -----------------------------------
AC_12_Geo_Percent_dat <- data.frame(
  AC_12_Geo_Percent = c("Corner A", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Geo_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Geo_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Geo_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Geo_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AC_12_Geo_Percent_dat, aes(x = AC_12_Geo_Percent, y = Mean, fill = AC_12_Geo_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and C", y = "Mean Geo_Percentmetric Responses", 
       title = "Mean Geo_Percentmetric Responses for Corner A and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Feat_Percent Corner A vs Corner C -----------------------------------
AC_12_Feat_Percent_dat <- data.frame(
  AC_12_Feat_Percent = c("Corner A", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Feat_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Feat_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Feat_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Feat_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AC_12_Feat_Percent_dat, aes(x = AC_12_Feat_Percent, y = Mean, fill = AC_12_Feat_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and C", y = "Mean Landmark Responses", 
       title = "Mean Landmark Responses for Corner A and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Correct_Percent Corner A vs Corner D -----------------------------------
AD_12_Correct_Percent_dat <- data.frame(
  AD_12_Correct_Percent = c("Corner A", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Correct_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Correct_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Correct_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Correct_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AD_12_Correct_Percent_dat, aes(x = AD_12_Correct_Percent, y = Mean, fill = AD_12_Correct_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and D", y = "Mean Correct_Percent Responses", 
       title = "Mean Correct_Percent Responses for Corner A and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Diagonal_Percent Corner A vs Corner D -----------------------------------
AD_12_DI_dat <- data.frame(
  AD_12_DI = c("Corner A", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Diagonal_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Diagonal_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Diagonal_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AD_12_DI_dat, aes(x = AD_12_DI, y = Mean, fill = AD_12_DI)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and D", y = "Mean DI Errors", 
       title = "Mean Diagonal_Percent Errors for Corner A and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Near_Percent Corner A vs Corner D -----------------------------------
AD_12_N_dat <- data.frame(
  AD_12_N = c("Corner A", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Near_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Near_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Near_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Near_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AD_12_N_dat, aes(x = AD_12_N, y = Mean, fill = AD_12_N)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and D", y = "Mean N Errors", 
       title = "Mean Near_Percent Errors for Corner A and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Far_Percent Corner A vs Corner D -----------------------------------
AD_12_F_dat <- data.frame(
  AD_12_F = c("Corner A", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Far_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Far_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Far_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Far_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AD_12_F_dat, aes(x = AD_12_F, y = Mean, fill = AD_12_F)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and D", y = "Mean Far_Percent Errors", 
       title = "Mean Far_Percent Errors for Corner A and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Geo_Percent Corner A vs Corner D -----------------------------------
AD_12_Geo_Percent_dat <- data.frame(
  AD_12_Geo_Percent = c("Corner A", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Geo_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Geo_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Geo_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Geo_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AD_12_Geo_Percent_dat, aes(x = AD_12_Geo_Percent, y = Mean, fill = AD_12_Geo_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and D", y = "Mean Geo_Percentmetric Responses", 
       title = "Mean Geo_Percentmetric Responses for Corner A and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Feat_Percent Corner A vs Corner D -----------------------------------
AD_12_Feat_Percent_dat <- data.frame(
  AD_12_Feat_Percent = c("Corner A", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_A_Feat_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Feat_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_A_Feat_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Feat_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(AD_12_Feat_Percent_dat, aes(x = AD_12_Feat_Percent, y = Mean, fill = AD_12_Feat_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, A and D", y = "Mean Landmark Responses", 
       title = "Mean Landmark Responses for Corner A and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Correct_Percent Corner B vs Corner C -----------------------------------
BC_12_Correct_Percent_dat <- data.frame(
  BC_12_Correct_Percent = c("Corner B", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_B_Correct_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Correct_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_B_Correct_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Correct_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(BC_12_Correct_Percent_dat, aes(x = BC_12_Correct_Percent, y = Mean, fill = BC_12_Correct_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, B and C", y = "Mean Correct_Percent Responses", 
       title = "Mean Correct_Percent Responses for Corner B and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Diagonal_Percent Corner B vs Corner C -----------------------------------
BC_12_DI_dat <- data.frame(
  BC_12_DI = c("Corner B", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_B_Diagonal_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Diagonal_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_B_Diagonal_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Diagonal_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(BC_12_DI_dat, aes(x = BC_12_DI, y = Mean, fill = BC_12_DI)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, B and C", y = "Mean DI Errors", 
       title = "Mean Diagonal_Percent Errors for Corner B and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Near_Percent Corner B vs Corner C -----------------------------------
BC_12_N_dat <- data.frame(
  BC_12_N = c("Corner B", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_B_Near_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Near_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_B_Near_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Near_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(BC_12_N_dat, aes(x = BC_12_N, y = Mean, fill = BC_12_N)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, B and C", y = "Mean N Errors", 
       title = "Mean Near_Percent Errors for Corner B and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Far_Percent Corner B vs Corner C -----------------------------------
BC_12_F_dat <- data.frame(
  BC_12_F = c("Corner B", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_B_Far_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Far_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_B_Far_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Far_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(BC_12_F_dat, aes(x = BC_12_F, y = Mean, fill = BC_12_F)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, B and C", y = "Mean Far_Percent Errors", 
       title = "Mean Far_Percent Errors for Corner B and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Geo_Percent Corner B vs Corner C -----------------------------------
BC_12_Geo_Percent_dat <- data.frame(
  BC_12_Geo_Percent = c("Corner B", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_B_Geo_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Geo_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_B_Geo_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Geo_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(BC_12_Geo_Percent_dat, aes(x = BC_12_Geo_Percent, y = Mean, fill = BC_12_Geo_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, B and C", y = "Mean Geo_Percentmetric Responses", 
       title = "Mean Geo_Percentmetric Responses for Corner B and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Feat_Percent Corner B vs Corner C -----------------------------------
BC_12_Feat_Percent_dat <- data.frame(
  BC_12_Feat_Percent = c("Corner B", "Corner C"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_B_Feat_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_C_Feat_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_B_Feat_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_C_Feat_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(BC_12_Feat_Percent_dat, aes(x = BC_12_Feat_Percent, y = Mean, fill = BC_12_Feat_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, B and C", y = "Mean Landmark Responses", 
       title = "Mean Landmark Responses for Corner B and C, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Correct_Percent Corner C vs Corner D -----------------------------------
CD_12_Correct_Percent_dat <- data.frame(
  CD_12_Correct_Percent = c("Corner C", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_C_Correct_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Correct_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_C_Correct_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Correct_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(CD_12_Correct_Percent_dat, aes(x = CD_12_Correct_Percent, y = Mean, fill = CD_12_Correct_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, C and D", y = "Mean Correct_Percent Responses", 
       title = "Mean Correct_Percent Responses for Corner C and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Diagonal_Percent Corner C vs Corner D -----------------------------------
CD_12_DI_dat <- data.frame(
  CD_12_DI = c("Corner C", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_C_Diagonal_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Diagonal_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_C_Diagonal_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Diagonal_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(CD_12_DI_dat, aes(x = CD_12_DI, y = Mean, fill = CD_12_DI)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, C and D", y = "Mean DI Errors", 
       title = "Mean Diagonal_Percent Errors for Corner C and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Near_Percent Corner C vs Corner D -----------------------------------
CD_12_N_dat <- data.frame(
  CD_12_N = c("Corner C", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_C_Near_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Near_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_C_Near_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Near_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(CD_12_N_dat, aes(x = CD_12_N, y = Mean, fill = CD_12_N)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, C and D", y = "Mean N Errors", 
       title = "Mean Near_Percent Errors for Corner C and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Far_Percent Corner C vs Corner D -----------------------------------
CD_12_F_dat <- data.frame(
  CD_12_F = c("Corner C", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_C_Far_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Far_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_C_Far_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Far_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(CD_12_F_dat, aes(x = CD_12_F, y = Mean, fill = CD_12_F)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, C and D", y = "Mean Far_Percent Errors", 
       title = "Mean Far_Percent Errors for Corner C and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Geo_Percent Corner C vs Corner D -----------------------------------
CD_12_Geo_Percent_dat <- data.frame(
  CD_12_Geo_Percent = c("Corner C", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_C_Geo_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Geo_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_C_Geo_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Geo_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(CD_12_Geo_Percent_dat, aes(x = CD_12_Geo_Percent, y = Mean, fill = CD_12_Geo_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, C and D", y = "Mean Geo_Percentmetric Responses", 
       title = "Mean Geo_Percentmetric Responses for Corner C and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")

# Plotting Feat_Percent Corner C vs Corner D -----------------------------------
CD_12_Feat_Percent_dat <- data.frame(
  CD_12_Feat_Percent = c("Corner C", "Corner D"),
  Mean = c(mean(Orient_12_dat_Complete$Corner_C_Feat_Percent, na.rm = TRUE), 
           mean(Orient_12_dat_Complete$Corner_D_Feat_Percent, na.rm = TRUE)),
  SD = c(sd(Orient_12_dat_Complete$Corner_C_Feat_Percent, na.rm = TRUE), 
         sd(Orient_12_dat_Complete$Corner_D_Feat_Percent, na.rm = TRUE))
)

# Create the bar graph with error bars
ggplot(CD_12_Feat_Percent_dat, aes(x = CD_12_Feat_Percent, y = Mean, fill = CD_12_Feat_Percent)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, color = "black") +
  labs(x = "12 Trials, C and D", y = "Mean Landmark Responses", 
       title = "Mean Landmark Responses for Corner C and D, 12 Trials") +
  theme_minimal() +
  theme(legend.position = "none")


