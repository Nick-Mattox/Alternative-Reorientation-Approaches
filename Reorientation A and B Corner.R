library(tidyverse)
Reorient8_dat <- read.csv("/path/to/Reorientation Data.csv")

# Data Prep ---------------------------------------------------------------
CorrectT1 <- as.numeric(Reorient8_dat$Correct_Corner_T1)
CorrectT2 <- as.numeric(Reorient8_dat$Correct_Corner_T2)
CorrectT3 <- as.numeric(Reorient8_dat$Correct_Corner_T3)
CorrectT4 <- as.numeric(Reorient8_dat$Correct_Corner_T4)
CorrectT5 <- as.numeric(Reorient8_dat$Correct_Corner_T5)
CorrectT6 <- as.numeric(Reorient8_dat$Correct_Corner_T6)
CorrectT7 <- as.numeric(Reorient8_dat$Correct_Corner_T7)
CorrectT8 <- as.numeric(Reorient8_dat$Correct_Corner_T8)

DiagonalT1 <- as.numeric(Reorient8_dat$Diagonal_Corner_T1)
DiagonalT2 <- as.numeric(Reorient8_dat$Diagonal_Corner_T2)
DiagonalT3 <- as.numeric(Reorient8_dat$Diagonal_Corner_T3)
DiagonalT4 <- as.numeric(Reorient8_dat$Diagonal_Corner_T4)
DiagonalT5 <- as.numeric(Reorient8_dat$Diagonal_Corner_T5)
DiagonalT6 <- as.numeric(Reorient8_dat$Diagonal_Corner_T6)
DiagonalT7 <- as.numeric(Reorient8_dat$Diagonal_Corner_T7)
DiagonalT8 <- as.numeric(Reorient8_dat$Diagonal_Corner_T8)

NearT1 <- as.numeric(Reorient8_dat$Near_Corner_T1)
NearT2 <- as.numeric(Reorient8_dat$Near_Corner_T2)
NearT3 <- as.numeric(Reorient8_dat$Near_Corner_T4)
NearT4 <- as.numeric(Reorient8_dat$Near_Corner_T4)
NearT5 <- as.numeric(Reorient8_dat$Near_Corner_T5)
NearT6 <- as.numeric(Reorient8_dat$Near_Corner_T6)
NearT7 <- as.numeric(Reorient8_dat$Near_Corner_T7)
NearT8 <- as.numeric(Reorient8_dat$Near_Corner_T8)

FarT1 <- as.numeric(Reorient8_dat$Far_Corner_T1)
FarT2 <- as.numeric(Reorient8_dat$Far_Corner_T2)
FarT3 <- as.numeric(Reorient8_dat$Far_Corner_T3)
FarT4 <- as.numeric(Reorient8_dat$Far_Corner_T4)
FarT5 <- as.numeric(Reorient8_dat$Far_Corner_T5)
FarT6 <- as.numeric(Reorient8_dat$Far_Corner_T6)
FarT7 <- as.numeric(Reorient8_dat$Far_Corner_T7)
FarT8 <- as.numeric(Reorient8_dat$Far_Corner_T8)

GeoT1 <- as.numeric(Reorient8_dat$Geo_T1)
GeoT2 <- as.numeric(Reorient8_dat$Geo_T2)
GeoT3 <- as.numeric(Reorient8_dat$Geo_T4)
GeoT4 <- as.numeric(Reorient8_dat$Geo_T4)
GeoT5 <- as.numeric(Reorient8_dat$Geo_T5)
GeoT6 <- as.numeric(Reorient8_dat$Geo_T6)
GeoT7 <- as.numeric(Reorient8_dat$Geo_T7)
GeoT8 <- as.numeric(Reorient8_dat$Geo_T8)

FeatT1 <- as.numeric(Reorient8_dat$Feat_T1)
FeatT2 <- as.numeric(Reorient8_dat$Feat_T2)
FeatT3 <- as.numeric(Reorient8_dat$Feat_T3)
FeatT4 <- as.numeric(Reorient8_dat$Feat_T4)
FeatT5 <- as.numeric(Reorient8_dat$Feat_T5)
FeatT6 <- as.numeric(Reorient8_dat$Feat_T6)
FeatT7 <- as.numeric(Reorient8_dat$Feat_T7)
FeatT8 <- as.numeric(Reorient8_dat$Feat_T8)

Reorientation_Correct <- as.numeric(Reorient8_dat$Reorientation_Correct)
Reorientation_DI <- as.numeric(Reorient8_dat$Reorientation_DI)
Reorientation_IN <- as.numeric(Reorient8_dat$Reorientation_IN)
Reorientation_IF <- as.numeric(Reorient8_dat$Reorientation_IF)

Total_Trials <- as.numeric(Reorient8_dat$Reorientation_Total_Trials)
Trial_Split <- 4

# Reorientation Correct, by Corner A and Corner B Trials ---------------------------------------------------
# Corner A
Reorient8_dat$Corner_A_Correct <- rowSums(cbind(CorrectT1, CorrectT4, CorrectT6, CorrectT7), na.rm = TRUE)

#Make new variable for Corner A correct percent
Reorient8_dat$Corner_A_Correct_Percent <- (Reorient8_dat$Corner_A_Correct / Trial_Split) * 100 

# Corner B
Reorient8_dat$Corner_B_Correct <- rowSums(cbind(CorrectT2, CorrectT3, CorrectT5, CorrectT8), na.rm = TRUE)

#Make new variable for Corner B correct percent
Reorient8_dat$Corner_B_Correct_Percent <- (Reorient8_dat$Corner_B_Correct / Trial_Split) * 100 


# Diagonal Errors, by Corner A and Corner B Trials ---------------------------------------------------
# Corner A
Reorient8_dat$Corner_A_DI <- rowSums(cbind(DiagonalT1, DiagonalT4, DiagonalT6, DiagonalT7), na.rm = TRUE)

#Make new variable for Corner A Diagonal percent
Reorient8_dat$Corner_A_DI_Percent <- (Reorient8_dat$Corner_A_DI / Trial_Split) * 100 

# Corner B
Reorient8_dat$Corner_B_DI <- rowSums(cbind(DiagonalT2, DiagonalT3, DiagonalT5, DiagonalT8), na.rm = TRUE)

#Make new variable for Corner B Diagonal percent
Reorient8_dat$Corner_B_DI_Percent <- (Reorient8_dat$Corner_B_DI / Trial_Split) * 100 

# Near Errors, by Corner A and Corner B Trials ---------------------------------------------------
# Corner A
Reorient8_dat$Corner_A_N <- rowSums(cbind(NearT1, NearT4, NearT6, NearT7), na.rm = TRUE)

#Make new variable for Corner A Near percent
Reorient8_dat$Corner_A_N_Percent <- (Reorient8_dat$Corner_A_N / Trial_Split) * 100 

# Corner B
Reorient8_dat$Corner_B_N <- rowSums(cbind(NearT2, NearT3, NearT5, NearT8), na.rm = TRUE)

#Make new variable for Corner B Near percent
Reorient8_dat$Corner_B_N_Percent <- (Reorient8_dat$Corner_B_N / Trial_Split) * 100 

# Far Errors, by Corner A and Corner B Trials ---------------------------------------------------
# Corner A
Reorient8_dat$Corner_A_F <- rowSums(cbind(FarT1, FarT4, FarT6, FarT7), na.rm = TRUE)

#Make new variable for Corner A Far percent
Reorient8_dat$Corner_A_F_Percent <- (Reorient8_dat$Corner_A_F / Trial_Split) * 100 

# Corner B
Reorient8_dat$Corner_B_F <- rowSums(cbind(FarT2, FarT3, FarT5, FarT8), na.rm = TRUE)

#Make new variable for Corner B Far percent
Reorient8_dat$Corner_B_F_Percent <- (Reorient8_dat$Corner_B_F / Trial_Split) * 100 

# Geo Strategy, by Corner A and Corner B Trials ---------------------------------------------------
# Corner A
Reorient8_dat$Corner_A_Geo <- rowSums(cbind(GeoT1, GeoT4, GeoT6, GeoT7), na.rm = TRUE)

#Make new variable for Corner A Geo percent
Reorient8_dat$Corner_A_Geo_Percent <- (Reorient8_dat$Corner_A_Geo / Trial_Split) * 100 

# Corner B
Reorient8_dat$Corner_B_Geo <- rowSums(cbind(GeoT2, GeoT3, GeoT5, GeoT8), na.rm = TRUE)

#Make new variable for Corner B Geo percent
Reorient8_dat$Corner_B_Geo_Percent <- (Reorient8_dat$Corner_B_Geo / Trial_Split) * 100 

# Feat Strategy, by Corner A and Corner B Trials ---------------------------------------------------
# Corner A
Reorient8_dat$Corner_A_Feat <- rowSums(cbind(FeatT1, FeatT4, FeatT6, FeatT7), na.rm = TRUE)

#Make new variable for Corner A Feat percent
Reorient8_dat$Corner_A_Feat_Percent <- (Reorient8_dat$Corner_A_Feat / Trial_Split) * 100 

# Corner B
Reorient8_dat$Corner_B_Feat <- rowSums(cbind(FeatT2, FeatT3, FeatT5, FeatT8), na.rm = TRUE)

#Make new variable for Corner B Feat percent
Reorient8_dat$Corner_B_Feat_Percent <- (Reorient8_dat$Corner_B_Feat / Trial_Split) * 100 

# Export as csv file ---------------------------------------------------
write.csv(Reorient8_dat, file = "/path/to/Reorientation AB 8 Trials.csv", row.names = FALSE)
