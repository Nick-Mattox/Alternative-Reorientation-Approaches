library(dplyr)

Orient_12_dat <- read.csv("/path/to/Reorientation Scores 12 Trials.csv")

# Making Geo variable for each trial 
Orient_12_dat <- Orient_12_dat %>%
  mutate(
    Geo_T1 = Correct_Corner_T1 + Diagonal_Corner_T1,
    Geo_T2 = Correct_Corner_T2 + Diagonal_Corner_T2,
    Geo_T3 = Correct_Corner_T3 + Diagonal_Corner_T3,
    Geo_T4 = Correct_Corner_T4 + Diagonal_Corner_T4,
    Geo_T5 = Correct_Corner_T5 + Diagonal_Corner_T5,
    Geo_T6 = Correct_Corner_T6 + Diagonal_Corner_T6,
    Geo_T7 = Correct_Corner_T7 + Diagonal_Corner_T7,
    Geo_T8 = Correct_Corner_T8 + Diagonal_Corner_T8,
    Geo_T9 = Correct_Corner_T9 + Diagonal_Corner_T9,
    Geo_T10 = Correct_Corner_T10 + Diagonal_Corner_T10,
    Geo_T11 = Correct_Corner_T11 + Diagonal_Corner_T11,
    Geo_T12 = Correct_Corner_T12 + Diagonal_Corner_T12
  )

# Making Featural variable for each trial 
Orient_12_dat <- Orient_12_dat %>%
  mutate(
    Feat_T1 = Correct_Corner_T1 + Near_Corner_T1,
    Feat_T2 = Correct_Corner_T2 + Near_Corner_T2,
    Feat_T3 = Correct_Corner_T3 + Near_Corner_T3,
    Feat_T4 = Correct_Corner_T4 + Near_Corner_T4,
    Feat_T5 = Correct_Corner_T5 + Near_Corner_T5,
    Feat_T6 = Correct_Corner_T6 + Near_Corner_T6,
    Feat_T7 = Correct_Corner_T7 + Near_Corner_T7,
    Feat_T8 = Correct_Corner_T8 + Near_Corner_T8,
    Feat_T9 = Correct_Corner_T9 + Near_Corner_T9,
    Feat_T10 = Correct_Corner_T10 + Near_Corner_T10,
    Feat_T11 = Correct_Corner_T11 + Near_Corner_T11,
    Feat_T12 = Correct_Corner_T12 + Near_Corner_T12
  )

# Organize those columns 
trial_12_cols <- lapply(1:12, function(i) {
  c(paste0("Correct_Corner_T", i), 
    paste0("Diagonal_Corner_T", i), 
    paste0("Near_Corner_T", i), 
    paste0("Far_Corner_T", i), 
    paste0("Geo_T", i),
    paste0("Feat_T", i))
}) %>% unlist()

# Filter out any columns that don't exist in the dataset (safety check)
existing_trial_12_cols <- trial_12_cols[trial_12_cols %in% names(Orient_12_dat)]

# Get non-trial columns
non_trial_12_cols <- setdiff(names(Orient_12_dat), trial_12_cols)

# Reorder columns
Orient_12_dat <- Orient_12_dat %>%
  select(all_of(non_trial_12_cols), all_of(existing_trial_12_cols))

# Save the reordered data to a new CSV file
write.csv(Orient_12_dat, file = "/path/to/Reorientation 12 Trial Data.csv", row.names = FALSE)