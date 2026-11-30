############################################################
## INTER-OBSERVER VARIABILITY
## Common bottlenose dolphins (Tursiops truncatus)
##
## Residual observer variability following consensus
## discussions
##
## 1. Individual bone scores: descriptive statistics
## 2. Cumulative flipper scores: descriptive statistics
##    and Friedman test
############################################################

rm(list = ls())

############################################################
## 1. PACKAGES
############################################################

packages <- c("readxl", "dplyr", "tidyr")

missing_packages <- packages[
  !packages %in% installed.packages()[, "Package"]
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

library(readxl)
library(dplyr)
library(tidyr)

############################################################
## 2. FILE PATHS
############################################################

input_dir <- paste0(
  "C:/Users/ehanninger/OneDrive - Massey University/",
  "Desktop/Bottlenose dolphin manuscript"
)

output_dir <- file.path(
  input_dir,
  "FINAL_FRIEDMAN_ANALYSIS"
)

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

############################################################
## 3. IMPORT AND PREPARE DATA
############################################################

dat <- read_excel(
  file.path(input_dir, "evi.data.xlsx")
)

dat <- dat %>%
  mutate(
    score = as.numeric(score),
    obs = factor(obs),
    Location = factor(Location),
    ID = factor(ID)
  ) %>%
  filter(!is.na(score)) %>%
  droplevels()

############################################################
## 4. SEPARATE INDIVIDUAL AND CUMULATIVE SCORES
############################################################

# Locations 1–16: individual bone scores

dat_bones <- dat %>%
  filter(Location != "17") %>%
  droplevels()

# Location 17: cumulative flipper scores

dat_total <- dat %>%
  filter(Location == "17") %>%
  droplevels()

# Check for duplicate observations

stopifnot(
  !anyDuplicated(
    dat_bones[, c("ID", "Location", "obs")]
  )
)

stopifnot(
  !anyDuplicated(
    dat_total[, c("ID", "obs")]
  )
)

############################################################
## 5. VERIFY CUMULATIVE FLIPPER SCORES
############################################################

calculated_totals <- dat_bones %>%
  group_by(ID, obs) %>%
  summarise(
    n_bones = n(),
    calculated_score = sum(score),
    .groups = "drop"
  )

total_check <- dat_total %>%
  select(ID, obs, recorded_score = score) %>%
  full_join(
    calculated_totals,
    by = c("ID", "obs")
  ) %>%
  mutate(
    difference = recorded_score - calculated_score
  )

stopifnot(
  all(!is.na(total_check$difference)),
  all(total_check$difference == 0),
  all(total_check$n_bones == 16)
)

############################################################
## 6. INDIVIDUAL BONE SCORE DISCREPANCIES
############################################################

# For every anatomical scoring site within each dolphin,
# calculate the difference between the highest and lowest
# scores assigned by observers.

bone_discrepancies <- dat_bones %>%
  group_by(ID, Location) %>%
  summarise(
    n_observers = n_distinct(obs),
    lowest_score = min(score),
    highest_score = max(score),
    discrepancy = highest_score - lowest_score,
    .groups = "drop"
  ) %>%
  filter(n_observers >= 2)

############################################################
## 7. FREQUENCY OF INDIVIDUAL BONE SCORE DISCREPANCIES
############################################################

bone_frequency <- bone_discrepancies %>%
  count(discrepancy) %>%
  mutate(
    percentage = 100 * n / sum(n)
  )

print(bone_frequency)

############################################################
## 8. OVERALL INDIVIDUAL BONE SCORE DISCREPANCIES
############################################################

bone_summary <- bone_discrepancies %>%
  summarise(
    total_sites = n(),
    
    identical_scores =
      sum(discrepancy == 0),
    
    percentage_identical =
      100 * mean(discrepancy == 0),
    
    discrepancies_within_half_point =
      sum(discrepancy <= 0.5),
    
    percentage_within_half_point =
      100 * mean(discrepancy <= 0.5),
    
    mean_discrepancy = mean(discrepancy),
    
    median_discrepancy = median(discrepancy),
    
    sd_discrepancy = sd(discrepancy),
    
    maximum_discrepancy = max(discrepancy)
  )

print(bone_summary, width = Inf)

############################################################
## 9. CUMULATIVE FLIPPER SCORE DISCREPANCIES
############################################################

# For each dolphin, calculate the difference between
# the highest and lowest cumulative flipper scores
# assigned by observers.

total_discrepancies <- dat_total %>%
  group_by(ID) %>%
  summarise(
    n_observers = n_distinct(obs),
    lowest_cumulative_score = min(score),
    highest_cumulative_score = max(score),
    mean_cumulative_score = mean(score),
    discrepancy = max(score) - min(score),
    .groups = "drop"
  ) %>%
  filter(n_observers >= 2)

print(
  total_discrepancies,
  n = Inf,
  width = Inf
)

############################################################
## 10. OVERALL CUMULATIVE SCORE DISCREPANCIES
############################################################

total_summary <- total_discrepancies %>%
  summarise(
    n_dolphins = n(),
    
    identical_cumulative_scores =
      sum(discrepancy == 0),
    
    mean_discrepancy =
      mean(discrepancy),
    
    median_discrepancy =
      median(discrepancy),
    
    sd_discrepancy =
      sd(discrepancy),
    
    minimum_discrepancy =
      min(discrepancy),
    
    maximum_discrepancy =
      max(discrepancy)
  )

print(total_summary, width = Inf)

# Frequency of cumulative score discrepancies

total_frequency <- total_discrepancies %>%
  count(discrepancy) %>%
  mutate(
    percentage = 100 * n / sum(n)
  )

print(total_frequency, n = Inf)

############################################################
## 11. FRIEDMAN TEST
############################################################

# Response variable: cumulative flipper score
# Grouping variable: observer identity
# Blocking variable: dolphin identity
#
# The Friedman test compares the ranks of cumulative
# flipper scores assigned by observers within dolphins.
#
# Complete blocks are required for the Friedman test.

dat_total_complete <- dat_total %>%
  group_by(ID) %>%
  filter(
    n() == 3,
    n_distinct(obs) == 3
  ) %>%
  ungroup() %>%
  droplevels()

friedman_result <- friedman.test(
  score ~ obs | ID,
  data = dat_total_complete
)

print(friedman_result)

############################################################
## 12. SAVE ALL NUMERICAL RESULTS IN ONE TEXT FILE
############################################################

results_file <- file.path(
  output_dir,
  "ALL_STATISTICAL_RESULTS.txt"
)

capture.output({
  
  cat("INTER-OBSERVER VARIABILITY\n")
  cat("POST-CONSENSUS SCORING\n")
  
  cat("\n========================================\n")
  cat("DATASET STRUCTURE\n")
  cat("========================================\n\n")
  
  cat(
    "Number of dolphins:",
    n_distinct(dat_bones$ID),
    "\n"
  )
  
  cat(
    "Number of individual bone scores:",
    nrow(dat_bones),
    "\n"
  )
  
  cat(
    "Number of anatomical scoring sites:",
    nrow(bone_discrepancies),
    "\n"
  )
  
  cat(
    "Number of cumulative flipper scores:",
    nrow(dat_total),
    "\n"
  )
  
  cat("\n========================================\n")
  cat("INDIVIDUAL BONE SCORE DISCREPANCIES\n")
  cat("========================================\n\n")
  
  cat(
    "Discrepancy = highest minus lowest observer score\n\n"
  )
  
  print(bone_frequency, n = Inf, width = Inf)
  print(bone_summary, width = Inf)
  
  cat("\n========================================\n")
  cat("CUMULATIVE FLIPPER SCORE DISCREPANCIES\n")
  cat("========================================\n\n")
  
  cat(
    "Discrepancy = highest minus lowest cumulative score\n\n"
  )
  
  print(total_discrepancies, n = Inf, width = Inf)
  print(total_frequency, n = Inf, width = Inf)
  print(total_summary, width = Inf)
  
  cat("\n========================================\n")
  cat("FRIEDMAN TEST: CUMULATIVE FLIPPER SCORES\n")
  cat("========================================\n\n")
  
  cat(
    "Number of complete blocks:",
    n_distinct(dat_total_complete$ID),
    "\n\n"
  )
  
  print(friedman_result)
  
  cat("\n========================================\n")
  cat("SESSION INFORMATION\n")
  cat("========================================\n\n")
  
  print(sessionInfo())
  
}, file = results_file)

############################################################
## 13. SAVE ALL PLOTS IN ONE PDF
############################################################

# Base R plotting is used throughout.
# No previously created plot objects are required.

pdf(
  file.path(output_dir, "ALL_PLOTS.pdf"),
  width = 10,
  height = 7
)

# Individual bone score discrepancies

barplot(
  bone_frequency$percentage,
  names.arg = bone_frequency$discrepancy,
  xlab = "Difference between highest and lowest observer scores",
  ylab = "Percentage of anatomical scoring sites",
  main = "Individual bone score discrepancies",
  ylim = c(0, 100),
  col = "steelblue"
)

# Cumulative flipper score discrepancies

barplot(
  total_frequency$n,
  names.arg = total_frequency$discrepancy,
  xlab = "Difference between highest and lowest cumulative scores",
  ylab = "Number of dolphins",
  main = "Cumulative flipper score discrepancies",
  col = "steelblue"
)

# Cumulative flipper scores by observer

boxplot(
  score ~ obs,
  data = dat_total,
  xlab = "Observer",
  ylab = "Cumulative flipper score",
  main = "Cumulative flipper scores by observer",
  col = "lightblue"
)

# Individual dolphin cumulative scores across observers

plot(
  NA,
  xlim = c(1, 3),
  ylim = range(dat_total$score),
  xaxt = "n",
  xlab = "Observer",
  ylab = "Cumulative flipper score",
  main = "Cumulative scores assigned to individual dolphins"
)

axis(
  1,
  at = 1:3,
  labels = levels(dat_total$obs)
)

for (dolphin in unique(dat_total$ID)) {
  
  temp <- dat_total %>%
    filter(ID == dolphin) %>%
    arrange(obs)
  
  lines(
    as.integer(temp$obs),
    temp$score,
    type = "b",
    pch = 16,
    col = "grey40"
  )
}

dev.off()

############################################################
## 14. VERIFY SAVED FILES AND OPEN OUTPUT FOLDER
############################################################

print(
  file.info(
    list.files(output_dir, full.names = TRUE)
  )[, "size", drop = FALSE]
)

cat("\nAll results saved to:\n")
cat(output_dir, "\n")

shell.exec(normalizePath(output_dir))

############################################################
## END OF ANALYSIS
############################################################