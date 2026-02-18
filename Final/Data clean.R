# ============================================================================
# INFO 6105 Final Project - Part 1: Data Preparation
# Author: Ziao He
# ============================================================================

library(tidyverse)
library(car)

# Load data
survey_data <- read_csv("survey_results_public.csv")

# Select variables
data_work <- survey_data %>%
  select(ResponseId, ConvertedCompYearly, JobSat, YearsCode, EdLevel, 
         OrgSize, RemoteWork, Country)

# Convert data types
data_work <- data_work %>%
  mutate(
    YearsCode = suppressWarnings(as.numeric(YearsCode)),
    ConvertedCompYearly = suppressWarnings(as.numeric(ConvertedCompYearly)),
    JobSat = suppressWarnings(as.numeric(JobSat))
  )

# Create clean datasets for each analysis
data_analysis1 <- data_work %>%
  filter(!is.na(ConvertedCompYearly), !is.na(YearsCode), !is.na(EdLevel),
         ConvertedCompYearly > 1000, ConvertedCompYearly < 500000,
         YearsCode >= 0, YearsCode <= 50, EdLevel != "")

data_analysis2 <- data_work %>%
  filter(!is.na(JobSat), !is.na(OrgSize),
         JobSat >= 0, JobSat <= 10, OrgSize != "")

data_analysis3 <- data_work %>%
  filter(!is.na(JobSat), !is.na(OrgSize), !is.na(RemoteWork),
         JobSat >= 0, JobSat <= 10, OrgSize != "", RemoteWork != "")

# Simplify EdLevel
data_analysis1 <- data_analysis1 %>%
  mutate(
    EdLevel_Simple = case_when(
      grepl("Secondary|Primary|elementary", EdLevel, ignore.case = TRUE) ~ "HS or Less",
      grepl("Some college|Associate", EdLevel, ignore.case = TRUE) ~ "Some College",
      grepl("Bachelor", EdLevel, ignore.case = TRUE) ~ "Bachelor",
      grepl("Master|Professional|Ph.D|Ed.D|JD|MD", EdLevel, ignore.case = TRUE) ~ "Graduate",
      TRUE ~ "Other"
    ),
    EdLevel_Simple = factor(EdLevel_Simple, 
                            levels = c("HS or Less", "Some College", "Bachelor", "Graduate", "Other"))
  )

# Simplify OrgSize
simplify_orgsize <- function(data) {
  data %>%
    mutate(
      OrgSize_Simple = case_when(
        grepl("Just me|freelancer", OrgSize, ignore.case = TRUE) ~ "Freelance",
        grepl("2 to 9|10 to 19|20 to 99", OrgSize) ~ "Small (2-99)",
        grepl("100 to 499|500 to 999", OrgSize) ~ "Medium (100-999)",
        grepl("1,000|5,000|10,000", OrgSize) ~ "Large (1000+)",
        grepl("don't know", OrgSize, ignore.case = TRUE) ~ NA_character_,
        TRUE ~ NA_character_
      ),
      OrgSize_Simple = factor(OrgSize_Simple, 
                              levels = c("Freelance", "Small (2-99)", "Medium (100-999)", "Large (1000+)"))
    )
}

data_analysis2 <- simplify_orgsize(data_analysis2)
data_analysis3 <- simplify_orgsize(data_analysis3)

# Summary statistics
cat("\nSample sizes:\n")
cat("Analysis 1:", nrow(data_analysis1), "\n")
cat("Analysis 2:", nrow(data_analysis2), "\n")
cat("Analysis 3:", nrow(data_analysis3), "\n\n")

summary(data_analysis1 %>% select(ConvertedCompYearly, YearsCode))
table(data_analysis1$EdLevel_Simple)

# Save datasets
write_csv(data_analysis1, "data_analysis1_regression.csv")
write_csv(data_analysis2, "data_analysis2_anova1.csv")
write_csv(data_analysis3, "data_analysis3_anova2.csv")


