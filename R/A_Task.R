here::i_am("Mercier_Hugo_exam.Rproj")
library(here)
library(data.table)
library(tibble)
library(dplyr)
library(gtsummary)
library(gt)

# Task A-1: Attach packages and examine data structure
file_path <- here::here("data/raw/employee_data.csv")
exp_data <- data.table::fread(file = file_path)
exp_data

exp_data <- tibble::as_tibble(exp_data)
exp_data
employee_survey_data <- exp_data
employee_survey_data

# See the data in a table in R
View(employee_survey_data)

# Show the first 4 rows of the data
# Task A-1: Create new variables:
head(employee_survey_data, 4)


# Task A-2: Create new variables:
# Create variable experience_level
employee_survey_data <- employee_survey_data %>%
  mutate(experience_level = case_when(
    years_experience < 5 ~ "junior",
    years_experience >= 5 & years_experience <= 12 ~ "Mid-level",
    years_experience > 12 ~ "Senior"
  ))
employee_survey_data 

# Create variable training_intensity
employee_survey_data <- employee_survey_data %>%
mutate(training_intensity = case_when(
  training_hours < 20 ~ "low",
  training_hours >= 20 & training_hours <= 49 ~ "moderate",
  training_hours >= 50 ~ "high"
))
employee_survey_data 

# Save the tidy data in the tidy subfolder
employee_survey_data_tidy <- employee_survey_data
library(readr)
write_csv(employee_survey_data, here("data", "tidy", "employee_survey_data.csv"))

# Task A-3: Summary statistics showing:
# mean salary, mean performance score grouped by department and experience_level
# The summary table:
summary_table_employeeSurveyData <- employee_survey_data_tidy %>%
  select(employee_id, years_experience, training_hours, team_size, 
         department, performance_score, manager_rating, salary, 
         experience_level, training_intensity) %>% # Select your variables
  tbl_strata(
    strata = department,
    .combine_with = "tbl_stack",
    # We define the function explicitly here
    .tbl_fun = ~ .x %>%
      tbl_summary(
        by = experience_level,
        statistic = list(all_continuous() ~ "{mean} ({sd})"),
        digits = list(all_continuous() ~ 1),
        missing = "no" # Optional: hides the 'Unknown' row for missing data
      ) %>%
      modify_header(label = "**Variable**") %>%
      bold_labels()
  ) %>%
  modify_caption("**Mean Salary and Performance by Dept & Experience**")

summary_table_employeeSurveyData

# Save the summary table in output
summary_table_employeeSurveyData_gt <- as_gt(summary_table_employeeSurveyData) # Converts gtsummary to a gt object
gtsave(summary_table_employeeSurveyData_gt, filename = here("output", "summary_table.pdf"))

# Create a scatter Plot to explore the relationship between years_experience and salary


#To Zip the folder---------------------------------
# 1. Get the name of your current folder
Mercier_Hugo_examtest <- basename(getwd())

# 2. Create the zip file containing all files in the current directory
utils::zip(zipfile = paste0(Mercier_Hugo_examtest, ".zip"), files = list.files())

# 3. Message to confirm
message("Your zip file has been created in: ", getwd())