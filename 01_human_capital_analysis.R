
# ============================================================
# HUMAN CAPITAL ANALYTICS
# Employee Performance, Satisfaction & Attrition Analysis
# ============================================================


# ============================================================
# 1. INSTALL AND LOAD PACKAGES
# ============================================================

packages <- c(
  "tidyverse",
  "janitor",
  "lubridate",
  "skimr",
  "naniar",
  "scales"
)

installed <- packages %in% rownames(installed.packages())

if (any(!installed)) {
  install.packages(packages[!installed])
}

invisible(
  lapply(packages, library, character.only = TRUE)
)


# ============================================================
# 2. CREATE OUTPUT DIRECTORIES
# ============================================================

dir.create("data", showWarnings = FALSE)
dir.create("scripts", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)
dir.create("report/figures", recursive = TRUE, showWarnings = FALSE)


# ============================================================
# 3. IMPORT DATASET
# ============================================================

hr_data <- read_csv(
  "data/HRDataset_v14.csv",
  show_col_types = FALSE
) %>%
  clean_names()

cat("\n--- DATASET PREVIEW ---\n")
print(hr_data)

View(hr_data)


# ============================================================
# 4. DATA UNDERSTANDING
# ============================================================

cat("\n--- DATA DIMENSION ---\n")
print(dim(hr_data))

cat("\n--- TOTAL EMPLOYEES ---\n")
print(nrow(hr_data))

cat("\n--- TOTAL VARIABLES ---\n")
print(ncol(hr_data))

cat("\n--- COLUMN NAMES ---\n")
print(names(hr_data))

cat("\n--- DATA STRUCTURE ---\n")
glimpse(hr_data)

cat("\n--- STATISTICAL SUMMARY ---\n")
print(summary(hr_data))

cat("\n--- DETAILED DATA SUMMARY ---\n")
print(skim(hr_data))


# ============================================================
# 5. DATA QUALITY CHECKING
# ============================================================

# 5.1 Missing values by variable

missing_summary <- hr_data %>%
  summarise(
    across(everything(), ~sum(is.na(.)))
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  arrange(desc(missing_values))

print(missing_summary, n = Inf)


# 5.2 Total missing values

total_missing <- sum(is.na(hr_data))

print(total_missing)


# 5.3 Missing value percentage

missing_percentage <- hr_data %>%
  summarise(
    across(
      everything(),
      ~mean(is.na(.)) * 100
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing_percentage"
  ) %>%
  arrange(desc(missing_percentage))

print(missing_percentage, n = Inf)


# 5.4 Duplicate rows

duplicate_rows <- sum(duplicated(hr_data))

print(duplicate_rows)


# 5.5 Duplicate employee IDs

duplicate_employee_ids <- sum(duplicated(hr_data$emp_id))

print(duplicate_employee_ids)


# 5.6 Empty character values

empty_summary <- hr_data %>%
  summarise(
    across(
      where(is.character),
      ~sum(trimws(.) == "", na.rm = TRUE)
    )
  )

print(empty_summary)


# 5.7 Unique values

unique_summary <- hr_data %>%
  summarise(
    across(everything(), n_distinct)
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "unique_values"
  )

print(unique_summary, n = Inf)


# ============================================================
# 6. DATA PREPROCESSING
# ============================================================

# 6.1 Remove duplicate rows

hr_clean <- hr_data %>%
  distinct()


# 6.2 Convert date variables

hr_clean <- hr_clean %>%
  mutate(
    dob = mdy(dob, quiet = TRUE),
    dateof_hire = mdy(dateof_hire, quiet = TRUE),
    dateof_termination = mdy(dateof_termination, quiet = TRUE),
    last_performance_review_date = mdy(
      last_performance_review_date,
      quiet = TRUE
    )
  )


# 6.3 Create employee status

hr_clean <- hr_clean %>%
  mutate(
    employee_status = if_else(
      termd == 1,
      "Terminated",
      "Active"
    )
  )


# 6.4 Define dataset reference date

reference_date <- max(
  hr_clean$last_performance_review_date,
  na.rm = TRUE
)



# 6.5 Correct birth dates and calculate employee age

hr_clean <- hr_clean %>%
  mutate(
    dob = if_else(
      dob > reference_date,
      dob - years(100),
      dob
    ),
    employee_age = time_length(
      interval(dob, reference_date),
      unit = "years"
    )
  )

# 6.6 Calculate employee tenure

hr_clean <- hr_clean %>%
  mutate(
    tenure_end_date = case_when(
      employee_status == "Terminated" ~ dateof_termination,
      employee_status == "Active" ~ reference_date
    ),
    tenure_years = as.numeric(
      difftime(
        tenure_end_date,
        dateof_hire,
        units = "days"
      )
    ) / 365.25
  )

# 6.7 Check processed data

cat("\n--- PROCESSED DATA STRUCTURE ---\n")
glimpse(hr_clean)

cat("\n--- DATE CONVERSION CHECK ---\n")

date_check <- hr_clean %>%
  summarise(
    missing_dob = sum(is.na(dob)),
    missing_hire_date = sum(is.na(dateof_hire)),
    missing_termination_date = sum(is.na(dateof_termination)),
    missing_review_date = sum(is.na(last_performance_review_date))
  )

print(date_check)

cat("\n--- EMPLOYEE AGE SUMMARY ---\n")

age_summary <- hr_clean %>%
  summarise(
    total_valid_age = sum(!is.na(employee_age)),
    average_age = mean(employee_age, na.rm = TRUE),
    median_age = median(employee_age, na.rm = TRUE),
    minimum_age = min(employee_age, na.rm = TRUE),
    maximum_age = max(employee_age, na.rm = TRUE)
  )

print(age_summary)



# ============================================================
# 7. EMPLOYEE DEMOGRAPHICS ANALYSIS
# ============================================================

# 7.1 Gender distribution

gender_distribution <- hr_clean %>%
  count(sex, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(gender_distribution)


# 7.2 Marital status distribution

marital_distribution <- hr_clean %>%
  count(marital_desc, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(marital_distribution)


# 7.3 Citizenship distribution

citizenship_distribution <- hr_clean %>%
  count(citizen_desc, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(citizenship_distribution)


# 7.4 Race distribution

race_distribution <- hr_clean %>%
  count(race_desc, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(race_distribution)


# 7.5 Department distribution

department_distribution <- hr_clean %>%
  count(department, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(department_distribution)


# 7.6 Employee Age Summary

age_summary <- hr_clean %>%
  summarise(
    total_employees = n(),
    average_age = mean(employee_age, na.rm = TRUE),
    median_age = median(employee_age, na.rm = TRUE),
    minimum_age = min(employee_age, na.rm = TRUE),
    maximum_age = max(employee_age, na.rm = TRUE)
  )

print(age_summary)


# ============================================================
# 8. EMPLOYEE STATUS AND ATTRITION ANALYSIS
# ============================================================

# 8.1 Employee status distribution

employee_status_summary <- hr_clean %>%
  count(employee_status) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(employee_status_summary)


# 8.2 Employee status summary

attrition_summary <- hr_clean %>%
  summarise(
    total_employees = n(),
    active_employees = sum(termd == 0, na.rm = TRUE),
    terminated_employees = sum(termd == 1, na.rm = TRUE),
    terminated_share = mean(termd == 1, na.rm = TRUE) * 100
  )

print(attrition_summary)


# 8.3 Employee status by department

status_by_department <- hr_clean %>%
  count(department, employee_status) %>%
  group_by(department) %>%
  mutate(
    percentage = n / sum(n) * 100
  ) %>%
  ungroup()

print(status_by_department)


# 8.4 Termination reasons

termination_reasons <- hr_clean %>%
  filter(
    employee_status == "Terminated"
  ) %>%
  count(term_reason, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(termination_reasons)


# ============================================================
# 9. EMPLOYEE PERFORMANCE ANALYSIS
# ============================================================

# 9.1 Performance score distribution

performance_distribution <- hr_clean %>%
  count(performance_score, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(performance_distribution)

# 9.2 Performance distribution by department

performance_by_department <- hr_clean %>%
  count(department, performance_score) %>%
  group_by(department) %>%
  mutate(
    percentage = n / sum(n) * 100
  ) %>%
  ungroup() %>%
  arrange(department, desc(n))

print(performance_by_department, n = Inf)


# 9.3 Performance distribution by position

performance_by_position <- hr_clean %>%
  count(position, performance_score) %>%
  group_by(position) %>%
  mutate(
    percentage = n / sum(n) * 100
  ) %>%
  ungroup() %>%
  arrange(position, desc(n))

print(performance_by_position, n = Inf)


# 9.4 Performance by employee status

performance_by_status <- hr_clean %>%
  group_by(employee_status, performance_score) %>%
  summarise(
    total_employees = n(),
    .groups = "drop"
  )

print(performance_by_status)


# ============================================================
# 10. EMPLOYEE SATISFACTION ANALYSIS
# ============================================================

# 10.1 Employee satisfaction distribution

satisfaction_distribution <- hr_clean %>%
  count(emp_satisfaction, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(satisfaction_distribution)


# 10.2 Engagement survey summary

engagement_summary <- hr_clean %>%
  summarise(
    average_engagement = mean(
      engagement_survey,
      na.rm = TRUE
    ),
    median_engagement = median(
      engagement_survey,
      na.rm = TRUE
    ),
    minimum_engagement = min(
      engagement_survey,
      na.rm = TRUE
    ),
    maximum_engagement = max(
      engagement_survey,
      na.rm = TRUE
    )
  )

print(engagement_summary)


# 10.3 Satisfaction by department

satisfaction_by_department <- hr_clean %>%
  group_by(department) %>%
  summarise(
    total_employees = n(),
    average_satisfaction = mean(
      emp_satisfaction,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(average_satisfaction))

print(satisfaction_by_department)


# 10.4 Engagement by department

engagement_by_department <- hr_clean %>%
  group_by(department) %>%
  summarise(
    total_employees = n(),
    average_engagement = mean(
      engagement_survey,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(average_engagement))

print(engagement_by_department)


# 10.5 Satisfaction by employee status

satisfaction_by_status <- hr_clean %>%
  group_by(employee_status) %>%
  summarise(
    total_employees = n(),
    average_satisfaction = mean(
      emp_satisfaction,
      na.rm = TRUE
    ),
    average_engagement = mean(
      engagement_survey,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

print(satisfaction_by_status)


# ============================================================
# 11. SALARY ANALYSIS
# ============================================================

# 11.1 Salary summary

salary_summary <- hr_clean %>%
  summarise(
    total_employees = n(),
    average_salary = mean(salary, na.rm = TRUE),
    median_salary = median(salary, na.rm = TRUE),
    minimum_salary = min(salary, na.rm = TRUE),
    maximum_salary = max(salary, na.rm = TRUE)
  )

print(salary_summary)


# 11.2 Salary by department

salary_by_department <- hr_clean %>%
  group_by(department) %>%
  summarise(
    total_employees = n(),
    average_salary = mean(salary, na.rm = TRUE),
    median_salary = median(salary, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(average_salary))

print(salary_by_department)


# 11.3 Salary by position

salary_by_position <- hr_clean %>%
  group_by(position) %>%
  summarise(
    total_employees = n(),
    average_salary = mean(salary, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(average_salary))

print(salary_by_position)


# 11.4 Salary by employee status

salary_by_status <- hr_clean %>%
  group_by(employee_status) %>%
  summarise(
    total_employees = n(),
    average_salary = mean(salary, na.rm = TRUE),
    median_salary = median(salary, na.rm = TRUE),
    .groups = "drop"
  )

print(salary_by_status)


# ============================================================
# 12. RECRUITMENT ANALYSIS
# ============================================================

# 12.1 Recruitment source distribution

recruitment_distribution <- hr_clean %>%
  count(recruitment_source, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(recruitment_distribution)


# 12.2 Recruitment source by employee status

recruitment_by_status <- hr_clean %>%
  count(recruitment_source, employee_status) %>%
  group_by(recruitment_source) %>%
  mutate(
    percentage = n / sum(n) * 100
  ) %>%
  ungroup()

print(recruitment_by_status)


# 12.3 Terminated employees by recruitment source

terminated_by_recruitment <- hr_clean %>%
  filter(employee_status == "Terminated") %>%
  count(recruitment_source, sort = TRUE)

print(terminated_by_recruitment)


# ============================================================
# 13. ABSENTEEISM ANALYSIS
# ============================================================

# 13.1 Absenteeism summary

absenteeism_summary <- hr_clean %>%
  summarise(
    total_employees = n(),
    average_absences = mean(absences, na.rm = TRUE),
    median_absences = median(absences, na.rm = TRUE),
    minimum_absences = min(absences, na.rm = TRUE),
    maximum_absences = max(absences, na.rm = TRUE)
  )

print(absenteeism_summary)


# 13.2 Absenteeism by department

absences_by_department <- hr_clean %>%
  group_by(department) %>%
  summarise(
    total_employees = n(),
    average_absences = mean(absences, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(average_absences))

print(absences_by_department)


# 13.3 Absenteeism by employee status

absences_by_status <- hr_clean %>%
  group_by(employee_status) %>%
  summarise(
    total_employees = n(),
    average_absences = mean(absences, na.rm = TRUE),
    .groups = "drop"
  )

print(absences_by_status)


# ============================================================
# 14. EMPLOYEE TENURE ANALYSIS
# ============================================================

# 14.1 Tenure summary

tenure_summary <- hr_clean %>%
  summarise(
    average_tenure = mean(tenure_years, na.rm = TRUE),
    median_tenure = median(tenure_years, na.rm = TRUE),
    minimum_tenure = min(tenure_years, na.rm = TRUE),
    maximum_tenure = max(tenure_years, na.rm = TRUE)
  )

print(tenure_summary)


# 14.2 Tenure by employee status

tenure_by_status <- hr_clean %>%
  group_by(employee_status) %>%
  summarise(
    total_employees = n(),
    average_tenure = mean(tenure_years, na.rm = TRUE),
    median_tenure = median(tenure_years, na.rm = TRUE),
    .groups = "drop"
  )

print(tenure_by_status)


# 14.3 Tenure by department

tenure_by_department <- hr_clean %>%
  group_by(department) %>%
  summarise(
    total_employees = n(),
    average_tenure = mean(tenure_years, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(average_tenure))

print(tenure_by_department)


# ============================================================
# 15. ADDITIONAL WORKFORCE ANALYSIS
# ============================================================

# 15.1 Special projects participation

special_projects_summary <- hr_clean %>%
  group_by(special_projects_count) %>%
  summarise(
    total_employees = n(),
    .groups = "drop"
  ) %>%
  arrange(special_projects_count)

print(special_projects_summary)


# 15.2 Late days in the last 30 days

late_days_summary <- hr_clean %>%
  summarise(
    average_late_days = mean(
      days_late_last30,
      na.rm = TRUE
    ),
    median_late_days = median(
      days_late_last30,
      na.rm = TRUE
    ),
    maximum_late_days = max(
      days_late_last30,
      na.rm = TRUE
    )
  )

print(late_days_summary)


# 15.3 Late days by department

late_days_by_department <- hr_clean %>%
  group_by(department) %>%
  summarise(
    total_employees = n(),
    average_late_days = mean(
      days_late_last30,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(average_late_days))

print(late_days_by_department)


# ============================================================
# 16. DATA VISUALIZATION
# ============================================================

theme_hr <- theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      color = "#17365F",
      size = 14
    ),
    axis.title = element_text(
      color = "#52627A"
    ),
    axis.text = element_text(
      color = "#52627A"
    ),
    panel.grid.minor = element_blank()
  )


# 16.1 Gender distribution

plot_gender <- ggplot(
  gender_distribution,
  aes(x = sex, y = n)
) +
  geom_col(fill = "#2455A4") +
  labs(
    title = "Employee Distribution by Gender",
    x = "Gender",
    y = "Number of Employees"
  ) +
  theme_hr


# 16.2 Department distribution

plot_department <- ggplot(
  department_distribution,
  aes(
    x = reorder(department, n),
    y = n
  )
) +
  geom_col(fill = "#3978CC") +
  coord_flip() +
  labs(
    title = "Employee Distribution by Department",
    x = "Department",
    y = "Number of Employees"
  ) +
  theme_hr


# 16.3 Employee status

plot_status <- ggplot(
  employee_status_summary,
  aes(x = employee_status, y = n)
) +
  geom_col(fill = "#2455A4") +
  labs(
    title = "Employee Status Distribution",
    x = "Employee Status",
    y = "Number of Employees"
  ) +
  theme_hr


# 16.4 Performance distribution

plot_performance <- ggplot(
  performance_distribution,
  aes(
    x = reorder(performance_score, n),
    y = n
  )
) +
  geom_col(fill = "#3978CC") +
  coord_flip() +
  labs(
    title = "Employee Performance Score Distribution",
    x = "Performance Score",
    y = "Number of Employees"
  ) +
  theme_hr


# 16.5 Salary by department

plot_salary <- ggplot(
  salary_by_department,
  aes(
    x = reorder(department, average_salary),
    y = average_salary
  )
) +
  geom_col(fill = "#2455A4") +
  coord_flip() +
  scale_y_continuous(
    labels = label_comma()
  ) +
  labs(
    title = "Average Salary by Department",
    x = "Department",
    y = "Average Salary"
  ) +
  theme_hr


# 16.6 Satisfaction by department

plot_satisfaction <- ggplot(
  satisfaction_by_department,
  aes(
    x = reorder(department, average_satisfaction),
    y = average_satisfaction
  )
) +
  geom_col(fill = "#3978CC") +
  coord_flip() +
  labs(
    title = "Average Employee Satisfaction by Department",
    x = "Department",
    y = "Average Satisfaction"
  ) +
  theme_hr


# 16.7 Engagement by department

plot_engagement <- ggplot(
  engagement_by_department,
  aes(
    x = reorder(department, average_engagement),
    y = average_engagement
  )
) +
  geom_col(fill = "#2455A4") +
  coord_flip() +
  labs(
    title = "Average Employee Engagement by Department",
    x = "Department",
    y = "Average Engagement"
  ) +
  theme_hr


# 16.8 Recruitment source

plot_recruitment <- ggplot(
  recruitment_distribution,
  aes(
    x = reorder(recruitment_source, n),
    y = n
  )
) +
  geom_col(fill = "#3978CC") +
  coord_flip() +
  labs(
    title = "Employee Distribution by Recruitment Source",
    x = "Recruitment Source",
    y = "Number of Employees"
  ) +
  theme_hr


# 16.9 Absenteeism distribution

plot_absences <- ggplot(
  hr_clean,
  aes(x = absences)
) +
  geom_histogram(
    bins = 20,
    fill = "#2455A4",
    color = "white"
  ) +
  labs(
    title = "Employee Absenteeism Distribution",
    x = "Number of Absences",
    y = "Number of Employees"
  ) +
  theme_hr


# 16.10 Tenure distribution

plot_tenure <- ggplot(
  hr_clean,
  aes(x = tenure_years)
) +
  geom_histogram(
    bins = 20,
    fill = "#3978CC",
    color = "white"
  ) +
  labs(
    title = "Employee Tenure Distribution",
    x = "Tenure (Years)",
    y = "Number of Employees"
  ) +
  theme_hr


# 16.11 Salary distribution

plot_salary_distribution <- ggplot(
  hr_clean,
  aes(x = salary)
) +
  geom_histogram(
    bins = 25,
    fill = "#2455A4",
    color = "white"
  ) +
  scale_x_continuous(
    labels = label_comma()
  ) +
  labs(
    title = "Employee Salary Distribution",
    x = "Salary",
    y = "Number of Employees"
  ) +
  theme_hr


# 16.12 Age distribution

plot_age <- ggplot(
  hr_clean,
  aes(x = employee_age)
) +
  geom_histogram(
    bins = 20,
    fill = "#3978CC",
    color = "white"
  ) +
  labs(
    title = "Employee Age Distribution",
    x = "Age (Years)",
    y = "Number of Employees"
  ) +
  theme_hr


# Display all plots

print(plot_gender)
print(plot_department)
print(plot_status)
print(plot_performance)
print(plot_salary)
print(plot_satisfaction)
print(plot_engagement)
print(plot_recruitment)
print(plot_absences)
print(plot_tenure)
print(plot_salary_distribution)
print(plot_age)


# ============================================================
# 17. SAVE ANALYSIS OUTPUTS
# ============================================================

write_csv(
  hr_clean,
  "output/employees_processed.csv"
)

write_csv(
  missing_summary,
  "output/missing_summary.csv"
)

write_csv(
  missing_percentage,
  "output/missing_percentage.csv"
)

write_csv(
  gender_distribution,
  "output/gender_distribution.csv"
)

write_csv(
  marital_distribution,
  "output/marital_distribution.csv"
)

write_csv(
  citizenship_distribution,
  "output/citizenship_distribution.csv"
)

write_csv(
  race_distribution,
  "output/race_distribution.csv"
)

write_csv(
  department_distribution,
  "output/department_distribution.csv"
)

write_csv(
  age_summary,
  "output/age_summary.csv"
)

write_csv(
  employee_status_summary,
  "output/employee_status_summary.csv"
)

write_csv(
  attrition_summary,
  "output/attrition_summary.csv"
)

write_csv(
  status_by_department,
  "output/status_by_department.csv"
)

write_csv(
  termination_reasons,
  "output/termination_reasons.csv"
)

write_csv(
  performance_distribution,
  "output/performance_distribution.csv"
)

write_csv(
  performance_by_department,
  "output/performance_by_department.csv"
)

write_csv(
  performance_by_position,
  "output/performance_by_position.csv"
)

write_csv(
  performance_by_status,
  "output/performance_by_status.csv"
)

write_csv(
  satisfaction_distribution,
  "output/satisfaction_distribution.csv"
)

write_csv(
  engagement_summary,
  "output/engagement_summary.csv"
)

write_csv(
  satisfaction_by_department,
  "output/satisfaction_by_department.csv"
)

write_csv(
  engagement_by_department,
  "output/engagement_by_department.csv"
)

write_csv(
  satisfaction_by_status,
  "output/satisfaction_by_status.csv"
)

write_csv(
  salary_summary,
  "output/salary_summary.csv"
)

write_csv(
  salary_by_department,
  "output/salary_by_department.csv"
)

write_csv(
  salary_by_position,
  "output/salary_by_position.csv"
)

write_csv(
  salary_by_status,
  "output/salary_by_status.csv"
)

write_csv(
  recruitment_distribution,
  "output/recruitment_distribution.csv"
)

write_csv(
  recruitment_by_status,
  "output/recruitment_by_status.csv"
)

write_csv(
  terminated_by_recruitment,
  "output/terminated_by_recruitment.csv"
)

write_csv(
  absenteeism_summary,
  "output/absenteeism_summary.csv"
)

write_csv(
  absences_by_department,
  "output/absences_by_department.csv"
)

write_csv(
  absences_by_status,
  "output/absences_by_status.csv"
)

write_csv(
  tenure_summary,
  "output/tenure_summary.csv"
)

write_csv(
  tenure_by_status,
  "output/tenure_by_status.csv"
)

write_csv(
  tenure_by_department,
  "output/tenure_by_department.csv"
)

write_csv(
  special_projects_summary,
  "output/special_projects_summary.csv"
)

write_csv(
  late_days_summary,
  "output/late_days_summary.csv"
)

write_csv(
  late_days_by_department,
  "output/late_days_by_department.csv"
)


# ============================================================
# 18. SAVE VISUALIZATIONS
# ============================================================

dir.create(
  "report/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

ggsave("report/figures/gender_distribution.png", plot_gender, width = 9, height = 6)

ggsave("report/figures/department_distribution.png", plot_department, width = 9, height = 6)

ggsave("report/figures/employee_status.png", plot_status, width = 9, height = 6)

ggsave("report/figures/performance_distribution.png", plot_performance, width = 9, height = 6)

ggsave("report/figures/salary_by_department.png", plot_salary, width = 9, height = 6)

ggsave("report/figures/satisfaction_by_department.png", plot_satisfaction, width = 9, height = 6)

ggsave("report/figures/engagement_by_department.png", plot_engagement, width = 9, height = 6)

ggsave("report/figures/recruitment_distribution.png", plot_recruitment, width = 9, height = 6)

ggsave("report/figures/absenteeism_distribution.png", plot_absences, width = 9, height = 6)

ggsave("report/figures/tenure_distribution.png", plot_tenure, width = 9, height = 6)

ggsave("report/figures/salary_distribution.png", plot_salary_distribution, width = 9, height = 6)

ggsave("report/figures/age_distribution.png", plot_age, width = 9, height = 6)



# ============================================================
# 19. EXECUTIVE SUMMARY
# ============================================================

executive_summary <- hr_clean %>%
  summarise(
    total_employees = n(),
    active_employees = sum(termd == 0, na.rm = TRUE),
    terminated_employees = sum(termd == 1, na.rm = TRUE),
    terminated_share = mean(termd == 1, na.rm = TRUE) * 100,
    average_salary = mean(salary, na.rm = TRUE),
    median_salary = median(salary, na.rm = TRUE),
    average_age = mean(employee_age, na.rm = TRUE),
    fully_meets_share = mean(
      performance_score == "Fully Meets",
      na.rm = TRUE
    ) * 100,
    average_satisfaction = mean(emp_satisfaction, na.rm = TRUE),
    average_engagement = mean(engagement_survey, na.rm = TRUE),
    average_absences = mean(absences, na.rm = TRUE),
    average_tenure = mean(tenure_years, na.rm = TRUE)
  )

print(executive_summary)

write_csv(
  executive_summary,
  "output/executive_summary.csv"
)


# ============================================================
# 20. CREATE HTML REPORT
# ============================================================

figure_files <- c(
  "gender_distribution.png",
  "department_distribution.png",
  "employee_status.png",
  "performance_distribution.png",
  "salary_by_department.png",
  "satisfaction_by_department.png",
  "engagement_by_department.png",
  "recruitment_distribution.png",
  "absenteeism_distribution.png",
  "tenure_distribution.png",
  "salary_distribution.png",
  "age_distribution.png"
)

report_lines <- c(
  "<!DOCTYPE html>",
  "<html>",
  "<head>",
  "<meta charset='UTF-8'>",
  "<title>Human Capital Analytics Report</title>",
  "<style>",
  "body { font-family: Arial, sans-serif; margin: 40px; background: #FFFFFF; color: #52627A; }",
  "h1, h2, h3 { color: #17365F; }",
  ".kpi { background: #EAF2FC; padding: 15px; margin: 10px 0; border-radius: 8px; }",
  "img { width: 85%; max-width: 900px; display: block; margin: 20px auto; }",
  "p { line-height: 1.6; }",
  "</style>",
  "</head>",
  "<body>",
  "<h1>Human Capital Analytics</h1>",
  "<h2>Employee Performance, Satisfaction & Attrition Analysis</h2>",
  "<p>This report presents an analysis of employee demographics, workforce status, performance, satisfaction, salary, recruitment, absenteeism, and employee tenure.</p>",
  "<h2>Executive Summary</h2>",
  paste0("<div class='kpi'><b>Total Employees:</b> ", executive_summary$total_employees, "</div>"),
  paste0("<div class='kpi'><b>Active Employees:</b> ", executive_summary$active_employees, "</div>"),
  paste0("<div class='kpi'><b>Terminated Employees:</b> ", executive_summary$terminated_employees, "</div>"),
  paste0("<div class='kpi'><b>Terminated Share:</b> ", round(executive_summary$terminated_share, 2), "%</div>"),
  paste0("<div class='kpi'><b>Average Salary:</b> ", round(executive_summary$average_salary, 2), "</div>"),
  paste0("<div class='kpi'><b>Average Satisfaction:</b> ", round(executive_summary$average_satisfaction, 2), "</div>"),
  "<h2>Visual Analysis</h2>"
)

for (figure in figure_files) {
  report_lines <- c(
    report_lines,
    paste0(
      "<h3>",
      tools::file_path_sans_ext(figure),
      "</h3>"
    ),
    paste0(
      "<img src='figures/",
      figure,
      "' alt='",
      figure,
      "'>"
    )
  )
}

report_lines <- c(
  report_lines,
  "<h2>Data Source and Disclaimer</h2>",
  "<p>This project uses the publicly available HRDataset_v14 dataset for educational and portfolio purposes.</p>",
  "<p>The dataset contains historical employee records and does not represent the internal data of any specific company.</p>",
  "</body>",
  "</html>"
)

writeLines(
  report_lines,
  "report/human_capital_report.html"
)


# ============================================================
# 21. CREATE README FILE
# ============================================================

readme_content <- c(
  "# Human Capital Analytics",
  "",
  "## Employee Performance, Satisfaction & Attrition Analysis",
  "",
  "### Project Overview",
  "",
  "This project analyzes employee data to understand workforce characteristics, employee performance, job satisfaction, salary distribution, recruitment patterns, absenteeism, and employee termination.",
  "",
  "### Dataset",
  "",
  "- Dataset: HRDataset_v14",
  "- Total records: 311 employees",
  "- Total variables: 36 original variables",
  "- Source: Publicly available historical HR dataset",
  "",
  "### Tools",
  "",
  "- RStudio",
  "- R",
  "- Tidyverse",
  "- Janitor",
  "- Lubridate",
  "- Skimr",
  "- Naniar",
  "- ggplot2",
  "",
  "### Analysis Scope",
  "",
  "1. Data Understanding",
  "2. Data Quality Checking",
  "3. Data Preprocessing",
  "4. Employee Demographics",
  "5. Employee Status and Termination",
  "6. Employee Performance",
  "7. Employee Satisfaction and Engagement",
  "8. Salary Analysis",
  "9. Recruitment Analysis",
  "10. Absenteeism Analysis",
  "11. Employee Tenure",
  "12. Workforce Analysis",
  "",
  "### Project Outputs",
  "",
  "- Processed employee dataset",
  "- Data quality summaries",
  "- Employee analysis CSV files",
  "- Data visualizations",
  "- Executive summary",
  "- HTML analysis report",
  "",
  "### Disclaimer",
  "",
  "This project uses publicly available historical data for educational and portfolio purposes. It does not represent the internal employee data of any company."
)

writeLines(
  readme_content,
  "README.md"
)


# ============================================================
# 22. FINAL PROJECT CHECK
# ============================================================

cat("\n")
cat("====================================================\n")
cat("HUMAN CAPITAL ANALYTICS PROJECT COMPLETED\n")
cat("====================================================\n")

cat("\nTotal Employees:", nrow(hr_clean), "\n")
cat("Total Variables:", ncol(hr_data), "\n")
cat("Total Missing Values:", total_missing, "\n")
cat("Duplicate Rows:", duplicate_rows, "\n")
cat("Duplicate Employee IDs:", duplicate_employee_ids, "\n")

cat("\nOutput files saved in: output/\n")
cat("Visualization files saved in: report/figures/\n")
cat("HTML report saved in: report/human_capital_report.html\n")
cat("README saved in project root directory.\n")

cat("\nPROJECT SCRIPT FINISHED\n")
