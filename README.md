# Human Capital Analytics

**Employee Performance, Satisfaction & Attrition Analysis**

## Project Overview

This project explores workforce data to identify patterns in employee demographics, performance, job satisfaction, engagement, salary distribution, recruitment, absenteeism, tenure, and employee termination.

Using R and RStudio, the analysis covers data quality assessment, data cleaning, exploratory data analysis (EDA), descriptive statistics, and data visualization. The findings are presented through summary tables, charts, and an HTML analytical report.

## Dataset Overview

| Information | Description |
|---|---|
| Dataset | HRDataset_v14 |
| Total Records | 311 employees |
| Original Variables | 36 |
| Source | Publicly available historical HR dataset |

## Tools & Technologies

- **Programming Language:** R
- **Development Environment:** RStudio
- **Data Manipulation:** tidyverse, janitor
- **Data Inspection:** skimr, naniar
- **Date Processing:** lubridate
- **Data Visualization:** ggplot2, scales

## Analysis Scope

### 1. Data Preparation
- Data understanding and inspection
- Data quality assessment
- Data cleaning and preprocessing

### 2. Workforce Analysis
- Employee demographics and status
- Employee performance
- Job satisfaction and engagement
- Salary distribution
- Recruitment patterns
- Absenteeism
- Employee tenure
- Employee termination

## Key Findings

Based on the analysis of 311 employee records:

| Metric | Result |
|---|---:|
| Active Employees | 207 (66.6%) |
| Terminated Employees | 104 (33.4%) |
| Fully Meets Performance Rating | 243 (78.1%) |
| Average Job Satisfaction | 3.89 |
| Average Employee Engagement | 4.11 |
| Average Salary | 69,021 |
| Average Absences | 10.2 |
| Average Employee Tenure | 4.82 years |

These findings represent descriptive results from the dataset and do not establish causal relationships.

## Project Outputs

The analysis generates:

- Preprocessed employee dataset
- Data quality assessment summaries
- 39 CSV files containing analysis results
- 12 PNG data visualizations
- Executive summary
- HTML analysis report

## Data Visualizations

The following visualizations highlight key findings from the exploratory data analysis.

### Employee Analysis

![Employee Status](report/figures/employee_status.png)

![Performance Distribution](report/figures/performance_distribution.png)

### Employee Satisfaction & Engagement

![Satisfaction by Department](report/figures/satisfaction_by_department.png)

![Engagement by Department](report/figures/engagement_by_department.png)

### Compensation Analysis

![Salary by Department](report/figures/salary_by_department.png)

### Workforce Analysis

![Absenteeism Distribution](report/figures/absenteeism_distribution.png)

![Tenure Distribution](report/figures/tenure_distribution.png)

## Repository Structure

```text
Human-Capital-Analytics/
├── data/
│   └── HRDataset_v14.csv
├── scripts/
│   └── 01_human_capital_analysis.R
├── output/
│   └── Analysis results (CSV files)
├── report/
│   ├── figures/
│   │   └── Data visualizations (PNG files)
│   └── human_capital_report.html
└── README.md
```

## How to Run the Project

1. Clone or download this repository.
2. Open the project in RStudio.
3. Ensure the dataset is available in the `data` folder.
4. Install the required R packages if necessary.
5. Run `01_human_capital_analysis.R` from beginning to end.
6. Find the generated analysis results in `output` and the visualizations and HTML report in `report`.

## Project Report

Explore the full analysis and visualizations in the [Human Capital Analysis Report](report/human_capital_report.html).

## Disclaimer

This project uses a publicly available historical HR dataset for educational, data exploration, and portfolio development purposes. The data does not represent the internal employee data of any specific company.

## Author

**Wilma Tri Andayani**

Data Analytics Portfolio Project
