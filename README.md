# Human Capital Analytics

## Employee Performance, Satisfaction & Attrition Analysis

### Project Overview

This project analyzes employee data to gain insights into workforce characteristics, employee performance, job satisfaction, employee engagement, salary distribution, recruitment patterns, absenteeism, employee tenure, and employee termination.

The analysis was conducted using R and RStudio, covering data quality assessment, data cleaning and preprocessing, descriptive analysis, and data visualization. The results are presented through summary tables, charts, and an HTML report.

### Dataset

- **Dataset:** HRDataset_v14
- **Total Records:** 311 employees
- **Original Variables:** 36
- **Source:** Publicly available historical HR dataset.

### Tools & Technologies

- R
- RStudio
- Tidyverse
- Janitor
- Lubridate
- Skimr
- Naniar
- ggplot2
- Scales

### Analysis Scope

1. Data Understanding
2. Data Quality Assessment
3. Data Cleaning and Preprocessing
4. Employee Demographics Analysis
5. Employee Status and Termination Analysis
6. Employee Performance Analysis
7. Employee Satisfaction and Engagement Analysis
8. Salary Analysis
9. Recruitment Analysis
10. Absenteeism Analysis
11. Employee Tenure Analysis
12. Additional Workforce Analysis

### Key Findings

Based on the analysis of 311 employee records, several descriptive findings were identified:

- **Employee Status:** 207 employees (66.6%) were active, while 104 employees (33.4%) were terminated.
- **Employee Performance:** 243 employees (78.1%) received a Fully Meets performance rating.
- **Job Satisfaction:** The average employee satisfaction score was 3.89.
- **Employee Engagement:** The average engagement score was 4.11.
- **Salary:** The average employee salary was 69,021 in the dataset's original currency units.
- **Absenteeism:** The average number of absences was 10.2.
- **Employee Tenure:** The average employee tenure was 4.82 years.

These findings represent descriptive results from the dataset and do not establish causal relationships.

### Project Outputs

This project produces:

- Preprocessed employee dataset.
- Data quality assessment summaries.
- 39 CSV files containing analysis results.
- 12 PNG data visualizations.
- Executive summary.
- HTML analysis report.

### Repository Structure

```text
Human-Capital-Analytics/
│
├── data/
│   └── HRDataset_v14.csv
│
├── scripts/
│   └── 01_human_capital_analysis.R
│
├── output/
│   └── Analysis results (CSV files)
│
├── report/
│   ├── figures/
│   │   └── Data visualizations (PNG files)
│   │
│   └── human_capital_report.html
│
└── README.md
```

### How to Run the Project

1. Download or clone this repository.
2. Open the project in RStudio.
3. Make sure the dataset is available in the `data` folder.
4. Install the required R packages if they are not already installed.
5. Run `01_human_capital_analysis.R` from beginning to end.
6. The analysis results will be saved in the `output` folder, while visualizations and the HTML report will be saved in the `report` folder.

### Disclaimer

This project uses a publicly available historical HR dataset for educational, data exploration, and portfolio development purposes. The data does not represent the internal employee data of any specific company.
