# Intraoperative Hypothermia and Serious Postoperative Infection in Colorectal Surgery

This project examines the association between intraoperative hypothermia and serious postoperative infection in colorectal surgery patients. It also looks at whether the association differs between patients with and without diabetes.

The project was completed for the *Categorical Data Analysis* course at Shahid Beheshti University in 2026.

Authors: Saghar Barzegari Mulan, Parsa Akhbar    
Instructor: Professor Mojtaba Ganjali

## Research Questions

- Is intraoperative hypothermia associated with serious postoperative infection after adjusting for age, BMI, diabetes, and surgery duration?
- Does the association between hypothermia and infection differ between diabetic and non-diabetic patients?

## Data

The analysis uses data from 7,908 patients who underwent colorectal surgery at Cleveland Clinic between 2009 and 2014. After removing one record with an implausible BMI value, 7,907 patients remained in the analysis.

Hypothermia was defined as a time-weighted average core temperature (TWATemp) below 36 °C.

The outcome, SeriousInfection, records serious infections occurring within 30 days after surgery. It includes several types of postoperative infection, not only surgical site infections.

Dataset source: [https://www.kaggle.com/datasets/mexwell/core-temperature-during-surgery]


## Analysis

The analysis was carried out in R and included:

- Descriptive statistics and exploratory data analysis
- Contingency tables and infection rates
- Pearson chi-square and Fisher's exact tests
- Cochran–Mantel–Haenszel analysis stratified by diabetes
- Multiple binary logistic regression
- A model with a hypothermia × diabetes interaction
- Likelihood ratio tests and odds ratios with 95% confidence intervals
- Data visualization

The main model included hypothermia, diabetes, age, BMI, and surgery duration.


## Results

In the unadjusted analysis, hypothermia was associated with lower odds of serious postoperative infection (OR = 0.81, p = 0.010).

After adjusting for age, BMI, diabetes, and surgery duration, the association was no longer statistically significant (adjusted OR = 0.88, 95% CI: 0.75–1.04, p = 0.137).

Longer surgery duration was associated with higher odds of infection (adjusted OR ≈ 1.21 per hour). Patients classified as hypothermic had shorter surgeries on average (203 vs. 222 minutes).

The hypothermia × diabetes interaction was not statistically significant (p = 0.50), so the analysis did not provide sufficient evidence that the association differed by diabetes status.


## Limitations

- The data come from an observational study, so the results do not establish causality.
- The model includes a limited set of adjustment variables.
- The outcome combines several types of serious infection rather than focusing only on surgical site infection.
- Diabetes is represented by the available binary variable, which does not distinguish disease severity or complications.

## Files

- main.R — R script for data cleaning, statistical analysis, modeling, and plots.
- main.pdf — Full project report.
