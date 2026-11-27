# Medical Device Adverse Event Prediction

A logistic regression risk-screening model for 60,000 FDA MAUDE medical device reports, built in R and framed as a consultancy brief for a medical device safety team.

![Safety risk matrix](images/risk_matrix.png)

## Results at a glance

| Measure | Result |
|---|---|
| Reports analysed | 60,000 (29 variables) |
| Final model AUC | 0.834 on unseen test data |
| Sensitivity at 0.35 threshold | 79.2%, with 75.8% specificity |
| Negative predictive value | 87.5%, so low-scored reports can be deprioritised with confidence |
| Strongest risk factors | Class 3 devices (odds ratio 7.9) and single-use devices (odds ratio 6.8) |

## Business problem

Safety teams need to know which reports are genuine adverse events and which are product problems only, because adverse events trigger reporting duties, reviews and possible recalls. The question: which device, reporter and post-incident characteristics predict an adverse event once all other factors are controlled for?

## Data

A 60,000-report sample of the U.S. FDA MAUDE database (34.8% adverse events). The sample is not included in this repository; see [`data/README.md`](data/README.md).

## Approach

- **Cleaning:** recoded unknown values before factor conversion (this avoided a silent encoding bug), and grouped 20+ device operator types into three business-relevant categories.
- **Association testing:** chi-squared tests with Cramér's V for five literature-based hypotheses, since at n = 60,000 almost every test is significant and effect size is what matters.
- **Modelling:** three nested logistic regression models on one consistent sample, compared with AIC, BIC, McFadden R² and likelihood ratio tests, using a 70/30 train-test split.
- **Leakage check:** event type produced AUC = 1.0, because death and injury reports are adverse events by definition. It was removed, as was a predictor almost perfectly collinear with event location.
- **Threshold choice:** tested 0.30 to 0.55 and chose 0.35, because missing a genuine adverse event costs more than a false alarm.

## Key findings

![Predictor importance](images/odds_ratio_importance.png)

- All five hypotheses were supported.
- Class 3 single-use devices used by lay users have adverse event rates above 75%, which makes them the clear surveillance priority.
- Devices that are not available for inspection after an incident carry the highest odds, because the most serious incidents are the ones where the device can't be recovered.
- **Recommendations:** monitor Class 3 single-use devices quarterly, use the model as an automated pre-screen at the 0.35 threshold, route reporting through clinical staff, and treat device non-recovery as an escalation trigger.

## Tools

R · tidyverse · caret · pROC · ggplot2 · gridExtra

## Repository structure

```
├── R/adverse_event_logistic_regression.R   # cleaning, association tests, 3 models, evaluation
├── data/README.md                          # data source and access
├── report/                                 # full written report (PDF)
└── images/                                 # figures used in this README
```

## How to run

1. Place the data file in `data/` (see [`data/README.md`](data/README.md)).
2. Install the packages listed at the top of the script.
3. Run `R/adverse_event_logistic_regression.R` from the repository root.

## Report

The full report, including hypotheses, odds ratios with confidence intervals and the threshold analysis, is in [`report/`](report/Medical_Device_Adverse_Event_Prediction.pdf).

---

MSc Business Analytics coursework, Statistics for Business Analytics module, Queen's University Belfast (2026). By [Harsh Vikram Singh](https://www.linkedin.com/in/harsh-vikram-singh-20b455241/).
