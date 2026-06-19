# Evaluating the Effect of Ambulance Arrival on Mortality in First Hour Quintet Emergencies

*Does arrival by ambulance independently predict mortality in patients presenting with time-sensitive emergency conditions?*

---

## Background

Emergency Medical Services (EMS) play a critical role in the management of time-sensitive emergencies. Conditions within the European Resuscitation Council's First Hour Quintet (FHQ)—cardiac arrest, severe respiratory difficulty, stroke, severe trauma, and chest pain—require rapid recognition, treatment, and transport to optimize outcomes.

Patients arriving by ambulance frequently experience worse outcomes than those arriving by other means. However, it remains unclear whether this reflects deficiencies in prehospital care or simply that ambulance patients are sicker at baseline.

This study evaluated whether ambulance arrival was associated with all-location mortality (emergency department and in-hospital mortality combined) among patients presenting with First Hour Quintet emergencies.

---

## Research Question

> Does ambulance arrival independently predict mortality among patients presenting to the emergency department with First Hour Quintet emergencies?

Secondary questions:

* Does the association persist after adjustment for demographics, clinical severity, and comorbidities?
* Do results remain consistent after propensity score matching?
* Does the association differ across emergency condition types, age groups, or triage acuity levels?

---

## Dataset

* **Source:** MIMIC-IV and MIMIC-IV-ED databases
* **Cohort:** 53,898 adult emergency department visits
* **Population:** Patients presenting with First Hour Quintet emergency conditions identified through ICD-9 and ICD-10 codes
* **Exposure:** Arrival by ambulance
* **Outcome:** All-location mortality (emergency department mortality + in-hospital mortality)

First Hour Quintet conditions included:

* Cardiac Arrest
* Severe Respiratory Difficulty
* Stroke
* Severe Trauma
* Chest Pain

Because MIMIC-IV contains only hospital-based data, prehospital interventions, dispatch information, and EMS treatment records were unavailable.

> **Data availability:** MIMIC-IV and MIMIC-IV-ED require credentialed access and are not included in this repository. All code is reproducible for authorized users with access to the databases.

---

## Methods

Patients were identified through electronic phenotyping using ICD-9 and ICD-10 diagnostic codes associated with First Hour Quintet conditions.

### Data Processing

* Extracted patient encounters using SQL and R
* Removed records with missing demographic or outcome data
* Imputed missing vital signs and clinical variables using Multiple Imputation by Chained Equations (MICE)
* Grouped comorbidities using Charlson Comorbidity Index categories

### Statistical Analysis

A series of logistic regression models evaluated the association between ambulance arrival and mortality:

1. Unadjusted model
2. Demographic-adjusted model
3. Clinical severity-adjusted model
4. Fully adjusted model including comorbidity burden

To reduce confounding, 1:1 nearest-neighbor propensity score matching (caliper = 0.1) was performed using demographics, vital signs, acuity, insurance status, diagnostic category, and comorbidity burden.

Additional subgroup and interaction analyses assessed heterogeneity across:

* First Hour Quintet condition categories
* Age groups
* Triage acuity levels
* Insurance categories

---

## Results

![Adjusted Odds Ratios](figures/adjusted_odds_ratios.png)

### Cohort Summary

* 53,898 emergency department visits met inclusion criteria
* 23,894 patients (44.3%) arrived by ambulance
* Crude mortality was substantially higher among ambulance arrivals

### Mortality Association

| Model                    | Odds Ratio for Mortality |
| ------------------------ | ------------------------ |
| Unadjusted               | 2.19                     |
| Demographics Adjusted    | 1.33                     |
| Fully Adjusted           | 1.52                     |
| Propensity Score Matched | 1.41                     |

Ambulance arrival remained significantly associated with mortality across all models.

Propensity score matching achieved strong covariate balance (standardized mean differences <0.07), producing a matched cohort of 31,208 patients.

### Subgroup Findings

The strongest associations were observed among:

* Cardiac Arrest (OR = 5.97)
* Stroke (OR = 1.90)

No statistically significant interaction effects were identified for age or triage acuity.

---

## Key Findings

* Ambulance arrival was associated with significantly higher mortality even after extensive risk adjustment.
* The magnitude of association decreased substantially after adjustment, indicating strong confounding by patient severity.
* Propensity score matching confirmed the persistence of the association in balanced comparison groups.
* The strongest effects were observed among patients presenting with cardiac arrest and stroke.
* Age and triage acuity did not meaningfully modify the relationship between ambulance arrival and mortality.

---

## Healthcare Impact

This project highlights an important challenge in evaluating EMS performance.

### Risk Adjustment Matters

Patients arriving by ambulance are systematically different from those arriving by other means. Crude mortality comparisons substantially overestimate the effect of arrival mode because ambulance users are generally sicker.

### Confounding by Indication

The findings support a classic example of confounding by indication: higher mortality among ambulance arrivals likely reflects greater illness severity rather than harm caused by EMS care.

### Data Integration Gap

Perhaps the most important finding is methodological.

Despite studying an EMS-related question, the analysis relied entirely on hospital data because prehospital information was unavailable. This limits the ability to evaluate how dispatch decisions, response times, interventions, and transport practices influence outcomes.

### Implications for Health Systems

Robust EMS evaluation requires routine linkage of prehospital and hospital datasets. Without integrated data systems, assessments of emergency care performance remain incomplete.

---

## Repository Structure

```text
ems-arrival-mortality-analysis/
├── README.md
├── scripts/
│   └── ambulance_mortality_analysis.R
├── figures/
│   ├── adjusted_odds_ratios.png
│   └── love_plot.png
├── docs/
│   └── abstract.pdf
├── requirements.txt
├── LICENSE
└── .gitignore
```

---

## Reproducibility

This project uses MIMIC-IV and MIMIC-IV-ED, which require credentialed access through PhysioNet.

To reproduce the analysis:

1. Obtain authorized access to MIMIC-IV and MIMIC-IV-ED.
2. Configure local database paths.
3. Run the SQL extraction and R analysis pipeline.
4. Generate descriptive statistics, propensity score matching outputs, and regression models.

No patient-level data are included in this repository.

---

## Limitations

* Retrospective observational design
* Potential residual confounding despite extensive adjustment
* No access to prehospital interventions or EMS operational data
* First Hour Quintet identification relied on diagnostic coding
* Severe trauma coding may have captured patients with varying injury severity
* Mortality was the only outcome assessed

---

## Future Work

* Link EMS and hospital datasets to evaluate the full emergency care continuum
* Incorporate prehospital variables such as response times, dispatch priority, and field interventions
* Examine additional outcomes including ICU admission, length of stay, and functional recovery
* Validate findings using external emergency care databases
* Develop integrated risk-adjustment frameworks for EMS performance evaluation

