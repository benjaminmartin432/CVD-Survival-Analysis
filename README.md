# Cardiometabolic Risk and Cardiovascular Disease: A Survival Analysis of NHANES Data

A reproducible survival analysis examining the association between key
cardiometabolic risk factors and time to cardiovascular disease (CVD) onset,
using publicly available data from the National Health and Nutrition Examination
Survey (NHANES) 2013–2014.

This project was developed as a portfolio piece demonstrating applied
biostatistics and epidemiological data analysis skills relevant to population
health research, with a focus on reproducible workflows in R.

---

## Research Question

Do cardiometabolic risk factors — including diabetes, obesity, hypertension,
dyslipidaemia, and smoking — independently predict time to CVD onset in a
nationally representative US adult sample, and what is the absolute magnitude
of their effects?

---

## Methods Overview

- **Data**: NHANES 2013–2014, accessed directly in R via the `nhanesA` package
- **Outcome**: Composite CVD (coronary heart disease, angina, or heart attack),
  plus cause-specific analyses for each component separately
- **Design**: Age-as-time-axis pseudo-survival approach applied to
  cross-sectional survey data
- **Statistical methods**:
  - Kaplan–Meier survival and cumulative incidence curves with log-rank tests
  - Multivariable Cox proportional hazards regression
  - Proportional hazards assumption diagnostics (Schoenfeld residuals, `cox.zph()`)
  - Iterative PH correction via stratification
  - Restricted Mean Survival Time (RMST) as an absolute effect measure
  - Cause-specific survival analyses with data-driven exposure selection
  - Pooled multi-cycle survey-weighted analysis (NHANES 1999–2014) using
    `survey::svycoxph()`

---

## Repository Structure

```
nhanes-cardiometabolic-survival/
│
├── nhanes_survival_analysis.R      # Full annotated analysis script (primary)
├── nhanes_survival_report.Rmd      # R Markdown report (renders to HTML)
├── nhanes_survival_report.qmd      # Quarto version of the report
│
├── README.md                       # This file
├── .gitignore                      # Excludes cache, rendered outputs, temp files
└── LICENSE                         # MIT License
```

---

## How to Reproduce

### Prerequisites

- R (>= 4.2.0)
- RStudio (recommended) or any R-compatible IDE
- Internet connection (NHANES data is downloaded from CDC servers on first run)

### Running the analysis script

```r
# Install required packages (handled automatically at the top of the script)
source("nhanes_survival_analysis.R")
```

The script is self-contained. On first run it will:
1. Install any missing packages automatically
2. Download NHANES 2013–2014 component files from the CDC servers (~1–2 minutes)
3. Run the full analysis sequentially, producing plots and table output

### Rendering the report

**R Markdown:**
```r
rmarkdown::render("nhanes_survival_report.Rmd")
```

**Quarto (from terminal):**
```bash
quarto render nhanes_survival_report.qmd
```

Or open either file in RStudio and click **Knit** / **Render**.

> **Note on caching**: The data download chunk uses `cache = TRUE` (Rmd) /
> `cache: true` (Qmd), so subsequent renders will not re-download the data.
> Delete the `*_cache/` directory to force a fresh download.

### Pooled weighted analysis (Section 7 of the script)

The pooled analysis downloads eight NHANES cycles (1999–2014) and takes
approximately 15–20 minutes on first run. It is implemented as a standalone
section in `nhanes_survival_analysis.R` and is not executed during report
rendering. Run it interactively in the console after completing the primary
analysis.

---

## Key Packages

| Package | Purpose |
|---|---|
| `nhanesA` | Direct access to NHANES data from CDC servers |
| `tidyverse` | Data manipulation and visualisation |
| `survival` | Core survival analysis functions |
| `survminer` | Publication-quality KM and cumulative incidence plots |
| `broom` | Tidy model output |
| `gtsummary` | Table 1 generation |
| `knitr` / `kableExtra` | Table formatting in reports |
| `survey` / `srvyr` | Complex survey design and weighted analysis |
| `conflicted` | Explicit resolution of function name conflicts |

---

## Limitations

This analysis uses a cross-sectional pseudo-survival approach and should be
interpreted accordingly. Key limitations include:

- **Survival bias**: individuals who died from CVD before the survey cannot
  be sampled, likely attenuating true associations
- **Self-reported outcomes**: CVD diagnoses and ages at diagnosis are subject
  to recall bias
- **Complete-case analysis**: participants with missing data are excluded;
  total cholesterol is missing for ~15% of the primary sample
- **Race/ethnicity**: not included as a covariate in the primary model due to
  insufficient event counts in several subgroups in the single-cycle sample
- **Survey weights**: not applied in the primary analysis; a weighted pooled
  analysis is provided separately

See Section 4.2 of the rendered report for a full discussion of limitations,
and Section 4.3 for recommended future extensions.

---

## Results Summary

Diabetes was the strongest independent predictor of CVD across both relative
(hazard ratio) and absolute (RMST difference) effect measures, and was
consistent across composite and cause-specific outcomes. Smoking was
significantly associated with coronary heart disease and heart attack.
Proportional hazards violations were detected for diabetes and sex in the
composite and cause-specific models; these were addressed via an iterative
stratification procedure. Two counterintuitive findings, a protective
association for high cholesterol with CHD and for hypertension with angina,
are discussed in the context of survival bias and prevalent treatment effects.

---

## License

MIT License. See `LICENSE` for details.

---

## Author

Ben Martin  
benjaminmartin432@gmail.com
