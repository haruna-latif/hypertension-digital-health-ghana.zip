# Digital health tools for hypertension prevention among healthcare workers in Ghana

Data, R code and results for the cross-sectional survey reported in "Leveraging Digital Health Tools for Personalized Prevention of Hypertension: Examining Healthcare Workers' Literacy, Adoption, and Clinical Use in Ghana. A Cross-Sectional Study" (Health Science Reports).

## Data

`data/survey.csv` holds the 384 rows exported from the Google Form (26 June to 3 August 2025). The form had no name, email or other direct identifier fields. The script applies these steps:

1. 4 respondents who answered "No" to the consent question are excluded (380 remain).
2. 4 responses that were exact copies of another response are removed (376 remain).
3. The 182 responses received from 28 July 2025 onward are analyzed separately.
4. The main analysis uses the 194 earlier responses.

## Structure

| Folder or file | Contents |
|---|---|
| `R/analysis.R` | Full analysis: cleaning, tables, tests and figures |
| `data/` | Survey export |
| `tables/` | Tables as CSV files |
| `figures/` | Figures 1 to 4 as PNG files |
| `output/results_printout.txt` | Printed R output of the full run |
| `run_all.R` | Runs everything from the repository root |

## Methods in the code

- Chi-square tests (Yates-corrected for 2 x 2 tables), phi coefficient, and a Bonferroni threshold of 0.0083 for the six rural-urban barrier tests
- Spearman rank correlation with a 95% bootstrap confidence interval (5,000 resamples, `set.seed(2026)`)
- Descriptive statistics for the three four-point Likert items

## Reproducing the results

R version 4.3.3. From the repository root:

```
Rscript run_all.R
```

Tables, figures and `output/results_printout.txt` are rewritten. Figures use the Liberation Serif font if it is installed.
