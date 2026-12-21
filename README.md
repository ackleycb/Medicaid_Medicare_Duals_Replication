# Brief replication package: main event studies

"Are Medicaid and Medicare Patients Treated Equally?" (Ackley, Dunn, Liebman, Shapiro),
*American Economic Journal: Economic Policy*.

Three programs that go from the claim-line analysis files to the main event-study figures.
The programs that build the claim-line files from the raw CMS data, and the robustness
specifications, are in `replication_package_V1`.

## Files

| File | What it does |
|---|---|
| `construct_panel_dataset.R` | Builds the person-month panel for new duals and always duals. |
| `estimate_evt_studies.R` | Defines the event-study function, builds the regression analysis sample, estimates the main event studies, writes the figures. |
| `macro_functions.R` | Small utilities, the plot theme, and the sample flags. |

The two groups:

- **New duals (`EVTDUAL`)**: on Medicaid at 64, dually enrolled in Medicare and Medicaid from 65.
  Out-of-pocket cost is near zero on both sides, so a change at 65 reflects the supply side.
- **Always duals (`ALWDUAL`)**: on Medicare before and after 65. Nothing changes for them at 65,
  so they check for other age-65 effects.

## How to run

```
cd replication_package_brief
Rscript construct_panel_dataset.R     # about 1 minute on simulated data
Rscript estimate_evt_studies.R        # under 1 minute
```

Both programs read from the folder set by this line near the top of each file:

```r
data_dir <- Sys.getenv("DUALS_DATA_DIR", unset = "../replication_package_V1/data_simulated")
```

The default is the simulated data from `replication_package_V1` (run its
`run_data_construction.R` first). For the restricted CMS data, point `data_dir` at the folder
that contains `processed/` and `ref_tables/`. Figures from simulated data are not the paper's
results.

## `construct_panel_dataset.R`

Reads, for each group, `claim_line_analysis_file_<GROUP>.csv` (one row per paid service line),
`panel_data_template_<GROUP>.csv` (one row per enrolled person-month, with `event_time` = months
since the 65th-birthday month), and the provider database. Writes
`processed/person_month_panel_<GROUP>.csv`.

| Step | What happens |
|---|---|
| 1 | Assign each provider a broad class: primary care physician, NP/PA, specialist, other. |
| 2 | Load claim lines and the panel template. |
| 3 | Count office visits by provider type; lines on the same day with the same class count once. |
| 4 | Sum RVUs, spending and flags to the person-month. |
| 5 | Merge onto the template so months with no claims are zeros. |
| 6 | Flag six months of continuous enrollment on each side of 65 and excluded states. New duals only: drop anyone with Medicare-paid care before 65. |
| 7 | Build core RVU and core spending (E&M, imaging, procedures, tests). |
| 8 | Flag outlier months (top 0.5% of core RVU or core spending) and people with a usable month on each side of 65. |
| 9 | Save. |

Main outcome columns: `total_rvu_core`, `total_spend_core`, `total_rvu_rbcs_em_core`,
`total_rvu_rbcs_cat_I` / `_P` / `_T`, `visits_office_all_primary`, `visits_office_all_specialist`.

## `estimate_evt_studies.R`

Estimates, for each outcome,

```
y_it = sum over r of delta_r * 1[event time = r] + calendar year-month effects + person effects + error
```

with `fixest::feols`, standard errors clustered by person, and 95% confidence bands. The
coefficients are set to zero at event times -12 and -1: with person and calendar year-month
effects a linear trend in event time is not identified, so the flat pre-period is by construction
and the object of interest is the break at 0.

The regression analysis sample is built with an explicit filter: event time -12 to 12, six months
of continuous enrollment on each side of 65, included states, outlier months dropped, and at
least one usable month before and after 65. The program prints the sample size after each rule.

Each figure is made as in the original programs: one `est_event_study_normalized()` call per
panel, `plot_grid()`, then `ggsave()`.

| File written (`figures/`) | Group | Paper exhibit |
|---|---|---|
| `event_coef_plot_core_BETOS_EVT_normalized.png` | New duals | Figure 4 |
| `event_coef_plot_visits_BETOS_EVT_normalized.png` | New duals | Figure 3 |
| `event_coef_plot_core_BETOS_ALW_normalized.png` | Always duals | Figure 5 |
| `event_coef_plot_visits_BETOS_ALW_normalized.png` | Always duals | Figure A1 |

## Relation to the original programs

`construct_panel_dataset.R` is the data-preparation half, and `estimate_evt_studies.R` the
estimation half, of `for_rr/regression_analysis_EVT_ERZO_NORM_1_23_26.R` and
`for_rr/regression_analysis_ALW_ERZO_NORM_1_23_26.R`. Steps, variable names and output file names
are kept. Changes:

- Server paths are replaced by the single `data_dir` setting; input files use undated names.
- Both groups are built in one loop; lines that differ are marked `EVT only` / `ALW only`.
- The panel is saved to a file and estimation reads it.
- The `if (1 == 1)` switches and `setwd()` calls around the saves are removed; every figure is written.
- The robustness specifications are left out.

## Notes

- Excluded states differ by group, as in the originals: eleven for new duals
  (CA, FL, ID, KS, NY, RI, TN, TX, UT, DE, HI), the first nine for always duals.
- The Core Spending panel inherits a labelling problem from the claim-line files (the E&M
  spending columns do not hold E&M spending). Core RVU is not affected. See
  `replication_package_V1/docs/open_questions.md`, item 4.

## Software

R 4.4.0 with data.table 1.15.4, dplyr 1.1.4, tidyr 1.3.1, stringr 1.5.1, fixest 0.14.0,
broom 1.0.6, ggplot2 4.0.2, cowplot 1.1.3, ggthemes 5.1.0.
