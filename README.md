Set the working directory to the project folder (open Final_project.Rproj in RStudio, or setwd()).
Every script sources 00 Load Data.R, which sets the data and output paths. Edit them there if your
data is elsewhere.

Not in the repo (keep in the project folder): export.csv (raw event log) and
event-definitions.csv (data dictionary). Cleaned data and model results are saved to
Clean Fingerhut Data 20261210/, also not in the repo.

Repo map:

```
00 Load Data.R                  paths and data loaders, sourced by every script
1_cleaning/
  20261210DataCleaning FINAL.R          cleans the raw event log, builds journeys
  20261210DataCleaningAnalysis FINAL.R  one row per customer: treatment, outcome, confounders
2_analysis/
  20261210DataAnalysis(IPW, DML) Final.R  naive, IPW and DML estimates; saves folds and tuning
  Sensitivity Analysis.R                  E-value and leave-one-confounder-out benchmarks
3_figures_tables/
  Figure 1 Flowchart.R                  paper/fig1_flowchart.png, fig1_flowchart_counts.csv
  Figure 2 Design.R                     paper/fig2_design.png
  Figure 4 Promotions.R                 paper/fig4_promotions_time.png, fig4_burst_days.csv
  Table 1.R                             paper/table1_sample.docx/.csv
  Table 2 Assumptions Check.R           paper/table2_assumptions.docx/.csv
  Table 3 Results.R                     paper/table3_results.docx/.csv
  Table 2.R                             paper/table2_results.docx/.csv (older version of Table 3)
  Supplementary Table 1 Sensitivity.R   paper/supp_table1_sensitivity.docx/.csv
eda/
  20261209DataExploration.R             exploratory analysis of the event log
  1209DataExploration(time between milestones).R  timing between journey milestones
paper/                          generated figures and tables (sensitivity_evalue.csv and
                                sensitivity_benchmarks.csv come from Sensitivity Analysis.R)
```

Run in order:
1. 1_cleaning/20261210DataCleaning FINAL.R
2. 1_cleaning/20261210DataCleaningAnalysis FINAL.R
3. 2_analysis/20261210DataAnalysis(IPW, DML) Final.R
4. 2_analysis/Sensitivity Analysis.R
5. Scripts in 3_figures_tables (Supplementary Table 1 needs step 4; the others need steps 1-3)

The eda scripts are not needed for the results. They need step 1.
