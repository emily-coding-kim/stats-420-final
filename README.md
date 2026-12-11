Set the working directory to the project folder. Every script sources 00 Load Data.R, which
sets the data and output paths (edit them there if your data is elsewhere).

Folders:
1_cleaning: data cleaning and the analysis dataset
2_analysis: naive, IPW and DML estimates, and the sensitivity analysis
3_figures_tables: figures and tables for the paper (saved to paper/)
eda: exploratory analysis

Run in order:
1. 1_cleaning/20261210DataCleaning FINAL.R
2. 1_cleaning/20261210DataCleaningAnalysis FINAL.R
3. 2_analysis/20261210DataAnalysis(IPW, DML) Final.R
4. 2_analysis/Sensitivity Analysis.R

Then the scripts in 3_figures_tables (Supplementary Table 1 Sensitivity needs step 4).
