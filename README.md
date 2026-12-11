Setup: every script sources `00 Load Data.R`, which sets the paths (DATA_PATH, DICT_PATH,
OUT_DIR, PAPER_DIR). Edit those defaults there if your data lives elsewhere, and set the
working directory to the project folder (setwd(), or an RStudio project there). The raw data is read once per R session; later
scripts use the cleaned data in memory (df_clean, journeys_clean, analysis) if present,
otherwise the files saved in OUT_DIR.

Run scripts in order: 
1. 20261210DataCleaningFinal
2. 20261210Data Cleaning Analysis FINAL
3. 20261210DataAnalysis(IPW, DML) FINAL 

Scripts to create tables and figures: 
Figure 1 Flowchart
Figure 2 Design
Figure 4 Promotions
Table 1
Table 2 Assumtpions
Table 3 Results
