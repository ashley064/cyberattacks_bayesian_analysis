# cyberattacks_bayesian_analysis

This repository stores code and documentation produced as part of a final project submitted for the Fall 2026 Bayesian Statistics Class at JHU. This project
is about using Bayesian statistical methods to investigate types and motives of global cyber attacks. Please note that this report was not submitted
as part of the NeurIPS Conference, as indicated at the bottom of some of the pages of the report. The formatting for such papers was used when formatting 
this report, so the aforementioned message is an artifact.

## Repository structure
- `/documentation/Bayesian_Final_Report.pdf`: The final report, including findings
- `/documentation/Bayesian_Final_Report.tex`: The LaTeX file used to generate the above report using the relevant formatting
- `/code/data_cleaning.R`: The script used for cleaning the original data. The original data is located in `/code/cyber_events_2026-11-17.csv`, while the cleaned data 
is located in `/code/cleaned_cyber_data.csv`.
- `/code/descriptive_statistics.R`: File containing the code used to derive the frequentist statistical findings from the cleaned data
- `/code/preliminary_findings.R`: File containing the code used to derive the Bayesian findings presented in the final report

## Known Limitations / Future Work
The following feedback was provided on our work as part of the grading process:
- The shared parameter mu is not updated using the data.
- Predictions presented do not currently propagate posterior parameter uncertainty.
- The interpretation of probability estimates could be clarified to better reflect what the model measures.
