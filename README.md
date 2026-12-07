# STAT293 Final Project: Time Series Models with Exogenous Effects
A final project repository for STAT293: Methods in Applied Statistics at UC Riverside for Fall 2026. 

## File Descriptions

| File | Experiment Type | Role |
|---|---|---|
| `README.md` | |Overview of project and file roles |
| `00_requirements.R` | | Installs and loads `glmnet`, `ggplot2`, `knitr`, `rmarkdown`, `tidyquant`, `dplyr`, `tidyr`, `readr`, `here`, and `BigVAR` |
| `01_funct_EndogenousCoefficientMatrix.R` | Simulation | Function for constructing true endogenous coefficient matrices at each lag |
| `02_func_CompanionRadius.R` | Simulation | Function for calculating the companion matrix spectral radius (ensures stability) |
| `03_func_ExogenousCoefficientMatrix.R` | Simulation | Function for constructing true exogenous coefficient matrices at each lag |
| `04_func_GeneratingSimData.R` | Simulation | Functions for generating Gaussian innovations, the exogenous process, and simulated endogenous time series |
| `05_func_MethodImplementation.R` | Simulation | Functions for fitting unregularized and regularized VAR and VARX models |
| `06_func_ModelEvaluation.R` | Simulation | Functions for evaluating forecasting accuracy, coefficient estimation accuracy, and variable selection performance |
| `07_func_ResultsCleaningandSaving.R` | Simulation | Functions for summarizing, organizing, and saving simulation results |
| `08_data_loading.R` | Real-Data | Loads data for the empirical application |
| `09_data_preprocessing.R` | Real-Data |  Cleans and preprocesses data for the empirical application |
| `10_func_fit_model.R` | Real-Data |  Fits models to the empirical data |
| `11_RMD_Simulation.Rmd` | Simulation |  Fits and evaluates model performance for the simulated experiments |
| `12_RMD_model_evaluation.rmd` | Real-Data |  Evaluates and compares model performance in the empirical application |
| `13_RMD_preCOVIDanalysis.rmd` | Real-Data | Fits the model for data prior to COVID as a sensitivity analysis |
| `21_RMD_SimulationFigures.Rmd` | Simulation |  Creates figures from final report using saved, final results from simulation experiments |
| `Final_Simulation_Results` | Simulation |  Contains the numerical results from the final simulation experiments, including forecasting performance metrics, replication results, and aggregated summaries across simulation conditions |
| `Papers` |  |  Contains research articles related to the final project's methodology |
| `Plots` |  |  Contains the figures and visualizations generated to evaluate and compare model forecasting performance across simulation conditions and support the final report |
| `Final_Report.Rmd` |  |  Final report RMarkdown file |
| `Final_Report.pdf` |  |  Final report PDF file |


## Reproducibility Instructions

First, download the zip file for this repository. After extracting your files, use `getwd()` in RStudio to check what file directory you're in. Then, use `setwd()` to set your file directory to the one referring to the clone of this repository on your device. Finally, run the following: 

```
source("00_requirements.R")
rmarkdown::render("11_RMD_Simulation.Rmd") # Simulation experiments
rmarkdown::render("12_RMD_model_evaluation.rmd") # Real data experiments
rmarkdown::render("13_RMD_preCOVIDanalysis.rmd") # Real data experiments
rmarkdown::render("21_RMD_SimulationFigures.Rmd") # Figures for simulation experiments
```

Simulations take approximately 5 to 6 hours to run. Progress can be tracked via the Simulation_Results folder which stores each replication's output as .rds files. 
