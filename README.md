# STAT293 Final Project: Time Series Models with Exogenous Effects
A final project repository for STAT293: Methods in Applied Statistics at UC Riverside for Fall 2026. 

## File Descriptions

| File | Experiment Type | Role |
|---|---|---|
| `README.md` | |Overview of project and file roles |
| `00_requirements.R` | | Installs and loads `ggplot2`, `knitr`, `rmarkdown`, `tidyquant`, `dplyr`, `tidyr`, `readr`, `here`, and `BigVAR` |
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

## Simulation Design

Please use the two tables below to navigate the simulation results produced by this project. 

### Experimental Groups

| Experiment | Factor | Notation | Experimental Levels |
| :---: | :--- | :---: | :---: |
| A | Exogenous effect strength | $\beta$ magnitudes | None, Weak, Strong |
| A | Endogenous temporal dependence | $\rho(C)$ | 0.2, 0.8 |
| B | Number of nonzero exogenous effects | $n_\beta$ | 0, 2, 10 |
| C | Endogenous lag order | $p$ | 1, 3 |
| D | Sample size | $T$ | 100, 200, 400 |
| E | Exogenous lag order | $s$ | 1, 3 |
| F | Endogenous sparsity ($p=1$) | $\lVert\Phi\rVert_0$ | 39, 74 |
| G | Endogenous entrywise signal ($p=1$) | $\gamma$ | 0.05, 0.20, 0.25, 0.50 |
| H | Innovation covariance structure | $\Sigma_\varepsilon$ | Identity, Toeplitz |
### Experimental Conditions

| Condition | $\rho$ | Strength | $n_\beta$ | $T$ | $p$ | $s$ | Bands | $\gamma$ | $c_u$ |
| :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| A1 | 0.2 | None | 0 | 200 | 1 | 1 | 1 | 0.05 | 0.0 |
| A2 | 0.8 | None | 0 | 200 | 1 | 1 | 1 | 0.20 | 0.0 |
| A3 | 0.2 | Weak | 2 | 200 | 1 | 1 | 1 | 0.05 | 0.0 |
| A4 | 0.8 | Weak | 2 | 200 | 1 | 1 | 1 | 0.20 | 0.0 |
| A5 | 0.2 | Strong | 2 | 200 | 1 | 1 | 1 | 0.05 | 0.0 |
| A6 | 0.8 | Strong | 2 | 200 | 1 | 1 | 1 | 0.20 | 0.0 |
| B1 | 0.8 | Weak | 10 | 200 | 1 | 1 | 1 | 0.20 | 0.0 |
| B2 | 0.8 | Strong | 10 | 200 | 1 | 1 | 1 | 0.20 | 0.0 |
| C1 | 0.8 | None | 0 | 200 | 3 | 1 | 1 | 0.20 | 0.0 |
| C2 | 0.8 | Strong | 10 | 200 | 3 | 1 | 1 | 0.20 | 0.0 |
| D1 | 0.8 | None | 0 | 100 | 3 | 1 | 1 | 0.20 | 0.0 |
| D2 | 0.8 | Strong | 10 | 100 | 3 | 1 | 1 | 0.20 | 0.0 |
| D3 | 0.8 | None | 0 | 400 | 3 | 1 | 1 | 0.20 | 0.0 |
| D4 | 0.8 | Strong | 10 | 400 | 3 | 1 | 1 | 0.20 | 0.0 |
| E1 | 0.8 | None | 0 | 200 | 3 | 3 | 1 | 0.20 | 0.0 |
| E2 | 0.8 | Strong | 10 | 200 | 3 | 3 | 1 | 0.20 | 0.0 |
| F1 | 0.8 | None | 0 | 200 | 1 | 1 | 3 | 0.20 | 0.0 |
| F2 | 0.8 | Strong | 2 | 200 | 1 | 1 | 3 | 0.20 | 0.0 |
| G1 | 0.8 | None | 0 | 200 | 1 | 1 | 1 | 0.25 | 0.0 |
| G2 | 0.8 | None | 0 | 200 | 1 | 1 | 1 | 0.50 | 0.0 |
| H1 | 0.8 | None | 0 | 200 | 1 | 1 | 1 | 0.20 | 0.5 |
| H2 | 0.8 | Strong | 10 | 200 | 1 | 1 | 1 | 0.20 | 0.5 |
