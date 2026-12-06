# STAT293 Final Project: Time Series Models with Exogenous Effects
A final project repository for STAT293: Methods in Applied Statistics at UC Riverside for Fall 2026.

## File Descriptions

| File | Role |
|---|---|
| `README.md` | Overview of project and file roles |
| `00_requirements.R` | Installs and loads `glmnet`, `ggplot2`, `knitr`, `rmarkdown`, and `BigVAR` |
| `01_funct_GenerateSimData.R` | Function for generating simulated data  |


## Reproducibility Instructions

First, download the zip file for this repository. After extracting your files, use `getwd()` in RStudio to check what file directory you're in. Then, use `setwd()` to set your file directory to the one referring to the clone of this repository on your device. Finally, run the following: 

```
source("00_requirements.R")
rmarkdown::render("11_RMD_Simulation.Rmd")
rmarkdown::render("21_RMD_VAR_EstimatorComparison.Rmd")
```

