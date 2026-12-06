set.seed(92129)

required_packages <- c(
  "BigVAR",     ## for model fitting
  "ggplot2",    ## figures
  "knitr",      ## tables inside the R Markdown files
  "rmarkdown",   ## knitting the .Rmd files to PDF
  "tidyquant",
  "dplyr",
  "tidyr",
  "readr",
  "here"
)

missing_packages <- required_packages[
  !(required_packages %in% rownames(installed.packages()))
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

invisible(lapply(required_packages, library, character.only = TRUE))
