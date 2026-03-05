---
title: README.md
output: html_document
---

# Power Analysis Tool - Bayesian Approach

Shiny application for computing sample sizes in Bayesian analysis with binary outcome variables.

## Quick Start

### Requirements
- R 4.0 or higher
- RStudio (recommended)

### Installation & Run

```r
# Install required packages 
packages <- c("shiny", "shinyBS", "bslib", "MCMCpack", "rhandsontable", "shinyalert", "shinyWidgets")
install.packages(packages)

# Run the app
setwd("/path/to/ShinyApp")
shiny::runApp()
```

Then open `http://localhost:3838` in your browser.

## Features

- **One or Two Outcome Variables:** Choose between univariate and bivariate analyses
- **Effect Size Input:** Specify effects via success probabilities, joint probabilities, or data
- **Decision Rules:** Support for multiple decision criteria
- **Visualizations:** Posterior distributions, power curves, and decision boundaries

## User Guide

1. **Select number of outcomes** (1 or 2)
2. **Specify effect sizes** in the Effect Size panel
3. **Choose decision rule** (Comprehensive, Exploratory, Single, etc.)
4. **Set alpha and power** in Decision Criteria
5. **Click "Compute sample size"** button
6. **View results** in tabs for sample size, prior info, data, and visualizations

## System Requirements

- Minimum: 512 MB RAM, modern browser
- Recommended: 2 GB RAM for faster computation

## Citation

If you use this tool in research, please cite:

- For full sample analysis: 

Kavelaars X., Mulder J., & Kaptein M. (2020) Decision-making with multiple correlated binary outcomes in clinical trials. 
_Statistical Methods in Medical Research, 29_(11):3265-3277. \doi{10.1177/0962280220922256}

- For subgroup analysis: 

Kavelaars, X., Mulder, J., & Kaptein, M. (2024). 
Bayesian Multivariate Logistic Regression for Superiority and Inferiority Decision-Making under Observable Treatment Heterogeneity. 
_Multivariate Behavioral Research, 59_(4), 859–882. \doi{10.1080/00273171.2024.2337340}

## Contact

xynthia.kavelaars@ou.nl

## License

GPL 3.0