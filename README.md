# Survival Analysis Project
A Shiny app Tiffany Hsieh, Bowen Chen and I built in December 2021 as the final project for Methods in Biostatistics. It explains basic survival analysis without much maths and then applies it to the practice dataset from the USG COVID-19 Response Team / CoVPN vaccine efficacy trial (Gilbert, Fong et al., figshare 2020): 30,000 simulated participants, half vaccinated, with time to infection by day 57.

## What the data show

I re-ran the analysis in Nov 2026 (R 4.6.2, `survival` package). By day 57 there were 1,053 infections among 15,000 placebo participants (7.0%) and 57 among 15,000 vaccinated (0.4%). A Cox model gives a hazard ratio of 0.05 (95% CI 0.04 to 0.07), so vaccine efficacy of about 95%, and the log-rank test is decisive (chi-squared 959 on 1 df). The data are simulated for practising the trial's analysis plan, so the 95% was built into the practice set. It isn't a finding about any real vaccine.

## Data

`COVID_VEtrial_practicedata_primarystage1.csv` is the CoVPN practice file (about 6 MB). An identical copy named `_old` used to sit next to it; I removed it in Nov 2026.

## Features

The application includes the following features:

1. __Survival Tables__: The app generates survival tables that summarize the data and provide key statistics.

2. __Survival Plots__: The app creates Kaplan-Meier survival plots, which visualize the survival function over time. It also includes a censoring plot to visualize right-censored survival data.

3. __Statistical Tests__: The app performs Chi-square tests to analyze the relationship between different variables.

4. __Probability Density Functions (PDFs), Cumulative Density Functions (CDFs), and Survival Functions__: The app includes functions to plot the PDF, CDF, and survival function for normal, exponential, and uniform distributions.

5. __Interactive UI__: The app has an interactive user interface that allows users to input parameters for the distribution functions.

## Installation

```r
install.packages(c("shiny", "shinythemes", "ggplot2", "transformr", "tidyr", "plotly", "ggthemes", "DT",
                   "survival", "survminer", "dplyr", "tidyverse", "haven", "gt", "gtsummary", "knitr"))
shiny::runApp("Survival_Visual_Project.R")
```

The app file loads and builds on R 4.6.2. The distribution tabs take parameters from the sidebar, and the plots are interactive (plotly).

### References
The References tab in the app lists the papers, books and course pages we used.
