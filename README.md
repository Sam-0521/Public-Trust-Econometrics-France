# Public Trust in the French Government (2001-2022): An Econometric Analysis
## Project Overview
This project investigates the determinants of public trust in the French government
using longitudinal data from 2001 to 2022. Based on a sample of
approximately 70,000 observations , we explore how individual socio-economic
characteristics and broader economic cycles influence political trust.

The study was conducted as part of the Magistère Ingénieur Économiste at the Aix-
Marseille School of Economics (AMSE).

## Research Question
*To what extent do economic conditions and individual socio-demographic
characteristics influence the level of trust granted to the government?*

## Dataset & Variables
The analysis is based on the "Conditions de vie et aspirations des Français" survey
produced by CREDOC.
- Target Variable: CONFGOUV (Trust in government), recoded into a binary
variable (Trust vs. Mistrust) for logistic modeling.
- Key Explanatory Variables:
  - Income (REVTOT7): 7 categories of monthly income.
  - Education (DIPLOME): 7 levels of educational attainment.
  - Employment Status (SITUEMP3): Employed, Inactive, or Unemployed.
  - Demographics: Age (binned into 5 groups) and Gender.
  - Time Factor (ANNEFUZ2): Year of the survey to capture political and economic cycles.

## Methodology
We employed a rigorous econometric approach to ensure the robustness of our
findings:
  1. Descriptive Analysis: Contingency tables, Chi-squared tests, ANOVA, and T-
tests to identify initial correlations.
 
  2. Econometric Modeling: Comparison between a Multiple Linear
Regression and a Binary Logistic Regression.
  
  3. Model Selection: The Logistic model was preferred based on the Akaike
Information Criterion (AIC) (60,355 vs. 126,998 for the linear model).
  
  4. Diagnostic Tests:
     - Breusch-Pagan Test: Detected heteroscedasticity, justifying the move to a non-linear model.
     - VIF (Variance Inflation Factor): Confirmed the absence of multicollinearity (all indices near 1).
     - Ramsey RESET Test: Indicated that a non-linear functional form was more appropriate.

## Key Findings (Odds Ratios)
The logistic regression revealed that trust is deeply structured by social position:
- Income Effect: High-income individuals (>€4,000/month) are 44% more likely to trust the government compared to those earning less than €900.
- Education Effect: Individuals with a Master's degree or higher are 42% more likely to be confident than those without a diploma.
- Age Paradox: Trust follows a U-shaped relationship with age ; mistrust peaks during middle age (35-64 years old).
- Gender: Women are slightly less likely to trust the government than men (OR = 0.806).
- Political Cycles: We observed significant spikes in mistrust (e.g., 2017)followed by recoveries (2018), highlighting the impact of political changes.

## Repository Structure
- code/: Contains the complete R script for data cleaning, statistical testing, and visualization.
- report/: The final research paper (in French) detailing the methodology and theoretical framework.
- visuals/: PNG exports of the key graphs (Evolution of trust over time, Income effects).

## How to Run
R
- Required libraries
library(tidyverse)
library(questionr)
library(lmtest)
library(ggplot2)
- Load the analysis script
source("code/analyse.R")
