# *Predicting Preventable Healthcare Utilization Based on Social Determinants of Health*

A county-level U.S. study of how social, economic, and environmental conditions relate to preventable hospitalizations.

**[Read the final paper (HTML)](https://chongwen7.github.io/Predicting-Preventable-Healthcare-Utilization/)**

## Project overview

This project examines county-level preventable hospitalization rates and evaluates the predictive value of social determinants of health. It compares a state fixed-effects model, Ridge and Lasso regression with state-level demeaning, and a random forest model.

## Key findings

- State context matters: models using only within-state variation had limited predictive performance, while incorporating state information improved performance.
- Average daily PM2.5 was the most consistent predictor across all models.
- Social connectedness and healthcare infrastructure also showed meaningful associations with preventable hospitalization rates.

These are observational findings and should not be interpreted as causal effects.

## About

- **Author:** Chongwen Wang
- **Affiliation:** Denison University
- **Course:** DA352 Advanced Predictive Method

## Repository Content
- rendered final paper (index.html)
- R codes used in my analysis. It includes detailed comments across the code explaining each step.
- The dataset that is extracted from the original *County Health Rankings & Roadmaps* project. It contains acknowledgement, the variables used for analysis, the description, sources, and years for the variables.
