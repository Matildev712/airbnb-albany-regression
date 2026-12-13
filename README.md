# Airbnb Price Prediction in Albany (NY): Multiple Linear Regression

Building and validating a multiple linear regression model to explain and predict the price of Airbnb listings in Albany, following CRISP-DM.

> Regression Models · BSc in Data Science, ISCTE · 2025/26 · Group project (Beatriz Teixeira, Inês Reis, Leonor Neves and Matilde Valadas)
>
> **My contribution:** wrote most of the code: data preparation, model building and diagnostics.

![Airbnb listings in Albany](figures/mapa_albany.jpeg)

## Data
`listings.csv` from [Inside Airbnb](http://insideairbnb.com/) for Albany, plus a GeoJSON map of the city's neighbourhoods.

## Methods
- Cleaning and transformation (outliers in price, log transformations, distance to the city centre, macro-zones).
- Exploratory analysis: correlations and scatter plots.
- More than 20 candidate models: variable selection, non-linear terms (quadratic, logarithmic, polynomial), interactions.
- Assumption checks: residual plots, component-plus-residual plots, VIF, heteroscedasticity tests and robust standard errors.
- Train/test split with MAPE, RMSE, MAE and R².

## Key results
- The final model (10 predictors) explains **35.6% of the variation in log price** (adjusted R²); on the test set MAE ≈ 24.7 and MAPE ≈ 28%.
- Room type has the largest effect on price; annual availability, distance to the centre and the number of listings per host also matter, and the effect of distance depends on room type.
- Predictive power is moderate, which is expected: photos, host reputation and guest reviews are not in the data.

## Repository structure
```
analysis.R             full analysis and models
map.R                  map of listings
data/                  listings and neighbourhood boundaries
figures/               exploratory plots and model diagnostics
report/relatorio.pdf   final report (Portuguese)
```

## Tech stack
R · car · lmtest · sandwich · olsrr · lm.beta · sf · tigris · ggplot2
