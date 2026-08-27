# ModelPath

ModelPath is an English-language R Shiny application that narrows a statistical research question to a defensible model family.

It asks about:

1. Research purpose: descriptive, association, prediction, or causal.
2. Data structure: cross-sectional, time series, multivariate time series, panel, or repeated cross-section.
3. Outcome type: continuous, binary, ordered, nominal, or count.
4. A design-specific question about causal identification, time-series dynamics, or panel assumptions.

The result includes candidate models, the reason for the recommendation, pre-estimation checks, evaluation criteria, and the matching workflow.

## Run locally

Install R and the `shiny` package, then run:

```r
shiny::runApp()
```

Only the `shiny` package is required.

## Files

- `app.R`: user interface and server logic.
- `model_logic.R`: pure model-selection rules.
- `www/styles.css`: responsive visual design.
- `tests/logic_cases.csv`: decision-table cases for review.

## Privacy

The application contains no uploaded travel-company files, customer records, or order-level data.
