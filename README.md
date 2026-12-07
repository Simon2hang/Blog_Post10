# Blog Post 10: Predicting F1 Points Finishes

This project uses machine learning to predict whether a Formula 1 driver will score championship points in a race.

The analysis compares:

- A simple grid-position benchmark
- Logistic Regression
- XGBoost


## Workflow

The data cover the 2022–2026 F1 seasons.

- 2022–2024: training data
- 2025: validation and XGBoost tuning
- 2026: final out-of-sample test

Models are evaluated using ROC-AUC, accuracy, precision, recall, and F1 score.

## Main Result

Both machine-learning models outperform the simple grid-position benchmark.

Logistic Regression performs slightly better than XGBoost on the 2026 test season and is also easier to interpret.

Qualifying position is the most important predictor of whether a driver scores points, while recent driver and constructor performance also provide useful information.
