# Beyond Goals
### Identifying Overlooked Attacking Talent Through Expected Goals and Performance Analytics

**Devina Saxena | Football Analytics & Recruitment**

[Read the Full Scouting Report](Beyond_Goals_Report.md)

## Project Overview

Goals alone do not always capture a player's attacking contribution. A player may consistently accumulate high-quality scoring opportunities without converting them into goals, making traditional scoring statistics an incomplete recruitment metric.

This project develops an expected goals (xG) model and a data-driven scouting framework using StatsBomb's open event data from the 2015/16 English Premier League season.

## Key Findings

- Analyzed **9,799 eligible shots across 380 matches**, covering 452 players.
- Developed two logistic regression models to estimate shot-level scoring probabilities.
- Achieved an out-of-sample AUC of **0.743** using shot geometry and shot characteristics.
- Screened 117 players with at least 30 eligible shots.
- Identified **nine persistent scouting candidates** supported by both our model and StatsBomb across two minimum shot thresholds.

## Model Performance

| Model | AUC | Brier Score | Log Loss |
|---|---:|---:|---:|
| Constant Baseline | 0.500 | 0.0810 | 0.300 |
| Geometry Model | 0.719 | 0.0759 | 0.274 |
| Extended xG Model | 0.743 | 0.0745 | 0.267 |
| StatsBomb Benchmark | 0.785 | 0.0680 | 0.247 |

Models were evaluated on held-out matches to prevent shots from the same match appearing in both training and testing datasets.

![Model Performance](figures/03_roc_comparison.png)

## From Expected Goals to Recruitment

Five-fold cross-validation was used to generate out-of-fold expected goal predictions for every eligible shot.

Player-level scoring output was then compared with expected goals using both the independently developed model and StatsBomb's benchmark.

![Player Performance](figures/05_player_performance.png)

The scouting framework identifies players whose expected goal rankings exceed their actual goal rankings and whose scoring output falls below expectations under both models.

## Scouting Shortlist

![Scouting Shortlist](figures/06_scouting_shortlist.png)

Three particularly interesting candidates emerged:

- **Wilfried Bony:** Largest consensus ranking gap among persistent candidates.
- **Aleksandar Mitrović:** Highest total expected goals among the nine persistent candidates under both models.
- **Christian Benteke:** Highest average shot quality according to our model among the persistent candidates.

These results identify players for further investigation rather than definitive recruitment recommendations.

## Technical Skills

- **R:** Data manipulation, statistical modeling and visualization
- **SQL and SQLite:** Relational database design and player-level data retrieval
- **Predictive modeling:** Logistic regression and probability estimation
- **Model evaluation:** ROC-AUC, Brier score, log loss and calibration
- **Sports analytics:** Expected goals, finishing performance and recruitment screening
- **Git and GitHub:** Version control and reproducible research

## Repository Structure

| Directory | Contents |
|---|---|
| `scripts/` | Data collection, cleaning, SQL database construction, modeling and recruitment analysis |
| `figures/` | Analytical visualizations |
| `data/` | Exported model evaluation and player-level results |

## Reproducibility

Run the six R scripts in numerical order from the project root. The scripts retrieve the source data, construct the analytical dataset and database, estimate the models and generate the final outputs.

Generated RDS datasets and SQLite databases are excluded from version control and can be recreated through the scripts.

## Limitations

This project uses one historical season and does not account for playing time, player positions, defensive pressure, goalkeeper positioning, transfer valuations or tactical suitability.

Underperformance relative to expected goals does not necessarily indicate future improvement or financial undervaluation. The shortlist should serve as a starting point for further statistical analysis and video scouting.

## Data Source

[StatsBomb Open Data](https://github.com/statsbomb/open-data)

English Premier League, 2015/16 season.
