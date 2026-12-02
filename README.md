# Does Winning Football Games Pay Off? A Replication of Anderson (2017)

An R replication of Michael L. Anderson, "The Benefits of College Athletic Success: An Application of the Propensity Score Design," *The Review of Economics and Statistics* 99(1), 2017, 119–134 ([doi:10.1162/REST_a_00589](https://doi.org/10.1162/REST_a_00589)). The original code is in Stata; this version rebuilds the analysis in R and checks it line by line against the authors' do file.

## Question

Does winning college football games *cause* schools to receive more alumni donations? Winning isn't random: well-run schools may attract both good teams and generous donors. Anderson uses betting spreads to get around this. Bookmakers price in everything known about a team, so once you account for the spread, whether a team wins is close to luck.

## Method

1. **Propensity score.** A logit of game outcome on a 5th-degree polynomial of the betting line gives each team's probability of winning each game.
2. **Sequential treatment effects (STE).** The probability of a team's actual win-loss sequence is the product of its game probabilities. Each team-season is weighted by 1 / that probability (inverse probability weighting), and weights above the 90th percentile are trimmed.
3. **Regression.** The two-year change in alumni athletic donations is regressed on last season's wins, controlling for wins three seasons earlier, games played and year fixed effects, with standard errors clustered by school.

## Results

| | Paper | This replication |
|---|---|---|
| Effect of one win on athletic donations ($000) | 191.2 (65.0) | 191.2 (65.0) |
| N | 616 | 616 |
| Propensity score range | 0.005–0.994 | 0.005–0.994 |

Table 1 summary statistics (season wins, expected wins, donations, applicants) also match the paper.

## Extensions

- **Noise tests.** Adding random noise to the outcome leaves the estimate unbiased but lowers power. Noise correlated with unexpected wins biases the estimate from 191 to 561 and can't be detected; noise correlated with expected wins biases it to 309 because trimming leaves some imbalance.
- **Balance check.** The link between wins and expected wins falls from 0.203 (no weights) to 0.136 (trimmed weights) and 0.004 (full weights).
- **Stress tests.** Five altered versions of the outcome all give plausible estimates. Diagnostics (two-way clustering, a one-year-later outcome, and an expected-wins control) identify the likely problem in three of them.
- **Bad control.** Controlling for bowl-game appearance, which is caused by winning, cuts the estimate to 119.4 (82.4).

See `Anderson_Replication_slides.pdf` for the full write-up.

## Files

| File | Description |
|---|---|
| `anderson_replication.R` | Full analysis: data cleaning, propensity scores, IPW weights, main regression, noise tests, balance check, stress tests |
| `Anderson_Replication_slides.pdf` | Presentation of results |

## Running the code

The data is not included. Download Anderson's replication files from the paper's supplemental materials ([doi:10.1162/REST_a_00589](https://doi.org/10.1162/REST_a_00589)) and place `college data.dta`, `covers_data.dta` and `generate tables.do` in an `anderson_data/` folder next to the script. The stress-test steps (Steps 5a–5d) use a course-provided file, `data/stress_tests.csv`, which is not included.

Required packages: `haven`, `dplyr`, `fixest`, `ggplot2`.
