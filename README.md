# robust-model

[![regression-suite](https://github.com/delleroselorenzo-oss/robust-model/actions/workflows/suite.yml/badge.svg)](https://github.com/delleroselorenzo-oss/robust-model/actions/workflows/suite.yml)

**A semi-automatic pipeline, in R, that starts from a research question and builds the statistical model
that answers it (a quantity, yes/no, counts, categories, time to an event, grouped data, time series), proves how well it predicts on
data it has never seen, and explains every decision in three HTML reports.**

The mechanical work is automatic: collinearity, transformations, interactions, model selection,
outliers, heteroskedasticity, bootstrap, out-of-sample verification. The substantive choices stay
with a human, at three checkpoints. It works on its own from the command line, and it is designed to
be driven by an AI agent (Claude, Codex, Cursor, Copilot, Gemini CLI...) that talks to the user at the
checkpoints.

> Reports, code comments and the lesson log are in Italian for now (the project started as a Data
> Mining course assignment). The pipeline itself is language-independent; translations are welcome.

## Why

A linear model done properly takes an analyst many hours: check collinearity, try Box-Cox, find the
shape of each predictor, test interactions, deal with influential points, robust standard errors,
bootstrap, and then verify on held-out data. Most of it is mechanical, and most of the mistakes are
silent: a model that looks good on the data used to fit it and predicts worse than the naive one.

This pipeline does that work in minutes and is honest about the result:

- every number that compares models is measured on **data never used to build them**;
- **what is optimised depends on the question**: by default prediction, so each step is kept only if it
  lowers the error on unseen data; alternatively explanation, or the effect of one variable of interest;
- the model delivered is **the one that predicts better on unseen data**, not the last one built: on a
  tie (within 2%) the simpler one wins, and if the initial model wins, the initial model is delivered;
- the course-style procedure **competes with other methods** (elastic net, GAM, negative binomial for counts)
  on the same unseen cases: a less readable method wins only if its error is at least 2% lower *and* the gain
  is larger than chance (one standard error; two below 300 cases);
- **what is already known is the starting point**: published formulas compete too, with their source. Another method
  challenges them only with clear evidence, and the replacement must be **approved by the user**;
- with repeated units (pupils in schools, visits of a patient) a **mixed model** joins in, and the check mimics the
  real use: new units, or new cases of units already seen;
- **time series** are judged by going back in time and forecasting with the data of that moment only;
- every prediction comes with an **interval**, whose real coverage is measured and reported;
- variables found by selection are re-tested honestly, and called "not certain" when they do not hold;
- weak signal is reported as such, with what data is probably missing.

## How it works

```
 question  ── what is asked, for which decision, what is known when predicting, expected signs (`contesto`)
 report 0  ── explore ──► checkpoint A: y, goal, leakage, metric, time, groups
 report 1  ── initial model (all x, no transformation), already measured on unseen data
           ── steps 0-7 on a build sample ─────────────────────────────────────────────
              missing data (mice) · collinearity (VIF, chi-norm, exact aliases)
              scale of y (Box-Cox, then chosen by cross-validation on the scale of y)
              shapes of x (optimal grouping, GAM → parametric forms, thresholds)
              interactions (ΔSBC screening, form chosen out of sample)
              selection (AIC/SBC hybrid) · influence (Cook / DFFITS, with safeguards)
              heteroskedasticity (BP, White, HC3 / cluster-robust) · bootstrap
           ── verification on unseen data (hold-out, future period, or CV of the whole procedure)
           ── competition between methods · prediction intervals · honest p-values · expected signs
 report 2  ── "In breve": error on unseen cases, gain over no model and over the initial model,
              which model is delivered and why · effects in units of y · what is missing
           ── checkpoint B: confirm or change the proposals ── (logistic model if needed)
```

Every decision is logged in `registro.csv` as **AUTO** (clear rule), **PROPOSTA** (needs judgement:
a default is chosen and shown to the user) or **UTENTE** (the user's choice, written in the config).

## All the datasets used so far

54 datasets: 16 in the first regression suite, 30 against published analyses (6 of them now also in the
suite, for counts, categories, durations, repeated units and time series), 8 from other trials.

### Regression suite

The same public datasets are re-run on every change (GitHub Actions): the 16 below, plus `quine`, `WVS`
(1,500 rows), `BEPS`, `gbsg`, `sleepstudy` and `Seatbelts` from the blind tests; `quine` and insurance also run with a
known formula. R² is measured on data never
used to build the model (fast mode of the suite).

| Dataset | n | y | Main difficulty | R² unseen: initial → final | Delivered |
|---|---:|---|---|---|---|
| Palmer penguins | 344 | body mass | small n, missing values | 0.86 → 0.86 | final (tie, simpler) |
| CEO salaries | 177 | salary | very skewed y | 0.13 → 0.15 | final |
| Student performance | 395 | final grade | weak signal, impossible zeros | 0.11 → 0.10 | final (tie, simpler) |
| Body fat | 71 | DEXA body fat | tiny n, twin predictors | 0.90 → 0.89 | initial |
| San Francisco rents | 63k | rent | time drift, 140-level factors | 0.64 → 0.75 | final |
| NYC flights + weather | 337k | arrival delay | weak signal, joined tables | 0.07 → 0.14 | final |
| Diamonds | 54k | price | non-linearity, extreme collinearity | 0.92 → 0.97 | final (error −49%) |
| Spotify songs | 28k | popularity | duplicated units, zero-inflated y | 0.12 → 0.12 | final (tie, simpler) |
| Board games | 10.5k | average rating | tag lists, ratings as averages (FGLS) | 0.37 → 0.42 | final |
| Bechdel movies | 1.8k | worldwide gross | numbers stored as text, post-release leakage | 0.38 → 0.39 | final |
| Titanic | 891 | survived (binary) | separation, missing ages | AUC 0.87 vs 0.86 | initial |
| Coffee ratings | 1.3k | cup points | narrow y, high-cardinality origin | 0.25 → 0.24 | final (tie, simpler) |
| California housing | 20.6k | house value | censoring at $500k, coordinates | 0.65 → 0.70 | final (+ logistic above the cap, AUC 0.95) |
| Bike sharing | 731 | registered rentals | forecasting the future, lagged leakage | 0.81 → 0.85 | final (next 5 months) |
| Medical insurance | 1.3k | charges | bimodal y, smoker × BMI threshold found automatically | 0.75 → 0.87 | final (error −44%) |
| Concrete strength | 1k | compressive strength | repeated mixes, total = sum of parts | 0.59 → 0.85 → 0.88 | elastic net (error −50%; it beat the final model by 13%) |

Where the initial model wins or ties, the pipeline says so and delivers it: the point is not that
every step always helps, but that you always know what helps on unseen data.

### Against published analyses

Four datasets the pipeline had never seen, with the library frozen and the rules written down first.
Every model is judged on the same unseen cases (10 × 5-fold cross-validation, same folds for everyone);
the pipeline redoes all its choices inside every fold. The test also exposed weaknesses, now fixed: the
last column is measured on the same data after the fixes, so it is **no longer a blind result**.

| Dataset | n | y | Published analysis | Error* published | Error* pipeline, blind | Verdict | After the fixes |
|---|---:|---|---|---:|---:|---|---:|
| Boston housing | 506 | house value ($1000s) | Harrison & Rubinfeld, 1978 | 2.86 | 2.56 | **better** (−10%) | 2.55 (2 × 5-fold) |
| CPU performance | 209 | relative performance | Venables & Ripley, *MASS* | 39.9 | 30.7 | tie (−23%, just short) | 29.1, better |
| Women's labour force (Mroz) | 753 | works, yes/no | Fox; Long | 0.216 | 0.215 | tie | 0.215, tie |
| Low birth weight | 189 | under 2.5 kg, yes/no | Venables & Ripley, *MASS* | 0.204 | 0.217 | **worse** (+6%) | 0.207, tie |

\* Mean absolute error for a numeric y, Brier score for a yes/no y: lower is better. "Tie" means that the
95% bootstrap interval of the difference includes zero. The wage variable was dropped from the Mroz data:
for women who do not work it is imputed, and it gave the pipeline a false advantage (it is now flagged).
On the CPU data the original authors' own predictions (Ein-Dor & Feldmesser, 1987) have a lower error,
24.3, but on the same cases they used to fit their model.

### Second blind test: 12 more datasets

Protocol written before the new code; library frozen; 5-fold cross-validation (3-fold above 5,000 rows) run end
to end as a user would: fit on one file, predict another. The published formula is refitted in every fold.

| Dataset | n | y | Published analysis | Error* published | Error* pipeline | Verdict | 90% interval covers |
|---|---:|---|---|---:|---:|---|---:|
| SLID | 4.1k | hourly wage | Fox | 4.68 | 4.65 | tie | 91.6% |
| Salaries | 397 | professors' salary | Fox & Weisberg | 16,979 | 16,856 | tie | 92.2% |
| bdf | 2.3k pupils, 131 schools | language score | Snijders & Bosker | 5.56 | 4.38 | better, but only thanks to more columns† | 91.0% |
| UN | 193 | infant mortality | Fox & Weisberg | 10.5 | 8.7 | **better** (−17%; −12% with equal columns) | 95.3% |
| Wells | 3k | switches well, yes/no | Gelman & Hill | 0.226 | 0.227 | tie | |
| Arrests | 5.2k | released, yes/no | Fox | 0.128 | 0.129 | tie | |
| Pima | 532 | diabetes, yes/no | Venables & Ripley | 0.148 | 0.148 | tie | |
| Ornstein | 248 | shared directors (count) | Fox | 7.75 | 7.79 | tie | 94.8% |
| quine | 146 | days absent (count) | Venables & Ripley | 13.1 | 11.0 | tie | 91.8% |
| WVS | 5.4k | opinion on poverty (ordered) | Fox | 0.181 | 0.181 | tie | |
| BEPS | 1.5k | vote (3 parties) | Fox & Andersen | 0.750 | 0.751 | tie | |
| gbsg | 686 | time to cancer recurrence | Sauerbrei & Royston | 0.703 | 0.684 | **worse** | |

\* MAE for quantities and counts, Brier for yes/no, RPS for ordered and log-loss for unordered categories (lower
is better); C-index for gbsg (higher is better). † With every column the pipeline had, a mixed model does 1%
better (4.33). Here the competition between methods almost never changed the model (−0.1% on average, never
harmful): it pays off where shapes are strongly curved or interactive (concrete: −13%).

### Third blind test: mixed models and time series

Same rules, equal columns for everyone. The "after" columns use the same data once the weaknesses were fixed on
*other* datasets, so they are no longer blind.

**Repeated units.** Error against the published mixed model (negative = pipeline better).

| Dataset | Units | Question | Published | Blind | Verdict | After | Against ignoring the units (after) |
|---|---|---|---|---:|---|---:|---:|
| MathAchieve | 160 schools | new schools | Raudenbush & Bryk | −0.2% | better, negligibly | −0.2% | 0% |
| MathAchieve | | known schools | | +2.3% | worse | +0.1%, tie | −2% |
| Blackmore | 231 girls | new girls | Fox | +7.0% | worse | +7.0%, worse | 0% |
| Blackmore | | known girls | | +13.8% | worse | +4.1%, worse | −32% |
| bacteria (yes/no) | 50 children | new children | Venables & Ripley | +0.9% | tie | +0.9%, tie | 0% |
| bacteria (yes/no) | | known children | | +15.7% | worse | +5.9%, tie | −8% |
| sleepstudy | 18 drivers | known drivers | Bates | −1.9% | tie | −2.0%, tie | −45% |
| Orthodont | 27 children | known children | Pinheiro & Bates | +0.7% | tie | +0.9%, tie | −35% |
| Oxboys | 26 boys | known boys | Pinheiro & Bates | 0.0% | tie | −5.2%, better | −91% |

**Time series.** 5 origins each, 12 months (or 8 years) ahead; "better" or "worse" beyond 5%.

| Series | Published model | Against repeating the past | Against the published model | Verdict |
|---|---|---:|---:|---|
| AirPassengers | Box & Jenkins | −44% | +7% | worse |
| USAccDeaths | Brockwell & Davis | +20% | −6% | better (but repeating last year was best) |
| ldeaths | Venables & Ripley | −31% | −33% | better |
| Seatbelts | Harvey & Durbin | −25% | −21% | better |
| LakeHuron | Brockwell & Davis | −10% | +28% | worse |
| Nile | Durbin & Koopman | −18% | +13% | worse |
| WWWusage | Makridakis | −39% | −6% | better |
| lynx | Campbell & Walker | −45% | −6% | better |

On average 26% less error than repeating the past and 5% less than the published models; 90% intervals covered 89%,
but only 65% on Seatbelts, where a new law changes the level halfway through. The method-choice rule was then changed
because of 200 trials on other series; on these eight it makes no difference overall (−4%).

### Starting from what is already known

In the tests above the published formulas were kept out of the competition. That was a fair exam of the search, but not
how a statistician works. 28 comparisons of the second and third tests were therefore repeated (no longer blind) with the published formula given
to the pipeline as known (`formule_note`).

- **Known formula kept** (what happens until the user approves a change): no loss left beyond 1%, except Blackmore, known
  girls (+2.4%), where the comparison favoured the expert: its way back from logarithms was chosen on the test cases.
  Without that, the gap is below 1%. Being level with the expert is expected here: it is the expert's formula.
- **New evidence always approved, without thinking**: a challenger appeared in 7 comparisons out of 28.

| Data | Error when the new method replaces the known one |
|---|---:|
| ldeaths | −23% |
| Seatbelts | −9% |
| Oxboys | −5% |
| UN | −3% |
| SLID | 0% |
| quine | +3% |
| USAccDeaths | +11% |

Four better, one equal, two worse: on average it helps (−4%), but not enough to be automatic. This is why the pipeline
shows the evidence and waits for a decision. Caution has a price too: on UN the course-style model had 15% less error
than the known formula, but with 193 countries the evidence was sufficient in only 3 folds out of 5.

### Other trials

Not redistributed here (course material, or licence to be checked).

| Dataset | n | y | Main difficulty | Result on unseen data: initial → final |
|---|---:|---|---|---|
| Hotel booking demand | 60k stays | average daily rate | time drift between 2016 and 2017 | R² 0.61 → 0.75 (2016), 0.64 → 0.76 (2017) |
| Ames housing | 2.4k | sale price | missing = absent, totals and parts | cross-validated RMSE $15,966 → $12,531 |
| Bank of Italy household survey | 1.2k | labour income | y leaking through its components | first trial, no unseen-data check |
| FIFA players | 18k | sprint speed | one x almost identical to y | MAE 4.11 → 4.12 (tie) |
| Student grades and family background (Kaggle) | 12k | final grade | weak signal, columns cut from y | R² 0.31 → 0.31 (tie) |
| Viral songs (Kaggle) | 10k | viral, yes/no | synthetic data, post-release leakage | AUC 0.79 → 0.79 (tie) |
| Sustainable energy (Kaggle) | 174 countries × 20 years | renewable share | repeated units | R² 0.64 → 0.71 by year, 0.64 → 0.72 by country |
| Maths grades, course version | 382 | final grade | 21-27% missing values, dropouts | error 1.43 → 1.28 points, with previous grades |

Example reports (open them in a browser): [`examples/`](examples/) — insurance, Titanic, concrete,
bike sharing, coffee.

## Quick start

Requirements: R ≥ 4.1 and
```r
install.packages(c("car", "MASS", "lmtest", "sandwich", "mice", "leaps", "mgcv",
                   "robustbase", "boot", "knitr", "jsonlite", "base64enc", "glmnet", "lme4", "forecast"))
```

```bash
git clone https://github.com/delleroselorenzo-oss/robust-model.git
cd robust-model
cp scripts/config_template.json my_config.json      # set "dati" (csv path), "y", "output"
Rscript scripts/rm_run.R my_config.json profilo     # report 0: exploration
Rscript scripts/rm_run.R my_config.json iniziale    # report 1: initial model
Rscript scripts/rm_run.R my_config.json tutto       # report 2: final model and competition between methods
Rscript scripts/rm_prevedi.R output/insurance new_cases.csv predictions.csv   # predictions with intervals
Rscript scripts/rm_prevedi.R output/sales 12 forecast.csv                      # time series: the next 12 periods
```

A minimal config:
```json
{
  "dati": "data/15_insurance.csv.gz",
  "y": "charges",
  "output": "output/insurance",
  "obiettivo": "previsivo",
  "metrica": "media"
}
```
`obiettivo` says what to optimise:

| `obiettivo` | The question sounds like | What the pipeline does |
|---|---|---|
| `previsivo` (default) | "predict", "how much will it cost" | stops at the last step within 2% of the lowest error on unseen data |
| `interpretativo` | "what does it depend on" | runs every step: few terms, all significant |
| `effetto` + `x_interesse` | "how much does X matter, other things equal" | keeps X and every control, and repeats the estimate under 5 specifications |

`contesto` states the question before any result is seen. It opens the reports, and the expected signs are
checked against the estimates: a surprise is something to explain, not just to report.

```json
"contesto": {
  "domanda": "How strong will a new concrete mix be?",
  "decisione": "Choose which mixes to test in the lab",
  "momento": "Before mixing: only doses and age are known",
  "segni_attesi": {"cement": "+", "water": "-"}
}
```

A published or previously used formula goes in the same place, with its source (up to three):

```json
"contesto": {
  "formule_note": [{"formula": "charges ~ age + bmi * smoker", "fonte": "last year's report"}]
}
```
It is judged on the same unseen cases and delivered unless another method is clearly better (at least 2% less error *and* a
gain above two standard errors; 20% for time series). Even then report 2 shows "new evidence to approve" and still delivers
the known formula, until you set `"decisioni": {"supera_noto": true}`. Repeated units: `(x | unita)`; series:
`"log ARIMA(0,1,1)(0,1,1)"`.

The kind of model follows from what y is:

| y | Model | Config |
|---|---|---|
| a quantity | robust linear | automatic |
| yes/no, or above a threshold | logistic | automatic if y is yes/no; `evento`: `"charges > 10000"` |
| a count | linear against negative binomial | automatic; `esposizione` if cases are observed for different times |
| ordered categories | ordinal logistic | `tipo_y`: `"ordinale"`, `livelli_y`: `["low", "medium", "high"]` |
| unordered categories | multinomial | automatic for text with 3-12 values |
| the next periods of a series | exponential smoothing, ARIMA, their average, regression | `tipo_y`: `"serie"`, `tempo`, `frequenza`, `orizzonte`, `note_in_anticipo` |
| repeated units (any y above, quantity or yes/no) | mixed model joins in | `gruppo`, `prevedi_per`: `"unita_nuove"` or `"unita_note"` |
| time to an event | Cox | `tipo_y`: `"durata"`, `colonna_evento`: column with 1 = happened, 0 = not yet |

All the keys (time ordering, groups, weights, two-part models, decisions to force) are documented in
`scripts/config_template.json` and `SKILL.md`. The configs in `collaudi/` are worked examples.

## Using it with an AI agent

- **Claude**: the repository is a Claude skill. Copy it into your skills folder (or upload `SKILL.md`
  with the scripts) and ask for "/modello-robusto" or "the best robust model for this dataset".
  `SKILL.md` is the full procedure, with the questions to ask at each checkpoint.
- **Other agents** (Codex, Cursor, Copilot, Gemini CLI, ...): `AGENTS.md` contains the same workflow
  in agent-neutral form: commands, checkpoints, rules, how to change the code safely.
- **No agent**: run the scripts yourself; the reports tell you what to decide.

## Built with AI

This project was developed in collaboration with an AI agent (Claude, by Anthropic), as a deliberate
test of how far AI can automate expert analytical work. The division of labour is the one the
pipeline itself follows: the human sets the goal, judges the trade-offs and decides at the
checkpoints; the AI implements, tests on real datasets and records what it learns.

The process is documented: `references/lezioni_apprese.md` holds **169 numbered lessons**, each from a
real failure on a real dataset (a rule that removed the strongest interaction, a model that
extrapolated to RMSE in the millions, a report that compared in-sample with out-of-sample numbers...),
with the fix. `references/regole_e_soglie.md` lists every threshold with its source (course material,
literature or heuristic).

## Limitations and roadmap

- Statistical models only (by design): linear, logistic, count, ordinal, multinomial, Cox, elastic net, GAM,
  mixed models, exponential smoothing, ARIMA.
  Random forests, boosting and neural networks are a separate future module.
- Not covered yet: many series at once (panels forecast jointly), several nested or crossed groupings, mixed models
  for categories and durations, competing risks.
- One table at a time; joins and feature engineering go in `codice_preparazione` (R code in the config).
- Reports and comments in Italian; English translation to do.
- To do: splitting `rm_lib.R` by phase, recording package versions in
  the outputs, a "high-cardinality factor" option as true mixed models.

## Repository layout

```
SKILL.md, AGENTS.md, CLAUDE.md   instructions for AI agents (Claude / any agent)
scripts/      rm_run.R (entry point), rm_lib.R (pipeline), rm_gara.R (competition, intervals, honest p-values),
              rm_famiglie.R (categories and durations), rm_serie.R (time series), rm_prevedi.R (predict new cases), rm_report.R (HTML),
              rm_suite.R (tests), rm_esperienza.R (which steps helped in past runs)
collaudi/     configs of the 25 checks (22 datasets, 2 of them also with a known formula) + riferimento.json (reference results)
data/         test datasets (see data/SOURCES.md for sources and licenses)
references/   lessons learned and thresholds
examples/     example HTML reports
docs/         test plan
```

## License

Code: MIT (see `LICENSE`). Datasets in `data/` keep their original licenses (`data/SOURCES.md`).
