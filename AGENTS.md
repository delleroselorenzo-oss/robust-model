# AGENTS.md: instructions for AI coding agents

This file is for any AI agent (Codex, Cursor, Copilot, Gemini CLI, Claude Code, ...) asked to build a
model with this repository. Claude users get the same procedure, in more detail, in `SKILL.md`
(Italian). The R scripts also work without any agent: see `README.md`.

## What the user wants

The best statistical model **for the question asked**: a robust linear model for a quantity, a logistic for
yes/no, count, ordinal, multinomial or Cox models when y calls for them, with honest evidence on data the
model has never seen. The agent does the mechanical
work; **the user makes the substantive choices**. Never skip a checkpoint by guessing silently: if the
user is not available, take the most prudent option and write it at the top of your reply.

## Workflow

Run everything from the repository root. One JSON config per dataset (start from
`scripts/config_template.json`; the keys are documented there and in `SKILL.md`).

0. **Question and context first**: fill in `contesto` in the config (question, decision it serves,
   population, what is known at prediction time, costly errors, expected signs) *before* looking at any
   result. Ask only what is missing and would change the analysis. **Use everything already known**: the data
   documentation, the literature, previous analyses, your own knowledge (search if needed; never send user data).
   A published formula goes in `contesto.formule_note` with its source. It is the starting point: another method
   challenges it only with clear evidence on unseen cases, and **the user must approve** the replacement
   (`decisioni.supera_noto`).
1. **Explore**: `Rscript scripts/rm_run.R config.json profilo`
   Send the user `output/report_0_esplorazione.html`.
   **Checkpoint A**: ask the user (at most 4 questions, recommended option first):
   which y and research goal; which x are known only *after* y (leakage) and must be excluded;
   what to optimise, inferred from the question and confirmed (`obiettivo`): `"previsivo"` (default: each
   step is kept only if it lowers the error on unseen cases), `"interpretativo"` (few, significant terms)
   or `"effetto"` + `x_interesse` (how much one x matters: all controls stay in the model);
   guiding metric (`"tipico"` = MAE, `"media"` = RMSE, `"ordine"` = AUC for a binary y);
   time ordering (`tempo`, `trend`), repeated units (`gruppo`), totals and parts, high-cardinality
   categories (`effetti_gruppo`), whether a binary event is of interest. Write the answers in the config.
2. **Initial model**: `Rscript scripts/rm_run.R config.json iniziale`
   Send `output/report_1_iniziale.html` with its "In breve" sentence: how well the initial model
   (all x, no transformation) already predicts unseen cases.
3. **Robust model (+ logistic if needed)**: `Rscript scripts/rm_run.R config.json tutto`
   Look at `output/report_2_finale.html` before sending it (render it or take a screenshot).
   **Checkpoint B**: present only the PROPOSTA rows of `output/registro.csv` that change the model,
   each with your recommendation; write the user's choices under `decisioni` and run again.
4. **Report to the user in plain words**, reusing the sentences of the "In breve" box: error on unseen
   cases in units of y, gain over no model and over the initial model, how much the x explain,
   **which model is delivered and why** (the one that predicts better out of sample; on a tie, the
   simpler one, which may be the initial model). Always send all three reports.

## Rules

- Effects are associations, never causal claims.
- Every removed observation or variable must have a row in `registro.csv`: never drop data by hand.
- Weak signal is a result: say so plainly and say what data is missing (`cosa_manca` in the config).
- With a predictive goal the course procedure competes with elastic net, GAM and (for counts) negative
  binomial regression on the same unseen cases. Random forests, boosting and neural networks are out of scope.
- Always give the prediction interval with a prediction, and call "not certain" what the honest p-values do
  not confirm. New cases: `Rscript scripts/rm_prevedi.R <output> new.csv predictions.csv`.
- `tipo_y`: `conteggio` (`esposizione`), `ordinale` (`livelli_y`), `nominale`, `durata` (`colonna_evento`),
  `serie` (`tempo`, `frequenza`, `orizzonte`, `note_in_anticipo`: only variables whose future is known).
- Repeated units (`gruppo`): ask whether predictions are for new units or for units already in the data
  (`prevedi_per`: `unita_nuove` / `unita_note`); the answer changes both the winner and the stated error.

## Changing the code

- Read `references/lezioni_apprese.md` first: 168 numbered lessons, each from a real failure.
- **Never edit a script while an R process that uses it is running**: Rscript reads the file as it
  executes, and a half-edited file produces meaningless errors.
- After any change to `scripts/`, run the regression suite and compare with the reference:
  `Rscript scripts/rm_suite.R collaudi /tmp/suite` (about 17 minutes, 2 processes).
  Accept differences with `--aggiorna` only when they are improvements or justified changes.
- Record each new trap as a numbered lesson, and new thresholds in `references/regole_e_soglie.md`
  with their source ([C] course, [F] literature, [E] heuristic).
