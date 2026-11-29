# Acceptance test results (Decision Tree Pro v1.0)

Generated 2026-11-29 11:22 HST by tests/run_all.R.

| AT | Test | Status | Checks passed | Notes |
|---|---|---|---|---|
| AT1 | Any-Y routing | PASS | 10/10 |  |
| AT2 | Type override | PASS | 4/4 |  |
| AT3 | Edge-case file | PASS | 8/8 |  |
| AT4 | Regression engine vs rpart | PASS | 2/2 |  |
| AT5 | Classification G^2 / LogWorth | PASS | 5/5 |  |
| AT6 | Ordinal vs nominal X | PASS | 2/2 |  |
| AT7 | Interactive controls (desktop + phone) | PASS | 4/4 |  |
| AT8 | Go (CV / Validation, Test untouched) | PASS | 6/6 |  |
| AT9 | Partition tab | PASS | 7/7 |  |
| AT10 | Reports per set | PASS | 13/13 |  |
| AT11 | Scoring | PASS | 6/6 |  |
| AT12 | Tree-variables model by Y type | PASS | 10/10 |  |
| AT13 | Relative weights | PASS | 10/10 |  |
| AT14 | Profiler | PASS | 11/11 |  |
| AT15 | Labels and fallbacks | PASS | 10/10 |  |
| AT16 | n and warnings | PASS | 4/4 |  |
| AT17 | Theme and UX | PASS (local part) | 9/9 | Lighthouse accessibility score not measured on the box. |
| AT18 | Single file | PASS (local part) | 9/9 | Not run on a clean R 4.0.x install (box has R 4.5); syntax/package checks and tests 1/11/13 pass on the single file. |
| AT19 | Public repo and leak check | PASS (local part) | 1/1 | Local leak check only; the public repo does not exist yet (push waits for QA sign-off and the user). Current app repo untouched. |
| AT20 | QA sign-off | PENDING | - | Waiting for QA review. |
| AT21 | Three deliverables | PENDING | - | Repo, shinyapps.io deploy and the e-mailed .txt wait for QA's sign-off and the user's confirmation. |
| AT22 | Tooltips + shared glossary | PASS | 16/16 |  |

## All checks

| AT | Check | Result | Detail |
|---|---|---|---|
| AT1 | routing Attrition | PASS | classification tree, report has Misclassification/AUC, model Logistic |
| AT1 | routing species | PASS | classification tree, report has Misclassification/AUC, model Multinomial |
| AT1 | routing JobSatisfaction | PASS | classification tree, report has Misclassification/AUC, model Proportional odds |
| AT1 | routing strength | PASS | regression tree, report has RSquare/RMSE, model OLS |
| AT1 | routing price | PASS | regression tree, report has RSquare/RMSE, model OLS |
| AT2 | JobSatisfaction Continuous -> regression with leaf means | PASS |  |
| AT2 | JobSatisfaction Ordinal -> classification with 4 Prob columns | PASS |  |
| AT2 | numeric 0/1 set to Binary -> classification + confusion matrix | PASS |  |
| AT3 | ID column flagged and excluded | PASS |  |
| AT3 | constant column flagged and excluded | PASS |  |
| AT3 | currency text parsed as Continuous | PASS | 'spend' was stored as text with $ , or %; it was read as numbers. |
| AT3 | missing-Y rows dropped and counted | PASS | 15 dropped |
| AT3 | 120-level column triggers the lump warning | PASS | 'region_code' has over 50 levels; rare levels were lumped into 'Other' (68 levels remain). |
| AT3 | 120-level column (unlumped) still splits within 3 s | PASS | 0.00 s |
| AT3 | missing X shows '(or missing, n = k)' on the rule | PASS | usage_share < 0.5 / usage_share >= 0.5 (or missing, n = 174) |
| AT3 | no unhandled error growing the edge-case tree | PASS |  |
| AT4 | first split variable and cut match rpart | PASS | age < 21 vs rpart age < 21 |
| AT4 | SS reduction matches to 1e-6 relative | PASS | 71243.301478 vs 71243.301478 |
| AT5 | root G^2 equals hand 2x2 likelihood-ratio chi-square (1e-6) | PASS | 81.40157919 vs 81.40157919 |
| AT5 | LogWorth = -log10(m * p) as documented | PASS | 18.734685 vs 18.734685 (m = 1) |
| AT5 | G^2 also equals glm deviance drop | PASS |  |
| AT6 | ordinal color splits are always contiguous in the user order | PASS | 17 nodes checked |
| AT6 | a nominal X can group non-adjacent levels | PASS | A,C |
| AT8 | (a) default uses 5-fold CV on Training | PASS | 5-fold CV on Training |
| AT8 | (a) chosen size = max mean CV R-square in Split History | PASS | 3 vs 3 |
| AT8 | (a) Test rows never read during Go (poisoned Test rows give the same tree) | PASS |  |
| AT8 | (b) with Validation, Go picks max Validation R-square | PASS |  |
| AT8 | (c) seed 1 repeated runs give an identical tree | PASS |  |
| AT8 | (c) changing the seed changes the folds and the sets | PASS |  |
| AT9 | (a) default 70/30 +/- 1 row, seed 1, no Validation | PASS | 1029/0/441 |
| AT9 | (b) stratified: class % and Y-quintile shares within 2 points | PASS | class diff 0.0003; max quintile diff 0.0037 |
| AT9 | (c) 80/20 and 60/20/20 sizes +/- 1 row | PASS | 1176/0/294 882/294/294 |
| AT9 | (e) an uploaded 0/1/2 column is honored exactly | PASS |  |
| AT10 | regression R-square/RMSE/N per set match (1e-6) | PASS |  |
| AT10 | classification misclassification/AUC/confusion per set match (1e-6) | PASS |  |
| AT10 | ROC and lift curves computed per set | PASS |  |
| AT12 | variable list equals the tree's split variables | PASS | age,cement,water |
| AT12 | list updates after Prune | PASS |  |
| AT12 | Concrete: lm and R-square equals summary(lm)$r.squared | PASS |  |
| AT13 | (a) continuous: bars equal relaimpo LMG (1e-6) | PASS |  |
| AT13 | (c) in-house dominance with OLS R-square reproduces LMG (1e-6) | PASS |  |
| AT12 | IBM Attrition: glm binomial | PASS |  |
| AT12 | McFadden and Nagelkerke match the formulas (logistic, 1e-6) | PASS |  |
| AT13 | (b) categorical: bars equal brute-force general dominance of McFadden (1e-6) | PASS |  |
| AT13 | (d) nominal X dummies form one bar (Department) | PASS |  |
| AT12 | penguins species: multinom | PASS |  |
| AT12 | McFadden matches the formula (multinomial, 1e-6) | PASS |  |
| AT12 | JobSatisfaction Ordinal: polr or multinomial fallback with a notice | PASS | Proportional odds |
| AT12 | no linear probability model for any categorical Y | PASS |  |
| AT12 | ordinal X enter as a single numeric-score term | PASS |  |
| AT13 | (d) sorted, sum to 100% - OLS | PASS |  |
| AT13 | (d) sorted, sum to 100% - Logistic | PASS |  |
| AT13 | (d) sorted, sum to 100% - Multinomial | PASS |  |
| AT13 | (d) sorted, sum to 100% - Proportional odds | PASS |  |
| AT14 | OLS prediction equals predict(lm) (1e-8) and CI/PI bands match | PASS |  |
| AT14 | every trace point equals predict() (1e-8) | PASS |  |
| AT14 | logistic Prob equals predict(type='response') and CI is the back-transformed logit CI | PASS |  |
| AT14 | multi probabilities equal predict(type='probs') and sum to 1 | PASS |  |
| AT14 | ord probabilities equal predict(type='probs') and sum to 1 | PASS |  |
| AT14 | OLS extrapolation warning when h > 3p/n (and not at the means) | PASS | h 1.352 vs limit 0.017 |
| AT14 | Set to row copies the row and respects locks | PASS |  |
| AT15 | polr -> multinom fallback shows a visible notice | PASS | The proportional-odds assumption is violated (LR test p = 3.3e-269), so the model fell back to multinomial logistic. |
| AT15 | above the variable cap the top-variables notice appears | PASS |  |
| AT15 | model and fit statistic are named | PASS |  |
| AT15 | separation shows a visible notice | PASS | Logistic regression did not converge; the coefficients are unreliable. Possible separation: some groups are perfectly predicted, so some coefficients and odds r |
| AT11 | IBM 200-row file: 200 rows, predicted class, Prob[Yes]+Prob[No] = 1 (1e-9) | PASS |  |
| AT11 | download matches the screen | PASS |  |
| AT11 | unseen levels and missing X are flagged per row (renamed column mapped) | PASS | 5 unseen, 5 missing |
| AT9 | (d) each set downloads with the right row count | PASS | 1029/441/1470 |
| AT7 | Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below (server) | PASS | 0 1 0 1 0 2 1 TRUE |
| AT7 | Lock: Go keeps the path to the locked node and does not split it | PASS |  |
| AT11 | penguins file returns 3 probability columns | PASS |  |
| AT11 | regression predictions equal the leaf means | PASS |  |
| AT14 | setting a factor, Lock, Reset, Set to row, Remember Settings (server) | PASS | TRUE TRUE TRUE TRUE TRUE TRUE |
| AT14 | a factor change recomputes the prediction within 500 ms (server side) | PASS | 322 ms |
| AT10 | mosaic column widths are proportional to leaf n | PASS | 16:45 6:114 7:179 17:78 9:196 5:417 |
| AT10 | mosaic columns sorted from highest to lowest share of the chosen class | PASS | 0.556 0.535 0.168 0.167 0.087 0.048 |
| AT10 | the sort-level control reverses the order (No vs Yes) | PASS | 5 9 17 7 6 16 |
| AT10 | jittered plot: widths proportional to n and leaves sorted by mean (high to low) | PASS | 56.8 48.1 36.4 35.6 25.6 18.7 |
| AT10 | server: the sort-level control re-sorts the mosaic; bar widths = n share | PASS | 6,4,7,5 -> 5,7,4,6 |
| AT10 | a click is mapped by x position to the column under it (server) | PASS | selected 6 ; per column TRUE,TRUE,TRUE,TRUE |
| AT10 | the jitter/plot code leaves the global random stream untouched | PASS |  |
| AT5 | 30-level noise nominal X: LogWorth >= 2 in under 5% of 200 null runs (m = 2^(L-1)-1) | PASS | 0.0% of runs; median LogWorth 0.00 |
| AT15 | multinomial quasi-separation shows a visible notice | PASS | 1 Training row(s) with missing values in the model variables were left out (model n = 240). Possible separation: 161 Training row(s) are predicted with probabil |
| AT15 | no approximate-weights note on non-separated fits (IBM logistic; concrete OLS) | PASS |  |
| AT15 | separation: Tab 6 notice says the relative weights are approximate | PASS | 1 Training row(s) with missing values in the model variables were left out (model n = 240). Possible separation: 161 Training row(s) are predicted with probabil |
| AT15 | separation: weights chart title ends with '(approximate: separation)' (server render) | PASS | Total McFadden pseudo-R-square = 0.976 (Training n = 240) (approximate: separation) |
| AT13 | multinomial McFadden matches a tightly converged independent fit and does not depend on term order (1e-6) | PASS | app 0.620688017 vs 0.620688017; reversed order diff -2.2e-08 |
| AT5 | 30-level nominal X with a real effect still reaches LogWorth >= 2 | PASS | LogWorth 13.97 |
| AT16 | Tab 6 notice when Training rows with missing values are left out | PASS | 1 rows dropped; 1 Training row(s) with missing values in the model variables were left out (model n = 240). Possible separation: 161 Training row(s) are predict |
| AT22 | Flag and Level headers are mapped; unmapped headers get a key outside the glossary | PASS |  |
| AT22 | plain metric labels | PASS |  |
| AT16 | small-group wording 'Very small group, results unreliable' | PASS |  |
| AT2 | Ordinal Y above 20 classes is blocked like Nominal | PASS | simpleError |
| AT22 | glossary defines every required term | PASS |  |
| AT22 | every tooltip key in the code and the rendered UI exists in the glossary | PASS | 67 keys in rendered UI; bad:  |
| AT22 | Help tab renders every glossary term with identical wording | PASS |  |
| AT18 | single file is byte-identical to a fresh build-script run (no drift) | PASS |  |
| AT18 | .R and .txt are identical | PASS |  |
| AT18 | parses; no native pipe /> and no \(x) lambdas (parser tokens) | PASS |  |
| AT18 | uses only CRAN / recommended packages | PASS | shiny,rsconnect,htmltools,jsonlite,nnet,MASS,relaimpo,bslib,DT,plotly,htmlwidgets |
| AT18 | no R >= 4.1-only base functions (...names, gregexec, Sys.setLanguage) | PASS |  |
| AT18 | single file builds a Shiny app object | PASS |  |
| AT18 | test 1 in the single file: IBM Attrition -> classification tree | PASS |  |
| AT18 | test 11 in the single file: 200 rows, probabilities sum to 1 | PASS |  |
| AT18 | test 13 in the single file: weights sorted, sum to 100% | PASS |  |
| AT1 | UI badge: IBM Attrition -> Classification | PASS | Classification tree · Y = Attrition · binary |
| AT17 | light theme (white/#F5F6F8 background, #333 text) | PASS |  |
| AT17 | Upload and Load sample visible without scrolling at 1366x768 | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Data tab | PASS | 138 elements checked; 0 missing  |
| AT9 | (a) default shows only Training and Test cards | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Partition tab | PASS | 64 elements checked; 0 missing  |
| AT9 | (c) ticking Add a Validation set shows a third card | PASS |  |
| AT17 | Split / Prune / Go visible without scrolling at 1366x768 | PASS |  |
| AT7 | desktop: Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below | PASS | 0 1 0 1 0 2 1 TRUE |
| AT10 | real browser clicks on the mosaic select the column under the pointer (top/middle/bottom) | PASS | 18/18 correct over 3 columns  |
| AT16 | every node shows its n; nodes under 30 in any set carry the n<30 badge | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Tree tab | PASS | 67 elements checked; 0 missing  |
| AT16 | metrics table shows N for every set | PASS |  |
| AT10 | report shows confusion matrix, ROC and lift for each set (UI) | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Model report tab | PASS | 46 elements checked; 0 missing  |
| AT11 | UI: scored table shows 200 rows | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Score tab | PASS | 49 elements checked; 0 missing  |
| AT15 | Tab 6 names the model and the weights statistic | PASS |  |
| AT13 | (d) weights title shows the total McFadden value | PASS |  |
| AT14 | UI: changing a factor updates the prediction within 500 ms | PASS | 281 ms |
| AT14 | profiler has a draggable (editable) current-value line per cell | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Tree-variables model tab | PASS | 74 elements checked; 0 missing  |
| AT22 | Help tab shows the full glossary | PASS | 140 of 140 terms |
| AT22 | a tooltip shows the glossary wording on hover (Go button) | PASS |  |
| AT1 | UI badge: Concrete strength -> Regression | PASS | Regression tree · Y = strength · continuous |
| AT10 | real browser clicks on the jittered plot select the column under the pointer (top/middle/bottom) | PASS | 24/24 correct over 4 columns  |
| AT15 | Tab 6 shows OLS with LMG for a continuous Y | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Tab 6 (regression) | PASS | 47 elements checked; 0 missing  |
| AT1 | UI badge: penguins | PASS | Classification tree · Y = species · nominal |
| AT1 | UI badge: ibm_js | PASS | Classification tree · Y = JobSatisfaction · ordinal |
| AT1 | UI badge: diamonds | PASS | Regression tree · Y = price · continuous |
| AT17 | no raw R error text on any visited tab (desktop) | PASS |  |
| AT17 | no browser console errors (desktop) | PASS |  |
| AT17 | phone: primary controls reachable with >= 44 px targets | PASS |  |
| AT7 | phone (390 px): Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below | PASS | 0 1 0 1 0 2 1 TRUE |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone Tree tab | PASS | 68 elements checked; 0 missing  |
| AT17 | phone: one profiler cell per row | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone Tab 6 | PASS | 75 elements checked; 0 missing  |
| AT17 | no raw R error text (phone) | PASS |  |
| AT17 | no browser console errors (phone) | PASS |  |
| AT19 | tools/leak_check.sh passes on the tree and the history | PASS | docs/leak_check.log |
