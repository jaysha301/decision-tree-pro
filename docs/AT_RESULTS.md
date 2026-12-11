# Acceptance test results (Decision Tree Pro v1.4.0)

Generated 2026-12-10 12:03 HST by tests/run_all.R.

| AT | Test | Status | Checks passed | Notes |
|---|---|---|---|---|
| AT0 | Test scripts complete | PASS | 20/20 |  |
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
| AT14 | Profiler | PASS | 11/11 | Server recompute is checked at 500 ms or less; browser round trip is checked at 1 s or less. |
| AT15 | Labels and fallbacks | PASS | 10/10 |  |
| AT16 | n and warnings | PASS | 12/12 |  |
| AT17 | Theme and UX | PASS (local part) | 11/11 | Lighthouse accessibility score not measured on the box. |
| AT18 | Single file | PASS (local part) | 9/9 | Not run on a clean R 4.0.x install (box has R 4.5); syntax/package checks and tests 1/11/13 pass on the single file. |
| AT19 | Public repo and leak check | FAIL | 0/1 | Local leak check on the tree and history; v1.3.2 is not pushed (push waits for QA sign-off and the owner). Failed: tools/leak_check.sh passes on the tree and the history |
| AT20 | QA sign-off | PENDING | - | v1.3.1 signed off and published at 7bfc76a; v1.3.2 waits for QA review. |
| AT21 | Three deliverables | PENDING | - | v1.3.1 published; v1.3.2 push, tag and deploy wait for QA sign-off. |
| AT22 | Tooltips + shared glossary | PASS | 29/29 |  |
| AT24 | Hierarchical regression tab (v1.1) | PASS | 43/43 |  |
| AT25 | Explore data tab (v1.1) | PASS | 21/21 |  |
| V12 | Node menu, custom split and lock (v1.2) | PASS | 30/30 |  |
| V122 | Manual splits kept by Go, menu and legend fixes (v1.2.2, v1.3 S10) | PASS | 71/71 |  |
| AT26 | Bulk variable edits (v1.3) | PASS | 51/51 |  |
| AT27 | R Code tab and reproduction by Rscript (v1.3) | PASS | 42/42 |  |
| AT28 | Ordinal order inside Column roles (v1.3) | PASS | 20/20 |  |
| AT29 | Light visual redesign and step navigation (v1.3) | PASS | 40/40 |  |
| AT34 | Larger step tabs with local icons (v1.3.1) | PASS | 15/15 |  |
| AT30 | Algorithm toggle and labels (v1.4) | PASS | 18/18 |  |
| AT31 | Interactivity per algorithm (v1.4) | PASS | 69/69 |  |
| AT32 | Switching algorithms keeps each tree (v1.4) | PASS | 14/14 |  |
| AT33 | R Code follows the algorithm (v1.4) | PASS | 16/16 |  |
| AT35 | Explore correlation views (v1.4) | PASS | 61/61 |  |
| AT36 | Other methods: rule mining and SIRUS-style rules (v1.4) | PASS | 70/70 |  |
| AT37 | Auto dashboard (v1.4) | PASS | 39/39 |  |
| AT38 | Tab and step order follows the workflow (v1.4) | PASS | 16/16 |  |

## All checks

| AT | Check | Result | Detail |
|---|---|---|---|
| AT0 | tests/test_engine_at.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_engine_at.R wrote its results CSV with enough checks | PASS | at_engine_results.csv: 184 rows (min 184) |
| AT0 | tests/test_single_file_at.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_single_file_at.R wrote its results CSV with enough checks | PASS | at_single_file_results.csv: 10 rows (min 10) |
| AT0 | tests/test_ui_at.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_ui_at.R wrote its results CSV with enough checks | PASS | at_ui_results.csv: 129 rows (min 129) |
| AT0 | tests/test_v13_server.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_v13_server.R wrote its results CSV with enough checks | PASS | at_v13_server_results.csv: 63 rows (min 59) |
| AT0 | tests/test_v13_ui.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_v13_ui.R wrote its results CSV with enough checks | PASS | at_v13_ui_results.csv: 101 rows (min 97) |
| AT0 | tests/test_v14_algos.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_v14_algos.R wrote its results CSV with enough checks | PASS | at_v14_algos_results.csv: 88 rows (min 88) |
| AT0 | tests/test_v14_ui.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_v14_ui.R wrote its results CSV with enough checks | PASS | at_v14_ui_results.csv: 58 rows (min 48) |
| AT0 | tests/test_v14_explore.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_v14_explore.R wrote its results CSV with enough checks | PASS | at_v14_explore_results.csv: 61 rows (min 61) |
| AT0 | tests/test_v14_autodash.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_v14_autodash.R wrote its results CSV with enough checks | PASS | at_v14_autodash_results.csv: 40 rows (min 39) |
| AT0 | tests/test_v14_other.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_v14_other.R wrote its results CSV with enough checks | PASS | at_v14_other_results.csv: 71 rows (min 70) |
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
| AT7 | Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below after confirming (server) | PASS | 0 1 0 1 0 2 1 TRUE |
| AT7 | Lock: Go keeps the path to the locked node and does not split it | PASS |  |
| AT11 | penguins file returns 3 probability columns | PASS |  |
| AT11 | regression predictions equal the leaf means | PASS |  |
| AT14 | setting a factor, Lock, Reset, Set to row, Remember Settings (server) | PASS | TRUE TRUE TRUE TRUE TRUE TRUE |
| AT14 | a factor change recomputes the prediction within 500 ms (server side) | PASS | 114 ms |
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
| AT24 | OLS: F change, df and p match anova() for every step (1e-10) | PASS | 230.986 265.051 209.383 |
| AT24 | OLS: step-2 F change equals the hand formula ((RSS1-RSS2)/df1)/(RSS2/df2) | PASS | 265.051265 vs 265.051265 |
| AT24 | OLS: R-square, adjusted R-square and R-square change match summary(lm) | PASS |  |
| AT24 | OLS: step-1 F change equals the overall F of the block-1 model | PASS |  |
| AT24 | OLS: coefficient table per step equals coef(summary(lm)) | PASS |  |
| AT24 | verdict in plain language (explains N% more, is significant) | PASS | Step 2: adding age explains 14.2% more of the variation in strength and is statistically significant (F change(1, 1026) = 265.05, p < 0.001). |
| AT24 | OLS with category blocks (salary ~ controls, then gender): df1 = levels - 1 and F matches anova() | PASS | Step 2: adding Gender explains less than 0.1% more of the variation in MonthlyIncome and is not statistically significant (F change(1, 1466) = 0.06, p = 0.802). |
| AT24 | a non-significant block is called not significant | PASS | p = 0.802 |
| AT24 | logistic: LR chi-square, df and p match anova(glm, test = 'Chisq') | PASS | 57.6338 87.1934 46.3539 |
| AT24 | logistic: McFadden, McFadden change and Nagelkerke match the hand formulas | PASS |  |
| AT24 | multinomial: LR chi-square matches independent multinom fits (1e-4) with df = (classes - 1) x new terms | PASS | 273.848618 vs 273.848702 |
| AT24 | same listwise sample at every step (complete cases on Y and all block variables); per-step complete cases shown | PASS | n used 411; complete cases 585/411 |
| AT24 | unlimited blocks (8 here); a variable repeated in a later block is dropped with a note | PASS | 8 steps |
| AT24 | n<30 gives the 'Very small group, results unreliable' notice | PASS |  |
| AT24 | low events per variable gives a warning | PASS | Step 2: about 2.6 events per variable (smallest class n = 26, 10 terms); below 10, estimates may be biased. Step 2: some rows are predicted with probability nea |
| AT24 | no interaction terms: only main effects enter the models | PASS |  |
| AT24 | no e-notation in any hierarchical or EDA table (steps, LR / F change, coefficients, Cramer's V, missing) | PASS |  |
| AT24 | p shown as '< 0.001' below 0.001 and with 3 decimals otherwise; estimates with 3 significant digits | PASS | 0.003 0.002 0.577 0.006 |
| AT24 | separation: affected coefficient rows flagged 'Unreliable: groups perfectly separated' (islandTorgersen included), intercepts never | PASS | Chinstrap: islandDream, Chinstrap: islandTorgersen, Gentoo: islandDream, Gentoo: islandTorgersen |
| AT24 | no separation flags when separation does not fire | PASS |  |
| AT25 | heatmap text colour by luminance: white on dark cells (navy end), black on light cells, WCAG-AA (>= 4.5:1) on every cell, both signs incl. the #7A8088 end | PASS | min contrast 4.60; r=-1 -> #000000 (5.27); r=1 -> #FFFFFF |
| AT24 | rounding: a non-zero R-square / McFadden change is never shown as 0.0000 (shows '< 0.0001') next to a significant p | PASS | 0.3100 < 0.0001 |
| AT24 | tiny coefficients keep 3 significant digits (signif-based), e.g. -0.00004713 -> -0.0000471; odds ratios near 1 keep digits | PASS | 0.9999700 1.0000240 |
| AT24 | separation greying hits only the separated island dummies in penguins step 2, never bill_len; warning count equals the greyed rows | PASS | Chinstrap: islandDream, Chinstrap: islandTorgersen, Gentoo: islandDream, Gentoo: islandTorgersen |
| AT24 | planted perfect predictor (logistic): its dummies are greyed, x1 is not; non-separated fits (IBM logistic, Concrete OLS) grey nothing | PASS | gB, gC |
| AT24 | R1: R-square / Adj. R-square / McFadden / Nagelkerke show '< 0.0001' for non-zero values below 0.0001 (diamonds noise block), never 0.0000; tiny negative changes show 0.0000; fmt_est never prints all zeros | PASS | R2 = 1.60e-05 shown as '< 0.0001' |
| AT24 | R1: odds ratios below 0.001 show '< 0.001' (penguins intercepts), above 1000 show '> 1000', never '0.00' | PASS | < 0.001 3.95 > 1000 0.00177 < 0.001 4.10 < 0.001 < 0.001 |
| AT24 | R2: scale-free flag: bill_len in metres is never greyed, the island terms still are (same as in mm) | PASS | Chinstrap: islandDream, Chinstrap: islandTorgersen, Gentoo: islandDream, Gentoo: islandTorgersen |
| AT24 | m13: planted Leak = Attrition: LeakB is 'separated'; Age and OverTimeYes (SE inflated) are 'unstable', not 'separated'; glossary entry | PASS | (Intercept)=; Age=Unstable: SE inflated by separation elsewhere in the model; OverTimeYes=Unstable: SE inflated by separation elsewhere in the model; LeakB=Unre |
| AT24 | S3: a multiple-testing caveat appears with 3+ steps (not with 2), and in the p (change) glossary | PASS |  |
| AT24 | m3/m5/m11: McFadden verdict says 'raises McFadden pseudo-R-square by'; coefficient glossary says association; header 'Odds ratio' | PASS | Step 2: adding JobRole raises McFadden pseudo-R-square by 0.032 and is statistically significant (LR chi-square(8) = 41.51, p < 0.001). |
| AT24 | 'Unreliable' has a glossary entry (and the full row note too) | PASS |  |
| AT25 | S2: the missing summary states that rows with a missing Y are excluded (edge_cases: 15 of 600) | PASS | 15 row(s) with a missing Y (churned) are not included (the file has 600 rows), so churned shows 0 missing here. |
| AT25 | S1: Explore data flags groups with n<30 (IBM EducationField 'Human Resources', n = 27) | PASS | Groups with fewer than 30 rows: Human Resources (n = 27). |
| AT25 | m2/m6/m7: df1 notes ordered scores; heatmap glossary says pairwise complete rows; Cramer's V labelled uncorrected | PASS |  |
| AT25 | Pearson and Spearman heatmap values equal cor() | PASS |  |
| AT25 | sorted order is by mean /r/ (high to low); clustered order is a permutation of the variables | PASS | strength,cement,water,age,slag |
| AT25 | heatmap hover n is the pairwise complete count | PASS |  |
| AT25 | Cramer's V = sqrt(chi2 / (n (k-1))) and its p match chisq.test | PASS | V = 0.2461 |
| AT25 | missing-data summary counts equal is.na() and complete rows equal complete.cases() | PASS |  |
| AT25 | filter keeps the chosen categories or range | PASS |  |
| AT25 | Hierarchical and EDA tabs have no train/full toggle; no interaction picker | PASS |  |
| AT24 | server: Block 1 defaults to the tree's split variables | PASS | OverTime,JobLevel |
| AT24 | server: Add block has no cap (7 blocks after 5 clicks) | PASS |  |
| AT24 | server: Remove last block | PASS |  |
| AT24 | server: steps fit on the FULL data (n used = all complete rows, not Training) | PASS | 1470 rows |
| AT24 | label reads 'Full data, n = ...' | PASS | <span class="full-data-badge gtip" data-gloss="full_data" data-bs-title="These views use every row in your file that has a Y value, not only the Training set, s |
| AT25 | server: EDA uses the full data and labels it | PASS |  |
| AT25 | server: filter narrows the rows and the label shows both n | PASS |  |
| V12 | custom continuous split (IBM Age < 33.7): child n, rates, G^2 and LogWorth equal a manual calculation | PASS | n 574/896; G2 48.397712 vs 48.397712; LogWorth 11.458453 vs 11.458453 |
| V12 | custom nominal grouping (JobRole left group of 3 levels): child n, rates and G^2 equal a manual calculation | PASS | G2 44.623890 vs 44.623890 |
| V12 | custom regression cut (Concrete water < 180): child n, means, SS and LogWorth equal a manual calculation | PASS | SS 41744.8726 vs 41744.8726 |
| V12 | menu candidates are sorted from most to least significant (LogWorth) and show type, best split, LogWorth, SS and child n | PASS | age > cement > water |
| V12 | forced non-best split (3rd candidate, water) matches a single-split rpart on the same rule (child n, means, SS) | PASS | rpart n 640/390; SS 44939.7115 vs 44939.7115 |
| V12 | forced non-best classification split (Gender) matches a single-split rpart (class counts per child) | PASS | 501/87 / 732/150 |
| V12 | validation/test rows follow a forced custom split exactly like any split (predictions equal the Training child means by rule) | PASS |  |
| V12 | lock blocks Go: a locked leaf is never split; a locked internal node keeps exactly its own subtree; Split skips frozen nodes | PASS | unlocked Go: 26 nodes under 2; locked: 0; locked subtree: 4,5 |
| AT24 | S4: a 12 log-odds/SD predictor (not separated, z large) is not flagged; the warning says 'possible separation, or a very strong predictor' | PASS | Step 1: some rows are predicted with probability near 1 (possible separation, or a very strong predictor). / Step 2: some rows are predicted with probability ne |
| AT25 | m17: heatmap labels never show -0.00 | PASS |  |
| V12 | server: right-click/long-press input opens the menu for that node (root) with every candidate, top first | PASS |  |
| V12 | server: clicking a non-top variable in the menu splits the node on that variable's best split | PASS | StockOptionLevel |
| V12 | server: custom nominal split from the menu (Left/Right groups with move buttons) is applied to that node | PASS |  |
| V12 | server: custom continuous split via the draggable cut point is applied (cut 41.5) | PASS |  |
| V12 | server: Prune below from the menu removes the node's subtree | PASS |  |
| V12 | server: Lock from the menu locks the node, shows the lock icon, and blocks splitting it | PASS |  |
| V12 | server: Go after a menu lock does not grow the locked node | PASS |  |
| V122 | S5: Go (validation) keeps manual splits fixed (custom water < 180 at node 2, menu-chosen age at node 3, the path to them) and still grows below them, without locking | PASS | kept 2 manual; 42 nodes grown below node 2, 18 below node 3; Go chose 33 splits |
| V122 | S5: Go (cv) keeps manual splits fixed (custom water < 180 at node 2, menu-chosen age at node 3, the path to them) and still grows below them, without locking | PASS | kept 2 manual; 40 nodes grown below node 2, 16 below node 3; Go chose 31 splits |
| V122 | S5: an automatic split (Split button, not manual) is still re-chosen by Go; Go history counts the kept splits | PASS |  |
| V122 | m18: a 20 log-odds/SD predictor (z about 14, not separated) is not flagged; complete separation still is | PASS | z = 14.3 |
| V122 | m21: a custom split with a child under the Minimum size split is reported (n = 1 < 5); a normal one is not | PASS | Left child n = 1 is below the Minimum size split (5). |
| V122 | m22: the custom split reports both LogWorths; for the best split the adjusted one equals the menu value and the gap is log10(m) | PASS |  |
| V122 | m23: prunes that would remove or unsplit a locked node are detected (node itself, an ancestor, the Prune target) | PASS |  |
| V122 | m19: the Split and lock icons are inline SVG (no U+2442 or emoji font needed) | PASS |  |
| V122 | S5 server: a menu-click split is marked manual (user = TRUE), Go keeps it at the root, grows below it, says so, and the node shows a manual tag | PASS | StockOptionLevel; 7 splits |
| V122 | v1.3.1: Go status says 'split' or 'splits', never 'split(s)' | PASS | <p class="note">
  Go chose 7 splits using 5-fold CV on Training. The Test set was not used.
  <span class="go-kept gtip" data-gloss="manual_split" data-bs-titl |
| V122 | S6 server: the tree badge names the small set (Test n<30 (k)) and does not use a bare n<30 label | PASS | >Test n&lt;30 (15)< >Test n&lt;30 (21)< >Test n&lt;30 (21)< |
| V122 | server: the custom split controls render (numeric cut and a slider with its tooltip placed above the preview) | PASS |  |
| V122 | m21 server: the custom preview says the child is below the Minimum size split and Apply is blocked | PASS |  |
| V122 | m22 server: the custom preview shows both LogWorths, each labelled (unadjusted; adjusted with the number of candidate splits searched) | PASS |  |
| V122 | m23 server: Prune below over a locked subtree asks first (nothing removed), and prunes only after Prune anyway | PASS | 2 splits before |
| V122 | m23 server: the Prune button asks too when its target is a locked node; an unlocked prune runs at once | PASS | pending 2 |
| V122 | m23 server: after unlocking, Prune removes the split at once | PASS |  |
| V122 | S6: small_set_label names the set and its n | PASS |  |
| V122 | S6: the mosaic flags a leaf as small when Test n<30 even if Training n is 30 or more, with the set label | PASS |  |
| V122 | S6: a leaf with Training n>=30 and Test n>=30 stays unflagged; Training n<30 stays flagged when no other sets are given | PASS |  |
| V122 | m25: run_all.R exits with status 1 if any check fails | PASS |  |
| AT22 | glossary defines every required term | PASS |  |
| AT22 | every tooltip key in the code and the rendered UI exists in the glossary | PASS | 188 keys in rendered UI; bad:  |
| AT22 | Help tab renders every glossary term with identical wording | PASS |  |
| AT18 | single file is byte-identical to a fresh build-script run (no drift) | PASS |  |
| AT18 | .R and .txt are identical | PASS |  |
| AT18 | parses; no native pipe /> and no \(x) lambdas (parser tokens) | PASS |  |
| AT18 | uses only CRAN / recommended packages (plus ComplexHeatmap from Bioconductor, optional and guarded) | PASS | BiocManager,shiny,rsconnect,htmltools,jsonlite,partykit,nnet,MASS,relaimpo,ggcorrplot,ggplot2,grid,ComplexHeatmap,qgraph,circlize,GGally,ranger,DALEX,modelStudi |
| AT18 | no R >= 4.1-only base functions (...names, gregexec, Sys.setLanguage) | PASS |  |
| AT18 | single file builds a Shiny app object | PASS |  |
| AT18 | test 1 in the single file: IBM Attrition -> classification tree | PASS |  |
| AT18 | test 11 in the single file: 200 rows, probabilities sum to 1 | PASS |  |
| AT27 | single file: its R Code script runs with Rscript and reproduces the same tree, node n's, statistics, model and scores | PASS | exit 0 |
| AT18 | test 13 in the single file: weights sorted, sum to 100% | PASS |  |
| AT1 | UI badge: IBM Attrition -> Classification | PASS | Classification tree · Y = Attrition · binary |
| AT17 | light theme (v1.3 palette: #F6F7F9 page background, #1E2A38 dark slate text) | PASS | rgb(246, 247, 249) rgb(30, 42, 56) |
| AT17 | Upload and Load sample visible without scrolling at 1366x768 | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Data tab | PASS | 178 elements checked; 0 missing  |
| AT9 | (a) default shows only Training and Test cards | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Partition tab | PASS | 64 elements checked; 0 missing  |
| AT9 | (c) ticking Add a Validation set shows a third card | PASS |  |
| V122 | UI: a glowing, pulsing 'Right-click any node' hint sits just above the tree, with its glossary tooltip | PASS | {"pulse":true,"anim":"dtp-glow","mouse":true,"touch":false,"text":"Right-click any node","gloss":"node_menu","near":true} |
| V122 | UI: the hint does not animate when the user prefers reduced motion | PASS | none |
| V122 | UI: hovering the hint stops the pulse | PASS |  |
| V122 | UI m19: the Split button icon is an inline SVG that renders (no font glyph needed) | PASS |  |
| V122 | UI: the leaf graph (mosaic) sits above the tree | PASS |  |
| AT17 | Split / Prune / Go visible without scrolling at 1366x768 | PASS |  |
| V122 | UI m23: Prune Below on a locked node asks first (nothing removed until Prune anyway) | PASS | asked TRUE; splits while asking 2 |
| AT7 | desktop: Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below | PASS | 0 1 0 1 0 2 1 TRUE |
| AT10 | real browser clicks on the mosaic select the column under the pointer (top/middle/bottom) | PASS | 18/18 correct over 3 columns  |
| AT16 | every node shows its n; nodes under 30 in any set carry the n<30 badge | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Tree tab | PASS | 85 elements checked; 0 missing  |
| V122 | UI: the hint stops pulsing after the first menu open | PASS |  |
| V12 | UI: a real right-click on the root opens the node menu anchored at that node | PASS | menu at (378, 8), node bottom 644, left 386 |
| V12 | UI: the menu lists every candidate variable, most to least significant by LogWorth | PASS | OverTime > JobLevel > StockOptionLevel > JobRole |
| AT22 | every control/metric/chart/header has a glossary tooltip - node menu (open) | PASS | 125 elements checked; 0 missing  |
| V12 | UI: clicking a non-top variable in the menu splits the root on it (menu closes) | PASS | StockOptionLevel |
| V12 | UI: custom continuous split: dragging the cut point updates the numeric box and the live child-n preview | PASS | cut 37.110; left n 174 -> 277 |
| V122 | UI m22: the custom split preview shows both LogWorths, each labelled | PASS | LogWorth i 4.82 unadjusted (this exact split) ; 3.20 adjusted (as if found by searching 41 candidate splits of Age here) ; G^2 18.7 |
| AT22 | every control/metric/chart/header has a glossary tooltip - custom split dialog (continuous) | PASS | 143 elements checked; 0 missing  |
| V12 | UI: Apply makes the custom continuous split at that node | PASS | Age < 37.11
∷ |
| V12 | UI: custom nominal split: tapping a level moves it between the Left and Right groups (touch-size buttons) and the preview follows | PASS | Healthcare Representative, Human Resources, Manager, Manufacturing Director, Research Director, Research Scientist, Sales Executive |
| AT22 | every control/metric/chart/header has a glossary tooltip - custom split dialog (nominal) | PASS | 162 elements checked; 0 missing  |
| V12 | UI: Apply makes the custom nominal split at that node | PASS |  |
| V12 | UI: 'Show node details' opens the side drawer with the selected node and the candidate table (tree stays the main canvas) | PASS | drawer 951-1351 of 1366; Selected: Node 2 |
| V12 | UI: the scattered Selected node / Candidates panels are gone from the main page (they live in the drawer) | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - node drawer (open) | PASS | 153 elements checked; 0 missing  |
| V12 | UI: Prune below from the menu removes that node's subtree | PASS |  |
| V12 | UI: Lock from the menu shows the lock icon and Go does not grow the locked node | PASS | 4 splits after Go; lock icon TRUE; node 4 FALSE; menu before lock {"open":true,"node":"2","content_node":"2","left":378,"top":458.625,"bottom":760,"width":980," |
| V122 | UI S5: a menu-chosen root split survives Go (tagged manual); Go grows below it and says it kept it | PASS | StockOptionLevel; 7 splits; Go chose 7 splits using 5-fold CV on Training. The Test set was not used. It kept your 1 manual split fixed and grew below them. |
| V122 | UI S6: the n<30 badge names the set and its n (e.g. Test n<30 (21)) and matches every shown set under 30 | PASS | 15 nodes, 3 Test-only small; Test n<30 (15) / Test n<30 (21) / Test n<30 (21) |
| V122 | UI S7: the focus-class row in an n<30 node is grey/amber, not navy | PASS | 6 small focus cells; colour rgb(95, 107, 122) bg rgb(255, 244, 224) |
| V122 | UI S9/S10: the RENDERED mosaic legend swatches are at full opacity and their fill equals the bar colour of their class (Yes #1F3A5F, No #9AA0A6), distinct per class, even when the first leaf is small | PASS | ok; Yes fill #1F3A5F opacity 1 (bar #1F3A5F) / No fill #9AA0A6 opacity 1 (bar #9AA0A6) |
| V122 | UI S10: clicking a mosaic legend item does not hide or toggle any class (itemclick and itemdoubleclick are off) | PASS | undefined,undefined,true,true -> undefined,undefined,true,true |
| V122 | UI: focus class defaults to the event class (Yes); its Count and Rate are bold, larger and accent-coloured in every node that is not small; the mosaic sorts by it | PASS | 15 nodes; weight 700; colour rgb(31, 58, 95); size 15.2 vs 12.0; focus Yes sort Yes |
| V122 | UI: the tree toolbar items (Focus class, hint, legend, Reset layout, Fit tree) never overlap (1366 px) | PASS |  |
| V122 | UI: the focus-class picker and the mosaic sort class stay in sync both ways | PASS | No No Yes Yes |
| V122 | UI: branch lines are drawn for every child, width scales with n (1.5 + up to 16 px, mosaic-style), hover shows n, with a legend | PASS | 14 branches for 15 nodes; Branch to node 2: n = 440 (42.8% of Training) |
| AT22 | every control/metric/chart/header has a glossary tooltip - Tree tab (v1.2.1 tools) | PASS | 195 elements checked; 0 missing  |
| V122 | UI: dragging a node (mouse) moves it and the nodes below it by the pointer distance; branch lines follow; no split, no menu, no selection change | PASS | transform translate(150px, 66.6667px) (scale 0.60); sel 1 -> 1; splits 7 -> 7 |
| V122 | UI: a press that moves less than the threshold is still a click (selects the node) | PASS | 2 |
| V122 | UI: Reset layout puts every node back and the branches follow | PASS |  |
| V122 | UI m20 (1280 px): the larger menu shows the whole candidate table with every Custom button, no sideways scroll, no mid-word breaks, one-line action buttons | PASS | menu 980 px wide; broken:  |
| V122 | UI: the menu has a resize grip in its corner (with its glossary tooltip) | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - node menu (v1.2.1) | PASS | 195 elements checked; 0 missing  |
| V122 | UI: dragging the menu corner resizes it | PASS | 980 -> 820 px |
| V122 | UI: the menu can be dragged by its header and stays where it was put | PASS | moved (120, 50) |
| V122 | UI m24: a click that follows a grip resize ending outside the menu does not close it | PASS | open TRUE; click (388, 478); menu (412,502)-(772,702) |
| V122 | UI m31: a click inside the menu still works after a resize (it is not swallowed) | PASS |  |
| V122 | UI m20 (1024 px): every Custom button is fully visible, no sideways scroll, no mid-word breaks | PASS | menu 980 of 1009 px; broken:  |
| V122 | UI (1024 px): dragging works and branches follow | PASS | ends TRUE; moved TRUE |
| AT16 | metrics table shows N for every set | PASS |  |
| AT10 | report shows confusion matrix, ROC and lift for each set (UI) | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Model report tab | PASS | 46 elements checked; 0 missing  |
| AT11 | UI: scored table shows 200 rows | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Score tab | PASS | 49 elements checked; 0 missing  |
| AT15 | Tab 6 names the model and the weights statistic | PASS |  |
| AT13 | (d) weights title shows the total McFadden value | PASS |  |
| AT14 | UI: changing a factor updates the prediction within 1 s | PASS | attempt 1: updated in 316 ms |
| AT14 | profiler has a draggable (editable) current-value line per cell | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Tree-variables model tab | PASS | 74 elements checked; 0 missing  |
| AT24 | UI: hierarchical tab shows 'Full data, n = 1,470', 3 steps and a verdict per step | PASS | Step 1: adding JobLevel, OverTime, StockOptionLevel raises McFadden pseudo-R-square by 0.126 and is statistically significant (LR chi-square(3) = 163.46, p < 0. |
| AT24 | UI: no train/full toggle and no interaction picker on the tab | PASS |  |
| AT24 | UI: no e-notation in the rendered steps and coefficient tables; p shown as '< 0.001' or 3 decimals | PASS | (Intercept) -0.471 0.268 0.079 0.625 / JobLevel -0.374 0.227 0.099 0.688 / OverTimeYes 1.43 0.153 < 0.001 4.17 / StockOptionLevel -0.531 0.102 < 0.001 0.588 / G |
| AT22 | every control/metric/chart/header has a glossary tooltip - Hierarchical regression tab | PASS | 32 elements checked; 0 missing  |
| AT25 | UI: EDA shows 'Full data, n = 1,470', a heatmap, a distribution, a pairwise view and the missing summary | PASS |  |
| AT25 | UI: Spearman / clustered toggles redraw the heatmap | PASS |  |
| AT25 | UI: heatmap diagonal is blank (no value, no label) and labels cover only off-diagonal cells | PASS | {"n":6,"labels":30,"diagBlank":true,"noDiagLab":true,"okCol":true,"anyWhite":true,"whiteDark":true,"hoverOk":true} |
| AT25 | UI: heatmap label colour chosen by luminance (white on dark cells, black on light cells, >= 4.5:1 WCAG AA) | PASS | {"n":6,"labels":30,"diagBlank":true,"noDiagLab":true,"okCol":true,"anyWhite":true,"whiteDark":true,"hoverOk":true} |
| AT25 | UI: heatmap hover still shows r and n on every off-diagonal cell (diagonal says 'same variable') | PASS | {"n":6,"labels":30,"diagBlank":true,"noDiagLab":true,"okCol":true,"anyWhite":true,"whiteDark":true,"hoverOk":true} |
| AT16 | UI (S1): Explore distribution flags IBM EducationField 'Human Resources' (n = 27) with the n<30 badge and grey/amber bar | PASS | {"note":"n<30 Groups with fewer than 30 rows: Human Resources (n = 27).","badge":true,"cols":["#BFC4CA","#B26B00","#1F3A5F"]} |
| AT25 | UI: no e-notation in the rendered missing-values and Cramer's V tables | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Explore data tab | PASS | 52 elements checked; 0 missing  |
| AT22 | Help tab shows the full glossary | PASS | 320 of 320 terms |
| AT22 | a tooltip shows the glossary wording on hover (Go button) | PASS |  |
| AT1 | UI badge: Concrete strength -> Regression | PASS | Regression tree · Y = strength · continuous |
| AT10 | real browser clicks on the jittered plot select the column under the pointer (top/middle/bottom) | PASS | 24/24 correct over 4 columns  |
| V122 | UI: for a continuous Y every node that is not small highlights its mean (bold, accent colour) | PASS |  |
| AT15 | Tab 6 shows OLS with LMG for a continuous Y | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Tab 6 (regression) | PASS | 47 elements checked; 0 missing  |
| AT1 | UI badge: penguins | PASS | Classification tree · Y = species · nominal |
| AT1 | UI badge: ibm_js | PASS | Classification tree · Y = JobSatisfaction · ordinal |
| AT1 | UI badge: diamonds | PASS | Regression tree · Y = price · continuous |
| AT24 | UI: warnings and notes show (common sample, separation) next to the verdicts | PASS | Step 2: some rows are predicted with probability near 1 (possible separation, or a very strong predictor). 4 coefficient row(s) are flagged in the coefficient t |
| AT24 | UI: separation flags rows (islandTorgersen included) with the note, greyed out, and a note under the table | PASS | Chinstrap: islandDream, Chinstrap: islandTorgersen, Gentoo: islandDream, Gentoo: islandTorgersen |
| AT24 | UI: no e-notation in the separated-step tables | PASS |  |
| V122 | UI responsive: at 1280x720 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| V122 | UI responsive: at 1366x768 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| V122 | UI responsive: at 1440x900 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| V122 | UI responsive: at 1920x1080 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| V122 | UI responsive: at 375x812 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| V122 | UI responsive: at 390x844 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| V122 | UI phone: the tree toolbar items never overlap | PASS |  |
| V122 | UI phone: a tree wider than the screen opens centred on the root node; the Focus class picker shows its value; the leaf graph legend does not overlap its axis title, which fits the chart | PASS | picker 120 px; axis title 271 of 286 px |
| V122 | UI: no tooltip is left stuck on screen after changing tabs | PASS |  |
| V122 | UI phone: Fit is on by default after Go, at a readable scale (at least 0.6, smallest node text at least 11 px), with sideways pan if the tree is still wider than the box (branches still meet the nodes) | PASS | scale 0.93; smallest text 11.0 px; 782 px in a 286 px box; overflow auto |
| V122 | UI phone: the fitted tree box is tall enough for its padding (no leftover vertical scrollbar) | PASS | scrollH 485 / clientH 485 |
| V122 | UI phone: a short 'swipe sideways to see more' hint shows when the fitted tree is still wider than its box | PASS | hint TRUE; 782.302185058594 px in 286 px box |
| V122 | UI: pressing Fit tree returns to full size; pressing again scales it down only as far as a readable size (smallest node text at least 11 px) and keeps pan if it is still wider than the box | PASS | off 1.00 -> on 0.93 (smallest text 11.0 px) |
| AT17 | no raw R error text on any visited tab (desktop) | PASS |  |
| AT17 | no browser console errors (desktop) | PASS |  |
| AT17 | phone: primary controls reachable with >= 44 px targets | PASS |  |
| AT7 | phone (390 px): Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below | PASS | 0 1 0 1 0 2 1 TRUE |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone Tree tab | PASS | 87 elements checked; 0 missing  |
| V122 | phone: the hint reads 'Long-press any node' | PASS | Long-press any node |
| V12 | phone: a long-press on the root opens that node's menu as a bottom sheet (full width, docked at the bottom) | PASS | sheet 253-844, width 390 of 390 |
| V122 | phone m20: the menu columns fit the screen (no sideways scroll), no mid-word breaks, Custom visible, one-line action buttons | PASS |  |
| V122 | phone m20: Split, Prune and Go are the same height (Prune label does not wrap) | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone node menu (open) | PASS | 127 elements checked; 0 missing  |
| V12 | phone: the node panel is a bottom sheet (full width, docked at the bottom, at most 70% of the screen) | PASS | sheet 253-844 of 844 |
| V122 | phone S5: a tap on a variable in the sheet splits on it; Go keeps that manual root split (tagged manual) and says so | PASS | StockOptionLevel; splits after the tap 1; menu open TRUE |
| V122 | phone: dragging a node by its grip (touch) moves it; branches follow; no split, no menu | PASS | moved (40, 60); room (72, 450) box 286x591 node 189x116 |
| V122 | phone m26: a node dragged toward the edge stays inside the tree area (not clipped off-canvas) | PASS | node (134,388)-(334,532) box (52,350)-(338,941) wide=FALSE |
| V122 | phone m33: no empty-looking sliver of a neighbour node at the tree edge after a drag | PASS | 0 slivers |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone Tree tab (v1.2.1) | PASS | 197 elements checked; 0 missing  |
| V122 | phone m35: v122_phone_tree is a fresh capture, not a copy of v121_phone_dragged | PASS |  |
| AT17 | phone: one profiler cell per row | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone Tab 6 | PASS | 84 elements checked; 0 missing  |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone Hierarchical tab | PASS | 32 elements checked; 0 missing  |
| AT25 | phone: EDA charts fit the 390 px screen | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone EDA tab | PASS | 53 elements checked; 0 missing  |
| AT17 | no raw R error text (phone) | PASS |  |
| AT17 | no browser console errors (phone) | PASS |  |
| AT26 | server: a bulk type change sets the Assigned type for every selected column that can take it | PASS |  |
| AT26 | server: Y and a constant column are skipped (Y is changed on its own row; the constant stays Excluded), and only they | PASS | Education,JobLevel |
| AT26 | server: Undo is available after a bulk change and lists the changed columns | PASS |  |
| AT26 | server: Undo restores the last bulk change exactly (types and roles) | PASS |  |
| AT26 | server: a bulk role change sets Role for every selected column; Y keeps its role | PASS |  |
| AT26 | server: the bulk-ignored columns leave the model (not among the predictors) | PASS |  |
| AT26 | server: setting X on columns without a modeling type is refused (nothing changes; Undo still holds the last real change) | PASS |  |
| AT26 | server: an empty selection changes nothing | PASS |  |
| AT28 | server: an inline Set order control and a short order preview appear in Ordinal rows only | PASS |  |
| AT28 | server: Set order opens a compact editor in that row with drag handles, up/down arrows and Reset | PASS |  |
| AT28 | server: a drag-and-drop order (lvl_set) becomes the column's level order | PASS |  |
| AT28 | server: the order feeds the splits (Education's best split keeps a prefix of the new order on the left) | PASS | 5,4 |
| AT28 | server: the up/down arrows still reorder (accessibility) | PASS |  |
| AT28 | server: an order that is not a permutation of the levels is ignored | PASS |  |
| AT28 | server: Reset returns to the natural order | PASS |  |
| AT27 | server: a new tree action adds its step to the script | PASS |  |
| AT27 | server: Undo removes the step from the script; Redo puts it back | PASS |  |
| AT27 | script header names R and each package with its version, and the install line (CRAN only) | PASS | # R >= 4.0 (written on R 4.5.0). Packages: BiocManager 1.30.27, ComplexUpset 1.3.3, kernelshap 0.9.1, MASS 7.3.65, nnet 7.3.20, nuggets 2.2.4, partykit 1.3.2, p |
| AT27 | script Generated line includes a time zone (or a numeric UTC offset) | PASS | # Generated 2026-12-10 11:40 HST. Every action you took in the app, in order (undone steps left out). |
| AT27 | script Done line says split/splits and node/nodes, never 'split(s)' or 'node(s)' | PASS |  |
| AT27 | script parses and uses no R 4.1+ syntax (no /> or \(x)), so it runs on R 4.0 | PASS |  |
| AT27 | script uses CRAN / recommended packages only (ComplexHeatmap, optional and from Bioconductor, is the one exception), and no Shiny | PASS | DALEX,modelStudio,htmlwidgets,htmltools,ranger,partykit,ggcorrplot,ggplot2,grid,ComplexHeatmap,circlize,qgraph,GGally,BiocManager,nnet,MASS,relaimpo,rpart,kerne |
| AT27 | script records every action type: load, types, bulk + undo, ordinal orders, exclusions, partition and seed, Go, manual / custom / auto splits, prunes, locks, settings, report, model, scoring, hierarchical blocks, EDA (and its plots) | PASS | 22 action types |
| AT27 | script is commented by step, in order (load, columns, outcome, Explore data, partition, tree, report, model, scoring, hierarchical) | PASS | Load the data / Column types, roles, bulk edits and ordinal orders (in the order you made them) / Outcome (Y) and modeling frame / Explore data (full data): cor |
| AT38 | R Code: the steps follow the tab order (Explore data comes right after the outcome and before Partition; hierarchical after scoring) | PASS | data>data>data>eda>partition>tree>report>model>score>hier>rcode |
| AT27 | manual splits are written as explicit rules (cut point or level list) with the rule in words | PASS |  |
| AT27 | Download .R returns the same script as the R Code tab | PASS |  |
| AT27 | optional R Markdown export: a YAML header and one R chunk per step | PASS |  |
| AT27 | R Code tab view: a step outline, the full script (engine block collapsible) and line count | PASS |  |
| AT27 | reproduction A (IBM: bulk edits, ordinal order, Go, menu/custom/auto splits, lock, prune, model, scoring, hierarchical, EDA): the downloaded script runs on its own with Rscript (exit 0, 5s) | PASS |   LR chi-square df p (change) Nagelkerke / 1        133.05  2    < 0.001     0.1475 / 2         14.66  2    < 0.001     0.1630 / - Step 1: adding OverTime, JobL |
| AT27 | reproduction A (IBM: bulk edits, ordinal order, Go, menu/custom/auto splits, lock, prune, model, scoring, hierarchical, EDA): same splits (node, variable, rule) as the app | PASS | 1 OverTime; 2 JobLevel |
| AT27 | reproduction A (IBM: bulk edits, ordinal order, Go, menu/custom/auto splits, lock, prune, model, scoring, hierarchical, EDA): same node n's and node statistics (counts / mean, SD, LogWorth) | PASS | 5 nodes; n = 1029,736,293,279,457 |
| AT27 | reproduction A (IBM: bulk edits, ordinal order, Go, menu/custom/auto splits, lock, prune, model, scoring, hierarchical, EDA): same model-report statistics for every set | PASS | Training, Test |
| AT27 | reproduction A (IBM: bulk edits, ordinal order, Go, menu/custom/auto splits, lock, prune, model, scoring, hierarchical, EDA): same tree-variables model fit and relative weights | PASS | OverTime 57.29; JobLevel 42.71 |
| AT27 | reproduction A (IBM: bulk edits, ordinal order, Go, menu/custom/auto splits, lock, prune, model, scoring, hierarchical, EDA): same hierarchical regression steps | PASS | 2 steps |
| AT27 | reproduction A (IBM: bulk edits, ordinal order, Go, menu/custom/auto splits, lock, prune, model, scoring, hierarchical, EDA): same scored predictions | PASS | 200 rows |
| AT27 | reproduction A: the EDA plots are written (decision_tree_pro_eda.pdf) | PASS |  |
| AT28 | the ordinal order is in the R script (levels_map) and in the model frame used by the tree | PASS |  |
| AT27 | script B records the Validation partition (60/20/20, seed 7) | PASS |  |
| AT27 | reproduction B (penguins: 3 classes, Validation set, Split, prune, custom level-group split, Go): the downloaded script runs on its own with Rscript (exit 0, 3s) | PASS | 2    bill_len      1  77.46523 0.20011278 / 1      island      1  57.43321 0.14836488 / 3    bill_dep      1  18.54260 0.04790035 / 5   body_mass      0   0.000 |
| AT27 | reproduction B (penguins: 3 classes, Validation set, Split, prune, custom level-group split, Go): same splits (node, variable, rule) as the app | PASS | 1 flipper_len; 2 island; 3 bill_dep; 4 bill_len |
| AT27 | reproduction B (penguins: 3 classes, Validation set, Split, prune, custom level-group split, Go): same node n's and node statistics (counts / mean, SD, LogWorth) | PASS | 9 nodes; n = 206,130,76,74,56,71,5,34,40 |
| AT27 | reproduction B (penguins: 3 classes, Validation set, Split, prune, custom level-group split, Go): same model-report statistics for every set | PASS | Training, Validation, Test |
| AT27 | script C carries the sample's preset ordinal orders and the arrow change | PASS |  |
| AT27 | reproduction C (diamonds: regression, ordinal orders, depth 3, menu split, model, hierarchical): the downloaded script runs on its own with Rscript (exit 0, 4s) | PASS |    F change df1  df2 p (change) / 1 29,268.90   1 4998    < 0.001 / 2    307.58   2 4996    < 0.001 / - Step 1: adding carat explains 85.4% of the variation in  |
| AT27 | reproduction C (diamonds: regression, ordinal orders, depth 3, menu split, model, hierarchical): same splits (node, variable, rule) as the app | PASS | 1 cut; 2 carat; 3 x; 4 carat; 5 z; 6 z; 7 y |
| AT27 | reproduction C (diamonds: regression, ordinal orders, depth 3, menu split, model, hierarchical): same node n's and node statistics (counts / mean, SD, LogWorth) | PASS | 15 nodes; n = 3500,2156,1344,1828,328,995,349,1136,692,215,113,777,218,252,97 |
| AT27 | reproduction C (diamonds: regression, ordinal orders, depth 3, menu split, model, hierarchical): same model-report statistics for every set | PASS | Training, Test |
| AT27 | reproduction C (diamonds: regression, ordinal orders, depth 3, menu split, model, hierarchical): same tree-variables model fit and relative weights | PASS | carat 32.67; x 24.19; z 22.98; y 19.51; cut 0.65 |
| AT27 | reproduction C (diamonds: regression, ordinal orders, depth 3, menu split, model, hierarchical): same hierarchical regression steps | PASS | 2 steps |
| AT28 | server: for a built-in sample, Reset returns to the order it comes with (diamonds clarity I1 < SI2 < ... < IF) | PASS |  |
| AT29 | theme is light only: page background is near-white and text is dark (no dark mode) | PASS | #F6F7F9, #353F4C, #1F3A5F |
| AT29 | one accent colour: primary is the navy #1F3A5F | PASS |  |
| AT29 | design layer respects reduced motion and has no dark colour scheme | PASS |  |
| AT38 | tab order: TAB_ORDER, the rendered nav links and the step numbers all follow the workflow order (Data, Explore, Partition, Tree, Report, Model, Score, Hierarchical, Other methods, Auto dashboard, R Code, Help) | PASS | data>eda>partition>tree>report>model>score>hier>othermethods>autodash>rcode>help |
| AT38 | tab order: the step list in app.js (progress ticks and meter) is the same order, without Help | PASS | data>eda>partition>tree>report>model>score>hier>othermethods>autodash>rcode |
| AT38 | tab order: the progress meter starts at 0 of 11 steps, matching the 11 steps in app.js | PASS |  |
| AT29 | step navigation: twelve numbered steps (Data ... Other methods, Auto dashboard, R Code, Help) and a progress meter | PASS |  |
| AT34 | each of the twelve steps has its matched local icon (table, split, hierarchy, chart, target, bars, layers, magnifier, rule dots, speedometer, brackets, question mark) | PASS | data=table, partition=layout-split, tree=diagram-3, report=graph-up, score=bullseye, model=bar-chart, hier=layers, eda=search, othermethods=rules, autodash=spee |
| AT34 | step icons are inline SVG from the bundled set (no external icon font or CDN) | PASS |  |
| AT29 | every tooltip key on the page exists in the shared glossary (new v1.3 controls included) | PASS |  |
| AT28 | the separate, disconnected Ordinal level order panel is gone (the order lives in the Column roles row) | PASS |  |
| AT29 | version is 1.4.0 | PASS |  |
| AT29 | UI: the top bar is sticky from page load | PASS |  |
| AT29 | UI desktop: light theme only (light page, white navbar, dark text; no large dark panels) | PASS | bg 0.93, nav 1.00, text 0.022; dark:  |
| AT29 | UI desktop: clear step navigation: 12 numbered steps on one row, all visible at 1366 px, with a progress meter | PASS | 12 links; 2 of 11 steps done; active data |
| AT29 | UI: the primary action (Go) is prominent: solid accent button, light text, at least 38 px tall | PASS | h 45, bg lum 0.041 |
| AT29 | UI: in the redesigned tree every node shows n and every node under 30 keeps its n<30 badge and dashed amber outline (never highlighted) | PASS | 23 nodes, 10 small |
| AT29 | UI: progress advances as steps are finished (ticks on finished steps) | PASS | 2 -> 4: data,partition,tree,report |
| AT26 | UI: every Column roles row has a checkbox | PASS | 35 rows |
| AT26 | UI: with nothing selected the bulk buttons are disabled and the count reads 0 | PASS |  |
| AT26 | UI: Undo bulk edit is hidden until there is something to undo | PASS |  |
| AT26 | UI: clicking row checkboxes selects them and the count shows 2 | PASS | Attrition,DailyRate |
| AT26 | UI: shift-click selects the whole range from the last clicked row | PASS | 7 selected: Attrition,DailyRate,Department,DistanceFromHome,Education,EducationField,EmployeeCount |
| AT26 | UI: clicking a selected row clears it (count 6) | PASS |  |
| AT26 | UI: the header checkbox selects every row | PASS |  |
| AT26 | UI: Select none clears the selection | PASS |  |
| AT26 | UI: Select all in the bulk bar selects every row | PASS |  |
| AT26 | UI: the bulk bar sets the Assigned type of every selected row at once (3 rows -> Nominal), and the selection survives the table refresh | PASS | Ordinal,Ordinal,Ordinal -> Nominal,Nominal,Nominal ; checked: Education,JobLevel,StockOptionLevel ; count 3 |
| AT26 | UI: after the bulk Set type, each of the three selected checkboxes is still checked() | PASS | Education,JobLevel,StockOptionLevel |
| AT26 | UI: an Undo last bulk change button appears | PASS |  |
| AT26 | UI 1366: the success toast is present and does not overlap any form control, label, header, navbar, table or the Preview (0 px2) | PASS | overlap 0 px2; hits ; top 118 left 496 |
| AT26 | UI 1024: the success toast is present and does not overlap any form control, label, header, navbar, table or the Preview (0 px2) | PASS | overlap 0 px2; hits ; top 118 left 324 |
| AT26 | UI 1100: the success toast is present and does not overlap any form control, label, header, navbar, table or the Preview (0 px2) | PASS | overlap 0 px2; hits ; top 118 left 362 |
| AT26 | UI 1920: the success toast is present and does not overlap any form control, label, header, navbar, table or the Preview (0 px2) | PASS | overlap 0 px2; hits ; top 118 left 772 |
| AT26 | UI: a bulk-bar tooltip sits off the Set type button (no overlap) | PASS | shown TRUE overlap FALSE place bottom |
| AT26 | UI: Undo restores the previous types | PASS |  |
| AT26 | UI: Undo hides again once there is nothing left to undo | PASS |  |
| AT26 | UI: the bulk bar sets Role for every selected row (Ignore) | PASS |  |
| AT26 | UI: every bulk control has a glossary tooltip | PASS | 43 checked  |
| AT28 | UI: Ordinal rows show an inline Set order button and a short order preview (1 < 2 < 3 < ... < 5) | PASS | 1 < 2 < 3 < … < 5 |
| AT28 | UI: Set order opens a compact editor right under that row | PASS |  |
| AT28 | UI: the down arrow moves a level (2 < 1 < 3 < 4 < 5) and the preview updates | PASS | 2 < 1 < 3 < … < 5 |
| AT28 | UI: drag and drop with the mouse reorders the levels (2 dropped after 4 -> 1 < 3 < 4 < 2 < 5), saved to the app | PASS | 1,3,4,2,5 |
| AT28 | UI: every control in the order editor has a glossary tooltip | PASS | 37 checked  |
| AT28 | UI: Reset returns to the natural order | PASS |  |
| AT28 | UI: Done closes the editor and the row keeps the new order in its preview | PASS | 1 < 2 < 3 < … < 4 |
| AT27 | UI: the R Code tab shows the live script with a step outline and records the actions just made (ordinal order, Go) | PASS | 7 steps, 4736 lines |
| AT27 | UI: the page holds the whole script (engine included): line count on the page equals the script's | PASS | 4736 vs 4736 |
| AT27 | UI: Copy puts the whole script on the clipboard and confirms it | PASS | 181068 chars; clipboard 181068 |
| AT27 | UI: Download .R gives exactly the script shown on the page | PASS |  |
| AT27 | UI: Download .Rmd gives an R Markdown report with one chunk per step | PASS |  |
| AT27 | UI: clicking a step in the outline jumps to that step in the code | PASS |  |
| AT27 | UI: every R Code control has a glossary tooltip | PASS | 12 checked  |
| AT29 | UI: the code view is light too (no dark code panel) | PASS |  |
| AT29 | UI 1280x720: all 12 steps visible in the step bar without page sideways scroll | PASS | vis TRUE page 1265/1265 |
| AT34 | UI 1280x720: step tabs are large (label at least 16 px, tap target at least 64 px), each with an inline icon and a tooltip | PASS | font 16.0 px; height 72; icons 12; gloss 12; table,search,layout-split,diagram-3,graph-up,bar-chart,bullseye,layers,rules,speedometer2,code-slash,question-circl |
| AT29 | UI 1366x768: all 12 steps visible in the step bar without page sideways scroll | PASS | vis TRUE page 1351/1351 |
| AT34 | UI 1366x768: step tabs are large (label at least 16 px, tap target at least 64 px), each with an inline icon and a tooltip | PASS | font 16.0 px; height 72; icons 12; gloss 12; table,search,layout-split,diagram-3,graph-up,bar-chart,bullseye,layers,rules,speedometer2,code-slash,question-circl |
| AT29 | UI 1440x900: all 12 steps visible in the step bar without page sideways scroll | PASS | vis TRUE page 1425/1425 |
| AT34 | UI 1440x900: step tabs are large (label at least 16 px, tap target at least 64 px), each with an inline icon and a tooltip | PASS | font 17.0 px; height 76; icons 12; gloss 12; table,search,layout-split,diagram-3,graph-up,bar-chart,bullseye,layers,rules,speedometer2,code-slash,question-circl |
| AT29 | UI 1920x1080: all 12 steps visible in the step bar without page sideways scroll | PASS | vis TRUE page 1905/1905 |
| AT34 | UI 1920x1080: step tabs are large (label at least 16 px, tap target at least 64 px), each with an inline icon and a tooltip | PASS | font 18.0 px; height 76; icons 12; gloss 12; table,search,layout-split,diagram-3,graph-up,bar-chart,bullseye,layers,rules,speedometer2,code-slash,question-circl |
| AT29 | UI: after a 1920 to 1024 resize with Fit off, a 7-node tree is fitted to the current box or fully reachable (no 0.38 over-shrink) | PASS | 7-node default after resize: scale 0.640; 0 of 7 outside; reachable TRUE; 549.034240722656 in 549 |
| AT29 | UI: after a 1920 to 1024 resize, pressing Fit on a 7-node tree uses the current box and does not over-shrink to 0.38 | PASS | 7-node Fit press: scale 0.640; fill 1.000; 0 of 7 outside |
| AT29 | UI 1024: a 7-node tree fits whole (HARD check: no node outside the box, tree no wider than the box) at the scale it is fitted to, and shows no scroll cue | PASS | 7 nodes; observed scale 0.640; tree 549 px in a 549 px box; 0 outside; cue visible FALSE |
| AT29 | UI 1024x768: Fit shows the whole tree, or keeps every node reachable at a readable scale (at least 0.6) | PASS | scale 0.600; 886.809326171875 px in 534 px box; 5 of 13 nodes outside; reachable TRUE; right gap -263.0 |
| AT29 | UI 1024x768: the desktop scroll cue shows exactly when the fitted tree is still wider than its box (observed scale 0.600, tree 887 px, box 534 px, cue TRUE) | PASS | Wide tree: scroll sideways to see every node (shown at the smallest readable size) |
| AT29 | UI 1024: a 13-node (or larger) tree either fits with an 8 px right margin or stays reachable at a scale of at least 0.6 | PASS | 13 nodes; 5 outside; right gap -263.0 px; reachable TRUE; scale 0.600 |
| AT29 | UI 1366x768: Fit shows the whole tree, or keeps every node reachable at a readable scale (at least 0.6) | PASS | scale 0.600; 890.278076171875 px in 891 px box; 0 of 13 nodes outside; reachable TRUE; right gap 19.5 |
| AT29 | UI 1366x768: the desktop scroll cue shows exactly when the fitted tree is still wider than its box (observed scale 0.600, tree 890 px, box 891 px, cue FALSE) | PASS | Wide tree: scroll sideways to see every node (shown at the smallest readable size) |
| AT29 | UI: after a 1920 to 1024 resize the tree stays fitted or every node is reachable at a readable scale | PASS | after resize: scale 0.600; 6 of 13 outside; reachable TRUE; 886.809326171875 in 534 |
| AT29 | UI: after a 1920 to 1024 resize, pressing Fit uses the current box at a readable scale (no 0.38 over-shrink) | PASS | after Fit: scale 0.600; 6 of 13 outside; reachable TRUE |
| AT29 | UI: after a 1920 to 1366 resize the tree fills the box sensibly or stays reachable at a readable scale | PASS | fill 1.031 (W 1.012 H 1.031); scale 0.600; 0 of 13 outside; reachable TRUE |
| AT29 | UI: after a 1920 to 1024 resize with Fit off, a 13-node tree is fitted or fully reachable at a scale of at least 0.6 | PASS | 13-node default after resize: scale 1.000; 12 of 13 outside; reachable TRUE |
| AT29 | UI: after a 1920 to 1024 resize, pressing Fit on a 13-node tree uses the current box and stays at a readable scale (no 0.38 over-shrink) | PASS | 13-node Fit press: scale 0.600; 5 of 13 outside; reachable TRUE |
| AT29 | UI 1366x600: a fitted 13-node tree is fully reachable (vertical scroll if it is taller than the box) | PASS | scale 0.600; boxH 389 visualH 445.518798828125; overflowY auto; 4 of 13 outside; reachable TRUE |
| V12 | UI 1366: the Custom-split modal and backdrop sit above the open node drawer | PASS | modal z 2200 backdrop z 2190 drawer z 2050; drawer open TRUE |
| V12 | UI 1366: Apply split works with the node drawer open (the split is applied) | PASS | splits 6 -> 7; hit before click action-label; drawer was TRUE |
| AT22 | UI 1366: a help tooltip sits on top of the open node menu, drawer and modal | PASS | tooltip z 2300 modal z 2200 menu z 2100 drawer z 2050; hit tooltip-inner#; layers menu/drawer/modal TRUE/TRUE/TRUE |
| AT17 | no browser console errors (v1.3 desktop) | PASS |  |
| AT29 | UI phone 390: before Go the swipe hint is hidden because the tree does not overflow sideways | PASS | hint FALSE; tree 190 in 270 |
| AT29 | UI phone 360: before Go the swipe hint is hidden because the tree does not overflow sideways | PASS | hint FALSE; tree 190 in 240 |
| AT29 | UI phone: the step bar is a full-width swipeable row under the title with the active step in view; no page sideways scroll | PASS | bar 390x72; page 390/390 |
| AT34 | UI phone: the step bar keeps all 10 icons, stays inside the page (no page sideways scroll) and is a horizontally scrollable icon row when the tabs do not all fit | PASS | 12 icons; bar scroll 910 / 326; page 390/390; h 64 |
| AT34 | UI phone: step tabs do not overlap and have a real gap between neighbours | PASS | min gap 8.0 px; overlap FALSE |
| AT34 | UI phone: a visible scroll affordance (chevron, edge fade or a thin scrollbar) shows that there are more steps | PASS | hint TRUE fade TRUE |
| AT34 | UI phone: step-bar chevrons are at least 44 px and do not cover tab labels | PASS | n 1 min 44 px; covers label FALSE |
| AT34 | UI phone: scrolling the step bar brings Help fully into view, with no overlap and no page sideways scroll | PASS | helpIn TRUE helpRight 382.4 barRight 382.0; min gap 8.0; page 390/390 |
| AT34 | UI phone: at the end of the step bar the chevrons stay at least 44 px and do not cover tab labels | PASS | n 1 min 44 px; covers label FALSE |
| AT26 | UI phone: Column roles names do not break mid-word at 390 px, and the page has no sideways scroll | PASS | 0 mid-word: ; page 390/390 |
| AT26 | UI phone: tapping checkboxes (or their cell) selects rows; count shows 3 | PASS | DailyRate,Department,Education |
| AT26 | UI phone: the bulk bar fits the screen with touch-sized controls (>= 36 px), no sideways page scroll | PASS | min height 40; page 390/390 |
| AT26 | UI 390: the success toast is present and does not overlap any form control, label, header, navbar, table or the Preview (0 px2) | PASS | overlap 0 px2; hits ; top 116 left 16 |
| AT26 | UI phone: the sticky top bar returns to its normal height after the toast is gone | PASS | bar before 107.9 after 107.9; rail 0.0; body pad 0.0 |
| AT26 | UI phone: after a bulk Role change the three checkboxes stay checked and the badge still reads 3 | PASS | checked DailyRate,Department,Education count 3 |
| AT26 | UI phone: bulk role change, Undo, Select all and Select none all work by touch | PASS | ok_role TRUE; all 35 of 35; none 0 |
| AT28 | UI phone: the order editor opens and fits the screen with touch-sized buttons | PASS | min button 36 px |
| AT28 | UI phone: drag and drop by touch reorders the levels (1 dropped after 3 -> 2 < 3 < 1 < 4 < 5) | PASS | 2,3,1,4,5 |
| AT28 | UI phone: Reset by touch returns to the natural order | PASS |  |
| AT29 | UI phone 390: after Go with a wide tree the swipe hint shows when the tree overflows sideways | PASS | hint TRUE; tree 723 in 270 |
| AT29 | UI phone 360: after Go with a wide tree the swipe hint shows when the tree overflows sideways | PASS | hint TRUE; tree 723 in 240 |
| AT29 | UI phone: Fit is on by default after Go, at a readable scale (at least 0.6, smallest node text at least 11 px), with sideways pan if the tree is still wider than the box | PASS | scale 0.929; smallest text 11.0 px; 722.839782714844 px in 286 px box; overflow auto canPan TRUE |
| AT29 | UI phone: the fitted tree box is tall enough for its padding (no leftover vertical scrollbar) | PASS | scrollH 431 / clientH 431 |
| AT29 | UI phone: a short 'swipe sideways to see more' hint shows when the fitted tree is still wider than its box | PASS | hint TRUE; 722.839782714844 px in 286 px box |
| AT34 | UI phone: switching programmatically to rcode scrolls the active tab into view | PASS | rcode act TRUE scrollLeft 584.0 left 238.4 in [56.0, 382.0] |
| AT34 | UI phone: switching programmatically to help scrolls the active tab into view | PASS | help act TRUE scrollLeft 584.0 left 314.4 in [56.0, 382.0] |
| AT34 | UI phone: switching programmatically to model scrolls the active tab into view | PASS | model act TRUE scrollLeft 304.0 left 132.0 in [56.0, 334.0] |
| AT26 | UI phone 390: after a bulk edit, a toast does not change page scroll (starts scrolled down more than 800 px) | PASS | scrollY 1565 -> 1565 (delta 0) |
| AT26 | UI phone: page scrolling is instant (no smooth gliding that a toast or a test could catch mid-flight) | PASS | scroll-behavior: auto |
| AT26 | UI phone: on the Tree tab, a toast does not change page scroll | PASS | Tree scrollY 940 -> 940 (delta 0) |
| AT29 | UI 844x390 landscape: the readability floor keeps the smallest node text at least 11 px | PASS | effective 12.0 px; scale 1.000; base 12.0; viewport 844x390 |
| AT27 | UI phone: the R Code tab fits the phone (code scrolls inside its box, no page sideways scroll) and Copy is touch-sized | PASS | page 390/390; copy 44 px |
| AT17 | no browser console errors (v1.3 phone) | PASS |  |
| AT30 | five algorithms in the registry, in order, with proper names (Partition first and the default) | PASS | Partition (JMP-style, LogWorth) / CART (rpart) / Conditional inference (ctree) / CHAID (multiway) / C5.0 |
| AT30 | the Tree tab shows a segmented control with one choice per algorithm, each with a tooltip | PASS |  |
| AT30 | an Algorithm settings panel holds each algorithm's own settings (cp, alpha, CHAID levels and bins) with tooltips | PASS |  |
| AT30 | every criterion has a glossary entry (Gini improvement, adjusted p, adjusted chi-square p, gain ratio) | PASS |  |
| AT30 | the criterion column is named by the algorithm (LogWorth, Gini improvement, Adjusted p, Adjusted chi-square p, Gain ratio) | PASS |  |
| AT30 | Partition (default) is unchanged: same tree whether the algorithm is left default or chosen | PASS |  |
| AT30 | C5.0 needs a categorical Y: no candidate splits for a numeric Y (the toggle refuses it) | PASS |  |
| AT31 | species / partition: grows a tree (5 splits, 6 leaves); every row routes to a leaf; leaf n's add up to n = 344 | PASS |  |
| AT31 | species / partition: candidates at a node are sorted by LogWorth (the algorithm's own criterion) | PASS |  |
| AT31 | species / cart: grows a tree (3 splits, 4 leaves); every row routes to a leaf; leaf n's add up to n = 344 | PASS |  |
| AT31 | species / cart: candidates at a node are sorted by Gini improvement (the algorithm's own criterion) | PASS |  |
| AT31 | species / ctree: grows a tree (5 splits, 6 leaves); every row routes to a leaf; leaf n's add up to n = 344 | PASS |  |
| AT31 | species / ctree: candidates at a node are sorted by Adjusted p (the algorithm's own criterion) | PASS |  |
| AT31 | species / chaid: grows a tree (6 splits, 12 leaves); every row routes to a leaf; leaf n's add up to n = 344 | PASS |  |
| AT31 | species / chaid: candidates at a node are sorted by Adjusted chi-square p (the algorithm's own criterion) | PASS |  |
| AT31 | species / c50: grows a tree (6 splits, 7 leaves); every row routes to a leaf; leaf n's add up to n = 344 | PASS |  |
| AT31 | species / c50: candidates at a node are sorted by Gain ratio (the algorithm's own criterion) | PASS |  |
| AT31 | Attrition / partition: grows a tree (16 splits, 17 leaves); every row routes to a leaf; leaf n's add up to n = 1,470 | PASS |  |
| AT31 | Attrition / partition: candidates at a node are sorted by LogWorth (the algorithm's own criterion) | PASS |  |
| AT31 | Attrition / cart: grows a tree (15 splits, 16 leaves); every row routes to a leaf; leaf n's add up to n = 1,470 | PASS |  |
| AT31 | Attrition / cart: candidates at a node are sorted by Gini improvement (the algorithm's own criterion) | PASS |  |
| AT31 | Attrition / ctree: grows a tree (9 splits, 10 leaves); every row routes to a leaf; leaf n's add up to n = 1,470 | PASS |  |
| AT31 | Attrition / ctree: candidates at a node are sorted by Adjusted p (the algorithm's own criterion) | PASS |  |
| AT31 | Attrition / chaid: grows a tree (60 splits, 50 leaves); every row routes to a leaf; leaf n's add up to n = 1,470 | PASS |  |
| AT31 | Attrition / chaid: candidates at a node are sorted by Adjusted chi-square p (the algorithm's own criterion) | PASS |  |
| AT31 | Attrition / c50: grows a tree (60 splits, 64 leaves); every row routes to a leaf; leaf n's add up to n = 1,470 | PASS |  |
| AT31 | Attrition / c50: candidates at a node are sorted by Gain ratio (the algorithm's own criterion) | PASS |  |
| AT31 | strength / partition: grows a tree (47 splits, 48 leaves); every row routes to a leaf; leaf n's add up to n = 1,030 | PASS |  |
| AT31 | strength / partition: candidates at a node are sorted by LogWorth (the algorithm's own criterion) | PASS |  |
| AT31 | strength / cart: grows a tree (12 splits, 13 leaves); every row routes to a leaf; leaf n's add up to n = 1,030 | PASS |  |
| AT31 | strength / cart: candidates at a node are sorted by SS improvement (the algorithm's own criterion) | PASS |  |
| AT31 | strength / ctree: grows a tree (45 splits, 46 leaves); every row routes to a leaf; leaf n's add up to n = 1,030 | PASS |  |
| AT31 | strength / ctree: candidates at a node are sorted by Adjusted p (the algorithm's own criterion) | PASS |  |
| AT31 | strength / chaid: grows a tree (49 splits, 82 leaves); every row routes to a leaf; leaf n's add up to n = 1,030 | PASS |  |
| AT31 | strength / chaid: candidates at a node are sorted by Adjusted chi-square p (the algorithm's own criterion) | PASS |  |
| AT31 | CART species cp 0.01: same splits (variables) and leaf count as rpart | PASS | ours 3 splits, rpart 3 |
| AT31 | CART species cp 0.02: same splits (variables) and leaf count as rpart | PASS | ours 3 splits, rpart 3 |
| AT31 | CART strength cp 0.01: same splits (variables) and leaf count as rpart | PASS | ours 12 splits, rpart 12 |
| AT31 | CART strength cp 0.02: same splits (variables) and leaf count as rpart | PASS | ours 8 splits, rpart 8 |
| AT31 | ctree species: the root variable and its adjusted p-value match partykit::ctree (island) | PASS | ours p_adj 1.46e-62, partykit 1.46e-62 |
| AT31 | ctree Attrition: the root variable and its adjusted p-value match partykit::ctree (OverTime) | PASS | ours p_adj 1.19e-19, partykit 1.19e-19 |
| AT31 | ctree strength: the root variable and its adjusted p-value match partykit::ctree (cement) | PASS | ours p_adj 1.67e-56, partykit 1.67e-56 |
| AT31 | CHAID Bonferroni multiplier: nominal 3 categories to 2 groups = 3; ordered 5 to 3 groups = C(4,2) = 6; 4 nominal to 2 = 7 | PASS |  |
| AT31 | CHAID merges categories with similar outcomes: six levels fall into the three true groups (a,b / c,d / e,f), a 3-way split | PASS | ab / cd / ef |
| AT31 | CHAID reports an adjusted p far below 0.05 for the true variable and not for noise (noise is not split at the 0.05 level) | PASS |  |
| AT31 | CHAID bins a numeric X into at most 10 ordered groups and keeps them contiguous (cuts increase); more bins allowed when asked | PASS |  |
| AT31 | CHAID tree is multiway: the root has 3 children with ids B*n + j (B = 12) | PASS |  |
| AT31 | CHAID: missing X goes to the largest branch and is flagged | PASS |  |
| AT31 | a custom multiway split (groups of levels) can be applied at a node; children sum to the node n | PASS |  |
| AT31 | Split grows one more node at a time, and prune removes the last split again | PASS |  |
| AT31 | locked nodes and manual splits are kept by the skeleton (Go keeps them) | PASS |  |
| AT31 | Go grows the rest with CHAID and keeps the manual multiway root split | PASS | 8 splits |
| AT31 | C5.0 splits a nominal X into one branch per level and its gain ratio equals the hand computation | PASS | 0.518386 vs 0.518386 |
| AT31 | C5.0 species: root variable matches C50::C5.0 (flipper_len) | PASS | flipper_len |
| AT31 | C5.0 Attrition: root variable matches C50::C5.0 (TotalWorkingYears) | PASS | TotalWorkingYears |
| AT31 | n is shown for every node and n<30 groups are flagged (same rule as Partition) | PASS |  |
| AT33 | exported R rules for a CHAID (multiway) tree give the same leaf class as the engine for every row | PASS | 1.0000 agree |
| AT33 | exported SQL rules exist for every leaf of the multiway tree | PASS |  |
| AT32 | Partition is the active algorithm at the start and has its 3 splits | PASS |  |
| AT32 | switching to CHAID starts a fresh one-node CHAID tree (multiway ids, B = 12) | PASS |  |
| AT32 | CHAID Split works from the toolbar and grows one node at a time | PASS |  |
| AT32 | CART starts fresh and Go grows it with CART | PASS |  |
| AT32 | ctree is another independent tree | PASS |  |
| AT32 | switching back to Partition restores its exact tree, Undo history and step log | PASS |  |
| AT32 | switching back to CHAID restores its tree (the same nodes and rules) | PASS |  |
| AT32 | CART's tree is also restored | PASS |  |
| AT33 | R Code records the active algorithm and its settings, with the reference package call | PASS | # Tree algorithm: CART (rpart)
# Reference package call: rpart::rpart(Y ~ ., data, method = "class" or "anova", control = rpart.control(cp = cp, minbucket = min |
| AT33 | the model report follows the active algorithm (it is computed from the CART tree) | PASS |  |
| AT33 | CHAID's script names the in-app CHAID, its settings and its explicit steps | PASS | # Tree algorithm: CHAID (multiway)
# Reference package call: the chaid() function of the CHAID package (the CHAID package is not on CRAN, so this script uses th |
| AT33 | C5.0 script cites C50::C5.0 | PASS |  |
| AT30 | choosing C5.0 with a numeric Y is refused and the current algorithm stays | PASS |  |
| AT30 | regression works with ctree | PASS |  |
| AT33 | reproduction cart: the script runs with Rscript (exit 0) | PASS | 26          WorkLifeBalance      0  0.00000 0.0000000 / 27           YearsAtCompany      0  0.00000 0.0000000 / 28       YearsInCurrentRole      0  0.00000 0.00 |
| AT33 | reproduction cart: same splits, rules, node n's and statistics as the app (7 nodes) | PASS | JobLevel,OverTime,Age |
| AT33 | reproduction ctree: the script runs with Rscript (exit 0) | PASS | 26          WorkLifeBalance      0  0.00000 0.0000000 / 27           YearsAtCompany      0  0.00000 0.0000000 / 28       YearsInCurrentRole      0  0.00000 0.00 |
| AT33 | reproduction ctree: same splits, rules, node n's and statistics as the app (9 nodes) | PASS | JobLevel,OverTime,Department,StockOptionLevel |
| AT33 | reproduction chaid: the script runs with Rscript (exit 0) | PASS | 26          WorkLifeBalance      0  0.00000 0.00000000 / 27           YearsAtCompany      0  0.00000 0.00000000 / 28       YearsInCurrentRole      0  0.00000 0. |
| AT33 | reproduction chaid: same splits, rules, node n's and statistics as the app (20 nodes) | PASS | JobLevel,OverTime,Department,StockOptionLevel,Age,OverTime,StockOptionLevel,StockOptionLevel,StockOptionLevel |
| AT33 | reproduction c50: the script runs with Rscript (exit 0) | PASS | 24        TotalWorkingYears      0  0.000000 0.00000000 / 25    TrainingTimesLastYear      0  0.000000 0.00000000 / 26          WorkLifeBalance      0  0.000000 |
| AT33 | reproduction c50: same splits, rules, node n's and statistics as the app (16 nodes) | PASS | JobLevel,OverTime,MonthlyIncome,YearsInCurrentRole,YearsAtCompany,MonthlyIncome |
| AT30 | CART 1-SE: Go with the rule picks the smallest tree within one SE of the best cross-validated fit (fewer or equal splits) | PASS | best-CV 76 splits, 1-SE 36 splits (threshold 0.7920); 5-fold CV on Training, 1-SE rule |
| AT30 | CART 1-SE: the rule is off by default and does nothing for Partition | PASS |  |
| AT30 | CART 1-SE: with a Validation set the rule is not applied and the method says why | PASS | Validation (1-SE rule needs cross-validation) |
| AT16 | small-group flag: the default threshold is 30 and leaf_report flags exactly the leaves under it | PASS | 123,8,139,11,51,12 |
| AT16 | small-group flag: a higher threshold (1000) flags every leaf, and the labels and badges name the threshold | PASS |  |
| AT16 | small-group flag: the leaf graph marks every leaf small (hatched, never highlighted) at threshold 1000 but not at 30 here | PASS |  |
| AT31 | multiway custom split: min_size_issue names the Branch that is too small | PASS | Branch 1 and Branch 2 and Branch 4 child n = 22 and 78 and 57 is below the Minimum size split (150). |
| AT31 | multiway custom split: categorical groups give one child per group with the right n | PASS | 168/124/52 |
| AT30 | desktop: the segmented control shows five algorithms with Partition selected | PASS | partition:true,cart:false,ctree:false,chaid:false,c50:false |
| AT30 | desktop: each choice has a tooltip, is at least 44 px tall and fits the screen width (no sideways scroll) | PASS | {"n":5,"minH":46,"right":1009.1875,"vw":1366,"tips":5} |
| AT32 | desktop: switching to CHAID shows a fresh one-node tree | PASS | 1 nodes |
| AT31 | desktop: a CHAID split on a numeric X draws a multiway node (3 or more branches, each with its n) | PASS | 4 branches, 5 nodes |
| AT31 | desktop: the node menu names the algorithm's criterion in its column header (Adjusted chi-square p) | PASS | Variable Type Best split Adjusted chi-square p G^2 n left / right  |
| AT32 | desktop: switching back to Partition restores its tree (5 nodes) | PASS | 5 vs 5 |
| AT32 | desktop: and back to CHAID restores its tree (7 nodes) | PASS | 7 vs 7 |
| AT30 | desktop: no browser errors | PASS |  |
| AT30 | phone: the segmented control shows five algorithms with Partition selected | PASS | partition:true,cart:false,ctree:false,chaid:false,c50:false |
| AT30 | phone: each choice has a tooltip, is at least 44 px tall and fits the screen width (no sideways scroll) | PASS | {"n":5,"minH":46,"right":329.5938,"vw":390,"tips":5} |
| AT32 | phone: switching to CHAID shows a fresh one-node tree | PASS | 1 nodes |
| AT31 | phone: a CHAID split on a numeric X draws a multiway node (3 or more branches, each with its n) | PASS | 4 branches, 5 nodes |
| AT31 | phone: the node menu names the algorithm's criterion in its column header (Adjusted chi-square p) | PASS | Variable Best split Adjusted chi-square p n L/R  |
| AT32 | phone: switching back to Partition restores its tree (5 nodes) | PASS | 5 vs 5 |
| AT32 | phone: and back to CHAID restores its tree (7 nodes) | PASS | 7 vs 7 |
| AT30 | phone: no browser errors | PASS |  |
| AT31 | desktop: the Custom split preview is greyed straight after an edit (opacity below 0.6) | PASS |  |
| AT31 | desktop: and the grey clears when the redrawn preview arrives, showing the typed cut 40 | PASS | Age < 40 |
| AT31 | desktop: the CHAID Custom split dialog offers a cut-points box with a tooltip (multiway) | PASS |  |
| AT31 | desktop: three cuts preview four branches, each with its n, and the dialog fits the screen | PASS | 4 rows; fits TRUE |
| AT31 | desktop: Apply makes a four-branch custom split at the root | PASS | 4 branches, 5 nodes |
| AT31 | desktop: the C5.0 Custom split dialog on a category asks for a branch count and a branch number per category (9 categories, 3 branches) | PASS | k box TRUE; 9 selects; 3 options |
| AT31 | desktop: Apply makes a three-branch custom split on JobRole (preview had 3 rows) | PASS | 3 branches |
| AT33 | desktop: the R Code tab records the multiway custom split as an explicit rule | PASS | spec_check(spec, assigned = c(Age = "Continuous", Attrition = "Binary", BusinessTravel = "Nominal", DailyRate = "Continu |
| AT16 | desktop: the Small-group flag box defaults to 30, has a tooltip, and the node badges read n<30 | PASS |  |
| AT16 | desktop: raising the flag to 300 flags more nodes and the badges now read n<300 (0 flagged before, 7 after) | PASS | Test n<300 (130)/Training n<300 (123); Test n<300 (50)/Training n<300 (196); Test n<300 (80)/Test n<300 (188)/Training n<300 (293); Test n<300 (123)/Training n< |
| AT31 | phone: the Custom split preview is greyed straight after an edit (opacity below 0.6) | PASS |  |
| AT31 | phone: and the grey clears when the redrawn preview arrives, showing the typed cut 40 | PASS | Age < 40 |
| AT31 | phone: the CHAID Custom split dialog offers a cut-points box with a tooltip (multiway) | PASS |  |
| AT31 | phone: three cuts preview four branches, each with its n, and the dialog fits the screen | PASS | 4 rows; fits TRUE |
| AT31 | phone: Apply makes a four-branch custom split at the root | PASS | 4 branches, 5 nodes |
| AT31 | phone: the C5.0 Custom split dialog on a category asks for a branch count and a branch number per category (9 categories, 3 branches) | PASS | k box TRUE; 9 selects; 3 options |
| AT31 | phone: Apply makes a three-branch custom split on JobRole (preview had 3 rows) | PASS | 3 branches |
| AT33 | phone: the R Code tab records the multiway custom split as an explicit rule | PASS | spec_check(spec, assigned = c(Age = "Continuous", Attrition = "Binary", BusinessTravel = "Nominal", DailyRate = "Continu |
| AT16 | phone: the Small-group flag box defaults to 30, has a tooltip, and the node badges read n<30 | PASS |  |
| AT16 | phone: raising the flag to 300 flags more nodes and the badges now read n<300 (0 flagged before, 7 after) | PASS | Test n<300 (130)/Training n<300 (123); Test n<300 (50)/Training n<300 (196); Test n<300 (80)/Test n<300 (188)/Training n<300 (293); Test n<300 (123)/Training n< |
| AT26 | desktop 1366: a held toast is up and the page did not move when it opened (scrollY 500 -> 500) | PASS | 500 -> 500 |
| AT26 | desktop 1366: three small wheel steps down (20 px each) during a toast move the page (500 -> 560) | PASS | delta 60 |
| AT26 | desktop 1366: a 60 px wheel step down during a toast moves the page (560 -> 620) | PASS | delta 60 |
| AT26 | desktop 1366: a 60 px wheel step up during a toast still works (620 -> 560) | PASS | delta -60 |
| AT26 | desktop 1366: closing the toast does not snap the page back (560 -> 560) | PASS | 560 -> 560 |
| AT26 | desktop 1366: the app ships no toast-hold hook (no DTP_HOLD_TOASTS or dtp_hold_toasts in the served page or its scripts) | PASS |  |
| AT26 | phone 390: a held toast is up and the page did not move when it opened (scrollY 500 -> 500) | PASS | 500 -> 500 |
| AT26 | phone 390: a 60 px swipe down during a toast moves the page (500 -> 563) | PASS | delta 63 |
| AT26 | phone 390: a 200 px swipe down during a toast moves the page (563 -> 765) | PASS | delta 202 |
| AT26 | phone 390: a 200 px swipe up during a toast still works (765 -> 561) | PASS | delta -204 |
| AT26 | phone 390: closing the toast does not snap the page back (561 -> 561) | PASS | 561 -> 561 |
| AT26 | phone 390: the app ships no toast-hold hook (no DTP_HOLD_TOASTS or dtp_hold_toasts in the served page or its scripts) | PASS |  |
| AT38 | desktop 1366: the step bar lists the tabs in workflow order (Data, Explore, Partition, Tree, Report, Model, Score, Hierarchical, Other methods, Auto dashboard, R Code, Help), numbered 1 to 12, left to right | PASS | data>eda>partition>tree>report>model>score>hier>othermethods>autodash>rcode>help |
| AT38 | desktop 1366: Data is first and open at the start, Explore data is second, and the progress meter counts 11 steps (2 of 11 steps done) | PASS | 2 of 11 steps done |
| AT38 | desktop 1366: the step list that draws the ticks (app.js) is the same order as the bar, without Help | PASS | data>eda>partition>tree>report>model>score>hier>othermethods>autodash>rcode |
| AT38 | desktop 1366: a real click on each of the 12 tabs opens that tab (by id), Shiny gets the same id, and the active tab is inside the bar | PASS |  |
| AT38 | desktop 1366: the ticks follow tab ids: Data and Explore data are ticked after visiting Explore, and the later steps are not | PASS | data,eda,partition,rcode |
| AT38 | phone 390: the step bar lists the tabs in workflow order (Data, Explore, Partition, Tree, Report, Model, Score, Hierarchical, Other methods, Auto dashboard, R Code, Help), numbered 1 to 12, left to right | PASS | data>eda>partition>tree>report>model>score>hier>othermethods>autodash>rcode>help |
| AT38 | phone 390: Data is first and open at the start, Explore data is second, and the progress meter counts 11 steps (2 of 11 steps done) | PASS | 2 of 11 steps done |
| AT38 | phone 390: the step list that draws the ticks (app.js) is the same order as the bar, without Help | PASS | data>eda>partition>tree>report>model>score>hier>othermethods>autodash>rcode |
| AT38 | phone 390: a real click on each of the 12 tabs opens that tab (by id), Shiny gets the same id, and the active tab is inside the bar (the bar scrolls it into view) | PASS |  |
| AT38 | phone 390: the ticks follow tab ids: Data and Explore data are ticked after visiting Explore, and the later steps are not | PASS | data,eda,partition,rcode |
| AT35 | mixed types: only the 7 numeric columns enter the correlation, and the 3 category columns are named as left out | PASS | Attrition,JobRole,OverTime |
| AT35 | the diagonal is blank (NA) and r matches stats::cor on the full data | PASS |  |
| AT35 | row cap: 11,760 rows are sampled down to the cap (5,000) with a fixed seed, and the sample is reproducible | PASS |  |
| AT35 | preparing a sample does not change the caller's random stream | PASS |  |
| AT35 | pairs with fewer rows than the small-group setting are blanked, never drawn, and counted | PASS | 3 pair(s) with fewer than 30 rows are left blank, never highlighted. |
| AT35 | fewer than two numeric columns gives no matrix, and the title asks for more columns | PASS |  |
| AT35 | a takeaway title names the finding with its numbers (ggcorrplot, heatmap family) | PASS | MonthlyIncome and TotalWorkingYears move together (r = 0.77); 7 of 21 pairs reach /r/ of 0.50 |
| AT35 | when the numeric Y is selected the title leads with the column most related to Y | PASS | TotalWorkingYears is the column most related to MonthlyIncome (r = 0.77); 4 of 6 pairs reach /r/ of 0.50 |
| AT35 | network and chord titles count the pairs that reach the chosen cut-off, so the title follows the slider | PASS |  |
| AT35 | every note starts with n, and says when rows were sampled | PASS | n = 5,000 rows (a random sample of 11,760, seed 1); Pearson correlation of 7 numeric columns (each pair uses the rows where both have a value, fewest = 5,000). |
| AT35 | scatterplot matrix: at most 8 columns (Y first), at most 600 rows, coloured by the category Y with the focus level as the one accent | PASS | Attrition,Age,MonthlyIncome,TotalWorkingYears,YearsAtCompany,YearsInCurrentRole,YearsSinceLastPromotion,DistanceFromHome |
| AT35 | scatterplot matrix on a narrow screen keeps 4 columns | PASS |  |
| AT35 | ggcorrplot draws to a PNG with its title and n caption (no error, a real image) | PASS | 58533 bytes, 1.3 s |
| AT35 | complexheatmap draws to a PNG with its title and n caption (no error, a real image) | PASS | 61491 bytes, 1.8 s |
| AT35 | qgraph draws to a PNG with its title and n caption (no error, a real image) | PASS | 58897 bytes, 1.5 s |
| AT35 | circlize draws to a PNG with its title and n caption (no error, a real image) | PASS | 49491 bytes, 0.3 s |
| AT35 | ggpairs draws to a PNG with its title and n caption (no error, a real image) | PASS | 339346 bytes, 9.7 s |
| AT35 | a cut-off that no pair reaches draws a plain message instead of an empty or broken plot | PASS |  |
| AT35 | a missing package gives a plain install note (ComplexHeatmap names Bioconductor, the others CRAN); installed views give none | PASS |  |
| AT35 | all five plot packages are in install.R (ComplexHeatmap is Bioconductor and noted there) | PASS |  |
| AT35 | desktop: the Explore tab shows a six-way view toggle (Heatmap first, selected) and each choice has a tooltip | PASS |  |
| AT35 | desktop: the original interactive heatmap is still the default view | PASS |  |
| AT35 | desktop: ggcorrplot renders an image in 2.4 s with no error text | PASS |  |
| AT35 | desktop: ggcorrplot has a takeaway title, shows n, has a tooltip-carrying PNG button, and fits the screen width | PASS | title: No pair reaches /r/ of 0.50; the strongest is Age and MonthlyIncome (r / note: n = 1,470 rows; Pearson correlation of 6 / right 1304 of 1366 |
| AT35 | desktop: complexheatmap renders an image in 3.0 s with no error text | PASS |  |
| AT35 | desktop: complexheatmap has a takeaway title, shows n, has a tooltip-carrying PNG button, and fits the screen width | PASS | title: No pair reaches /r/ of 0.50; the strongest is Age and MonthlyIncome (r / note: n = 1,470 rows; Pearson correlation of 6 / right 1304 of 1366 |
| AT35 | desktop: qgraph renders an image in 2.4 s with no error text | PASS |  |
| AT35 | desktop: qgraph has a takeaway title, shows n, has a tooltip-carrying PNG button, and fits the screen width | PASS | title: Age and MonthlyIncome move together (r = 0.50); 1 of 15 pairs reaches  / note: n = 1,470 rows; Pearson correlation of 6 / right 1304 of 1366 |
| AT35 | desktop: circlize renders an image in 2.4 s with no error text | PASS |  |
| AT35 | desktop: circlize has a takeaway title, shows n, has a tooltip-carrying PNG button, and fits the screen width | PASS | title: Age and MonthlyIncome move together (r = 0.50); 1 of 15 pairs reaches  / note: n = 1,470 rows; Pearson correlation of 6 / right 1304 of 1366 |
| AT35 | desktop: ggpairs renders an image in 10.6 s with no error text | PASS |  |
| AT35 | desktop: ggpairs has a takeaway title, shows n, has a tooltip-carrying PNG button, and fits the screen width | PASS | title: Age vs MonthlyIncome is the strongest pair (r = 0.48); check its shape / note: n = 600 rows drawn (a random sample of 1 / right 1304 of 1366 |
| AT35 | desktop: ggcorrplot options (circle, numbers, cross out) redraw the image without error | PASS |  |
| AT35 | desktop: moving the cut-off slider changes the title count ( 15 pairs reaches /r/ of 0.30 ->  and MonthlyIncome (r = 0.50)) | PASS |  |
| AT35 | desktop: every new Explore control has its own glossary tooltip | PASS |  |
| AT35 | desktop: the scatterplot matrix shows 8 of the selected columns and says how to choose | PASS |  |
| AT35 | desktop: no browser errors | PASS |  |
| AT35 | phone: the Explore tab shows a six-way view toggle (Heatmap first, selected) and each choice has a tooltip | PASS |  |
| AT35 | phone: the original interactive heatmap is still the default view | PASS |  |
| AT35 | phone: ggcorrplot renders an image in 2.4 s with no error text | PASS |  |
| AT35 | phone: ggcorrplot has a takeaway title, shows n, has a tooltip-carrying PNG button, and fits the screen width | PASS | title: No pair reaches /r/ of 0.50; the strongest is Age and MonthlyIncome (r / note: n = 1,470 rows; Pearson correlation of 6 / right 363 of 390 |
| AT35 | phone: complexheatmap renders an image in 2.4 s with no error text | PASS |  |
| AT35 | phone: complexheatmap has a takeaway title, shows n, has a tooltip-carrying PNG button, and fits the screen width | PASS | title: No pair reaches /r/ of 0.50; the strongest is Age and MonthlyIncome (r / note: n = 1,470 rows; Pearson correlation of 6 / right 363 of 390 |
| AT35 | phone: qgraph renders an image in 2.4 s with no error text | PASS |  |
| AT35 | phone: qgraph has a takeaway title, shows n, has a tooltip-carrying PNG button, and fits the screen width | PASS | title: Age and MonthlyIncome move together (r = 0.50); 1 of 15 pairs reaches  / note: n = 1,470 rows; Pearson correlation of 6 / right 363 of 390 |
| AT35 | phone: circlize renders an image in 2.4 s with no error text | PASS |  |
| AT35 | phone: circlize has a takeaway title, shows n, has a tooltip-carrying PNG button, and fits the screen width | PASS | title: Age and MonthlyIncome move together (r = 0.50); 1 of 15 pairs reaches  / note: n = 1,470 rows; Pearson correlation of 6 / right 363 of 390 |
| AT35 | phone: ggpairs renders an image in 3.0 s with no error text | PASS |  |
| AT35 | phone: ggpairs has a takeaway title, shows n, has a tooltip-carrying PNG button, and fits the screen width | PASS | title: No pair is strongly linked (largest /r/ is 0.04); look for groups and  / note: n = 600 rows drawn (a random sample of 1 / right 363 of 390 |
| AT35 | phone: ggcorrplot options (circle, numbers, cross out) redraw the image without error | PASS |  |
| AT35 | phone: moving the cut-off slider changes the title count ( 15 pairs reaches /r/ of 0.30 ->  and MonthlyIncome (r = 0.50)) | PASS |  |
| AT35 | phone: every new Explore control has its own glossary tooltip | PASS |  |
| AT35 | phone: the scatterplot matrix keeps 4 columns so it stays readable at 390 px | PASS |  |
| AT35 | phone: no browser errors | PASS |  |
| AT35 | server: the interactive heatmap view records no extra block in R Code | PASS |  |
| AT35 | server: each opened view is remembered with its own settings | PASS | ggcorrplot,qgraph,complexheatmap,circlize,ggpairs |
| AT35 | R Code: one commented block per recorded view, with its settings and a PNG file name | PASS |  |
| AT35 | R Code with the views parses and uses no R 4.1+ syntax | PASS |  |
| AT35 | R Code keeps the plot packages optional: they are not in the hard package check, and ComplexHeatmap is never installed with install.packages | PASS |  |
| AT35 | R Code order: the views come inside the Explore data step (after the EDA PDF, before the comparison record) | PASS |  |
| AT35 | R Code reproduction: the script runs with Rscript (exit 0, 15 s) and writes a real PNG for each of the five views | PASS | 29  YearsSinceLastPromotion      0  0.00000 0.0000000 / 30     YearsWithCurrManager      0  0.00000 0.0000000 / Done: 3 splits, 7 nodes. |
| AT37 | the three packages are installed (modelStudio, DALEX, ranger) and autodash_missing() is NULL | PASS |  |
| AT37 | a missing package gives a plain note that names it and says how to install it (no error) | PASS | The Auto dashboard needs the notARealPackage123 package. Install once with install.packages(c("notARealPackage123")), then restart the app. |
| AT37 | categorical Y: the forest explains the probability of the chosen class; the sample is capped at 300 of the 1,000 Training rows and says so | PASS | n = 300 Training rows used to fit the forest (a random sample of 1,000, seed 1); 8 predictors; 100 trees. |
| AT37 | Training only: no sampled row comes from the Test rows (1001-1470), and a picked Test row (1200) is left out and counted | PASS | dropped 3 |
| AT37 | observation limit: 8 rows picked, at most 5 explained, always inside the sample | PASS |  |
| AT37 | the explainer's y is the 0/1 indicator of the chosen class and the predictions are probabilities in [0, 1] | PASS |  |
| AT37 | the note reports n first, the out-of-bag AUC with its event count, and the class explained | PASS | n = 300 Training rows used to fit the forest (a random sample of 1,000, seed 1); 8 predictors; 100 trees. / Explaining 5 observations (row 3, row 50, row 7, row |
| AT37 | same seed and settings give the same sample and the same forest predictions (reproducible) | PASS |  |
| AT37 | numeric Y: the forest predicts the value; out-of-bag R-squared is reported and plausible | PASS | n = 200 Training rows used to fit the forest (a random sample of 1,000, seed 2); 4 predictors; 100 trees. / Explaining 2 observations (row 5, row 6). / Explaine |
| AT37 | random sample of node rows: k rows, reproducible, sorted, all inside the node, and the caller's random stream is untouched | PASS |  |
| AT37 | too few complete Training rows gives a plain error | PASS |  |
| AT37 | a dashboard builds (modelStudio widget, 1 s) with the app's colours: the package purple is gone from its script and style | PASS |  |
| AT37 | the HTML file is self-contained (no external script or style links, no pandoc), light (white page), and carries the title and n | PASS | 593 KB |
| AT37 | the HTML file has no telemetry call and no local path or address inside | PASS |  |
| AT37 | all three packages are in install.R and the single-file header | PASS |  |
| AT37 | desktop: the Auto dashboard tab exists, opens, and shows the Training n and an empty state that says what Generate does | PASS |  |
| AT37 | desktop: every control on the tab (16 checked) sits inside a glossary tooltip | PASS |  |
| AT37 | desktop: a categorical Y shows the class to explain, set to the event level | PASS |  |
| AT37 | desktop: the node picker lists the tree's nodes (with n) and says how many rows will be drawn | PASS | n = 1,029 rows in this node; 3 will be drawn at random (seed 1). |
| AT37 | desktop: Generate builds the dashboard and embeds it in the page (16 s, a real plot is drawn inside the frame) | PASS | 16 s |
| AT37 | desktop: light theme: the frame's page is white, with a takeaway title inside it and the n note above it | PASS | rgb(255, 255, 255) / One minus AUC
0.000
0.002
0.004
0.006
OverTime
EducationField
MonthlyRate
MonthlyIncome
JobInvolvement
NumCompaniesWorke |
| AT37 | desktop: the dashboard fits the screen width (frame 1304 of 1366 px, page scroll width 1351) and has a usable height | PASS | h 702 |
| AT37 | desktop: Download HTML returns one self-contained light page (1.2 MB, no external links) | PASS |  |
| AT37 | desktop: the actions row has Download HTML and Open full page, each with a tooltip, and the page link points at the dashboard file | PASS |  |
| AT37 | desktop: no browser errors | PASS |  |
| AT37 | phone: the Auto dashboard tab exists, opens, and shows the Training n and an empty state that says what Generate does | PASS |  |
| AT37 | phone: every control on the tab (14 checked) sits inside a glossary tooltip | PASS |  |
| AT37 | phone: Generate builds the dashboard and embeds it in the page (13 s, a real plot is drawn inside the frame) | PASS | 13 s |
| AT37 | phone: light theme: the frame's page is white, with a takeaway title inside it and the n note above it | PASS | rgb(255, 255, 255) / Root mean square error (RMSE)
1,000
1,500
2,000
2,500
3,000
3,500
JobLevel
TotalW..gYears
YearsAtCompany
JobRole
Age
Yea |
| AT37 | phone: the dashboard fits the screen width (frame 363 of 481 px, page scroll width 481) and has a usable height | PASS | h 608 |
| AT37 | phone: Download HTML returns one self-contained light page (1.2 MB, no external links) | PASS |  |
| AT37 | phone: the actions row has Download HTML and Open full page, each with a tooltip, and the page link points at the dashboard file | PASS |  |
| AT37 | phone: no browser errors | PASS |  |
| AT37 | server: nothing is recorded in R Code before the first Generate | PASS |  |
| AT37 | server: Generate records the settings for R Code (rows, class, cap, seed, trees, detail, columns) and the page shows the dashboard frame | PASS | obs_rows,class,cap,seed,trees,N,B,max_features |
| AT37 | R Code: an Auto dashboard step with the rows, class, cap, seed, trees, detail and the HTML file name | PASS |  |
| AT37 | R Code with the dashboard parses and uses no R 4.1+ syntax; the three packages are optional (checked where used) and never installed by the script | PASS |  |
| AT38 | R Code: every step follows the tab order (see rc_step_tabs) | PASS |  |
| AT37 | R Code order: the Auto dashboard step comes after the Explore data step (when it was visited) and before the comparison record | PASS |  |
| AT37 | R Code reproduction: the script runs with Rscript (exit 0, 18 s) and writes the self-contained dashboard HTML | PASS | [3] "Explained: the predicted probability of Attrition = Yes. Out-of-bag AUC 0.59 (27 Yes rows in the sample)."  / [4] "Top driver: HourlyRate (the column the f |
| AT36 | nuggets (R >= 4.4) and ComplexUpset are installed here, so the app uses them | PASS |  |
| AT36 | the nuggets search and the built-in search find the same 1012 groups with the same n | PASS |  |
| AT36 | auto picks nuggets when it is installed | PASS |  |
| AT36 | minimum group size respected: every group has at least 30 rows; at most 3 conditions; never two conditions on the same column | PASS |  |
| AT36 | the top group's n, rate and lift recompute exactly from the rows (Training only) | PASS | MonthlyIncome <= 3,600 AND OverTime = Yes AND MaritalStatus = Single |
| AT36 | p values are BH-adjusted; small groups are never marked as standing out | PASS |  |
| AT36 | the takeaway title names the top large group, its rate and lift | PASS | MonthlyIncome <= 3,600 AND OverTime = Yes AND MaritalStatus = Single: 75% Attrition = Yes, 4.5x the baseline |
| AT36 | the note starts with n and names the search engine and the overlap caveat | PASS |  |
| AT36 | sorting: lowest lift first, or largest n first | PASS |  |
| AT36 | anatomy: with groups under the small-group setting present, the chart draws only groups of at least 30 rows, and the accent goes only to large groups that stand out | PASS |  |
| AT36 | anatomy and overlap (ComplexUpset) charts render to PNG | PASS |  |
| AT36 | numeric Y: groups are ranked by mean difference; no lift; the title gives the mean and the overall mean | PASS | Age > 40 AND JobLevel = 5: MonthlyIncome averages 19,132 (overall 6,627) |
| AT36 | 3-class Y: works with a chosen focus class (Gentoo) | PASS |  |
| AT36 | a minimum group size larger than half the rows gives a plain error, not a crash | PASS |  |
| AT36 | table: rule, conditions, n, share, rate, lift, adjusted p and a flag column | PASS |  |
| AT36 | SIRUS-style: 12 stable rules, all with n >= 30 and n <= N - 30, reproducible with the seed, caller's random stream untouched | PASS |  |
| AT36 | SIRUS-style: rules recur in at least 4% of the trees; a rule and its complement are not both listed | PASS |  |
| AT36 | SIRUS-style: coverage and inside / outside rates are consistent with the overall rate | PASS |  |
| AT36 | SIRUS-style: the note says in-app and gives n; the table has the plain column names | PASS |  |
| AT36 | SIRUS-style: numeric Y gives mean inside / outside | PASS |  |
| AT36 | packages: ComplexUpset and patchwork in install.R, nuggets optional there; the sirus package is not used anywhere in the app | PASS |  |
| AT36 | errors: cross-validated forest gives one out-of-fold prediction per Training row (n = 1000), reproducible with the seed, caller's random stream untouched | PASS |  |
| AT36 | errors: a confident miss is exactly a focus row under the low threshold or another row over the high threshold | PASS |  |
| AT36 | errors: cross-validated AUC 0.754 recomputes from the predictions and is better than chance | PASS |  |
| AT36 | errors: title gives the misses with n and share; the note starts with n and says cross-validated | PASS | 63 of 1,000 rows (6.3%) are confident misses: the model was sure and wrong |
| AT36 | exception explorer: light theme, misses in the one accent colour and the rest in light grey; x axis is the predicted probability | PASS |  |
| AT36 | rows most wrong: misses only, largest error first, with the row number, actual, probability and columns | PASS |  |
| AT36 | groups where misses concentrate: the rule search on the misses respects the minimum size and the miss rate recomputes | PASS | Misses are spread out: no large group has a clearly higher miss rate than the 6.3% overall |
| AT36 | errors, numeric Y: residuals; large misses are the top 10% of /residual/; R-squared in the note; axis = predicted value | PASS |  |
| AT36 | errors, 3-class Y: works with the chosen focus class | PASS |  |
| AT36 | errors: too few rows for the folds gives a plain error, not a crash | PASS |  |
| AT36 | SHAP / DALEX: permutation importance for every column and SHAP values for a capped sample (n = 40) | PASS |  |
| AT36 | SHAP beeswarm and DALEX importance render to PNG with takeaway titles | PASS |  |
| AT36 | SIRUS-style rule masks reproduce each rule's n exactly (exact cut points kept with the rules) | PASS |  |
| AT36 | rules vs tree: cross-validated AUC for the SIRUS-style rules (0.739) and a CART tree (0.472), with n and a plain note | PASS |  |
| AT36 | rules vs tree, numeric Y: cross-validated R-squared and RMSE | PASS |  |
| AT36 | desktop: the Other methods tab exists right before Auto dashboard, opens, and shows the Training n and an empty state | PASS |  |
| AT36 | desktop: every control on the tab (22 checked) sits inside a glossary tooltip | PASS |  |
| AT36 | desktop: the minimum group size starts at the small-group setting (30) and the focus class at the event level | PASS |  |
| AT36 | desktop: Find groups shows a takeaway title, the n note, the anatomy chart, the overlap chart and the table (10 rows) | PASS | JobRole = Sales Representative AND MaritalStatus = Single: 60% Attrition = Yes, 3.7x the baseline  |
| AT36 | desktop: the charts fit the screen width (anatomy right 1304, overlap right 1304, of 1366 px; page 1351) | PASS |  |
| AT36 | desktop: tapping a table row shows that group with its n | PASS |  |
| AT36 | desktop: Find stable rules lists the SIRUS-style rules (in-app) with n and a note | PASS |  |
| AT36 | desktop: Compare with cross-validation shows the rules and the tree side by side with AUC and n | PASS |  |
| AT36 | desktop: Find model errors shows the takeaway title, the n note, the exception explorer, the rows most wrong and the groups where misses concentrate | PASS | 46 of 1,029 rows (4.5%) are confident misses: the model was sure and wrong  |
| AT36 | desktop: the exception explorer fits the screen (right 1304 of 1366 px; page 1351) | PASS |  |
| AT36 | desktop: Explain the model draws permutation importance and the SHAP beeswarm with n, both inside the screen | PASS | n = 1,029 Training rows for the forest and permutation importance; SHAP for a random sample of n = 100 rows (seed 1). |
| AT36 | desktop: the step bar ticks Other methods once a method has run | PASS |  |
| AT36 | desktop: no browser errors | PASS |  |
| AT36 | phone: the Other methods tab exists right before Auto dashboard, opens, and shows the Training n and an empty state | PASS |  |
| AT36 | phone: every control on the tab (22 checked) sits inside a glossary tooltip | PASS |  |
| AT36 | phone: the minimum group size starts at the small-group setting (30) and the focus class at the event level | PASS |  |
| AT36 | phone: Find groups shows a takeaway title, the n note, the anatomy chart, the overlap chart and the table (10 rows) | PASS | JobRole = Sales Representative AND MaritalStatus = Single: 60% Attrition = Yes, 3.7x the baseline  |
| AT36 | phone: the charts fit the screen width (anatomy right 363, overlap right 363, of 438 px; page 438) | PASS |  |
| AT36 | phone: tapping a table row shows that group with its n | PASS |  |
| AT36 | phone: Find stable rules lists the SIRUS-style rules (in-app) with n and a note | PASS |  |
| AT36 | phone: Compare with cross-validation shows the rules and the tree side by side with AUC and n | PASS |  |
| AT36 | phone: Find model errors shows the takeaway title, the n note, the exception explorer, the rows most wrong and the groups where misses concentrate | PASS | 46 of 1,029 rows (4.5%) are confident misses: the model was sure and wrong  |
| AT36 | phone: the exception explorer fits the screen (right 363 of 438 px; page 438) | PASS |  |
| AT36 | phone: Explain the model draws permutation importance and the SHAP beeswarm with n, both inside the screen | PASS | n = 1,029 Training rows for the forest and permutation importance; SHAP for a random sample of n = 100 rows (seed 1). |
| AT36 | phone: the step bar ticks Other methods once a method has run | PASS |  |
| AT36 | phone: no browser errors | PASS |  |
| AT36 | server: nothing is recorded in R Code before a method runs | PASS |  |
| AT36 | server: Find groups and Find stable rules record their settings for R Code | PASS |  |
| AT36 | server: Find model errors, Explain the model and Compare record their settings for R Code | PASS |  |
| AT36 | R Code: an Other methods step with the rule search (focus, min_n, max_len, sort) and the SIRUS-style rules (trees, stability, seed) | PASS |  |
| AT36 | R Code: model error slicing (folds, trees, seed, thresholds), SHAP / DALEX and the rules-vs-tree comparison are recorded | PASS |  |
| AT36 | R Code parses and uses no R 4.1+ syntax; nuggets stays optional and sirus is not used | PASS |  |
| AT38 | R Code: every step follows the tab order (see rc_step_tabs) | PASS |  |
| AT36 | R Code order: the Other methods step comes before the comparison record | PASS |  |
| AT36 | R Code reproduction: the script runs with Rscript (exit 0, 23 s) and writes the anatomy, overlap, exception explorer, importance and SHAP PNGs | PASS | 19       5.1                        13.5 2.57   0.31      / 20       5.1                        13.5 2.57   0.31      / Done: 3 splits, 7 nodes. |
| AT19 | tools/leak_check.sh passes on the tree and the history | FAIL | docs/leak_check.log |
