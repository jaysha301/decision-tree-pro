# Acceptance test results (Decision Tree Pro v1.2.2)

Generated 2026-11-30 07:03 HST by tests/run_all.R.

| AT | Test | Status | Checks passed | Notes |
|---|---|---|---|---|
| AT0 | Test scripts complete | PASS | 3/3 |  |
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
| AT16 | n and warnings | PASS | 5/5 |  |
| AT17 | Theme and UX | PASS (local part) | 9/9 | Lighthouse accessibility score not measured on the box. |
| AT18 | Single file | PASS (local part) | 9/9 | Not run on a clean R 4.0.x install (box has R 4.5); syntax/package checks and tests 1/11/13 pass on the single file. |
| AT19 | Public repo and leak check | PASS (local part) | 1/1 | Local leak check only; the public repo does not exist yet (push waits for QA sign-off and the user). Current app repo untouched. |
| AT20 | QA sign-off | PENDING | - | v1.0 signed off; v1.1 waits for QA review. |
| AT21 | Three deliverables | PENDING | - | v1.0 published; v1.1 push and deploy wait for QA sign-off. |
| AT22 | Tooltips + shared glossary | PASS | 28/28 |  |
| AT24 | Hierarchical regression tab (v1.1) | PASS | 43/43 |  |
| AT25 | Explore data tab (v1.1) | PASS | 21/21 |  |
| AT26 | Node menu, custom split and lock (v1.2) | PASS | 28/28 |  |
| AT27 | Manual splits kept by Go, menu and legend fixes (v1.2.2) | PASS | 65/65 |  |

## All checks

| AT | Check | Result | Detail |
|---|---|---|---|
| AT0 | tests/test_engine_at.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_single_file_at.R ran to the end (exit status 0) | PASS | exit 0 |
| AT0 | tests/test_ui_at.R ran to the end (exit status 0) | PASS | exit 0 |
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
| AT14 | a factor change recomputes the prediction within 500 ms (server side) | PASS | 378 ms |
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
| AT26 | custom continuous split (IBM Age < 33.7): child n, rates, G^2 and LogWorth equal a manual calculation | PASS | n 574/896; G2 48.397712 vs 48.397712; LogWorth 11.458453 vs 11.458453 |
| AT26 | custom nominal grouping (JobRole left group of 3 levels): child n, rates and G^2 equal a manual calculation | PASS | G2 44.623890 vs 44.623890 |
| AT26 | custom regression cut (Concrete water < 180): child n, means, SS and LogWorth equal a manual calculation | PASS | SS 41744.8726 vs 41744.8726 |
| AT26 | menu candidates are sorted from most to least significant (LogWorth) and show type, best split, LogWorth, SS and child n | PASS | age > cement > water |
| AT26 | forced non-best split (3rd candidate, water) matches a single-split rpart on the same rule (child n, means, SS) | PASS | rpart n 640/390; SS 44939.7115 vs 44939.7115 |
| AT26 | forced non-best classification split (Gender) matches a single-split rpart (class counts per child) | PASS | 501/87 / 732/150 |
| AT26 | validation/test rows follow a forced custom split exactly like any split (predictions equal the Training child means by rule) | PASS |  |
| AT26 | lock blocks Go: a locked leaf is never split; a locked internal node keeps exactly its own subtree; Split skips frozen nodes | PASS | unlocked Go: 26 nodes under 2; locked: 0; locked subtree: 4,5 |
| AT24 | S4: a 12 log-odds/SD predictor (not separated, z large) is not flagged; the warning says 'possible separation, or a very strong predictor' | PASS | Step 1: some rows are predicted with probability near 1 (possible separation, or a very strong predictor). / Step 2: some rows are predicted with probability ne |
| AT25 | m17: heatmap labels never show -0.00 | PASS |  |
| AT26 | server: right-click/long-press input opens the menu for that node (root) with every candidate, top first | PASS |  |
| AT26 | server: clicking a non-top variable in the menu splits the node on that variable's best split | PASS | StockOptionLevel |
| AT26 | server: custom nominal split from the menu (Left/Right groups with move buttons) is applied to that node | PASS |  |
| AT26 | server: custom continuous split via the draggable cut point is applied (cut 41.5) | PASS |  |
| AT26 | server: Prune below from the menu removes the node's subtree | PASS |  |
| AT26 | server: Lock from the menu locks the node, shows the lock icon, and blocks splitting it | PASS |  |
| AT26 | server: Go after a menu lock does not grow the locked node | PASS |  |
| AT27 | S5: Go (validation) keeps manual splits fixed (custom water < 180 at node 2, menu-chosen age at node 3, the path to them) and still grows below them, without locking | PASS | kept 2 manual; 42 nodes grown below node 2, 18 below node 3; Go chose 33 splits |
| AT27 | S5: Go (cv) keeps manual splits fixed (custom water < 180 at node 2, menu-chosen age at node 3, the path to them) and still grows below them, without locking | PASS | kept 2 manual; 40 nodes grown below node 2, 16 below node 3; Go chose 31 splits |
| AT27 | S5: an automatic split (Split button, not manual) is still re-chosen by Go; Go history counts the kept splits | PASS |  |
| AT27 | m18: a 20 log-odds/SD predictor (z about 14, not separated) is not flagged; complete separation still is | PASS | z = 14.3 |
| AT27 | m21: a custom split with a child under the Minimum size split is reported (n = 1 < 5); a normal one is not | PASS | Left child n = 1 is below the Minimum size split (5). |
| AT27 | m22: the custom split reports both LogWorths; for the best split the adjusted one equals the menu value and the gap is log10(m) | PASS |  |
| AT27 | m23: prunes that would remove or unsplit a locked node are detected (node itself, an ancestor, the Prune target) | PASS |  |
| AT27 | m19: the Split and lock icons are inline SVG (no U+2442 or emoji font needed) | PASS |  |
| AT27 | S5 server: a menu-click split is marked manual (user = TRUE), Go keeps it at the root, grows below it, says so, and the node shows a manual tag | PASS | StockOptionLevel; 7 splits |
| AT27 | S6 server: the tree badge names the small set (Test n<30 (k)) and does not use a bare n<30 label | PASS | >Test n&lt;30 (15)< >Test n&lt;30 (21)< >Test n&lt;30 (21)< |
| AT27 | server: the custom split controls render (numeric cut and a slider with its tooltip placed above the preview) | PASS |  |
| AT27 | m21 server: the custom preview says the child is below the Minimum size split and Apply is blocked | PASS |  |
| AT27 | m22 server: the custom preview shows both LogWorths, each labelled (unadjusted; adjusted with the number of candidate splits searched) | PASS |  |
| AT27 | m23 server: Prune below over a locked subtree asks first (nothing removed), and prunes only after Prune anyway | PASS | 2 splits before |
| AT27 | m23 server: the Prune button asks too when its target is a locked node; an unlocked prune runs at once | PASS | pending 2 |
| AT27 | m23 server: after unlocking, Prune removes the split at once | PASS |  |
| AT27 | S6: small_set_label names the set and its n | PASS |  |
| AT27 | S6: the mosaic flags a leaf as small when Test n<30 even if Training n is 30 or more, with the set label | PASS |  |
| AT27 | S6: a leaf with Training n>=30 and Test n>=30 stays unflagged; Training n<30 stays flagged when no other sets are given | PASS |  |
| AT27 | m25: run_all.R exits with status 1 if any check fails | PASS |  |
| AT22 | glossary defines every required term | PASS |  |
| AT22 | every tooltip key in the code and the rendered UI exists in the glossary | PASS | 97 keys in rendered UI; bad:  |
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
| AT27 | UI: a glowing, pulsing 'Right-click any node' hint sits just above the tree, with its glossary tooltip | PASS | {"pulse":true,"anim":"dtp-glow","mouse":true,"touch":false,"text":"Right-click any node","gloss":"node_menu","near":true} |
| AT27 | UI: the hint does not animate when the user prefers reduced motion | PASS | none |
| AT27 | UI: hovering the hint stops the pulse | PASS |  |
| AT27 | UI m19: the Split button icon is an inline SVG that renders (no font glyph needed) | PASS |  |
| AT27 | UI: the leaf graph (mosaic) sits above the tree | PASS |  |
| AT17 | Split / Prune / Go visible without scrolling at 1366x768 | PASS |  |
| AT27 | UI m23: Prune Below on a locked node asks first (nothing removed until Prune anyway) | PASS | asked TRUE; splits while asking 2 |
| AT7 | desktop: Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below | PASS | 0 1 0 1 0 2 1 TRUE |
| AT10 | real browser clicks on the mosaic select the column under the pointer (top/middle/bottom) | PASS | 18/18 correct over 3 columns  |
| AT16 | every node shows its n; nodes under 30 in any set carry the n<30 badge | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Tree tab | PASS | 73 elements checked; 0 missing  |
| AT27 | UI: the hint stops pulsing after the first menu open | PASS |  |
| AT26 | UI: a real right-click on the root opens the node menu anchored at that node | PASS | menu at (378, 8), node bottom 682, left 728 |
| AT26 | UI: the menu lists every candidate variable, most to least significant by LogWorth | PASS | OverTime > JobLevel > StockOptionLevel > JobRole |
| AT22 | every control/metric/chart/header has a glossary tooltip - node menu (open) | PASS | 113 elements checked; 0 missing  |
| AT26 | UI: clicking a non-top variable in the menu splits the root on it (menu closes) | PASS | StockOptionLevel |
| AT26 | UI: custom continuous split: dragging the cut point updates the numeric box and the live child-n preview | PASS | cut 37.110; left n 174 -> 277 |
| AT27 | UI m22: the custom split preview shows both LogWorths, each labelled | PASS | LogWorth i 4.82 unadjusted (this exact split) ; 3.20 adjusted (as if found by searching 41 candidate splits of Age here) ; G^2 18.7 |
| AT22 | every control/metric/chart/header has a glossary tooltip - custom split dialog (continuous) | PASS | 131 elements checked; 0 missing  |
| AT26 | UI: Apply makes the custom continuous split at that node | PASS | Age < 37.11
∷ |
| AT26 | UI: custom nominal split: tapping a level moves it between the Left and Right groups (touch-size buttons) and the preview follows | PASS | Healthcare Representative, Human Resources, Manager, Manufacturing Director, Research Director, Research Scientist, Sales Executive |
| AT22 | every control/metric/chart/header has a glossary tooltip - custom split dialog (nominal) | PASS | 150 elements checked; 0 missing  |
| AT26 | UI: Apply makes the custom nominal split at that node | PASS |  |
| AT26 | UI: 'Show node details' opens the side drawer with the selected node and the candidate table (tree stays the main canvas) | PASS | drawer 951-1351 of 1366; Selected: Node 2 |
| AT26 | UI: the scattered Selected node / Candidates panels are gone from the main page (they live in the drawer) | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - node drawer (open) | PASS | 141 elements checked; 0 missing  |
| AT26 | UI: Prune below from the menu removes that node's subtree | PASS |  |
| AT26 | UI: Lock from the menu shows the lock icon and Go does not grow the locked node | PASS | 4 splits after Go; lock icon TRUE; node 4 FALSE; menu before lock {"open":true,"node":"2","content_node":"2","left":378,"top":8,"bottom":358.46875,"width":980," |
| AT27 | UI S5: a menu-chosen root split survives Go (tagged manual); Go grows below it and says it kept it | PASS | StockOptionLevel; 7 splits; Go chose 7 split(s) using 5-fold CV on Training. The Test set was not used. It kept your 1 manual split fixed and grew below them. |
| AT27 | UI S6: the n<30 badge names the set and its n (e.g. Test n<30 (21)) and matches every shown set under 30 | PASS | 15 nodes, 3 Test-only small; Test n<30 (15) / Test n<30 (21) / Test n<30 (21) |
| AT27 | UI S7: the focus-class row in an n<30 node is grey/amber, not navy | PASS | 6 small focus cells; colour rgb(95, 107, 122) bg rgb(255, 244, 224) |
| AT27 | UI S9: mosaic legend swatches are unhatched and use a distinct colour per class, even when the first leaf is small | PASS | ok; Yes #1F3A5F  / No #9AA0A6  |
| AT27 | UI: focus class defaults to the event class (Yes); its Count and Rate are bold, larger and accent-coloured in every node that is not small; the mosaic sorts by it | PASS | 15 nodes; weight 700; colour rgb(31, 58, 95); size 15.2 vs 12.0; focus Yes sort Yes |
| AT27 | UI: the tree toolbar items (Focus class, hint, legend, Reset layout, Fit tree) never overlap (1366 px) | PASS |  |
| AT27 | UI: the focus-class picker and the mosaic sort class stay in sync both ways | PASS | No No Yes Yes |
| AT27 | UI: branch lines are drawn for every child, width scales with n (1.5 + up to 16 px, mosaic-style), hover shows n, with a legend | PASS | 14 branches for 15 nodes; Branch to node 2: n = 440 (42.8% of Training) |
| AT22 | every control/metric/chart/header has a glossary tooltip - Tree tab (v1.2.1 tools) | PASS | 183 elements checked; 0 missing  |
| AT27 | UI: dragging a node (mouse) moves it and the nodes below it by the pointer distance; branch lines follow; no split, no menu, no selection change | PASS | transform translate(90px, 40px) (scale 1.00); sel 1 -> 1; splits 7 -> 7 |
| AT27 | UI: a press that moves less than the threshold is still a click (selects the node) | PASS | 2 |
| AT27 | UI: Reset layout puts every node back and the branches follow | PASS |  |
| AT27 | UI m20 (1280 px): the larger menu shows the whole candidate table with every Custom button, no sideways scroll, no mid-word breaks, one-line action buttons | PASS | menu 980 px wide; broken:  |
| AT27 | UI: the menu has a resize grip in its corner (with its glossary tooltip) | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - node menu (v1.2.1) | PASS | 183 elements checked; 0 missing  |
| AT27 | UI: dragging the menu corner resizes it | PASS | 980 -> 820 px |
| AT27 | UI: the menu can be dragged by its header and stays where it was put | PASS | moved (120, 50) |
| AT27 | UI m24: a click that follows a grip resize ending outside the menu does not close it | PASS | open TRUE; click (522, 512); menu (412,519)-(772,719) |
| AT27 | UI m31: a click inside the menu still works after a resize (it is not swallowed) | PASS |  |
| AT27 | UI m20 (1024 px): every Custom button is fully visible, no sideways scroll, no mid-word breaks | PASS | menu 980 of 1009 px; broken:  |
| AT27 | UI (1024 px): dragging works and branches follow | PASS | ends TRUE; moved TRUE |
| AT16 | metrics table shows N for every set | PASS |  |
| AT10 | report shows confusion matrix, ROC and lift for each set (UI) | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Model report tab | PASS | 46 elements checked; 0 missing  |
| AT11 | UI: scored table shows 200 rows | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Score tab | PASS | 49 elements checked; 0 missing  |
| AT15 | Tab 6 names the model and the weights statistic | PASS |  |
| AT13 | (d) weights title shows the total McFadden value | PASS |  |
| AT14 | UI: changing a factor updates the prediction within 1 s | PASS | attempt 1: updated in 428 ms |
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
| AT22 | every control/metric/chart/header has a glossary tooltip - Explore data tab | PASS | 36 elements checked; 0 missing  |
| AT22 | Help tab shows the full glossary | PASS | 206 of 206 terms |
| AT22 | a tooltip shows the glossary wording on hover (Go button) | PASS |  |
| AT1 | UI badge: Concrete strength -> Regression | PASS | Regression tree · Y = strength · continuous |
| AT10 | real browser clicks on the jittered plot select the column under the pointer (top/middle/bottom) | PASS | 24/24 correct over 4 columns  |
| AT27 | UI: for a continuous Y every node that is not small highlights its mean (bold, accent colour) | PASS |  |
| AT15 | Tab 6 shows OLS with LMG for a continuous Y | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - Tab 6 (regression) | PASS | 47 elements checked; 0 missing  |
| AT1 | UI badge: penguins | PASS | Classification tree · Y = species · nominal |
| AT1 | UI badge: ibm_js | PASS | Classification tree · Y = JobSatisfaction · ordinal |
| AT1 | UI badge: diamonds | PASS | Regression tree · Y = price · continuous |
| AT24 | UI: warnings and notes show (common sample, separation) next to the verdicts | PASS | Step 2: some rows are predicted with probability near 1 (possible separation, or a very strong predictor). 4 coefficient row(s) are flagged in the coefficient t |
| AT24 | UI: separation flags rows (islandTorgersen included) with the note, greyed out, and a note under the table | PASS | Chinstrap: islandDream, Chinstrap: islandTorgersen, Gentoo: islandDream, Gentoo: islandTorgersen |
| AT24 | UI: no e-notation in the separated-step tables | PASS |  |
| AT27 | UI responsive: at 1280x720 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| AT27 | UI responsive: at 1366x768 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| AT27 | UI responsive: at 1440x900 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| AT27 | UI responsive: at 1920x1080 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| AT27 | UI responsive: at 375x812 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| AT27 | UI responsive: at 390x844 no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px | PASS |  |
| AT27 | UI phone: the tree toolbar items never overlap | PASS |  |
| AT27 | UI phone: a tree wider than the screen opens centred on the root node; the Focus class picker shows its value; the leaf graph legend does not overlap its axis title, which fits the chart | PASS | picker 120 px; axis title 260 of 282 px |
| AT27 | UI: no tooltip is left stuck on screen after changing tabs | PASS |  |
| AT27 | UI: Fit tree shrinks a tree wider than the phone screen to the box width (branches still meet the nodes); pressing again returns to full size | PASS | full 810 px in a 282 px box -> scale 0.35 |
| AT17 | no raw R error text on any visited tab (desktop) | PASS |  |
| AT17 | no browser console errors (desktop) | PASS |  |
| AT17 | phone: primary controls reachable with >= 44 px targets | PASS |  |
| AT7 | phone (390 px): Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below | PASS | 0 1 0 1 0 2 1 TRUE |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone Tree tab | PASS | 74 elements checked; 0 missing  |
| AT27 | phone: the hint reads 'Long-press any node' | PASS | Long-press any node |
| AT26 | phone: a long-press on the root opens that node's menu as a bottom sheet (full width, docked at the bottom) | PASS | sheet 253-844, width 390 of 390 |
| AT27 | phone m20: the menu columns fit the screen (no sideways scroll), no mid-word breaks, Custom visible, one-line action buttons | PASS |  |
| AT27 | phone m20: Split, Prune and Go are the same height (Prune label does not wrap) | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone node menu (open) | PASS | 114 elements checked; 0 missing  |
| AT26 | phone: the node panel is a bottom sheet (full width, docked at the bottom, at most 70% of the screen) | PASS | sheet 253-844 of 844 |
| AT27 | phone S5: a tap on a variable in the sheet splits on it; Go keeps that manual root split (tagged manual) and says so | PASS | StockOptionLevel; splits after the tap 1; menu open TRUE |
| AT27 | phone: dragging a node by its grip (touch) moves it; branches follow; no split, no menu | PASS | moved (40, 60) |
| AT27 | phone m26: a node dragged toward the edge stays inside the tree area (not clipped off-canvas) | PASS | node (120,380)-(320,524) box (54,344)-(336,935) wide=FALSE |
| AT27 | phone m33: no empty-looking sliver of a neighbour node at the tree edge after a drag | PASS | 0 slivers |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone Tree tab (v1.2.1) | PASS | 184 elements checked; 0 missing  |
| AT17 | phone: one profiler cell per row | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone Tab 6 | PASS | 83 elements checked; 0 missing  |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone Hierarchical tab | PASS | 31 elements checked; 0 missing  |
| AT25 | phone: EDA charts fit the 390 px screen | PASS |  |
| AT22 | every control/metric/chart/header has a glossary tooltip - phone EDA tab | PASS | 37 elements checked; 0 missing  |
| AT17 | no raw R error text (phone) | PASS |  |
| AT17 | no browser console errors (phone) | PASS |  |
| AT19 | tools/leak_check.sh passes on the tree and the history | PASS | docs/leak_check.log |
