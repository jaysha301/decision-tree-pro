# Changelog
## 1.1.0 (2026-11-29)
- New tab 7 Hierarchical regression (full data): unlimited editable blocks (Block 1 defaults to the tree's variables), OLS R-square / adjusted R-square / R-square change / F change with p, or logistic / multinomial McFadden change / LR test / Nagelkerke; coefficient table per step; plain-language verdicts; common complete-case sample with per-step complete cases; n<30, rows-per-term, events-per-variable, separation and redundancy warnings. Main effects only.
- New tab 8 Explore data (full data): correlation heatmap (Pearson/Spearman, sorted/clustered, hover r and n), distributions, type-adaptive pairwise views (scatter + fit line, box/violin, mosaic + Cramer's V), missing-data summary, Cramer's V table, variable picker and row filter.
- 43 new glossary entries (tooltips and Help); Help renumbered to tab 9.
- Tests: AT24 and AT25 (statistics checked against anova(), glm LR tests, independent multinom fits, cor() and chisq.test()).
## 1.0.0 (2026-11-29)
- First release: any-Y JMP-style partition (LogWorth, Split/Prune/Go/Split Specific/Lock/Undo/Redo), Training/Validation/Test partition with K-fold Go, per-set reports, scoring, tree-variables model (OLS+LMG; logistic/multinomial/proportional odds + general dominance), prediction profiler, shared glossary tooltips, single-file build, leak check.
- QA fixes: LogWorth adjustment m = 2^(L-1)-1 for nominal X above 12 levels; tighter multinomial/ordinal fits with non-convergence and separation notices; notice for rows dropped from the Tab 6 model; small-group flag in the leaf report and leaf graph; missing counts on split rules; plain metric labels; stricter tooltip audit; private leak-check patterns moved to a local denylist.
- QA re-review: when separation is flagged, Tab 6 says the relative weights are approximate and the weights chart title says (approximate: separation); progress per subset fit; Row glossary key.

### Known limitations / deferred to v1.1
- Accepted deviation: the picture of the tree itself cannot yet be exported as PNG/SVG (every Plotly chart can, from its toolbar).
- Accepted deviation: missing values in a nominal predictor are not offered as their own group; they go to the better child, and the rule says (or missing, n = k).
- Accepted deviation: ordinal levels are reordered with up/down buttons instead of drag and drop.
- Accepted deviation: node actions use tap-to-select plus an action bar instead of a right-click or long-press menu (the same on desktop and phone).
- Accepted deviation: for a multi-class Y the profiler shows one row of cells per class.
- Many-level categories are tested cautiously: for a categorical predictor with many levels, LogWorth is strongly adjusted and can miss moderate real effects, so lump levels or use Split Specific to test a grouping you expect.
- Deferred to v1.1: animation; goal seeking / optimizer; Shapley values; bootstrap intervals on the weights; calibration plot; tree step-profile in the profiler; extrapolation warning for logistic models; bands for multinomial and ordinal profilers; a Lighthouse accessibility score; a check on a clean R 4.0.x install.
