# Decision Tree Pro: ONE shared glossary. Every tooltip in the app and the
# Help tab glossary are drawn from this table, so the wording is identical.
# Columns: key, term, group, definition (plain language, no jargon).

GLOSSARY <- utils::read.csv(sep = "|", quote = "", stringsAsFactors = FALSE, strip.white = TRUE, text = '
key|term|group|definition
upload|Upload a file|Data|Load your own data as a CSV file (comma, semicolon or tab separated). It stays in this session and is not saved anywhere.
sample|Sample datasets|Data|Load a ready-made public dataset to try the app. Each one lists its source and license in the Help tab.
y_var|Dependent variable (Y)|Data|The column you want to explain or predict, such as price or whether an employee left.
x_vars|Predictors (X)|Data|The columns the tree may use to split the rows into groups.
modeling_type|Modeling type|Data|How a column is treated. Your choice here always overrides the type the app guessed.
continuous|Continuous|Data|A number where differences matter, such as price or age. A continuous Y gives a regression tree.
binary|Binary|Data|A column with exactly two values, such as Yes/No or 0/1. A binary Y gives a classification tree.
nominal|Nominal|Data|Categories with no natural order, such as department or species.
ordinal|Ordinal|Data|Categories with a natural order, such as Low < Medium < High or a 1-5 rating. Tree splits keep the order.
role|Role|Data|What a column is used for: Y (the outcome), X (a predictor), Validation (a column that assigns rows to sets) or Ignore.
event_level|Event level|Data|For a two-class Y, the class you care about (for example "Yes, left"). Probabilities and curves are shown for this class.
level_order|Level order|Data|The order of an ordinal column\'s categories, from lowest to highest. Use the arrows to change it.
flags|Flags|Data|Warnings about a column: ID (every value is unique), constant (only one value), many levels, or a date.
distinct|Distinct values|Data|How many different values the column has.
pct_missing|% missing|Data|The share of rows where this column is blank.
data_column|Your column|Data|A column from your file, shown as it was read.
lump|Lump rare levels|Data|Merge categories with very few rows into one "Other" group so the tree is not misled by tiny groups.
partition|Partition|Partition|Splitting the rows into separate sets: one to grow the tree and others to check it honestly on rows it never saw.
training|Training set|Partition|The rows used to grow the tree and fit models.
validation|Validation set|Partition|Optional rows held back to choose the tree size (used by Go). They are never used to grow the tree.
test|Test set|Partition|Rows held back until the end, used only to report how well the tree works on new data. Nothing is ever tuned on them.
test_pct|Test share|Partition|The percentage of rows held back as the Test set.
valid_pct|Validation share|Partition|The percentage of rows held back as the Validation set.
add_validation|Add a Validation set|Partition|Hold back a third set to choose the tree size. Without it, Go uses cross-validation on the Training rows.
seed|Random seed|Partition|A number that fixes the random shuffle, so the same seed always gives the same sets.
stratify|Stratify|Partition|Keep the mix of Y classes (or Y ranges for a number) the same in every set.
partition_mode|Partition method|Partition|Random split, a column in your file that names each row\'s set, or no partition (all rows in Training).
apply_partition|Apply partition|Partition|Re-draw the sets with these settings. This resets the tree.
kfold|K-fold cross-validation|Partition|Without a Validation set, Go splits the Training rows into K parts, grows a tree on K-1 parts, checks it on the part left out, and repeats.
set_download|Download set|Partition|Save the rows of this set as a CSV file.
n|n (row count)|General|The number of rows a number is based on. Small n means less certainty.
small_n|Small sample warning (n<30)|General|Very small group, results unreliable. Shown when a group has fewer than 30 rows; it is never highlighted as a finding.
tree_type|Tree type|Tree|A regression tree predicts a number (each leaf shows an average). A classification tree predicts a class (each leaf shows class shares).
split|Split|Tree|Make the single best split available anywhere in the tree.
prune|Prune|Tree|Remove the most recent split whose two children are leaves.
go|Go|Tree|Grow the tree automatically, then cut it back to the size that works best on rows it did not learn from. It never looks at the Test set.
undo|Undo|Tree|Step back to the tree before the last change.
redo|Redo|Tree|Re-apply a change you undid.
reset|Reset|Tree|Go back to a single node with all Training rows.
split_best|Split Best (this node)|Tree|Split the selected node using its best candidate.
split_specific|Split Specific|Tree|Choose the variable and the cut (or the groups of categories) for the selected node yourself, with a live preview.
prune_below|Prune Below|Tree|Remove every split under the selected node.
lock|Lock|Tree|Protect the selected node: Go and Split will not split it further, and Go keeps the path to it.
node|Node|Tree|A group of rows defined by the splits above it. Click a node to select it.
leaf|Leaf|Tree|A node with no further splits. Every row ends in exactly one leaf, which gives its prediction.
candidates|Candidates|Tree|For the selected node, the best possible split on each predictor, ranked by LogWorth.
logworth|LogWorth|Tree|How convincing a split is: higher means the difference between the two groups is less likely to be chance. 2 means about a 1-in-100 chance; 3 means 1-in-1,000. It is adjusted for how many cuts or groupings of categories were possible.
g2|G^2|Tree|How much better a split separates the classes, measured in likelihood units. Bigger is a stronger split for a classification tree.
ss|SS (sum of squares)|Tree|How much a split reduces the spread of Y around the group averages. Bigger is a stronger split for a regression tree.
gini|Gini|Tree|An alternative way to score splits for classes: how mixed the groups are. A split that makes the groups purer scores higher.
entropy|Entropy|Tree|An alternative way to score splits for classes based on information. It ranks splits the same way as G^2.
criterion|Split criterion|Tree|The score used to pick splits. LogWorth (the default, like JMP) or G^2 / Gini / entropy / SS.
min_size|Minimum size split|Tree|The smallest number of rows allowed in a node after a split.
max_depth|Maximum depth|Tree|The most levels of splits allowed from the top node down.
min_logworth|Minimum LogWorth|Tree|Split and Go only make splits at least this convincing. 2 is about a 1-in-100 chance.
search|Find a variable|Tree|Highlight every node that splits on a variable whose name contains this text.
rule|Rule|Tree|The plain-language conditions that define a node, such as "Carat < 0.95 AND Cut in {Ideal}".
or_missing|(or missing)|Tree|Rows with a blank value for this variable go to this side, the side that gave the better split.
leaf_graph|Leaf graph|Tree|A picture of the leaves, one column per leaf. Classification shows a mosaic plot, regression a jittered plot. Click a column to select that leaf in the tree.\nmosaic_plot|Mosaic plot|Tree|Each column is a leaf, divided into the share of each class, with the chosen class at the bottom of each column. Columns are sorted from the highest to the lowest share of the chosen class.\njittered_plot|Jittered plot|Tree|Each dot is a Training row, placed in its leaf\'s column and spread sideways at random so dots do not hide each other. Leaves are sorted from the highest to the lowest average.\ncolumn_width_n|Column width = n|Tree|A wider column holds more rows: each column\'s width is its share of the Training rows.\nmean_line|Mean line|Tree|The short line across a column is that leaf\'s average; the dotted line across the whole chart is the overall average.\nleaf_sort_level|Sort by class|Tree|The class whose share decides the order of the columns, from highest to lowest. Its share is shown in navy, except in columns with fewer than 30 rows, which are grey with amber hatching.
rate|Rate|Tree|The share of the node\'s Training rows in each class.
prob|Prob|Tree|The predicted probability of each class for a new row in this leaf. It is the rate nudged slightly toward the overall mix so it is never exactly 0 or 1.
mean|Mean|Tree|The average Y of the rows in the node.
sd|SD (standard deviation)|Tree|The typical distance of Y values from the node average.
rsquare|R-square|Report|The share of the variation in Y the model explains, from 0 (none) to 1 (all). For a classification tree it is the entropy R-square: the improvement in predicted probabilities over just using the overall class mix.
rmse|RMSE|Report|The typical size of a prediction error, in Y\'s own units. Smaller is better.
mae|MAE|Report|The average absolute prediction error, in Y\'s own units. Less affected by a few large misses than RMSE.
aicc|AICc|Report|A score that balances fit against tree size. Lower is better; only compare trees on the same data.
misclass|Misclassification rate|Report|The share of rows put in the wrong class.
accuracy|Accuracy|Report|The share of rows put in the right class.
balanced_accuracy|Balanced accuracy|Report|Accuracy averaged over the classes, so a rare class counts as much as a common one.
logloss|Log-loss|Report|How far the predicted probabilities are from what happened. Lower is better; confident wrong answers are punished most.
auc|AUC|Report|The chance that a randomly chosen row of the event class gets a higher score than one that is not. 0.5 is a coin flip; 1 is perfect. For 3+ classes it is the average across classes.
roc|ROC curve|Report|For every possible cutoff, the share of events caught (up) against the share of non-events wrongly flagged (across). Curves nearer the top-left are better.
lift|Lift|Report|How many times more events you find in the top-scored rows than by picking rows at random. A lift of 2 means twice as many.
confusion|Confusion matrix|Report|A table of actual classes (rows) against predicted classes (columns). The diagonal holds the correct predictions.
threshold|Decision threshold|Report|For a two-class Y, a row is predicted as the event when its probability is at or above this cutoff.
splits_count|Number of splits|Report|How many splits the tree has. Leaves = splits + 1.
column_contrib|Column contributions|Report|How much each predictor\'s splits add up to in G^2 or SS, as a share of the total.
split_history|Split history|Report|R-square as the tree grows, on Training and on the rows used to choose its size. The marker shows the size Go picked.
leaf_report|Leaf report|Report|One row per leaf: its rule, size and prediction.
actual_vs_pred|Actual vs predicted|Report|Each row\'s real Y against the tree\'s prediction. Points on the diagonal are perfect predictions.
residuals|Residuals|Report|Actual minus predicted for each row. A good model has residuals scattered evenly around zero.
summary_card|Summary|Report|A plain-language reading of how well the tree works on rows it did not learn from.
export_rules|Export rules|Report|Download the tree as R code or as SQL CASE WHEN rules to use elsewhere.
predictions_download|Predictions download|Report|Every row with its set, leaf, prediction and probabilities.
metric|Metric|Report|The name of the fit measure in this row.
set_col|Set|Report|Training, Validation or Test: which set the numbers come from.
score_upload|Score a new file|Score|Upload new rows to get the tree\'s prediction for each one. The file needs the predictor columns; Y is optional.
column_map|Column matching|Score|If a needed column has a different name in your file, pick which column to use.
include_probs|Include probabilities|Score|Add a Prob[class] column for each class to the scored file.
unseen_level|Unseen level|Score|A category the tree never saw in Training. The row is sent down the larger branch and flagged.
missing_flag|Missing X|Score|The row had a blank predictor value used by the tree; it followed the "(or missing)" side.
score_download|Download scored file|Score|Save the scored rows, exactly as shown, as a CSV file.
predicted|Predicted value|Score|The tree\'s prediction for the row: the leaf average (regression) or the most likely class (classification).
leaf_id|Leaf ID|Score|The number of the leaf the row ends in.
tv_model|Tree-variables model|Model|A regression fitted only on the variables the tree used, to give a smooth, interpretable view of their effects.
tv_vars|Model variables|Model|The variables used by the current tree. Add or remove some, then press Refit.
refit|Refit|Model|Fit the tree-variables model again with the current variable list.
ols|OLS|Model|Ordinary least squares: a straight-line regression for a numeric Y.
logistic|Logistic regression|Model|A regression that predicts the probability of the event class for a two-class Y.
multinomial|Multinomial logistic|Model|A regression that predicts the probability of each class for a Y with three or more unordered classes.
polr|Proportional odds|Model|A regression for an ordered Y that respects the order, with one effect per variable. If it fits badly, the app switches to multinomial and says so.
mcfadden|McFadden pseudo-R-square|Model|For a class outcome: how much better the model\'s probabilities are than knowing only the overall class mix (0 = no better). Values of 0.2-0.4 already mean a good fit, so it looks low next to an ordinary R-square.
nagelkerke|Nagelkerke R-square|Model|Another class-outcome R-square, rescaled so a perfect model would reach 1. Shown for reference.
adj_rsquare|Adjusted R-square|Model|R-square with a small penalty for each extra variable.
lmg|LMG|Model|A fair way to split R-square among the variables: each variable\'s added R-square is averaged over every order the variables could be added in.
dominance|General dominance|Model|The same fair-share idea as LMG, applied to McFadden pseudo-R-square for class outcomes. The shares add up to the total.
weights|Relative weights|Model|Each variable\'s share of the explained fit, as a percent of the total, so the bars add to 100%.
coef|Coefficients|Model|The model\'s estimated effect of each term, its standard error and p-value.
estimate|Estimate|Model|The estimated change in the outcome (or in its log-odds) for a one-unit change in the term.
se|SE (standard error)|Model|How uncertain the estimate is. Smaller is more precise.
pvalue|p-value|Model|The chance of seeing an effect at least this large if the true effect were zero. Small values (below 0.05) suggest a real effect.
odds_ratio|Odds ratio|Model|How the odds of the outcome multiply for a one-unit change in the term. Above 1 raises the odds; below 1 lowers them.
vif|VIF|Model|Variance inflation factor: how much a term overlaps with the others. Above 5 means the coefficients are unstable, although the weights stay fair.
term|Term|Model|A variable, or one category of a nominal variable, in the model.
profiler|Prediction profiler|Profiler|One small chart per variable showing how the prediction changes as that variable moves while the others stay at their current settings. Drag the red line or tap the chart to change a setting.
ci_band|Confidence band|Profiler|The blue band: where the average prediction for these settings plausibly lies (95%).
pi_band|Prediction band|Profiler|The green band: where a single new row with these settings plausibly falls (95%). It is wider than the confidence band.
profiler_reset|Reset settings|Profiler|Put every unlocked variable back at its average (or most common category).
profiler_lock|Lock factor|Profiler|Keep this variable fixed while you reset or set settings from a data row.
remember|Remember settings|Profiler|Save the current settings and prediction as a named scenario in the table below.
set_row|Set to data row|Profiler|Copy the settings from a Training row (by its number in the model data).
data_points|Data points|Profiler|Show the Training rows on each chart to see where the data support the curve.
colorize|Colorize by importance|Profiler|Shade each chart by its variable\'s relative weight; darker means more important.
extrapolation|Extrapolation warning|Profiler|The current settings are far from the Training data (leverage above 3p/n), so the prediction is less trustworthy.
scenarios|Scenarios|Profiler|Saved settings with their predictions. Download them as a CSV file.
separation|Separation|Model|Some rows are predicted perfectly (probability 0 or 1), so the model cannot settle on finite effects. Predictions may still be usable, but coefficients and odds ratios become extreme.
row|Row|Data|The position of a row in the data used for modeling, counted after rows with a missing Y are dropped (1 = the first row kept).
level|Level|Data|One category of a predictor. For a numeric predictor the row shows its average instead.
current_value|Current value|Profiler|The setting of this variable used for all the other charts.
sidebar_toggle|Show or hide settings|General|Open or close the side panel with the tree settings.
menu|Menu|General|Open the list of tabs (on a small screen).
cancel|Cancel|General|Close this window without making any change.
chart_tools|Chart tools|General|Zoom, pan, reset the view or save the chart as a PNG image.
page_nav|Page through rows|General|Move between pages of a long table.
')

stopifnot(!anyDuplicated(GLOSSARY$key))

# Definition for a key; unknown keys are a bug (tests/at22 checks this).
gloss <- function(key) {
  d <- GLOSSARY$definition[match(key, GLOSSARY$key)]
  if (is.na(d)) stop("Glossary key not found: ", key)
  d
}

# Attach a tooltip to any tag. Tooltips show on hover, focus and tap.
tip <- function(tag, key) {
  htmltools::tagAppendAttributes(tag, `data-gloss` = key, `data-bs-title` = gloss(key), class = "gtip")
}

# A small (i) icon that carries a tooltip, for headers, labels and metrics.
info <- function(key) {
  htmltools::tags$span(class = "ginfo gtip", tabindex = "0", role = "button", `aria-label` = paste("What is", GLOSSARY$term[match(key, GLOSSARY$key)]),
                       `data-gloss` = key, `data-bs-title` = gloss(key), "i")
}

# A label with an (i) icon, for inputs.
lab <- function(text, key) htmltools::tags$span(text, info(key))

# The glossary as JSON for the browser (tooltips attached by app.js to widgets the app does not build itself).
glossary_script <- function() {
  htmltools::tags$script(htmltools::HTML(paste0("window.DTP_GLOSS = ", jsonlite::toJSON(stats::setNames(as.list(GLOSSARY$definition), GLOSSARY$key), auto_unbox = TRUE), ";")))
}

# The full glossary for the Help tab (same wording as the tooltips).
glossary_ui <- function() {
  groups <- unique(GLOSSARY$group)
  htmltools::tags$div(id = "glossary", lapply(groups, function(g) {
    sub <- GLOSSARY[GLOSSARY$group == g, ]
    htmltools::tags$section(htmltools::tags$h4(g), htmltools::tags$dl(class = "gloss-list",
      lapply(seq_len(nrow(sub)), function(i) htmltools::tagList(
        htmltools::tags$dt(id = paste0("g-", sub$key[i]), `data-gloss-term` = sub$key[i], sub$term[i]),
        htmltools::tags$dd(sub$definition[i])))))
  }))
}

# Map a table column header to a glossary key.
COLUMN_KEYS <- c(Metric = "metric", N = "n", n = "n", RSquare = "rsquare", RMSE = "rmse", MAE = "mae", AICc = "aicc",
  Misclassification = "misclass", Accuracy = "accuracy", BalancedAccuracy = "balanced_accuracy", LogLoss = "logloss",
  AUC = "auc", Splits = "splits_count", Training = "training", Validation = "validation", Test = "test",
  Variable = "x_vars", Type = "modeling_type", Split = "rule", LogWorth = "logworth", `G^2` = "g2", SS = "ss",
  n_left = "n", n_right = "n", Leaf = "leaf_id", Rule = "rule", Mean = "mean", SD = "sd", Portion = "column_contrib",
  Set = "set_col", Term = "term", Estimate = "estimate", SE = "se", p = "pvalue", OddsRatio = "odds_ratio", VIF = "vif",
  McFadden = "mcfadden", Nagelkerke = "nagelkerke", AdjRSquare = "adj_rsquare", Predicted = "predicted",
  Leaf_ID = "leaf_id", Leaf_rule = "rule", Unseen_level = "unseen_level", Missing_X = "missing_flag",
  Weight_pct = "weights", Scenario = "scenarios", Prediction = "predicted",
  Class = "y_var", Count = "n", Percent = "rate", Actual = "y_var", Leaf_n = "n", Leaf_SD = "sd", Level = "level", Flag = "small_n",
  `R-square` = "rsquare", `R-square (entropy)` = "rsquare", `Misclassification rate` = "misclass", `Balanced accuracy` = "balanced_accuracy",
  `Log-loss` = "logloss", `Number of splits` = "splits_count", `Adjusted R-square` = "adj_rsquare", `McFadden pseudo-R-square` = "mcfadden",
  `Nagelkerke R-square` = "nagelkerke", Row = "row")

METRIC_LABELS <- c(N = "N", RMSE = "RMSE", MAE = "MAE", AICc = "AICc", Misclassification = "Misclassification rate", Accuracy = "Accuracy",
  BalancedAccuracy = "Balanced accuracy", LogLoss = "Log-loss", AUC = "AUC", Splits = "Number of splits", AdjRSquare = "Adjusted R-square",
  McFadden = "McFadden pseudo-R-square", Nagelkerke = "Nagelkerke R-square")
metric_label <- function(m, classification = FALSE) {
  if (m == "RSquare") return(if (classification) "R-square (entropy)" else "R-square")
  l <- METRIC_LABELS[m]; if (is.na(l)) m else unname(l)
}

# data_cols: headers that are the user's own columns (raw data). Anything else must be mapped;
# an unmapped header gets the key "unmapped", which has no glossary entry, so the AT22 audit fails.
col_key <- function(nm, data_cols = character(0)) {
  if (startsWith(nm, "Prob[")) return("prob")
  if (nm %in% data_cols) return("data_column")
  k <- COLUMN_KEYS[nm]
  if (is.na(k)) "unmapped" else unname(k)
}
gloss_or_blank <- function(k) { d <- GLOSSARY$definition[match(k, GLOSSARY$key)]; if (is.na(d)) "" else d }

# DT container whose header cells carry glossary tooltips.
dt_container <- function(cols, data_cols = character(0)) {
  htmltools::tags$table(class = "display", htmltools::tags$thead(htmltools::tags$tr(
    lapply(cols, function(cn) { k <- col_key(cn, data_cols); htmltools::tags$th(class = "gtip", `data-gloss` = k, `data-bs-title` = gloss_or_blank(k), cn) }))))
}
