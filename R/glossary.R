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
small_n|Small sample warning (n<30)|General|Very small group, results unreliable. Shown when a group has fewer than 30 rows in any shown set (Training, Validation or Test); the badge names the set and its n. It is never highlighted as a finding.
tree_type|Tree type|Tree|A regression tree predicts a number (each leaf shows an average). A classification tree predicts a class (each leaf shows class shares).
split|Split|Tree|Make the single best split available anywhere in the tree.
prune|Prune|Tree|Remove the most recent split whose two children are leaves.
go|Go|Tree|Grow the tree automatically, then cut it back to the size that works best on rows it did not learn from. It never looks at the Test set.
undo|Undo|Tree|Step back to the tree before the last change.
redo|Redo|Tree|Re-apply a change you undid.
reset|Reset|Tree|Go back to a single node with all Training rows.
split_best|Split Best (this node)|Tree|Split the selected node using its best candidate.
split_specific|Custom split|Tree|Choose the variable and the cut point (or the Left and Right groups of categories) for the node yourself, with a live preview of the child sizes and rates or means.
prune_below|Prune Below|Tree|Remove every split under the selected node.
lock|Lock|Tree|Protect a node: Go, Split and auto-split will not grow it or anything below it, Go keeps the path to it and its existing splits, and a lock icon shows on the node.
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
leaf_graph|Leaf graph|Tree|A picture of the leaves, one column per leaf. Classification shows a mosaic plot, regression a jittered plot. Click a column to select that leaf in the tree.\nmosaic_plot|Mosaic plot|Tree|Each column is a leaf, divided into the share of each class, with the chosen class at the bottom of each column. Columns are sorted from the highest to the lowest share of the chosen class.\njittered_plot|Jittered plot|Tree|Each dot is a Training row, placed in its leaf\'s column and spread sideways at random so dots do not hide each other. Leaves are sorted from the highest to the lowest average.\ncolumn_width_n|Column width = n|Tree|A wider column holds more rows: each column\'s width is its share of the Training rows.\nmean_line|Mean line|Tree|The short line across a column is that leaf\'s average; the dotted line across the whole chart is the overall average.\nleaf_sort_level|Sort by class|Tree|The class whose share decides the order of the columns, from highest to lowest. Its share is shown in navy, except in columns with fewer than 30 rows in any shown set, which are grey with amber hatching.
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
unreliable|Unreliable|Hierarchical|A coefficient row greyed out because its groups are perfectly separated; its estimate, SE and p-value should not be trusted.
unstable_coef|Unstable: SE inflated by separation elsewhere in the model|Hierarchical|This term is not itself separated, but separation by another term makes its standard error (and so its p-value) blow up. Treat its estimate and p-value with caution.
separated_coef|Unreliable: groups perfectly separated|Hierarchical|A category or value that perfectly sorts the rows into classes, so the model pushes its effect toward infinity. Its estimate, SE and p-value are not trustworthy; merge categories or drop the variable.
focus_class|Focus class|Tree|The outcome class to watch: its Count and Rate are bold and highlighted in every node, and the leaf graph sorts by it. It starts at the event class (or the smallest class). For a continuous Y the node mean is highlighted.
branch_width|Branch width = n|Tree|Each branch line is drawn wider when more Training rows go down it, like column widths in the mosaic. Hover a branch to see its n.
drag_node|Drag a node|Tree|Drag a node (on a phone, drag this grip) to move it and the nodes below it; the branch lines follow. It only changes the picture, never the tree. Reset layout puts every node back.
resize_menu|Resize the menu|Tree|Drag this corner to make the node menu larger or smaller. Drag the menu header to move it.
fit_tree|Fit tree|Tree|On a desktop this shrinks the tree so the whole picture fits the width of the box. On a phone it shrinks only as far as a readable size (every number and label stays at least 11 px) and you can swipe sideways to see the rest. Press again for full size.
reset_layout|Reset layout|Tree|Put every node you dragged back in its automatic place. The tree itself does not change.
manual_split|Manual split|Tree|A split you chose yourself: from the node menu, a custom split or Split Best on a selected node. It is tagged manual. Go keeps it fixed, with the path to it, and still grows below it. Prune it to let Go choose again.
logworth_unadj|Unadjusted LogWorth|Tree|LogWorth of this exact split, with no allowance for searching: right when you chose the cut or groups in advance.
logworth_adj|Adjusted LogWorth|Tree|LogWorth as if this split had been found by searching every eligible cut or grouping of the variable at this node, as the menu and the automatic search report it. Use it when you picked the split after looking at the data.
node_menu|Node menu|Tree|Right-click a node (long-press on a phone) to open its menu: the candidate splits from most to least significant, a custom split, Prune below, Lock and the node details.
node_drawer|Node panel|Tree|A side panel (a bottom sheet on a phone) with the selected node details, its actions and the full candidate table. Open or close it with the Node panel button.
menu_split|Split on this variable|Tree|Splits this node on the variable at its best cut or grouping, even when it is not the top candidate.
menu_candidates|Candidate splits|Tree|Every variable best split at this node, sorted from most to least significant by LogWorth, with the child sizes.
show_details|Show node details|Tree|Opens the node panel with this node rule, counts and rates or mean, and its candidate table.
cut_point|Cut point|Tree|Rows with a value below the cut go to the left child; the rest go right. For an ordered category, the left child holds levels 1 to k.
cut_slider|Drag the cut point|Tree|Drag to move the cut point; the child sizes and rates or means update as you drag.
left_group|Left group|Tree|Category levels that go to the left child. Tap a level to move it to the other group.
right_group|Right group|Tree|Category levels that go to the right child. Tap a level to move it to the other group.
move_level|Move level|Tree|Moves this level to the other child. The preview below updates at once.
child_preview|Child preview|Tree|The two children this split would make: their rule, n (flagged when under 30) and the rate of each class or the mean.
full_data|Full data|General|These views use every row in your file that has a Y value, not only the Training set, so n is larger than on the tree tabs.
hier_blocks|Blocks|Hierarchical|Groups of variables entered one after another. Block 1 is the base model; each later block is added on top, so you can see what it adds beyond the earlier ones.
hier_block|Block variables|Hierarchical|The variables entered at this step. A variable can be in only one block.
hier_add_block|Add block|Hierarchical|Add another block of variables. There is no limit on the number of blocks.
hier_remove_block|Remove last block|Hierarchical|Delete the last block and its variables.
hier_fit|Fit steps|Hierarchical|Fit one model per step: step 1 uses Block 1, step 2 adds Block 2, and so on. All steps use the same rows.
hier_kind|Model type|Hierarchical|OLS for a numeric Y, logistic for a two-class Y, multinomial for three or more classes.
hier_verdict|Plain-language verdict|Hierarchical|What each block adds, in words: how much more it explains and whether that gain is larger than chance would give.
hier_steps|Model fit by step|Hierarchical|One row per step with how well the model fits and how much the newest block added.
hier_plot|Fit by step chart|Hierarchical|The fit statistic after each step. The navy bar is the step shown in the coefficient table.
hier_step|Step|Hierarchical|A model that includes Block 1 up to this block.
hier_added|Added terms|Hierarchical|The variables that entered at this step.
hier_coef|Coefficients by step|Hierarchical|The estimated association of each term with Y in the model at the chosen step (not a causal effect).
n_used|n used|Hierarchical|The rows every step uses: those with no missing value in Y or in any block variable.
complete_cases|Complete cases|Hierarchical|Rows with no missing value in Y or in the variables up to this step. Steps still use the smaller common set (n used) so they can be compared.
r2_change|R-square change|Hierarchical|How much more of the variation in Y this step explains than the step before (for step 1, than no predictors).
f_change|F change|Hierarchical|A test of whether the R-square gain is bigger than chance would give. Larger F means a more convincing gain.
df1|df1|Hierarchical|The number of new terms added at this step (a category variable with k levels adds k-1; ordered categories enter as one numeric score).
df2|df2|Hierarchical|The rows left over after fitting this step\'s model: n minus the number of terms minus 1.
p_change|p (change)|Hierarchical|The chance of a gain at least this large if the new block truly added nothing. Below 0.05 is called significant here. Each step is tested at 0.05; with many steps, some "significant" gains can arise by chance, so judge gains by the R-square change as well as p.
mcfadden_change|McFadden change|Hierarchical|How much the McFadden pseudo-R-square rose at this step.
lr_test|LR chi-square|Hierarchical|Likelihood-ratio test of the new block: twice the gain in log-likelihood. Larger means a more convincing gain.
lr_df|df|Hierarchical|The number of new parameters the block added (for a multinomial model, one per term per extra class).
epv|Events per variable|Hierarchical|For a class outcome: rows in the smallest class divided by the number of terms. Below about 10, estimates can be biased.
eda_vars|Variables|Explore|The columns to show in the heatmap, the missing-data table and the Cramer\'s V table.
eda_filter|Filter rows|Explore|Show only some rows: pick a column, then the categories or the number range to keep.
eda_filter_values|Filter values|Explore|The categories, or the range of numbers, to keep.
corr_heatmap|Correlation heatmap|Explore|How strongly each pair of numeric columns moves together, from -1 (grey: one goes up as the other goes down) to +1 (navy: they go up together). Hover for the value and n. Each pair uses the rows where both columns have a value (pairwise complete rows), so n can differ between cells; * marks a pair with n<30.
cor_method|Correlation method|Explore|Pearson measures straight-line association. Spearman uses ranks, so it also catches curved but steady patterns and is less affected by outliers.
cor_order|Order|Explore|Sorted puts the most strongly related columns first. Clustered places columns that move together next to each other.
distribution|Distribution|Explore|How the values of one column are spread: a histogram or density for numbers, bars sorted by count for categories.
eda_dist_var|Variable|Explore|The column whose distribution is shown.
dist_type|Numeric view|Explore|Histogram counts rows in ranges of values; density is a smoothed outline of the same shape.
pairwise|Pairwise view|Explore|Two columns together. Number by number: scatter with a straight fit line. Number by category: box or violin plots. Category by category: a mosaic and Cramer\'s V.
pair_x|X|Explore|The first column of the pair (horizontal axis).
pair_y|Y|Explore|The second column of the pair (vertical axis).
box_violin|Number by group|Explore|A box shows the middle half of the values and the median; a violin shows the full shape of the spread.
cramers_v|Cramer\'s V|Explore|How strongly two category columns are related, from 0 (unrelated) to 1 (one fully decides the other). Uncorrected (no small-sample bias correction), so small tables can show a little association even when there is none.
chisq_p|Chi-square p|Explore|The chance of a relation at least this strong if the two columns were unrelated.
missing_summary|Missing-data summary|Explore|How many values are blank in each chosen column, and how many rows are complete. Rows with a missing Y are not part of the app data, so they are counted in a separate line.
missing_count|Missing|Explore|The number of blank values in this column.
nonmissing_n|Non-missing n|Explore|The number of rows with a value in this column.
pair_var|Variable 1 / Variable 2|Explore|The two category columns compared.
current_value|Current value|Profiler|The setting of this variable used for all the other charts.
sidebar_toggle|Show or hide settings|General|Open or close the side panel with the tree settings.
menu|Menu|General|Open the list of tabs (on a small screen).
cancel|Cancel|General|Close this window without making any change.
chart_tools|Chart tools|General|Zoom, pan, reset the view or save the chart as a PNG image.
page_nav|Page through rows|General|Move between pages of a long table.
bulk_select|Select a row|Data|Tick this box to include the column in a bulk edit. Hold Shift and tick another box to select every row in between.
bulk_select_all|Select all|Data|Tick to select every column in the table at once; untick to clear the selection.
bulk_select_none|Select none|Data|Clear the selection so no column is ticked.
bulk_count|Selected columns|Data|How many columns are ticked. A bulk edit changes all of them at once.
bulk_role|Bulk role|Data|Give every selected column the same role: X (used by the tree), Validation (the column that holds set labels) or Ignore (left out). Y keeps its role and type; change Y on its own row.
bulk_type|Bulk modeling type|Data|Give every selected column the same modeling type, such as Nominal or Ordinal. Columns that cannot take it (Y, which you change on its own row, and a constant column, which stays excluded) are skipped and named.
bulk_apply|Apply to selected|Data|Apply the chosen role or modeling type to every selected column now.
bulk_undo|Undo bulk edit|Data|Put the columns changed by the last bulk edit back to their earlier type and role.
set_order|Set order|Data|Open or close the editor for this ordinal column, where you put its categories in order from lowest to highest.
drag_level|Drag to reorder|Data|Drag this handle up or down to move the category. On a phone, press and drag. The arrows do the same one step at a time.
order_reset|Reset order|Data|Go back to the natural order: numbers from small to large, other text alphabetically (for a built-in sample, the order it comes with, such as Fair < Good < Very Good for diamond cut).
rcode_tab|R Code|R Code|A live R script of everything you did in the app, in order. Run it in R on the same file to get the same tree, node counts and statistics.
rcode_step|Script step|R Code|Jump to this step of the script.
rcode_engine|Engine block|R Code|The app own functions, copied word for word into the script so that every number matches the app. Open it to read them.
rcode_copy|Copy script|R Code|Copy the whole script, including the engine block, to the clipboard.
rcode_download|Download .R|R Code|Save the whole script as an .R file you can run with Rscript or open in RStudio.
rcode_rmd|Download .Rmd|R Code|Save the same script as an R Markdown document, one section per step, ready to knit into a report.
step_nav|Steps|Navigation|The steps of an analysis, from loading data to the R script. A tick means the step has been done in this session.
step_more|More steps|Navigation|More steps sit off to the side of this bar. Scroll sideways, or use this control, to reach them.
tab_data|Data|Navigation|Load a file or a sample and set each column\'s modeling type and role.
tab_partition|Partition|Navigation|Split the rows into Training, Validation and Test sets, or turn partitioning off.
tab_tree|Tree|Navigation|Grow, prune and inspect the tree. Right-click a node for its menu.
tab_report|Model report|Navigation|Metrics, charts and tables for every set, plus exports.
tab_score|Score|Navigation|Score a new file with the current tree and download the predictions.
tab_model|Tree-variables model|Navigation|A regression or classification model on the tree\'s variables, with weights and a profiler.
tab_hier|Hierarchical|Navigation|Build a hierarchical regression in blocks of predictors.
tab_eda|Explore data|Navigation|Describe the columns: distributions, a correlation heatmap and pairwise plots.
tab_rcode|R Code|Navigation|A live R script of what you did in the app, ready to run and to download.
tab_help|Help|Navigation|Method notes and the full glossary of every term used in the app.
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
  Set = "set_col", Term = "term", Estimate = "estimate", SE = "se", p = "pvalue", OddsRatio = "odds_ratio", `Odds ratio` = "odds_ratio", `Cramer's V (uncorrected)` = "cramers_v", VIF = "vif",
  McFadden = "mcfadden", Nagelkerke = "nagelkerke", AdjRSquare = "adj_rsquare", Predicted = "predicted",
  Leaf_ID = "leaf_id", Leaf_rule = "rule", Unseen_level = "unseen_level", Missing_X = "missing_flag",
  Weight_pct = "weights", Scenario = "scenarios", Prediction = "predicted",
  Class = "y_var", Count = "n", Percent = "rate", Actual = "y_var", Leaf_n = "n", Leaf_SD = "sd", Level = "level", Flag = "small_n",
  `R-square` = "rsquare", `R-square (entropy)` = "rsquare", `Misclassification rate` = "misclass", `Balanced accuracy` = "balanced_accuracy",
  `Log-loss` = "logloss", `Number of splits` = "splits_count", `Adjusted R-square` = "adj_rsquare", `McFadden pseudo-R-square` = "mcfadden",
  `Nagelkerke R-square` = "nagelkerke", Row = "row",
  Step = "hier_step", `Added terms` = "hier_added", `n used` = "n_used", `Complete cases` = "complete_cases", `Adj. R-square` = "adj_rsquare",
  `R-square change` = "r2_change", `F change` = "f_change", df1 = "df1", df2 = "df2", `p (change)` = "p_change", `McFadden change` = "mcfadden_change",
  `LR chi-square` = "lr_test", df = "lr_df", `Variable 1` = "pair_var", `Variable 2` = "pair_var", `Cramer's V` = "cramers_v", `Chi-square p` = "chisq_p",
  Missing = "missing_count", `% missing` = "pct_missing", `Non-missing n` = "nonmissing_n", Note = "separated_coef")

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
