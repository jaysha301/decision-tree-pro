# Decision Tree Pro: ONE shared glossary. Every tooltip in the app and the
# Help tab glossary are drawn from this table, so the wording is identical.
# Columns: key, term, group, definition (plain language, no jargon).

GLOSSARY <- utils::read.csv(sep = "|", quote = "", stringsAsFactors = FALSE, strip.white = TRUE, text = '
key|term|group|definition
project_save|Save project|Data|Download the current workspace as a local project file. Credentials are excluded.
project_load|Load project|Data|Restore a saved project into this session from a local file.
shap_info|SHAP explanations|Predictive|SHAP describes each predictor contribution relative to a dataset baseline for this model. Association is not cause.
shap_model|Model|Predictive|Choose a fitted model to explain.
shap_split|Dataset split|Predictive|Choose the records to explain.
shap_compute|Compute SHAP|Predictive|Compute feature contributions using a sample of Training records as background.
shap_record|Record|Predictive|Choose a row or a prediction preset.
shap_feature|Predictor|Predictive|Choose a predictor for the dependence plot.
shap_download|Download SHAP CSV|Predictive|Download row contributions and the dataset baseline.
upload|Upload a file|Data|Load your own data: a CSV file (comma, semicolon or tab separated), an Excel workbook (.xlsx or .xls, first sheet) or an R data file (.rds holding a data frame). Drag it onto the box or browse for it. It stays in this session and is not saved anywhere.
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
small_n|Small sample warning (n<30)|General|Very small group, results unreliable. Shown when a group has fewer than 30 rows in any shown set (Training, Validation or Test); the badge names the set and its n. It is never highlighted as a finding. The cut-off is 30 by default; change it with Small-group flag in Tree settings.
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
full_screen|Full screen|Tree|Expand the Interactive Tree to fill the whole window so a large or detailed tree has the most room. Split, Prune, Go, Undo, Redo, Reset, the Node panel, Focus class, Reset layout and Fit tree stay in a compact bar at the top, and right-click or long-press menus, the Node panel and custom-split windows still open on top. Press Exit full screen or Esc to return; the tree, node positions and Undo/Redo history stay as they were.
exit_full_screen|Exit full screen|Tree|Leave the full-screen tree workspace and return to the normal view. Esc does the same, unless a menu, the Node panel, a window or a tooltip is open: then Esc closes that first, and a second Esc leaves full screen.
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
explore_view|Correlation view|Explore|Pick how to draw the same selected columns. Every view uses numeric columns only (category columns are listed as left out) and shows n.
explore_heatmap|Interactive heatmap|Explore|The original grid of correlations. Hover a cell for r and n. Best for reading exact values.
explore_ggcorrplot|Correlogram|Explore|A tidy grid of correlations (ggcorrplot). Squares or circles are darker when the link is stronger; you can add the numbers and cross out pairs that could be chance.
explore_complexheatmap|Clustered heatmap|Explore|A heatmap with tree diagrams on the sides (ComplexHeatmap). Columns that move together are placed next to each other, so groups of related columns stand out.
explore_qgraph|Network|Explore|Each column is a dot and each strong link is a line (qgraph). Darker, thicker lines mean stronger links; navy lines go up together, grey lines go in opposite directions.
explore_circlize|Chord diagram|Explore|Columns sit on a circle and ribbons connect the pairs with a strong link (circlize). Wider, darker ribbons mean stronger links; navy goes up together, grey goes in opposite directions.
explore_ggpairs|Scatterplot matrix|Explore|Every pair of columns as a small scatterplot, with the spread of each column on the diagonal and the correlation above it (GGally). Colored by Y when Y is a category. Shows shapes that one number hides.
explore_shape|Cell shape|Explore|Squares fill each cell. Circles grow with the strength of the link.
explore_type|Show|Explore|The lower triangle shows each pair once. The full grid repeats every pair on both sides.
explore_coef|Show numbers|Explore|Print the correlation inside each cell.
explore_sig|Cross out chance pairs|Explore|Put a cross on pairs whose link could be chance (p of 0.05 or more). Pairs with very few rows are still drawn, marked *.
explore_threshold|Show links from|Explore|Only pairs whose correlation, ignoring the sign, is at least this value are drawn. Raise it to see just the strongest links.
explore_layout|Layout|Explore|Spring puts strongly related columns close together. Circle spaces them evenly.
explore_png|Download PNG|Explore|Save the plot on screen as a picture, with its takeaway title.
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
tab_othermethods|Other methods|Navigation|Other ways to find patterns: groups that stand out from the baseline (rule mining) and short, stable rules read from a random forest (SIRUS-style). Groups can overlap, unlike tree nodes.
om_rules|Rule mining|Other methods|Searches every combination of a few conditions and lists the groups whose outcome differs most from the baseline. Only Training rows are used.
om_focus|Focus class|Other methods|For a category Y, the class whose rate each group is compared on (for example Attrition = Yes).
om_min_n|Minimum group size|Other methods|Groups with fewer rows than this are never searched or shown. It starts at the small-group setting so small groups are never highlighted.
om_max_len|Conditions per group|Other methods|The most conditions combined into one group. More conditions find sharper but smaller and harder-to-act-on groups.
om_sort|Sort groups by|Other methods|Order of the chart and the table: how far the group is above (or below) the baseline, its size, or its adjusted p value.
om_top|Groups in the chart|Other methods|How many of the sorted groups the anatomy chart draws, up to 15. Groups under the small-group setting are drawn too when Minimum group size allows them, in full colour with their exact n, and they are not accented.
om_run|Find groups|Other methods|Run the search. A progress bar shows while the groups are tested.
om_anatomy|Anatomy chart|Other methods|Each row is a group. Filled dots are the conditions it needs; grey dots are columns it leaves open. The bar is the group\'s rate (or mean), the dashed line is the baseline, and lift is rate divided by baseline. Only large groups clearly above the baseline get the accent colour.
om_png|Download PNG|Other methods|Save the anatomy chart as a PNG with its title and n.
om_csv|Download table|Other methods|Save every group found, with n, share, rate or mean, lift and adjusted p, as a CSV file.
om_upset|How the groups overlap|Other methods|An UpSet chart: each column is one combination of the top groups\' conditions and its bar is how many rows have exactly that combination. Only combinations of at least the minimum group size are drawn.
om_table|All groups|Other methods|Every group found. Click a column title to sort and a row to see that group. Flag n<30 means too small to read as a finding; stands out means large and clearly different from the baseline (adjusted p below 0.05).
om_sirus|SIRUS-style rules|Other methods|Stable rules in the spirit of the SIRUS method, computed in the app: many depth-2 trees are grown, and splits that recur in many trees become short rules. The sirus package itself left CRAN in January 2026, so the app does not use it.
om_si_trees|Trees|Other methods|How many small trees are grown. More trees make the rule frequencies steadier.
om_si_p0|Stability|Other methods|A rule is kept only if it appears in at least this share of the trees. Higher keeps fewer, steadier rules.
om_si_seed|Seed|Other methods|Fixes the random choices so the same settings give the same rules.
om_si_run|Find stable rules|Other methods|Grow the trees and list the stable rules with their n, coverage and outcome inside and outside each rule.
om_cmp|Rules against a single tree|Other methods|Cross-validated accuracy of the SIRUS-style rules (used as yes/no columns in a regression) against one CART tree pruned with the 1-SE rule. Both are refitted inside each fold on the Training rows. AUC for a category Y, R-squared for a numeric Y.
om_cmp_run|Compare with cross-validation|Other methods|Refit the rules and the tree inside 5 folds of the Training rows and score each on the rows it did not see.
om_errors|Error slicing|Other methods|Where the model fails. A random forest is cross-validated on the Training rows, so each row gets a prediction from a forest that never saw it. Rows predicted confidently wrong (or with the largest residuals for a numeric Y) are the misses; the rule search then finds groups with many misses.
om_er_folds|Folds|Other methods|How many parts the Training rows are cut into. Each part is predicted by a forest fitted on the other parts.
om_er_trees|Trees|Other methods|Trees in each random forest. More trees give steadier predictions but take longer.
om_er_seed|Seed|Other methods|Fixes the folds and the forests so the same settings give the same errors.
om_er_thr|Miss threshold|Other methods|Category Y: a confident miss is a focus-class row predicted under this probability, or another row predicted over 1 minus it. Numeric Y: the share of rows with the largest absolute residuals that count as large misses.
om_er_run|Find model errors|Other methods|Cross-validate the forest, highlight the misses and search for groups where they concentrate. A progress bar shows while it runs.
om_exc|Exception explorer|Other methods|Each dot is a Training row. Category Y: predicted probability across, actual class up and down; dots in the shaded corners are confident misses. Numeric Y: predicted across, actual up; the dashed line is a perfect prediction. Misses carry the accent colour.
om_er_rows|Rows most wrong|Other methods|The misses with the largest error, with their prediction and a few columns.
om_er_groups|Groups with many misses|Other methods|The rule search run on the misses: groups of at least the minimum group size whose miss rate is far above the overall miss rate. Groups under the small-group setting are flagged and never highlighted.
om_er_csv|Download rows with predictions|Other methods|Save every Training row used with its cross-validated prediction, error and miss flag as a CSV file.
om_explain|What drives the model|Other methods|Two views of what the random forest relies on: permutation importance (DALEX) and SHAP values (kernelshap and shapviz) for a sample of rows.
om_ex_run|Explain the model|Other methods|Fit the forest on the same rows and compute permutation importance and SHAP values for a sample of at most 100 rows.
om_dalex|Permutation importance|Other methods|How much worse the forest gets when one column is shuffled. A longer bar means the forest relies more on that column.
om_shap|SHAP beeswarm|Other methods|Each dot is one row: how far that column pushed its prediction up or down. Colour shows the column value (low to high).
tab_autodash|Auto dashboard|Navigation|Build an interactive dashboard that explains a random forest on your data: which columns matter, why single rows are predicted as they are, and how the model performs.
ad_settings|Model and observations|Auto dashboard|Choose the rows to explain and how big the sample and the forest are. Only Training rows are used, so Test rows stay untouched.
ad_dashboard|Dashboard|Auto dashboard|The interactive dashboard. Click a plot title on the right to open a plot, pick another row in the top menu, and use Download HTML to share it.
ad_mode|Explain|Auto dashboard|Pick Training rows yourself, or draw them from a node of the tree you grew on the Tree tab.
ad_rows|Training rows to explain|Auto dashboard|The rows whose individual predictions the dashboard explains (break-down, SHAP values and what-if curves). Type a row number to find it.
ad_node|Tree node|Auto dashboard|Explain rows that fell in this node of your tree. A random few are drawn, using the seed.
ad_obs_n|How many rows to explain|Auto dashboard|The number of rows drawn from the node, and the most rows the dashboard explains at once. Each extra row adds computing time.
ad_cap|Row sample cap|Auto dashboard|The forest and the explanations use at most this many Training rows, chosen at random with the seed. A smaller sample is faster.
ad_trees|Trees|Auto dashboard|How many trees the random forest grows. More trees are steadier but slower.
ad_seed|Seed|Auto dashboard|The number that fixes the random choices, so the same settings give the same dashboard.
ad_detail|Detail|Auto dashboard|Quick uses fewer random permutations for the explanations and finishes sooner; Standard is steadier.
ad_features|Columns shown per plot|Auto dashboard|The most columns drawn in each explanation plot. The rest are summed into one bar.
ad_class|Class to explain|Auto dashboard|For a category Y the dashboard explains the predicted chance (probability) of this one class.
ad_generate|Generate dashboard|Auto dashboard|Fit the forest and build the dashboard. It takes about 20 to 60 seconds; a progress bar shows the stages.
ad_download|Download HTML|Auto dashboard|Save the dashboard as one HTML file with everything inside. Open it in any browser, offline, or send it to a colleague.
ad_open|Open full page|Auto dashboard|Open the dashboard in its own browser tab, which gives the plots more room.
tab_rcode|R Code|Navigation|A live R script of what you did in the app, ready to run and to download.
tab_help|Help|Navigation|Method notes and the full glossary of every term used in the app.
algo_toggle|Tree algorithm|Tree|Choose the method that decides how the tree splits. Each method keeps its own tree, so you can switch back and forth without losing work.
algo_partition|Partition (JMP-style, LogWorth)|Tree|The original method in this app. Splits in two, and ranks variables by LogWorth, which is higher when a split is less likely to be chance.
algo_cart|CART (rpart)|Tree|Classic regression and classification trees. Splits in two, and ranks variables by how much a split cleans up the groups (Gini for categories, squared error for numbers).
algo_ctree|Conditional inference (ctree)|Tree|Splits in two, and ranks variables by a statistical test p-value adjusted for how many variables were compared. Stops by itself when no split is significant.
algo_chaid|CHAID (multiway)|Tree|Built into this app (the CHAID package is not on CRAN). Splits into several branches at once. Similar categories are merged, numbers are cut into ordered bins, and variables are ranked by an adjusted chi-square p-value.
algo_c50|C5.0-style (in-app)|Tree|A C5.0-style search built into this app (no boosting or pruning). Splits a category into one branch per value, and ranks variables by gain ratio, which is the information gained divided by a penalty for many branches. Needs a categorical Y.
algo_settings|Algorithm settings|Tree|Settings that belong only to the selected algorithm. Defaults are sensible; change them to grow a bigger or smaller tree.
crit_gini|Gini improvement|Tree|How much a split lowers the mixing of classes in the node (for a numeric Y, how much it lowers the squared error). Higher is better.
crit_ctree|Adjusted p (ctree)|Tree|The chance of seeing a link this strong by luck, after allowing for how many variables were tested. Smaller is better.
crit_chaid|Adjusted chi-square p|Tree|The chance of seeing a difference this large between the merged groups by luck, after a Bonferroni adjustment for the ways categories could be merged. Smaller is better.
crit_gainratio|Gain ratio|Tree|The information a split gives about Y, divided by how many branches it creates. Higher is better.
cp|Complexity parameter (cp)|Tree|CART stops a split that improves the fit by less than this share of the starting error. Smaller values grow a bigger tree.
alpha|Significance level (alpha)|Tree|ctree only splits when the adjusted p-value is below this. 0.05 is the usual choice.
chaid_alpha_split|CHAID split level|Tree|CHAID only splits when the adjusted p-value is below this.
chaid_alpha_merge|CHAID merge level|Tree|Two categories are merged while their difference is not significant at this level. Higher values merge more.
chaid_bins|Bins for numbers (CHAID)|Tree|CHAID turns a numeric X into this many equal-sized bins (deciles by default) before merging similar neighbours.
small_n_setting|Small-group flag|Tree|Groups with fewer rows than this are flagged "n<" and are never highlighted as findings (default 30). It applies to the tree, the leaf graph, the reports and the Explore tab.
one_se|1-SE rule (CART)|Tree|When Go picks the tree size by cross-validation, choose the smallest tree whose cross-validated fit is within one standard error of the best one. It gives a simpler tree that is less likely to be overfit.
multi_cuts|Cut points (multiway)|Tree|Type the cut points in increasing order, separated by commas. Each branch holds the rows between two neighbouring cuts, so 3 cuts make 4 branches.
multi_branches|Number of branches|Tree|How many branches this split has (2 to 12). Then give every category a branch number below.
branch_group|Branch for this category|Tree|Pick the branch this category goes to. Categories with the same number are merged into one branch.
tab_indirect|Indirect effects|Navigation|Test whether a predictor affects an outcome partly through a mediator (mediation and path analysis).
ie_controls|Indirect-effects model|Indirect effects|Choose the method, the predictor (X), the mediator(s) (M), the outcome (Y) and any controls, then run.
ie_method|Method|Indirect effects|Classic: three regressions (c, a, b, c\') and the Sobel test. Bootstrap causal mediation: ACME (indirect), ADE (direct) and total effects with bootstrap CIs (mediation package). Path analysis: one model with one or more mediators and controls (lavaan).
ie_x|Predictor (X)|Indirect effects|The cause you are studying, such as overtime or years of experience. A number or a two-level column.
ie_m|Mediator (M)|Indirect effects|The in-between variable X may act through, such as job satisfaction. A number or a two-level column.
ie_ms|Mediators (M)|Indirect effects|One or more in-between variables (up to 4). With 2 or more, choose whether they act side by side (parallel) or in a chain (serial).
ie_mode|Mediator structure|Indirect effects|Parallel: each mediator carries its own route from X to Y. Serial: the mediators form a chain (X to M1 to M2 to Y), so routes through several mediators are also estimated.
ie_y|Outcome (Y)|Indirect effects|The result you want to explain. A number (linear models) or a two-level column (logistic models in the classic and bootstrap methods).
ie_covs|Control variables|Indirect effects|Optional columns held constant in every equation, such as age or department. Categories are dummy-coded.
ie_event|Event level|Indirect effects|For a two-level column, the value coded 1 (for example Yes = left). Effects are about this value.
ie_sims|Bootstrap sims|Indirect effects|How many bootstrap resamples the mediation package draws for the confidence intervals (50 to 2000). More is steadier but slower; 500 is a good default.
ie_seed|Seed|Indirect effects|Fixes the random resampling, so the same seed always gives the same bootstrap intervals.
ie_ci|CI method|Indirect effects|Standard: normal-theory standard errors (fast). Bootstrap: resample the rows to get intervals that do not assume a normal indirect effect (slower, more robust).
ie_boot|Bootstrap sims (lavaan)|Indirect effects|How many bootstrap resamples lavaan draws (50 to 1000). 200 is a fast default.
ie_run|Run indirect effects|Indirect effects|Fit the models with these settings on every complete row and show the diagram, the effects and the tables.
ie_takeaway|Takeaway|Indirect effects|The finding in plain words, with n. A clear indirect effect means part of the link from X to Y runs through the mediator(s).
ie_keep|Keep in mind|Indirect effects|Mediation is a statistical pattern that fits a causal story. It does not prove that X causes M or that M causes Y, especially with data collected at one point in time.
ie_diagram|Path diagram|Indirect effects|Boxes are the variables; arrows are the paths. Thicker arrows are larger standardized effects; blue is positive, orange is negative, dashed grey is not significant (p 0.05 or more). Hover or tap for full statistics.
ie_dl_svg|Download SVG|Indirect effects|Save the path diagram as a sharp, editable SVG image.
ie_dl_png|Download PNG|Indirect effects|Save the path diagram as a high-resolution PNG picture with a white background.
ie_decomp|Effect decomposition|Indirect effects|The total effect of X on Y split into the direct effect and the indirect effect (through the mediators), each with its 95% confidence interval.
ie_tables|Tables and fit|Indirect effects|Every effect and path with its estimate, standardized beta, SE, p-value and 95% CI, plus model fit for path analysis.
ie_effect|Effect|Indirect effects|Direct = X on Y holding the mediators fixed. Indirect = the part that runs through the mediator(s). Total = direct plus indirect.
ie_std|Std. beta|Indirect effects|The effect in standard deviations, so effects on different scales can be compared. Not shown when it is not defined (for example a two-level Y in logistic models).
ie_ci95|95% CI|Indirect effects|The range that likely holds the true effect. An interval that does not include 0 means a clear effect.
ie_pct|% mediated|Indirect effects|The share of the total effect that runs through the mediator(s). Not reported when the direct and indirect effects have opposite signs.
ie_path|Path|Indirect effects|The name of an arrow in the diagram: a (X to M), b (M to Y), c\' (direct, X to Y with M held fixed) and c (total, X to Y alone).
ie_route|Route|Indirect effects|Which variable the arrow starts from and which it points to.
ie_eq|Equation|Indirect effects|The regression fitted at this step. The classic method fits three: Y on X (total c), M on X (a), and Y on X and M (b and direct c\').
ie_model|Model|Indirect effects|Linear (lm) for a numeric outcome, logistic (glm) for a two-level outcome.
ie_fit|Model fit|Indirect effects|How well the path model reproduces the data: CFI and TLI near 1 (0.95 or more is good), RMSEA and SRMR near 0 (0.06 and 0.08 or less). A saturated model (df = 0) fits perfectly by construction, so these are not informative.
sample_card|Built-in dataset|Data|Click a card to load that public sample right away. The tick marks the dataset in use; rows and columns are the size of the file.
landing_workflow|Analysis workflow|Navigation|The usual path through the studio: explore the columns, grow an interactive decision tree, test indirect effects, then take the reproducible R script. Click a step to go there.
studio_privacy|Privacy and reproducibility|Navigation|Your data stays in this session and is not saved anywhere. Every step is written to the R Code tab so the analysis can be checked and run again.
nav_collapse|Collapse the sidebar|Navigation|Shrink the sidebar to a slim rail of icons to give charts more room; click again to show the labels.
nav_drawer|Navigation menu|Navigation|Open or close the list of analysis steps (on a small screen).
navg_setup|1. Data & Setup|Navigation|Load a file or a built-in dataset, pick the outcome (Y) and set each column\'s modeling type and role.
navg_explore|2. Exploratory|Navigation|Look at the columns before modeling: correlations, heatmaps, networks, chord diagrams, pairs and distributions.
navg_trees|3. Interactive Trees|Navigation|Split the rows, grow and prune the tree with any of five algorithms, read the report, model the tree\'s variables and score new rows.
navg_stats|4. Regression & Stats|Navigation|Hierarchical regression in blocks and indirect effects (mediation and path analysis).
navg_predict|5. Predictive & Discovery|Navigation|Predictive models compared on the same split, plus discovery tools: rule mining, stable rules, error slicing and the auto dashboard.
navg_code|6. R Code & Help|Navigation|The reproducible R script of everything you did, and the help pages with the full glossary.
tab_predictive|Predictive Modeling Studio|Navigation|Fit random forest, XGBoost, decision tree and logistic or linear models on one Training / Validation / Test split, compare them side by side and score a new file.
pm_section|Studio sections|Predictive|Switch between fitting and checking models, the side-by-side model comparison and scoring a new file.
pm_controls|Model settings|Predictive|Pick a technique and its settings. Every model is fitted on the Training rows and checked on Validation and Test.
pm_algo|Technique|Predictive|Random forest: many trees voting together. XGBoost: trees built one after another, each fixing the last one. Decision tree: one readable tree. Regression: logistic (two classes), multinomial (more classes) or linear (a number).
pm_rf_trees|Number of trees|Predictive|How many trees the random forest grows. More trees give steadier results but take longer; 300 to 1,000 is typical.
pm_rf_mtry|Predictors per split (mtry)|Predictive|How many randomly chosen predictors each split may look at. 0 = automatic (the square root of the number of predictors for classes, a third for a number).
pm_rf_min_node|Minimum leaf size|Predictive|The smallest number of rows a leaf of each forest tree may hold. 0 = automatic. Larger values give smoother, less overfitted forests.
pm_rf_imp|Importance type|Predictive|Permutation: how much worse the forest gets when a predictor is shuffled. Impurity: how much the predictor cleans up the splits. Permutation is the more honest of the two.
pm_xgb_nrounds|Boosting rounds|Predictive|How many trees XGBoost adds one after another. More rounds fit Training more closely; too many overfit.
pm_xgb_depth|Maximum tree depth|Predictive|How many questions deep each XGBoost tree may go. 3 to 6 is typical; deeper trees catch interactions but overfit faster.
pm_xgb_eta|Learning rate (eta)|Predictive|How big a step each new tree takes. Smaller values learn more slowly and usually need more rounds, but generalize better.
pm_xgb_subsample|Row sample per tree|Predictive|The share of Training rows each XGBoost tree sees (1 = all rows). Values like 0.8 add randomness that can reduce overfitting.
pm_tree_cp|Complexity (cp)|Predictive|A split is kept only if it improves the fit by at least this share. Smaller values grow bigger trees.
pm_tree_depth|Maximum depth|Predictive|The most levels of questions the decision tree may ask.
pm_tree_minbucket|Minimum leaf size|Predictive|The smallest number of Training rows a leaf of the decision tree may hold.
pm_reg_info|Regression model|Predictive|The app picks the regression for your Y: logistic for two classes, multinomial logistic for three or more, linear for a number. It warns when a logistic fit hits separation or does not converge.
pm_seed|Random seed|Predictive|Fixes the random draws of the random forest and XGBoost so the same settings always give the same model.
pm_cv|k-fold cross-validation|Predictive|Optional: also split the Training rows into k parts, fit k times leaving one part out each time, and report the average and spread of the main metric.
pm_cv_k|Number of folds (k)|Predictive|How many parts the Training rows are split into for cross-validation (3 to 10).
pm_fit|Fit model|Predictive|Fit the chosen technique with these settings. Each fit is added to the R Code tab as its own numbered result, so earlier fits are never replaced.
pm_fit_all|Fit all 4 models|Predictive|Fit the random forest, XGBoost, the decision tree and the regression with their current settings, one after another, for a quick comparison.
pm_view|Model to inspect|Predictive|Choose which fitted model the cards below describe. Every fit in this session stays available until the data, Y or partition changes.
pm_takeaway|Takeaway|Predictive|The finding in plain words, judged on Validation rows (or Test when there is no Validation set), with n.
pm_keep|Keep in mind|Predictive|Limits of what the model can tell you.
pm_nstrip|Rows per set|Predictive|How many rows are in Training (fit the model), Validation (compare and tune) and Test (final honest check). Set them on the Partition tab.
pm_metrics|Metrics by set|Predictive|The same measures on Training, Validation and Test. Training is always flattering; a big gap to Validation or Test means overfitting.
pm_events|Events|Predictive|How many rows in the set belong to the event level.
pm_precision|Precision|Predictive|Of the rows the model flags as the event, the share that really are. Higher means fewer false alarms.
pm_recall|Recall|Predictive|Of the rows that really are the event, the share the model flags. Higher means fewer missed events.
pm_f1|F1 score|Predictive|A single score that balances precision and recall (their harmonic mean), from 0 to 1.
pm_brier|Brier score|Predictive|The average squared gap between the predicted probability and what happened (0 or 1). Lower is better; 0 is perfect.
pm_macro_f1|Macro-F1|Predictive|The F1 score worked out for each class and then averaged, so a small class counts as much as a large one.
pm_adj_r2|Adjusted R-square|Predictive|R-square with a penalty for the number of model terms, so a bigger model does not look better just for being bigger.
pm_cm|Threshold and confusion matrix|Predictive|Move the threshold to see how the counts of caught events, missed events and false alarms change. Nothing is refitted.
pm_cm_set|Rows to show|Predictive|Which set the confusion matrix and the scores above it use.
pm_thr_f1|Best F1 threshold|Predictive|Set the threshold that gives the best F1 on Validation (Training when there is no Validation set). Never chosen on Test.
pm_thr_youden|Best Youden J threshold|Predictive|Set the threshold that best balances recall and specificity (Youden J = recall + specificity - 1) on Validation (or Training). Never chosen on Test.
pm_importance|Variable importance|Predictive|Which predictors the model leans on most, scaled so the top one is 100. It shows association, not cause.
pm_board|Model comparison leaderboard|Predictive|Every fitted model side by side on the same rows, ranked on Validation (or Test when there is no Validation set): AUC for two classes, Macro-F1 for more, RMSE for a number.
pm_board_plot|Metric comparison|Predictive|Each model on Training, Validation and Test. A long line from Training to the other sets means overfitting.
pm_roc_models|ROC curves of all models|Predictive|Every two-class model on the ranking set. The highest curve ranks the rows best.
pm_inspect|Inspect|Predictive|Open this model in Train & evaluate to see its metrics, curves and importance.
pm_new_data|Score a new dataset|Predictive|Upload a CSV or Excel file with the same predictor columns, pick a fitted model and get a prediction for every row.
pm_new_file|New file|Predictive|A CSV or Excel (.xlsx or .xls) file with the predictor columns the model uses. Extra columns are kept but not used.
pm_score_model|Model for scoring|Predictive|The fitted model that scores the new rows.
pm_score_run|Score the file|Predictive|Predict every row of the new file. The run is added to the R Code tab as its own numbered result.
pm_schema|Column check|Predictive|Checks the new file has every predictor the model needs, and reports missing values filled in and category levels the model has not seen.
pm_scored|Scored rows|Predictive|The new rows with the prediction columns first: .pred_class and .pred_prob_ (classes) or .pred_value (a number).
pm_dl_scored|Download scored CSV|Predictive|Save the whole scored file, every original column plus the prediction columns, as a CSV.
tab_causal|Causal Forest|Causal Forest|Estimate how a binary treatment (W) affects an outcome (Y) overall (ATE) and across subgroups (CATE) using grf::causal_forest, controlling for covariates (X).
cf_controls|Causal Forest setup|Causal Forest|Choose a binary treatment column (W), an outcome (Y), covariates (X) to control for, number of trees, and a random seed.
cf_w|Binary treatment (W)|Causal Forest|A two-level column representing the treatment or intervention being compared (coded 1 = treated, 0 = control).
cf_w_treated|Treated level|Causal Forest|Which of the two levels of W counts as treated (1); the other level is control (0).
cf_y|Outcome (Y)|Causal Forest|The numeric or two-level outcome whose treatment effect you want to estimate.
cf_y_event|Outcome event level|Causal Forest|For a two-level outcome Y, which level is coded as 1 so effects are in percentage points.
cf_x|Covariates (X)|Causal Forest|Pre-treatment variables to control for and test as sources of treatment-effect heterogeneity.
cf_trees|Number of trees|Causal Forest|More trees stabilize CATE estimates and confidence intervals (1000 is a solid default).
cf_seed|Random seed|Causal Forest|Fixes the random subsampling so the Causal Forest reproduces the same estimates on re-run.
cf_run|Run Causal Forest|Causal Forest|Fit grf::causal_forest on complete cases, compute overall ATE with 95% CI, CATE distribution, subgroup profile, and append to R Code.
cf_takeaway|Causal Forest takeaway|Causal Forest|Plain-English summary of the overall Average Treatment Effect (ATE), 95% confidence interval, complete-case n, and largest validated subgroup.
cf_cate_plot|CATE distribution|Causal Forest|Distribution of out-of-bag individual treatment effect estimates (CATE), with dashed cobalt line at the overall ATE and solid line at zero.
cf_subgroups|Subgroup responsiveness profile|Causal Forest|Rows grouped by predicted CATE (lowest to highest responders), showing group n, arm counts, mean CATE, and observed treated vs. control outcomes. Groups with small n are flagged and never headlined.
cf_importance|Heterogeneity variable importance|Causal Forest|Which covariates the causal forest split on most often when separating high from low responders (aggregated back to original predictors, top = 100).
cf_caveats|Causal assumptions|Causal Forest|Observational causal forests rely on unconfoundedness (no unmeasured confounders) and overlap across treatment arms; treat subgroup findings as exploratory until validated.
tab_whatif|What-If Simulator|What-If|Adjust predictor sliders and dropdowns from a baseline row or typical profile to see live predicted probability or outcome changes across all fitted Predictive Modeling Studio models.
wi_empty|Fit a model first|What-If|The What-If Simulator uses models fitted in Predictive Modeling Studio. Click Fit Default Model for a quick Random Forest or open Predictive Modeling Studio.
wi_fit_default|Fit default model|What-If|Fit a default Random Forest on the current Training set so you can start simulating right away.
wi_go_pm|Open Predictive Modeling Studio|What-If|Jump to Predictive Modeling Studio to fit Random Forest, XGBoost, Decision Tree, or Logistic/Linear Regression.
wi_baseline|Baseline profile|What-If|Choose the primary model and whether to start from a typical Training profile (median/mode) or an existing row in the dataset.
wi_model|Primary model|What-If|The fitted model used for the headline prediction and top-predictor ordering; all other fitted models are still compared side by side.
wi_base_mode|Baseline source|What-If|Start from the Training median/mode (typical profile) or pick any existing row by ID/search.
wi_row_idx|Pick a row|What-If|Search by row number or identifier to load an actual observation as the starting baseline.
wi_reset|Reset to baseline|What-If|Restore every slider and dropdown back to the baseline values.
wi_save_code|Save scenario to R Code|What-If|Append this What-If scenario (baseline, changed inputs, and predictions across fitted models) to the R Code tab as a numbered object.
wi_controls|Adjust predictors|What-If|Move sliders or change dropdowns to watch predictions update live relative to the baseline.
wi_extra_vars|Add other predictors|What-If|Add any additional predictor beyond the top 6 most important variables to the interactive controls.
wi_takeaway|Live What-If prediction|What-If|Baseline vs. simulated prediction and change (delta) for the primary model, along with Training n.
wi_compare|Side-by-side model comparison|What-If|Compare Baseline vs. Simulated predictions and deltas across every fitted Predictive Modeling Studio model at once.
wi_caveats|What-If caveats|What-If|Predictive models capture historical associations, not guaranteed causal outcomes; watch for amber warnings when inputs are sparse or out of range.
navg_ai|6. AI Studio|Navigation|Talk to your data in plain English (SQL via querychat + RSQLite) and chat with the In-App AI Analyst (ellmer + shinychat).
tab_ai_studio|AI Studio|AI Studio|Query the active dataset in plain English (translated to read-only SQL) and draft executive takeaways or row explanations with OpenAI, Claude, or Snowflake Cortex.
ai_provider_card|LLM Provider & Session Credentials|AI Studio|Choose OpenAI, Claude (Anthropic), or Snowflake Cortex. Uses server environment keys automatically when set, or password-masked session-only keys stored strictly in memory.
ai_provider|LLM Provider|AI Studio|Select OpenAI (ellmer::chat_openai), Claude (ellmer::chat_anthropic), or Snowflake Cortex (ellmer::chat_snowflake, recommended for confidential internal data).
ai_model|Model name|AI Studio|Optional model override for the chosen provider (leave as default or enter a specific model ID).
ai_sf_account|Snowflake Account|AI Studio|Snowflake account identifier (e.g. xy12345.us-east-1) used by ellmer::chat_snowflake when SNOWFLAKE_ACCOUNT is not set on the server.
ai_api_key|Session-only API key|AI Studio|Password-masked key held in memory for this session only. Never saved to disk, never printed to logs, and never exported to R Code.
ai_cred_apply|Apply session key|AI Studio|Store the masked key in session memory for AI Studio calls during this session.
ai_cred_clear|Clear session key|AI Studio|Remove the session key from memory immediately.
ai_setup_guide|AI Studio setup guide|AI Studio|Quick guide for configuring OpenAI, Claude, or Snowflake Cortex on public shinyapps.io or private Posit / RStudio servers.
ai_section|AI Studio mode|AI Studio|Switch between Talk to Your Data (live read-only SQL against the active dataset) and the In-App AI Analyst (streaming assistant reading active app context).
ai_talk_ask|Ask your data in plain English|AI Studio|Type a question in plain English to translate it into a read-only SQLite SELECT query on active_data, or click a preset SQL query.
ai_nl_question|Plain-English question|AI Studio|Ask about counts, rates, averages, filters, or subgroup comparisons in the active dataset.
ai_nl_run|Ask & Query Data|AI Studio|Translate your question to read-only SQL using the selected provider, run it against active_data, and append the query to R Code (without any API key).
ai_sql_card|Generated SQL|AI Studio|Inspect or edit the read-only SELECT query executed against the in-memory SQLite copy of the active dataset (table active_data).
ai_sql_text|SQL query|AI Studio|Single read-only SELECT (or WITH ... SELECT) statement on active_data. Write/DDL keywords are blocked automatically.
ai_sql_run|Run SQL|AI Studio|Validate and run the SQL query against active_data, show n (with small-group warnings if n < 30), and log it to R Code.
ai_sql_result|Query result|AI Studio|Rows returned by the SQL query with sample size n, small-group warning when n < 30, and CSV download.
ai_dl_csv|Download result CSV|AI Studio|Save the queried result table as a CSV file.
ai_privacy|Privacy & Verification|AI Studio|Prompts and schema summaries are sent to the chosen LLM provider; use Snowflake Cortex or private Posit for confidential data and always verify numbers.
ai_chips|One-click prompt chips|AI Studio|Pre-built prompts grounded in your active dataset, tree, Predictive Modeling Studio leaderboard, and Causal Forest results.
ai_chip_exec|Draft Executive Takeaway|AI Studio|Generate an Executive Summary -> What / So What / Now What takeaway plus a Keep in mind note using only the active app numbers.
ai_chip_models|Compare Fitted Models|AI Studio|Compare Predictive Modeling Studio models on Validation/Test, overfitting gaps, and sample sizes.
ai_chip_next|Suggest Next Steps|AI Studio|Recommend practical next analysis steps based on your progress so far.
ai_row_idx|Row to explain|AI Studio|Pick a row by index or ID to include its values and model predictions in the AI Analyst context.
ai_chip_row|Explain Row Prediction|AI Studio|Explain the selected row profile and model prediction(s) in plain language.
ai_context_card|Active context sent to AI|AI Studio|Transparent preview of the exact text summary sent to the AI Analyst (never includes API keys or tokens).
ai_chat_card|AI Analyst chat|AI Studio|Streaming chat assistant powered by ellmer and shinychat, grounded in the active app context.
ai_privacy_analyst|Privacy & Verification|AI Studio|Prompts and active summaries are sent to the chosen LLM provider; use Snowflake Cortex / private Posit for internal data and verify all numbers.
tab_ai_summary|AI Summary|AI Summary|Automatically collect completed session analyses and draft a 1-3 page executive report grounded in Industrial-Organizational (I/O) psychology using OpenAI (ellmer::chat_openai).
ais_key_card|OpenAI Configuration & Report Options|AI Summary|Configure a session-only OpenAI API key (or automatically reuse OPENAI_API_KEY or your AI Studio OpenAI key), choose model and report length, and add optional executive context.
ais_api_key|Session-only OpenAI API key|AI Summary|Password-masked OpenAI key held strictly in memory for this session. Never saved to disk, never printed to logs, and never exported to R Code or downloads.
ais_key_apply|Apply session key|AI Summary|Store the masked OpenAI key in session memory for AI Summary calls during this session.
ais_key_clear|Clear session key|AI Summary|Immediately remove the AI Summary session key from memory.
ais_model|OpenAI Model|AI Summary|Choose gpt-4.1 (recommended), gpt-4.1-mini, gpt-4o, or enter a custom OpenAI model ID.
ais_custom_model|Custom OpenAI Model ID|AI Summary|Enter any OpenAI chat model identifier supported by your account when Custom model is selected.
ais_length|Target Report Length|AI Summary|Choose 1 page (Brief), 2 pages (Standard), or 3 pages (Comprehensive) for the executive report.
ais_org_context|Organization / Audience Context|AI Summary|Optional short note about your organization, audience, or business goal so the I/O psychology narrative matches your executive framing.
ais_sections_card|Included Completed Sections|AI Summary|Live checklist of completed analyses from this session with exact n badges and small-group warnings (n < 30). Unrun tabs are skipped automatically.
ais_sections|Select completed sections|AI Summary|Check or uncheck completed session analyses to control which sections are summarized in the executive report.
ais_digest_preview|Preview data sent to OpenAI|AI Summary|Expand to audit the exact aggregated session summary text sent to OpenAI. Confirm that only aggregated metrics (zero raw row-level PII) are shared.
ais_generate|Generate Executive AI Summary|AI Summary|Call ellmer::chat_openai() to draft the 1-3 page I/O psychology executive report and append a reproducible, key-free snippet to the R Code tab.
ais_setup_card|AI Summary Setup Guide|AI Summary|Shown when no OpenAI key is configured yet. Inspect your live session digest preview first, then supply OPENAI_API_KEY or a session-only key.
ais_report_card|Executive AI Summary|AI Summary|Renders the 4-part executive report: 1. Executive Summary & Prioritized Recommendations, 2. Overall Key Findings, 3. Section-by-Section Findings (What / So What / Now What), and 4. Keep in mind.
ais_copy|Copy summary|AI Summary|Copy the generated executive summary Markdown text to your clipboard.
ais_dl_docx|Download Word (.docx)|AI Summary|Download the executive summary as a formatted Microsoft Word (.docx) document.
ais_dl_html|Download HTML (.html)|AI Summary|Download the executive summary as a standalone, print-ready light-theme HTML report.
ais_dl_md|Download Markdown (.md)|AI Summary|Download the executive summary as a clean Markdown (.md) file.
ais_privacy|Keep in mind (Privacy & Verification)|AI Summary|Only aggregated session summaries (no raw row-level PII) are sent to OpenAI; keys are never saved or exported; always verify numbers against the app.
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
