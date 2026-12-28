# Changelog

## 2.3.0 (2026-12-27)

**What is new, in plain words**

- **Explainability (SHAP).** The Predictive Modeling Studio has a fourth section, **Explainability (SHAP)**. Pick any fitted model (Random forest, XGBoost, Decision tree, Logistic / linear regression) and a split, then click **Compute SHAP**. A **Global SHAP Summary** shows which predictors matter most (mean |SHAP|) and whether high or low values push predictions up or down (beeswarm). **Why this prediction?** explains one record with a waterfall from the dataset baseline to that record's prediction, with row picker, Highest predicted, Lowest predicted and Closest to 50% / median presets, and a short plain-language summary of the top upward and downward drivers. A **Feature Dependence** plot shows how one predictor's values relate to its contribution, and **Download SHAP CSV** exports every contribution. The split selector starts on the first non-empty split and shows the exact n of each split; explained rows and background n are shown. Wording is domain-neutral, and a **Keep in mind** note explains that SHAP describes how this model weights predictors (association, not cause). Each SHAP run is added to the append-only R Code tab, and top SHAP drivers feed the AI Summary.
- **Save and reload project files.** **Save project** and **Load project** in the sidebar (and the phone navigation drawer), plus **Load a saved project (.dtp.rds)** on Upload & Dataset, save the workspace to your device and restore it later: dataset, column types and roles, partition and seed, the Interactive Tree with manual splits, locks, Undo/Redo history, dragged node positions and Focus class, fitted predictive models, leaderboard, threshold and cached SHAP results, and the R Code log. Files stay local, never contain API keys or tokens, are checked before loading, and a banner confirms what was restored.


## 2.2.2 (2026-12-26)

**What is new, in plain words**

- **Full-screen Interactive Tree builder (AT50).** A **Full screen** button in the Interactive Tree toolbar expands the tree into a full-window light workspace, so large and detailed trees can be viewed and built with the most room. A compact top bar keeps **Split**, **Prune**, **Go**, **Undo**, **Redo**, **Reset**, **Node panel**, **Focus class**, **Reset layout**, **Fit tree** and **Exit full screen** within reach. These are the same controls as in the normal view, so every split, prune and Go made in full screen is still logged to the append-only R Code tab.
- Right-click and long-press node menus, the Node panel, custom-split windows and glossary tooltips open above the full-screen workspace and stay fully usable. Branch connector lines (scaled by n), node dragging and Fit tree adjust to the full-screen canvas when you enter, after every edit, on resize, and after you exit.
- **Exit full screen** or **Esc** returns to the normal view with the tree, selection, node positions, scroll position and Undo/Redo history unchanged. If a window, node menu, Node panel or tooltip is open, Esc closes that first, and the next Esc leaves full screen. Works for all 5 algorithms (Partition, CART, ctree, CHAID, C5.0) on desktop and phone.
- **RC2.** In full screen, the Focus class glossary tooltip no longer covers the Focus class dropdown, so the No and Yes options stay visible; the tooltip shows again on hover once the dropdown closes. Switching to another tab while in full screen now returns to the normal view. Keyboard Tab in full screen stays inside the full-screen workspace and no longer reaches the hidden sidebar.

## 2.2.1 (2026-12-26)

**What is new, in plain words**

- **Interactive Tree branch connector lines restored & strengthened (AT47).** Fixed the bug where multiway trees (CHAID and C5.0, where `MULTIWAY_B = 12`) drew zero connector paths because `www/app.js` assumed binary `id / 2` parent math, and strengthened connector visibility across all 5 tree algorithms. Every parent-to-child branch now draws a high-contrast slate-blue curve (`#5B7BA8`, hover `#1D4ED8`) with a clearer 38 px vertical gap and stroke width distinctly scaled by sample size `n`. Subtree dragging, Reset layout, Fit tree, wide horizontal scroll, and phone layouts now keep all connectors aligned across all 5 algorithms.
- **Stop greying out smaller samples app-wide (AT48).** Removed all small-sample greying, muting, desaturation, amber hatching, and dashed-amber washout from charts, bars, tree nodes, and tables across the entire app (Interactive Tree leaf mosaic & regression plots, Tree node focus highlights, Explore Data distribution bars / pairwise box & violin / categorical mosaic bars, Discovery & Rules tables, and Causal Forest subgroup rows). Every bar, node, and data point now renders in full normal color while keeping exact `n` clearly displayed everywhere.

**Details**

- Updated `R/server.R` (`data-parent` / `data-branch-base` on tree nodes, full-color `leaf_plot`), `www/app.js` (DOM/`data-parent` edge resolution and subtree dragging, `createElementNS` SVG path rendering, distinct `n`-scaled stroke widths), `www/app.css` (38 px connector gap, high-contrast `#5B7BA8` strokes, full-color `.nbox.small` and `.cf-row-small`), `R/server_hier_eda.R` (full-color EDA distribution and pairwise charts), `R/othermethods.R` (full-color rules tables), and `R/ui_main.R` (matching branch legend & Help changelog).
- **CSV files from Excel on Windows load every row (AT49).** A CSV or TSV that is not UTF-8, such as a Windows-1252 Excel export with an em dash, smart quotes or accented letters, used to stop at the first such byte and drop the rest of the rows with no message in the app. The file is now read as bytes first. Valid UTF-8 is kept, and a leading UTF-8 BOM is removed. Anything that is not valid UTF-8 is converted from Windows-1252, with a Latin-1 fallback, before it is parsed, so every row loads.
- **RC2.** Explore correlation views (ggcorrplot, ComplexHeatmap, qgraph, circlize) no longer blank pairs with fewer rows than the small-group setting. Those pairs keep their r in full colour and are marked * with the pairwise n, matching the main correlation heatmap. Discovery anatomy and overlap charts draw every group the user allowed with Minimum group size, including groups under the small-group flag, in full colour with exact n; small groups stay un-accented. Anatomy height and PNG download size count those groups. Unused SMALL_GREYS and AMBER constants were removed, and the mosaic legend comment no longer mentions hatched leaves. Hierarchical Regression still greys separation and instability rows, which flag invalid estimates rather than small samples.
- **RC3.** Discovery anatomy and overlap charts follow the chosen sort, so small groups allowed by a lowered Minimum group size can appear in the top 8 or 15; the table still lists small groups after the large ones, and small groups stay un-accented with exact n. ggcorrplot marks small pairs with a compact * (or the coefficient plus *) so the label stays inside the cell, and lists each small pair's pairwise n under the plot. CSV files with embedded NUL bytes load instead of stopping, UTF-16 Excel exports with a BOM load, and a Windows-1252 file that also contains a byte Windows-1252 does not define still decodes characters such as the em dash correctly.
- Tests: added `tests/test_v221_tree_color.R` covering AT47 (all 5 tree algorithms, non-zero path bounding boxes, strictly thicker strokes for larger `n`, Fit tree / Reset layout / phone viewport) and AT48 (full-color small-sample bars and nodes with exact `n` intact).

## 2.2.0 (2026-12-21)

**What is new, in plain words**

- **AI Summary tab (Group 6: AI Studio, AT46).** After running analyses across Decision Tree Pro, open **AI Summary** in the seven-group Guided Studio sidebar to generate a 1–3 page executive report grounded in Industrial-Organizational (I/O) psychology (Job Demands–Resources, organizational justice, person–job/org fit, work design, motivation/retention, turnover contagion, and measurement validity—written in plain executive language).
- **Automatic Session Analysis Collector & Privacy Audit.** Automatically gathers aggregated metrics, exact `n`, splits, top variables, and `n < 30` small-group warnings from every completed analysis in the session (Data & Setup, Exploratory, Interactive Trees, Hierarchical Regression, Tree-Variables / LMG, Indirect Effects & Mediation, Predictive Modeling Studio, Causal Forest, What-If Simulator, Discovery & Rules, and Auto Dashboard), cleanly skipping unrun tabs. Includes an **Included Completed Sections** checklist with `n` badges and a collapsible **Preview data sent to OpenAI** digest confirming zero raw row-level PII is sent.
- **Security-first OpenAI Controls.** Uses `ellmer::chat_openai()`. Automatically reuses `OPENAI_API_KEY` from environment variables or the session-only OpenAI key already entered in AI Studio, and offers a password-masked session-only key input + Clear button right on the tab. Keys are never saved to disk, never logged, and never exported.
- **Executive Format, One-Click Export & R Code Logging.** Enforces the 4-part executive structure (1. Executive Summary & Prioritized Recommendations -> 2. Overall Key Findings -> 3. Section-by-Section What / So What / Now What -> 4. Keep in mind), with one-click **Copy**, **Word (.docx)**, **HTML (.html)**, and **Markdown (.md)** downloads, plus key-free reproducible snippets appended to the **R Code** tab (AT40).

**Details**

- New files: `R/ai_summary.R`, `R/ui_ai_summary.R`, `R/server_ai_summary.R`, `tests/test_ai_summary.R`.
- Word (`.docx`) export uses a pure-R standards-compliant OpenXML writer via CRAN `zip` (zero additional system-library build dependencies; `rsconnect::appDependencies()` 0 warnings).
- The workflow now has 18 tabs (17 numbered steps + Help) across 7 sidebar groups.
- Tests: AT46 (AI Summary collector, I/O prompt structure, key security, mocked OpenAI report generation, and `.docx`/`.html`/`.md` export checks).

## 2.1.0 (2026-12-17)

**What is new, in plain words**

- **AI Studio (new sidebar Group 6).** Added an AI Studio section to the modular Guided Studio sidebar (moving R Code & Help to Group 7), with matching phone drawer navigation and support for OpenAI, Claude (Anthropic), and Snowflake Cortex (`ellmer::chat_snowflake()`). Uses environment variables automatically when present and offers password-masked, session-only key entry otherwise (never saved to disk, logged, or exported in R Code, and cleared automatically when switching providers).
  - **Talk to Your Data (SQL):** Translates plain-English questions into read-only SQL against the active dataset (using `querychat::DBISource` + `RSQLite`), displays the generated SQL, result table with `n` (checking minimum group counts on aggregated `GROUP BY` tables and warning below `n = 30`), CSV download, and append-only R Code logging.
  - **In-App AI Analyst:** Streaming chat (`ellmer` + `shinychat`) with one-click prompt chips that read active dataset, tree, Predictive Modeling Studio, and Causal Forest context to draft an Executive Summary (What / So What / Now What + Keep in mind) or explain a selected row's prediction.
- **Causal Forest (new tab under Predictive & Discovery).** Fits `grf::causal_forest()` for a binary treatment `W`, numeric or binary outcome `Y`, and covariates `X`. Reports overall ATE with 95% CI and complete-case `n`, propensity-overlap diagnostics (with automatic fallback to Overlap-weighted ATE / ATO when propensity overlap is poor), CATE distribution chart, subgroup responsiveness table (with `n < 30` warnings), heterogeneity calibration test (`grf::test_calibration()`), variable importance, causal-assumption caveats, and append-only R Code logging.
- **Interactive What-If Simulator (new tab under Predictive & Discovery).** Works with any fitted Predictive Modeling Studio model (Random Forest, XGBoost, Decision Tree, Logistic/Linear Regression). Start from a typical profile or an existing row by ID/search, adjust sliders and dropdowns to see live prediction changes vs. baseline and side-by-side across fitted models, inspect sparse/out-of-range warnings and caveats, and save scenarios to the append-only R Code log.
- **Predictive Modeling Studio wording fix.** Corrected the validation-set vs. test-set guidance wording so it accurately directs users to tune thresholds on Validation and evaluate on Test.

**Details**

- New files: R/ai_studio.R, R/ui_ai_studio.R, R/server_ai_studio.R, R/causal_forest.R, R/ui_causal_forest.R, R/server_causal_forest.R, R/what_if.R, R/ui_what_if.R, R/server_what_if.R. Optional packages: `grf`, `ellmer`, `shinychat`, `querychat`, `DBI`, `RSQLite`. The workflow now has 17 tabs across 7 sidebar groups.

## 2.0.0 (2026-12-17)

**What is new, in plain words**

- **Guided Studio redesign.** The app has a bright, bluish light look. The tabs along the top are replaced by a sidebar that groups them into six families (Data & Setup, Exploratory, Interactive Trees, Regression & Stats, Predictive & Discovery, R Code & Help). Each group can be collapsed, and the whole sidebar can shrink to a slim icon rail. On a phone, a menu button opens the same sidebar as a drawer.
- **Data comes first.** The app opens on a clear start screen: drop a CSV, Excel (.xlsx, .xls) or RDS file, or pick one of the built-in datasets from cards. The outcome, column roles and data preview follow below.
- **Ready for later.** The sidebar is modular, so a future AI group can be added without redesigning the navigation.
- **Predictive Modeling Studio (new tab).** Fit a random forest, XGBoost, a decision tree and logistic or linear regression on the same Training / Validation / Test rows. See ROC curves and AUC, and a confusion matrix you can adjust with a threshold slider (with best-F1 and best-Youden shortcuts). Compare models on a leaderboard, then use Score a New Dataset to upload a CSV or Excel file and download the scored rows as CSV. Every fit and scoring run is added to the R Code tab.
- **R Code keeps a session log.** The R Code tab now keeps an append-only log of the whole session: each analysis run is added in the order you ran it, with its own numbered result objects (for example model_1, model_2), so the exported script reproduces everything you did. The log starts fresh with a new dataset.

**Details**

- New files: R/predictive.R, R/ui_predictive.R, R/server_predictive.R. xgboost and readxl are optional (listed under Suggests); without them the app shows an install note and the other models and file types still work. rpart moved to Imports. The workflow now has 14 tabs.
- Tests: AT40 (session log), AT41 (Guided Studio), AT42 (Predictive Modeling Studio).

## 1.5.0 (2026-12-11)

**What is new, in plain words**

- **Indirect effects (new tab)**, placed right after Hierarchical regression (13 tabs in the workflow order). It asks: how much of X's effect on Y travels through one or more mediators? Pick a method:
  - **Classic regression + Sobel test**: total (c), a, b and direct (c') effects with the Sobel z and p.
  - **Bootstrap causal mediation** (mediation package): indirect (ACME), direct (ADE), total effect and % mediated with bootstrap 95% intervals; continuous or binary Y and M.
  - **Path analysis / SEM** (lavaan): several mediators in parallel or in series, control variables, each specific indirect route, total indirect and total effects, with optional bootstrap intervals.
- **Interactive path diagram** (light theme): variable cards, arrows weighted by standardized effect and colored by sign, a / b / c' / a x b badges with significance stars, hover or tap details with n, and SVG / PNG export. Paired with an **Effect decomposition** chart (direct, indirect, total, with 95% intervals and % mediated).
- n is shown everywhere with a warning below n = 30. A plain note says statistical mediation does not prove causation.
- The R Code tab records the chosen method and settings. The single-file export bundles the new tab; mediation and lavaan are optional there (Sobel still runs without them).

**Details**

- New files: R/indirect_effects.R, R/ui_indirect.R, R/server_indirect.R; tests AT39 and IE0-IE7. Step bar, phone icon bar, progress ticks and R Code follow TAB_ORDER.

## 1.4.0 (2026-12-10)

**What is new, in plain words**

- **Five ways to grow a tree.** A switch on the Tree tab picks Partition (the default, unchanged), CART, conditional inference (ctree), CHAID or C5.0. Each one is fully interactive (split, prune, lock, Go, custom splits) and keeps its own tree when you switch. Reports, scoring, exports and the R Code tab follow the one you picked.
- **Explore data comes second.** The tabs now follow the order of a real project: Data, Explore data, Partition, Tree, Model report, Tree-variables model, Score, Hierarchical, Other methods, Auto dashboard, R Code, Help. The step numbers, the phone icon bar, the progress ticks and the R Code script all use the same order.
- **Explore data has five plot styles**: correlation grid, clustered heatmap, network, chord diagram and pairs plot.
- **Other methods (new tab)**: rule mining with a "what is inside each rule" view, an overlap view and a table; simpler, stable rules to compare with the tree; and a section on where the model goes wrong (which groups it misses, which variables drive its predictions). It works for any outcome, respects the minimum group size and is recorded in R Code.
- **Auto dashboard (new tab)**: one click builds an interactive dashboard that explains a random forest. You choose which rows (or tree node) to explain, see progress while it builds, and can download it as an HTML file. Light theme only.
- **Fixes**: scrolling down while a message pops up now works; page scrolling is instant, so nothing glides after you scroll; a wide tree at the smallest readable size says so and can be scrolled sideways; the custom split preview greys out while it is being redrawn; a few help tips were added.

**Details**

- Desktop scroll cue (from the v1.3.2 review): when a wide tree is at the smallest readable size (0.6; node text is about 7 px) and still wider than its box, a short note above the tree says to scroll sideways. The 0.6 floor stays; a 13-node tree at 1024 px still needs the scroll.
- Tabs and steps follow a data-science workflow (AT38): Data, Explore data, Partition, Tree, Model report, Tree-variables model, Score, Hierarchical, Other methods, Auto dashboard, R Code, Help. Explore data moved from the end to second place, since looking at the data comes first. The step numbers, the phone icon bar, the progress ticks and the R Code script all follow one list (TAB_ORDER in R/ui_main.R), and a test checks that they agree. Model now comes before Score (the R Code script already did).
- Tree algorithm toggle on the Tree tab (AT30): Partition (JMP-style, LogWorth; default and unchanged), CART (rpart-equivalent Gini / ANOVA search with cp pruning), Conditional inference (partykit::ctree tests, Bonferroni across variables, alpha stop), CHAID (in-app multiway: chi-square / F merge of categories, Bonferroni-adjusted p, numeric X in ordered bins) and C5.0 (in-app gain ratio, one branch per level of a nominal X; categorical Y only). Each choice has a tooltip; each algorithm has its own settings.
- Every algorithm is interactive (AT31): split, prune, lock, Go and custom splits; the candidate list and the node menu are sorted by that algorithm's own criterion and the column is named by it; multiway splits show every branch with its n and n<30 flag.
- Each algorithm keeps its own tree, Undo history, Go result and step log when you switch (AT32).
- The model report, scoring, tree exports (R, SQL) and the R Code tab follow the active algorithm; the script records the algorithm and settings and names the reference package call (AT33).
- Custom split dialog for CHAID and C5.0 (multiway): type comma-separated cut points for a number (3 cuts = 4 branches) or pick a branch count and a branch number for every category (2 to 12 branches); the preview shows every branch with its n, and R Code records the split as an explicit rule.
- Custom split preview is greyed from the first edit until the redrawn preview arrives (all algorithms).
- CART 1-SE rule (Algorithm settings): when Go picks the size by cross-validation it takes the smallest tree within one standard error of the best fit. Off by default; needs cross-validation (not a Validation set).
- Small-group flag (Tree settings, default 30): the group size under which a group is flagged "n<" and never highlighted; it drives the tree badges, leaf graph, reports and the Explore tab. It is recorded in the R Code settings.
- Fix (from the v1.3.2 review): while a toast is showing, scrolling down with the wheel, a swipe or the keys now works (the guard releases on any user input; it only exists to undo the toast strip's own layout shift). The toast-hold test hook is no longer in the app; it lives in tests/test_hooks.R.
- Page scrolling is now instant (Bootstrap sets smooth scrolling on the page root, which outranked the app's own rule), so a scripted or quick scroll can no longer be caught mid-glide.
- Known limits in this build: CART cp pruning is applied when the tree is grown to completion, and Go chooses its size by validation or cross-validation; the side-by-side algorithm comparison is not built.

## 1.3.2 (2026-12-05)

- On a desktop, whole-tree Fit keeps a minimum scale of about 0.6 so node type stays readable; if a large tree still does not fit, the box scrolls rather than shrinking to tiny type. After a window resize in the default state, a tree that no longer fits is fitted to the current box (or kept fully reachable by scroll if you have turned Fit off). Pressing Fit uses the current box and does not over-shrink (for example a 7-node tree after 1920 to 1024). The box keeps its 8 px side padding. At a short desktop height such as 1366×600, a fitted tree that is taller than the box stays reachable by vertical scroll.
- The readability floor (at least 11 px type, using the smallest node text) applies on a phone, on coarse-pointer devices, and on compact widths up to 932 px, so a landscape phone such as 844×390 stays readable; you can still pan sideways.
- Success toasts sit in a reserved status strip under the sticky top bar, released as soon as the toast is gone, so they never cover a form control, label, header, the navbar, a table or the Preview, at 1024, 1100, 1366, 1920 or 390 px. Showing a toast does not jump the page to the top. The phone top bar does not stay taller after the toast leaves.
- The title and step bar is wrapped in a sticky top bar from page load (not only after the first toast).
- Phone step-bar chevrons are at least 44 px and sit in a reserved gutter, so they no longer cover tab labels; the gutters are sized so more tabs stay in view. Switching to Code, Help or Model on a phone scrolls the active tab into view.
- The fitted tree box is tall enough for its padding, so a phone no longer gets a short vertical scrollbar.
- When a phone tree is still wider than its box, a short hint reads "Swipe sideways to see more". The hint stays hidden when the tree already fits (including before Go).
- The official phone Fit screenshot is guarded so a later empty capture will not replace a good frame; the capture itself is still often blank.
- The node menu and the details drawer sit above the top bar (they are no longer hidden behind it). The Custom-split modal and its backdrop sit above the drawer, so Apply split still works when the drawer is open. Help tooltips sit above the node menu, the drawer and the modal.

## 1.3.1 (2026-12-04)
- After a bulk Set type or Role, the selected checkboxes stay ticked and the count stays in step with them (the table redraw no longer leaves the boxes unchecked).
- On a phone, Column roles names no longer break mid-word (break-word, with a wider Name column).
- Fit tree is on by default on phones. A wide tree is scaled down only as far as a readable size; you can still pan sideways, and Fit can be turned off.
- The Undo bulk edit button is hidden until there is something to undo.
- Bulk-bar tooltips open below the buttons, after a short delay; success toasts are parked off the bulk bar, table and Preview, and dismiss after 3 seconds.
- "Go chose 3 split(s)" now reads "3 splits" (or "1 split"). The generated script's Done line does the same for splits and nodes.
- The generated script's "Generated" line includes a time zone.
- The top step tabs are larger and more prominent, each with a matching icon from Bootstrap Icons v1.11.3 (MIT, bundled in www/icons/ and inlined in the bar). On a phone the bar is a horizontally scrollable icon row that stays inside the page: tabs keep their own width with a real gap, all ten are reachable, and a thin scrollbar plus edge fade and chevrons (with a glossary tooltip) show that there are more steps.
- On a phone, default Fit scales the tree only down to a readable size (at least 0.6, and not below an 11 px effective node font) and keeps sideways scroll and pan for the rest, rather than shrinking text to a few pixels and locking overflow.
- Success toasts auto-dismiss sooner and are parked off the bulk bar, the Column roles table and the Preview.

## 1.3.0 (2026-12-04)
- Bulk edits in Column roles (AT26): row checkboxes, select all / none, shift-click ranges, a count of selected rows, a bulk bar that sets Role or Assigned type for every selected row, and Undo for the last bulk change. Y and constant columns are skipped and named. Works by touch on a phone.
- New R Code tab (AT27): a live, commented, reproducible R script of every action (load, types, roles, bulk edits, ordinal orders, exclusions, partition and seed, Go, manual / custom / Split Best splits, prunes, locks, setting changes, model report, tree-variables model, scoring, hierarchical blocks, Explore-data plots), with Copy, Download .R and Download .Rmd. Standalone (CRAN packages only, R 4.0+); reproduces the same tree, node n's and statistics, verified by running the script with Rscript in the tests. Undo/Redo keep the script in step.
- Ordinal order inside Column roles (AT28): a Set order button and an order preview in each Ordinal row; a compact editor with drag and drop (mouse, pen, touch), up/down arrows and Reset to the natural order (a sample's preset order). The separate order panel is removed.
- Visual redesign (AT29): light theme only, refined palette and type, polished cards, a numbered step bar with progress ticks and an "n of 9 steps done" meter, short step labels on narrower screens and a swipeable step row on phones. Every new control has a glossary tooltip; on touch screens only one tooltip shows at a time and a tap on a checkbox or button never leaves one open.
- Mosaic legend (S10): key swatches are real, visible bars drawn off the axis, so the rendered swatch has the bar colour at full opacity (Yes navy #1F3A5F, No grey #9AA0A6); clicking the key does nothing. Tests read the swatch from the page.
- Tests: new AT26-AT29 checks (server, Rscript reproduction of three scenarios, real mouse and touch input in the browser); the v1.2 and v1.2.2 checks are now labelled V12 and V122.
## 1.2.2 (2026-11-30)
- Mosaic legend swatches come from unhatched, visible, empty traces at full opacity, so they match the bar colours even when the first leaf is small (hatched). Clicking the key does not toggle traces.
- After a menu resize or header drag, only a following click outside the menu is ignored; a click on a variable or action inside the menu still works.
- On a phone, after a node is dragged, a sliver of a neighbour at the scroll edge is scrolled out of sight or faded, so it does not look like an empty box.
- Profiler timing is stated honestly: the server recompute is checked at 500 ms or less; the browser round trip is checked at 1 s or less. The browser check waits for the server to go idle before each attempt and logs the time.
## 1.2.1 (2026-11-29)
- Go keeps manual splits: a split chosen in the node menu, a custom split or Split Best on a selected node is tagged manual; Go keeps it fixed (with the path to it) and still grows below it, and says how many it kept. Manual splits are not locked.
- Tree tab layout: the leaf graph (mosaic) now sits above the tree. A glowing "Right-click any node" hint ("Long-press any node" on a phone) pulses until the first menu open or a hover, and stays still for reduced-motion users.
- Focus class: a picker (default: the event or smallest class, kept in sync with the mosaic sort class) makes that class's Count and Rate bold, larger and accent-coloured in every node; for a continuous Y the node mean is highlighted.
- Branch lines are drawn with a width proportional to n (hover shows n; legend "Branch width = n").
- Nodes can be dragged to rearrange the picture (with the mouse anywhere on the node, or by the grip on touch screens); branch lines follow, a 6 px threshold keeps clicks, right-clicks and long-presses working, and Reset layout puts everything back.
- Node menu: larger (up to 980 px), resizable from its corner and movable by its header; a bottom sheet on phones. Custom sits next to each variable, the best split shows only the condition, no mid-word breaks, phone columns fit the screen, and action buttons never wrap. The tap that ends a long-press no longer lands on the sheet.
- Custom split: the preview shows both the unadjusted LogWorth and the LogWorth adjusted for the number of candidate splits searched; a split with a child under Minimum size split is flagged and blocked, as for the automatic search.
- Prune Below or Prune that would remove a locked node asks first.
- Separation flag for numeric terms uses |z| < 2 alone; the Split and lock icons are inline SVG.
- Responsive sizing: no tab needs sideways page scrolling at 1280x720, 1366x768, 1440x900, 1920x1080 or 375/390 px phones; dialogs and the node menu have a maximum height and scroll inside; table paging wraps; phone node boxes are more compact. New Fit tree button scales the tree picture to its box (on by default when the shrink keeps text readable). Checked automatically for every tab at every size (AT27). On a phone a wide tree opens centred on the root node, leaf graph labels rotate to fit the chart width and its legend sits above the chart, and a tooltip left open never sticks after a tab change.
- n<30 badge names the set and its n (for example "Test n<30 (21)") so a node whose Training n is 30 or more is not labelled as if it were small; the mosaic uses the same any-shown-set rule (hatch, star and hover). The focus-class row in an n<30 node is grey/amber, never navy. A click that follows a menu drag or resize does not close the menu. On a phone, dragged nodes stay inside the tree area.
## 1.2.0 (2026-11-29)
- Tree tab node menu: right-click (desktop) or long-press (phone) any node, including the root, opens a menu anchored to it with every candidate variable sorted by LogWorth (type, best split, LogWorth, G^2 or SS, child n with n<30 flags). Clicking any variable splits on its best split.
- Custom split per variable with a live preview of child n and rates or means: numeric cut point plus a draggable slider (continuous, ordinal) or Left/Right level groups with tap-to-move buttons (nominal).
- Menu actions: Prune below, Lock (now also freezes everything below a locked node and keeps its subtree through Go; lock icon) and Show node details.
- Tidy layout: the tree is the main canvas; selected-node details and the candidate table moved into a Node panel drawer (a bottom sheet on a phone). The scattered panels are gone; Split, Prune and Go are unchanged.
- 11 new glossary entries; tests AT26 (custom-split math vs manual, forced splits vs rpart, validation routing, lock and Go, server menu actions, real right-click and long-press in the browser).
- v1.1.1 fixes: a numeric term is called separated only when its Wald statistic is also weak (very strong, well-estimated predictors are no longer flagged), and the step warning now says "possible separation, or a very strong predictor"; heatmap cells never show -0.00; the leak check denylist matches internal names in any case; the leak-check log names the parent commit when written before a commit.
## 1.1.0 (2026-11-29)
- New tab 7 Hierarchical regression (full data): unlimited editable blocks (Block 1 defaults to the tree's variables), OLS R-square / adjusted R-square / R-square change / F change with p, or logistic / multinomial McFadden change / LR test / Nagelkerke; coefficient table per step; plain-language verdicts; common complete-case sample with per-step complete cases; n<30, rows-per-term, events-per-variable, separation and redundancy warnings. Main effects only.
- New tab 8 Explore data (full data): correlation heatmap (Pearson/Spearman, sorted/clustered, hover r and n), distributions, type-adaptive pairwise views (scatter + fit line, box/violin, mosaic + Cramer's V), missing-data summary, Cramer's V table, variable picker and row filter.
- 43 new glossary entries (tooltips and Help); Help renumbered to tab 9.
- Tests: AT24 and AT25 (statistics checked against anova(), glm LR tests, independent multinom fits, cor() and chisq.test()).
- Polish (QA v4): no e-notation in any table of tabs 7/8 (shared 3-significant-digit formatter; p as '< 0.001' or 3 decimals; non-zero R-square, adjusted R-square, McFadden and Nagelkerke values and changes below 0.0001 show '< 0.0001', never 0.0000; odds ratios show '< 0.001' / '> 1000' at the extremes and keep the digits that separate them from 1; header 'Odds ratio').
- Separation: a scale-free flag (category levels with a zero cell in the level x outcome-class table; numeric terms with a standardized estimate above 10) greys the separated rows with 'Unreliable: groups perfectly separated'; other rows whose SE is inflated by that separation are greyed as 'Unstable: SE inflated by separation elsewhere in the model'. A note sits under the table, both notes have glossary entries, and the warning gives the number of flagged rows.
- Heatmap: blank diagonal (hover says same variable), per-cell white or black text chosen by luminance (WCAG AA, at least 4.5:1 on every cell), * and a hover note for pairs with n<30.
- Explore data applies the n<30 rule: grey/amber bars, boxes/violins and mosaic columns plus the n<30 badge and a list of small groups; the filtered n and pair stat get the badge too.
- Missing-data summary states how many rows with a missing Y are not included; a multiple-testing caveat appears with 3+ steps; verdicts say 'raises McFadden pseudo-R-square by' and 'adds no new information' for redundant blocks (redundancy warned once); glossary wording for df1, coefficients (association), heatmap (pairwise complete rows) and Cramer's V (uncorrected); single-file header mentions tabs 7/8.
- Test harness: run_all.R clears old result files and fails if any test script stops early; the UI test uses a free port and always stops its server; leak_check.sh supports case-sensitive whole-word patterns in the local denylist and notes when its log was written before the commit.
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
