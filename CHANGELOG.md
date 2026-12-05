# Changelog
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
