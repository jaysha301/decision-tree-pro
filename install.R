# Decision Tree Pro: install the packages the app needs (R >= 4.0).
pkgs <- c("shiny", "bslib", "DT", "plotly", "htmltools", "magrittr", "jsonlite", "relaimpo", "nnet", "MASS", "codetools", "partykit",
          "ggplot2", "ggcorrplot", "qgraph", "circlize", "GGally",   # the next five draw the Explore correlation views
          "modelStudio", "DALEX", "ranger", "shapviz", "kernelshap",   # Auto dashboard (modelStudio) and Other methods error slicing (SHAP)
          "ComplexUpset", "patchwork")   # Other methods: the overlap (UpSet) view
# Optional: the rule search uses nuggets when it is installed (needs R >= 4.4); the app has the same search built in for older R.
if (getRversion() >= "4.4.0") pkgs <- c(pkgs, "nuggets")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org") else message("All packages installed.")
# ComplexHeatmap (the Explore clustered heatmap) is on Bioconductor, not CRAN. The app runs without it and shows an install note.
if (!requireNamespace("ComplexHeatmap", quietly = TRUE)) {
  if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager", repos = "https://cloud.r-project.org")
  BiocManager::install("ComplexHeatmap", ask = FALSE, update = FALSE)
}
