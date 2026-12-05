# Decision Tree Pro: install the CRAN packages the app needs (R >= 4.0).
pkgs <- c("shiny", "bslib", "DT", "plotly", "htmltools", "magrittr", "jsonlite", "relaimpo", "nnet", "MASS", "codetools")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org") else message("All packages installed.")
