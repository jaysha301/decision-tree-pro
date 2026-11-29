# Decision Tree Pro: bundled public sample datasets (sources and licenses in data/SOURCE.md).
# The multi-file app reads data/; the single-file app downloads from the public repo.

SAMPLE_BASE_URL <- "https://raw.githubusercontent.com/jaysha301/decision-tree-pro/main/data/"

SAMPLES <- list(
  ibm = list(label = "IBM HR attrition: Attrition (binary)", file = "WA_Fn-UseC_-HR-Employee-Attrition.csv", y = "Attrition", types = list()),
  ibm_js = list(label = "IBM HR attrition: JobSatisfaction (ordinal)", file = "WA_Fn-UseC_-HR-Employee-Attrition.csv", y = "JobSatisfaction", types = list(JobSatisfaction = "Ordinal")),
  penguins = list(label = "Penguins: species (3 classes)", file = "penguins.csv", y = "species", types = list(year = "Ordinal")),
  concrete = list(label = "Concrete strength (regression)", file = "concrete.csv", y = "strength", types = list(age = "Continuous")),
  wine = list(label = "Wine quality, red (ordinal)", file = "winequality-red.csv", y = "quality", types = list(quality = "Ordinal")),
  diamonds = list(label = "Diamonds 5k sample: price (regression)", file = "diamonds_5k.csv", y = "price",
                  types = list(cut = "Ordinal", color = "Ordinal", clarity = "Ordinal"),
                  levels = list(cut = c("Fair", "Good", "Very Good", "Premium", "Ideal"),
                                color = c("J", "I", "H", "G", "F", "E", "D"),
                                clarity = c("I1", "SI2", "SI1", "VS2", "VS1", "VVS2", "VVS1", "IF"))),
  edge = list(label = "Edge-case test file (synthetic)", file = "edge_cases.csv", y = "churned", types = list(churned = "Binary"))
)

sample_choices <- function() stats::setNames(names(SAMPLES), vapply(SAMPLES, function(s) s$label, character(1)))

sample_path <- function(file) {
  local <- file.path("data", file)
  if (file.exists(local)) return(local)
  tmp <- tempfile(fileext = ".csv")
  ok <- tryCatch({ utils::download.file(paste0(SAMPLE_BASE_URL, file), tmp, quiet = TRUE, mode = "wb"); TRUE }, error = function(e) FALSE)
  if (!ok) stop("The sample could not be downloaded. Upload the CSV instead.")
  tmp
}
