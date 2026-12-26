# Decision Tree Pro: reading, typing and preparing data.
# Modeling types: "Continuous", "Binary", "Nominal", "Ordinal", plus "Excluded".

MODEL_TYPES <- c("Continuous", "Binary", "Nominal", "Ordinal")

# AT49: decode a CSV/TSV as text before parsing. Read the raw bytes, keep valid UTF-8
# (dropping a leading UTF-8 BOM), and transcode anything that is not valid UTF-8 from
# Windows-1252, falling back to Latin-1, so a stray byte never stops the read early.
# UTF-16 files (Excel Unicode Text) are converted from their BOM. Embedded NUL bytes
# are removed so a stray 0x00 cannot stop the read. The five bytes Windows-1252 leaves
# undefined (0x81, 0x8D, 0x8F, 0x90, 0x9D) are mapped as Latin-1, and the rest of the
# file is still decoded as Windows-1252, so an em dash stays an em dash.
decode_text_file <- function(path) {
  sz <- file.info(path)$size
  if (length(sz) != 1L || is.na(sz) || sz <= 0) return("")
  raw <- readBin(path, what = "raw", n = as.integer(sz))
  utf16 <- function(raw, little = TRUE) {
    if (length(raw) < 2L) return("")
    if (length(raw) %% 2L == 1L) raw <- raw[-length(raw)]
    ints <- as.integer(raw)
    odd <- seq(1L, length(ints), 2L)
    even <- seq(2L, length(ints), 2L)
    cp <- if (little) ints[odd] + 256L * ints[even] else ints[even] + 256L * ints[odd]
    out <- integer(0)
    i <- 1L
    while (i <= length(cp)) {
      u <- cp[i]
      if (u >= 0xD800L && u <= 0xDBFFL && i < length(cp) && cp[i + 1L] >= 0xDC00L && cp[i + 1L] <= 0xDFFFL) {
        out <- c(out, 0x10000L + (u - 0xD800L) * 0x400L + (cp[i + 1L] - 0xDC00L))
        i <- i + 2L
      } else {
        if (u == 0L) { i <- i + 1L; next }
        out <- c(out, u)
        i <- i + 1L
      }
    }
    txt <- intToUtf8(out)
    if (length(txt) != 1L || is.na(txt)) return("")
    Encoding(txt) <- "UTF-8"
    txt
  }
  if (length(raw) >= 2L && identical(raw[1:2], as.raw(c(0xff, 0xfe)))) return(utf16(raw[-seq_len(2L)], TRUE))
  if (length(raw) >= 2L && identical(raw[1:2], as.raw(c(0xfe, 0xff)))) return(utf16(raw[-seq_len(2L)], FALSE))
  if (length(raw) >= 3L && identical(raw[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) raw <- raw[-seq_len(3L)]
  raw <- raw[raw != as.raw(0x00)]
  if (!length(raw)) return("")
  txt <- rawToChar(raw)
  probe <- txt
  Encoding(probe) <- "UTF-8"
  if (isTRUE(validUTF8(probe))) {
    Encoding(txt) <- "UTF-8"
    return(txt)
  }
  undef <- as.raw(c(0x81, 0x8d, 0x8f, 0x90, 0x9d))
  hit <- raw %in% undef
  if (any(hit)) {
    marks <- as.raw(1:31)
    marks <- marks[!(marks %in% raw)]
    if (length(marks) >= 1L) {
      mark <- marks[1]
      raw2 <- raw
      raw2[hit] <- mark
      out <- tryCatch(iconv(rawToChar(raw2), from = "CP1252", to = "UTF-8"), error = function(e) NA_character_, warning = function(w) NA_character_)
      if (length(out) == 1L && !is.na(out)) {
        pieces <- strsplit(out, rawToChar(mark), fixed = TRUE)[[1]]
        repl <- vapply(raw[hit], function(b) iconv(rawToChar(b), from = "latin1", to = "UTF-8"), character(1))
        rebuilt <- pieces[1]
        if (length(repl)) for (i in seq_along(repl)) rebuilt <- paste0(rebuilt, repl[i], if (i + 1L <= length(pieces)) pieces[i + 1L] else "")
        Encoding(rebuilt) <- "UTF-8"
        return(rebuilt)
      }
    }
  }
  out <- tryCatch(iconv(txt, from = "CP1252", to = "UTF-8"), error = function(e) NA_character_, warning = function(w) NA_character_)
  if (length(out) != 1L || is.na(out)) out <- tryCatch(iconv(txt, from = "latin1", to = "UTF-8"), error = function(e) NA_character_, warning = function(w) NA_character_)
  if (length(out) != 1L || is.na(out)) out <- iconv(txt, from = "CP1252", to = "UTF-8", sub = "")
  if (length(out) != 1L || is.na(out)) out <- iconv(txt, from = "latin1", to = "UTF-8", sub = "")
  if (length(out) != 1L || is.na(out)) out <- ""
  Encoding(out) <- "UTF-8"
  out
}

# Read a data file. CSV / text: delimiter sniffing and BOM handling. Excel (.xlsx, .xls): first sheet via readxl
# (optional package). RDS: a saved data frame. Returns a data.frame of raw (character, numeric or logical)
# columns with the original names kept. The type comes from the file name's extension.
read_data_file <- function(path, name = path) {
  ext <- tolower(sub(".*\\.", "", basename(name)))
  if (ext %in% c("xlsx", "xls", "rds")) {
    if (ext == "rds") {
      df <- readRDS(path)
      if (!is.data.frame(df)) stop("The .rds file must hold a data frame (a table of rows and columns).")
    } else {
      if (!requireNamespace("readxl", quietly = TRUE)) stop("Reading Excel files needs the readxl package: install.packages(\"readxl\"), or save the sheet as CSV.")
      df <- readxl::read_excel(path, sheet = 1, na = c("", "NA", "N/A", "NaN", "null", "NULL", "."), guess_max = 10000)
    }
    df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
    for (j in seq_along(df)) {
      x <- df[[j]]
      if (is.factor(x)) df[[j]] <- as.character(x)
      else if (inherits(x, c("POSIXt", "Date"))) df[[j]] <- format(x)
      else if (!is.atomic(x) || !is.null(dim(x))) df[[j]] <- vapply(x, function(v) paste(format(v), collapse = " "), character(1))
      else if (is.character(x)) df[[j]] <- trimws(x)
    }
    if (!nrow(df) || !ncol(df)) stop("The file is empty.")
    nm <- names(df); if (is.null(nm)) nm <- rep("", ncol(df))
    nm[is.na(nm)] <- ""
    names(df) <- make.unique(ifelse(nchar(trimws(nm)) == 0, "V", trimws(nm)))
    rownames(df) <- NULL
    return(df)
  }
  txt <- decode_text_file(path)
  if (!nzchar(txt)) stop("The file is empty.")
  first <- utils::head(strsplit(txt, "\r\n|\n|\r", perl = TRUE)[[1]], 5L)
  if (!length(first)) stop("The file is empty.")
  first[1] <- sub("^\ufeff", "", first[1])
  cand <- c(",", ";", "\t", "|")
  counts <- vapply(cand, function(d) {
    k <- vapply(strsplit(first, d, fixed = TRUE), length, integer(1))
    if (min(k) < 2L) 0 else min(k)
  }, numeric(1))
  sep <- if (max(counts) > 0) cand[which.max(counts)] else ","
  con <- textConnection(txt, encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  df <- utils::read.csv(con, sep = sep, check.names = FALSE, stringsAsFactors = FALSE,
                        na.strings = c("", "NA", "N/A", "NaN", "null", "NULL", "."),
                        strip.white = TRUE)
  names(df) <- sub("^\ufeff", "", names(df))
  names(df) <- make.unique(ifelse(nchar(trimws(names(df))) == 0, "V", trimws(names(df))))
  df
}

# Parse numbers stored as text: "$1,234.50", "12%", "(300)".
parse_numeric_text <- function(x) {
  if (!is.character(x)) return(NULL)
  v <- x[!is.na(x)]
  if (!length(v)) return(NULL)
  s <- gsub("[$\u20ac\u00a3,% ]", "", v)
  s <- sub("^\\((.*)\\)$", "-\\1", s)
  num <- suppressWarnings(as.numeric(s))
  if (mean(!is.na(num)) < 0.98) return(NULL)
  if (!any(grepl("[$\u20ac\u00a3,%]", v))) return(NULL)
  out <- rep(NA_real_, length(x))
  out[!is.na(x)] <- suppressWarnings(as.numeric(sub("^\\((.*)\\)$", "-\\1", gsub("[$\u20ac\u00a3,% ]", "", x[!is.na(x)]))))
  out
}

looks_like_date <- function(x) {
  if (!is.character(x)) return(FALSE)
  v <- utils::head(x[!is.na(x)], 200)
  if (!length(v)) return(FALSE)
  mean(grepl("^\\d{4}-\\d{1,2}-\\d{1,2}([ T]\\d{1,2}:\\d{2}(:\\d{2})?)?$|^\\d{1,2}/\\d{1,2}/\\d{2,4}$", v)) > 0.9
}

# Clean columns (currency text to numbers, logical to character).
clean_columns <- function(df) {
  notes <- character(0)
  for (nm in names(df)) {
    x <- df[[nm]]
    if (is.logical(x)) df[[nm]] <- ifelse(is.na(x), NA_character_, as.character(x))
    if (is.factor(x)) df[[nm]] <- as.character(x)
    p <- parse_numeric_text(df[[nm]])
    if (!is.null(p)) {
      df[[nm]] <- p
      notes <- c(notes, sprintf("'%s' was stored as text with $ , or %%; it was read as numbers.", nm))
    }
  }
  attr(df, "notes") <- notes
  df
}

# Auto-detect a modeling type and flags for every column (brief R1.1, R1.3).
detect_column_types <- function(df) {
  n <- nrow(df)
  rows <- lapply(names(df), function(nm) {
    x <- df[[nm]]
    nn <- x[!is.na(x)]
    k <- length(unique(nn))
    miss <- if (n) mean(is.na(x)) else 0
    flags <- character(0)
    type <- "Continuous"
    if (k <= 1L) {
      flags <- c(flags, "constant"); type <- "Excluded"
    } else if (looks_like_date(x)) {
      flags <- c(flags, "date"); type <- "Excluded"
    } else if (is.numeric(x)) {
      if (k == 2L) type <- "Binary"
      else if (all(abs(nn - round(nn)) < 1e-9) && k >= 3L && k <= 10L) type <- "Ordinal"
      else type <- "Continuous"
    } else {
      type <- if (k == 2L) "Binary" else "Nominal"
    }
    idname <- grepl("^id$|_id$|^id_|employeenumber|^row(id|number)?$|^index$", tolower(nm))
    allunique <- k == length(nn) && length(nn) > 20 && (is.character(x) || all(abs(nn - round(nn)) < 1e-9))
    if (type != "Excluded" && (idname || allunique)) flags <- c(flags, "ID")
    if (!is.numeric(x) && k > 50L) flags <- c(flags, "many levels")
    data.frame(column = nm, detected = type, distinct = k, pct_missing = round(100 * miss, 1),
               flags = paste(flags, collapse = ", "), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out$assigned <- out$detected
  out$role <- ifelse(out$detected == "Excluded" | grepl("ID", out$flags), "Ignore", "X")
  out
}

# Default level order: numeric order when the values are numbers, else alphabetical.
default_levels <- function(x) {
  u <- unique(x[!is.na(x)])
  if (is.numeric(u)) return(as.character(sort(u)))
  num <- suppressWarnings(as.numeric(u))
  if (!anyNA(num)) return(as.character(u[order(num)]))
  sort(as.character(u))
}

# Lump rare levels of a nominal X into "Other" (brief R1.3).
lump_levels <- function(x, n_min = 30L) {
  tab <- table(x)
  rare <- names(tab)[tab < n_min]
  if (length(rare) == length(tab)) rare <- names(tab)[tab < stats::median(tab)]
  if (!length(rare) || length(rare) == length(tab)) return(x)
  x[x %in% rare] <- "Other"
  x
}

# Build the modeling frame from a raw data frame and a column spec.
# spec: data.frame(column, assigned, role); levels_map: list(column = ordered levels)
# Returns list(data, y, x_vars, types, levels, dropped_missing_y, y_type, event, notes)
prepare_model_data <- function(df, spec, y_var, levels_map = list(), lump = TRUE, lump_n = 30L) {
  notes <- character(0)
  if (is.null(y_var) || !nzchar(y_var) || !(y_var %in% names(df))) stop("Choose a dependent variable (Y).")
  types <- stats::setNames(spec$assigned, spec$column)
  y_type <- types[[y_var]]
  if (y_type == "Excluded") stop("This column cannot be the Y: it is constant or a date.")
  x_vars <- spec$column[spec$role == "X" & spec$column != y_var & spec$assigned != "Excluded"]
  if (!length(x_vars)) stop("Choose at least one predictor (X).")
  keep <- !is.na(df[[y_var]])
  dropped <- sum(!keep)
  df <- df[keep, , drop = FALSE]
  if (dropped) notes <- c(notes, sprintf("%d row(s) with a missing Y were dropped.", dropped))
  levs <- list()
  data <- data.frame(row_id = seq_len(nrow(df)))
  for (v in c(y_var, x_vars)) {
    x <- df[[v]]
    t <- types[[v]]
    if (t == "Continuous") {
      if (!is.numeric(x)) {
        num <- suppressWarnings(as.numeric(as.character(x)))
        if (mean(is.na(num[!is.na(x)])) > 0.02) stop(sprintf("'%s' is set to Continuous but holds text. Set it to Nominal.", v))
        x <- num
      }
      data[[v]] <- as.numeric(x)
    } else {
      xc <- ifelse(is.na(x), NA_character_, as.character(x))
      if (t == "Nominal" && v != y_var && lump && length(unique(xc[!is.na(xc)])) > 50L) {
        xc <- lump_levels(xc, lump_n)
        notes <- c(notes, sprintf("'%s' has over 50 levels; rare levels were lumped into 'Other' (%d levels remain).", v, length(unique(xc[!is.na(xc)]))))
      }
      lv <- levels_map[[v]]
      if (is.null(lv) || !all(unique(xc[!is.na(xc)]) %in% lv)) lv <- default_levels(xc)
      lv <- lv[lv %in% unique(xc)]
      levs[[v]] <- lv
      data[[v]] <- factor(xc, levels = lv)
    }
  }
  data$row_id <- NULL
  if (y_type != "Continuous") {
    k <- length(levs[[y_var]])
    if (k < 2L) stop("Y has only one class after dropping missing values.")
    if (y_type %in% c("Nominal", "Ordinal") && k > 20L) stop(sprintf("Y has %d classes; the limit for a classification tree is 20.", k))
    if (y_type == "Binary" && k != 2L) { y_type <- "Nominal"; notes <- c(notes, "Y has more than 2 classes, so it is treated as Nominal.") }
  }
  list(data = data, y = y_var, x_vars = x_vars, kept = which(keep), types = types[c(y_var, x_vars)],
       levels = levs, dropped_missing_y = dropped, y_type = y_type, notes = notes,
       tree_type = if (y_type == "Continuous") "regression" else "classification")
}

# Default event level: the minority class.
default_event <- function(y) {
  tab <- table(y)
  names(tab)[which.min(tab)]
}
