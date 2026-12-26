# AT49: CSV / TSV files saved as Windows-1252 (Excel) must load every row, with no warnings
# and no silent stop at the first non-UTF-8 byte. UTF-8 and UTF-8-BOM files must stay intact.
#   Rscript tests/test_at49_encoding.R
source("tests/at_lib.R"); load_app_code(".")

warns_of <- function(expr) {
  w <- character(0)
  val <- withCallingHandlers(expr, warning = function(cnd) {
    w <<- c(w, conditionMessage(cnd))
    invokeRestart("muffleWarning")
  })
  list(value = val, warnings = w)
}

# Windows-1252 bytes: em dash 0x97, smart quotes 0x93/0x94, e-acute 0xe9, placed mid-file.
mid <- paste0("3,dash", rawToChar(as.raw(0x97)), "quote", rawToChar(as.raw(c(0x93, 0x94))), ",caf", rawToChar(as.raw(0xe9)))
lines <- c("id,note,city", "1,plain,Boston", "2,before,Denver", mid, "4,after,Austin", "5,last,Seattle")
f <- tempfile(fileext = ".csv")
writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), f)
got <- warns_of(read_data_file(f))
df <- got$value
chk("AT49", "Windows-1252 CSV with an em dash, smart quotes and an accented letter mid-file loads every row", nrow(df) == 5L && identical(as.integer(df$id), 1:5), sprintf("%d rows", nrow(df)))
chk("AT49", "Windows-1252 CSV loads with 0 warnings", length(got$warnings) == 0L, paste(got$warnings, collapse = " | "))
chk("AT49", "rows after the Windows-1252 bytes are kept", identical(df$city[4:5], c("Austin", "Seattle")) && identical(df$note[4:5], c("after", "last")))
chk("AT49", "Windows-1252 em dash, smart quotes and e-acute are decoded to the right characters",
    identical(df$note[3], paste0("dash", intToUtf8(0x2014), "quote", intToUtf8(c(0x201c, 0x201d)))) && identical(df$city[3], paste0("caf", intToUtf8(0xe9))),
    paste(df$note[3], df$city[3], sep = " / "))

# Same bytes in a tab-separated file.
ft <- tempfile(fileext = ".tsv")
tab <- vapply(lines, function(z) {
  b <- charToRaw(z)
  b[b == charToRaw(",")] <- charToRaw("\t")
  rawToChar(b)
}, character(1), USE.NAMES = FALSE)
writeBin(charToRaw(paste0(paste(tab, collapse = "\n"), "\n")), ft)
gt <- warns_of(read_data_file(ft, name = "export.tsv"))
chk("AT49", "Windows-1252 TSV loads every row with 0 warnings", nrow(gt$value) == 5L && length(gt$warnings) == 0L && ncol(gt$value) == 3L,
    sprintf("%d rows, %d warnings", nrow(gt$value), length(gt$warnings)))

# UTF-8 BOM CSV: BOM stripped, names clean, all rows kept.
fb <- tempfile(fileext = ".csv")
writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("id,name\n1,Ann\n2,Bob\n3,Cy\n")), fb)
gb <- warns_of(read_data_file(fb))
chk("AT49", "UTF-8 BOM CSV strips the BOM and loads every row with 0 warnings",
    nrow(gb$value) == 3L && identical(names(gb$value), c("id", "name")) && length(gb$warnings) == 0L,
    paste(names(gb$value), collapse = ","))

# Plain UTF-8 with accented characters stays UTF-8 and keeps later rows.
fu <- tempfile(fileext = ".csv")
writeBin(charToRaw(enc2utf8(paste0("id,city\n1,caf", intToUtf8(0xe9), "\n2,before\n3,after\n"))), fu)
gu <- warns_of(read_data_file(fu))
chk("AT49", "valid UTF-8 CSV with accented characters keeps every row and the characters",
    nrow(gu$value) == 3L && identical(gu$value$city[1], paste0("caf", intToUtf8(0xe9))) && identical(gu$value$city[3], "after") && length(gu$warnings) == 0L,
    sprintf("%d rows", nrow(gu$value)))

# A byte that Windows-1252 leaves undefined (0x81) still loads through the Latin-1 fallback.
f81 <- tempfile(fileext = ".csv")
writeBin(c(charToRaw("id,note\n1,a"), as.raw(0x81), charToRaw("b\n2,after\n3,last\n")), f81)
g81 <- warns_of(read_data_file(f81))
chk("AT49", "a byte undefined in Windows-1252 falls back to Latin-1 and later rows still load",
    nrow(g81$value) == 3L && identical(g81$value$note[2:3], c("after", "last")) && length(g81$warnings) == 0L,
    sprintf("%d rows, %d warnings", nrow(g81$value), length(g81$warnings)))


# M2: an embedded NUL byte must not crash the reader, and UTF-16 Excel exports load.
fnul <- tempfile(fileext = ".csv")
writeBin(c(charToRaw("id,note\n1,a"), as.raw(0x00), charToRaw("b\n2,after\n3,last\n")), fnul)
gnul <- warns_of(read_data_file(fnul))
chk("AT49", "M2: a CSV with an embedded NUL byte loads every row, drops the NUL, and gives no raw error",
    is.data.frame(gnul$value) && nrow(gnul$value) == 3L && identical(gnul$value$note[1], "ab") && identical(gnul$value$note[2:3], c("after", "last")) && length(gnul$warnings) == 0L,
    if (is.data.frame(gnul$value)) sprintf("%d rows", nrow(gnul$value)) else as.character(gnul$value))
utf16le_bytes <- function(s) { cp <- utf8ToInt(enc2utf8(s)); as.raw(as.vector(rbind(cp %% 256L, cp %/% 256L))) }
f16 <- tempfile(fileext = ".csv")
writeBin(c(as.raw(c(0xff, 0xfe)), utf16le_bytes("id,name\n1,Ann\n2,caf\u00e9\n3,Bob\n")), f16)
g16 <- warns_of(read_data_file(f16))
chk("AT49", "M2: a UTF-16LE CSV with a BOM (Excel Unicode Text) loads every row with 0 warnings",
    is.data.frame(g16$value) && nrow(g16$value) == 3L && identical(names(g16$value), c("id", "name")) && identical(g16$value$name[2], paste0("caf", intToUtf8(0xe9))) && length(g16$warnings) == 0L,
    if (is.data.frame(g16$value)) sprintf("%d rows", nrow(g16$value)) else as.character(g16$value))

# M3: an undefined CP1252 byte must not force the whole file through Latin-1.
fmix <- tempfile(fileext = ".csv")
writeBin(c(charToRaw("id,note\n1,a"), as.raw(0x81), charToRaw("b"), as.raw(0x97), charToRaw("c\n2,after\n3,last\n")), fmix)
gmix <- warns_of(read_data_file(fmix))
chk("AT49", "M3: a file with both 0x81 and the em dash 0x97 keeps the em dash, maps 0x81 as Latin-1, loads every row, 0 warnings",
    is.data.frame(gmix$value) && nrow(gmix$value) == 3L && identical(gmix$value$note[1], paste0("a", intToUtf8(0x81), "b", intToUtf8(0x2014), "c")) &&
    identical(gmix$value$note[2:3], c("after", "last")) && length(gmix$warnings) == 0L,
    if (is.data.frame(gmix$value)) paste(charToRaw(gmix$value$note[1]), collapse = " ") else as.character(gmix$value))

ibm <- warns_of(read_data_file("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"))
chk("AT49", "the built-in IBM CSV still loads all 1,470 rows and 35 columns", nrow(ibm$value) == 1470L && ncol(ibm$value) == 35L && length(ibm$warnings) == 0L,
    sprintf("%d x %d", nrow(ibm$value), ncol(ibm$value)))

write_results(file.path(Sys.getenv("DTP_TEST_OUT", "test_output"), "at_at49_encoding_results.csv"))
n_fail <- sum(!AT$res$pass)
cat(sprintf("AT49 encoding checks: %d pass, %d fail\n", sum(AT$res$pass), n_fail))
if (n_fail) quit(status = 1)
