# ---------------------------------------------------------------------------
# Parsing helpers. Values are parsed strictly: anything that is not a plain
# number (optionally in scientific notation) is reported, never guessed.
# ---------------------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

is_blank <- function(x) {
  x <- as.character(x)
  is.na(x) | trimws(x) == "" | toupper(trimws(x)) %in% c("NA", "NULL")
}

# Strict numeric parser. Returns NA for anything that is not a clean number.
# "1,5" and "1,000" are deliberately rejected (decimal vs thousands separator
# is ambiguous); the validation layer explains why.
parse_num <- function(x) {
  x <- trimws(as.character(x))
  ok <- grepl("^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][+-]?[0-9]+)?$", x)
  out <- rep(NA_real_, length(x))
  out[ok & !is.na(x)] <- as.numeric(x[ok & !is.na(x)])
  out
}

is_whole <- function(x, tol = 1e-9) !is.na(x) & abs(x - round(x)) < tol

# Explain why a non-blank value failed numeric parsing.
explain_nonnumeric <- function(x) {
  x <- trimws(as.character(x))
  if (grepl("^[+-]?[0-9]+,[0-9]+$", x))
    return("contains a comma; use a dot as decimal separator and no thousands separators")
  if (grepl("^[+-]?[0-9.]+(e[+-]?[0-9]+)?\\s*[A-Za-z\u00b5%/]+", x, ignore.case = TRUE))
    return("contains unit text; enter the number only (the unit is set in Experiment setup)")
  if (grepl("^[<>\u2264\u2265]", x))
    return("is a censored value (< or >); enter the measured number")
  "is not a number"
}

# Stable row-identifier generator. IDs are character and never reused.
make_ids <- function(prefix, start, n) {
  if (n <= 0) return(character())
  sprintf("%s%04d", prefix, seq.int(start, length.out = n))
}

fmt_num <- function(x, digits = 4) {
  ifelse(is.na(x), "", formatC(x, digits = digits, format = "g", flag = "#") |>
           sub(pattern = "\\.?0+$", replacement = "") |>
           sub(pattern = "\\.$", replacement = ""))
}

fmt_pct <- function(x, digits = 1) {
  ifelse(is.na(x), "\u2014", formatC(x, digits = digits, format = "f"))
}
