# Parsing helpers for the Food.com CSV files --------------------------------
# Food.com stores list columns as Python literals, e.g. "['salt', 'eggs']".

#' Parse Python-style list strings into a list of character vectors.
#' @param x character vector such as "['a', 'b']"
#' @return list of character vectors (empty vector for empty/NA input)
parse_py_list <- function(x) {
  pattern <- "'((?:[^'\\\\]|\\\\.)*)'|\"((?:[^\"\\\\]|\\\\.)*)\""
  lapply(x, function(s) {
    if (is.na(s) || !nzchar(trimws(s))) return(character(0))
    items <- regmatches(s, gregexpr(pattern, s, perl = TRUE))[[1]]
    if (length(items) == 0) return(character(0))
    items <- substring(items, 2, nchar(items) - 1)
    trimws(gsub("\\\\(['\"])", "\\1", items))
  })
}

#' Parse the Food.com nutrition column.
#' Order: calories, total fat, sugar, sodium, protein, saturated fat, carbs
#' (all but calories are % daily value), per serving.
#' @return data.frame with one row per input
parse_nutrition <- function(x) {
  cols <- c("calories", "fat_pdv", "sugar_pdv", "sodium_pdv",
            "protein_pdv", "satfat_pdv", "carbs_pdv")
  vals <- lapply(x, function(s) {
    v <- suppressWarnings(as.numeric(strsplit(gsub("[][[:space:]]", "", s), ",")[[1]]))
    if (length(v) != 7) v <- rep(NA_real_, 7)
    v
  })
  out <- as.data.frame(do.call(rbind, vals))
  names(out) <- cols
  out
}
