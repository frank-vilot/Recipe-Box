# Turn free-text ingredient lines into canonical ingredient names ----------

.UNIT_WORDS <- c(
  "cups?", "c", "tablespoons?", "tbsps?", "tbs", "tbl", "teaspoons?", "tsps?",
  "t", "ounces?", "oz", "pounds?", "lbs?", "grams?", "g", "kilograms?", "kg",
  "ml", "milliliters?", "liters?", "l", "pints?", "quarts?", "qts?", "gallons?",
  "cans?", "packages?", "pkgs?", "sticks?", "cloves?", "pinch(es)?", "dash(es)?",
  "slices?", "pieces?", "large", "medium", "small", "jars?", "bottles?",
  "bunch(es)?", "heads?", "sprigs?", "stalks?", "handful", "envelopes?", "of"
)
.PREP_WORDS <- c(
  "chopped", "minced", "diced", "sliced", "grated", "shredded", "fresh",
  "freshly", "finely", "coarsely", "roughly", "thinly", "peeled", "seeded",
  "crushed", "melted", "softened", "beaten", "divided", "optional", "packed",
  "cubed", "trimmed", "rinsed", "drained", "halved", "quartered", "lightly",
  "firmly", "about", "approximately", "plus", "more", "for", "serving",
  "garnish", "to", "taste", "room", "temperature"
)

#' Clean one or more ingredient lines.
#' "2 cups chopped red onion" -> "red onion"
#' @param x character vector of raw ingredient lines
#' @return character vector of cleaned names ("" if nothing is left)
clean_ingredient <- function(x) {
  x <- tolower(html_unescape(as.character(x)))
  x <- gsub("\\([^)]*\\)", " ", x)                 # parentheticals
  x <- sub(",.*$", "", x)                          # "onion, chopped"
  x <- gsub("[¼½¾⅓⅔⅛]", " ", x)  # unicode fractions
  x <- gsub("[0-9]+([./-][0-9]+)?", " ", x)        # numbers, 1/2, 1-2
  x <- gsub("[^a-z' -]", " ", x)                   # keep letters, hyphen
  x <- gsub("'", "", x)
  words_re <- paste0("\\b(", paste(c(.UNIT_WORDS, .PREP_WORDS), collapse = "|"), ")\\b")
  # repeat: removing one word can expose another at a boundary
  for (i in 1:2) x <- gsub(words_re, " ", x, perl = TRUE)
  x <- gsub("(^|\\s)-+|-+(\\s|$)", " ", x)
  trimws(gsub("\\s+", " ", x))
}

#' Match cleaned names to the recipe vocabulary.
#' Tries exact, singular/plural, then dropping leading words
#' ("chopped red onion" -> "red onion" -> "onion"), then close spelling.
#' @param x cleaned ingredient names
#' @param vocab character vector of known ingredients
#' @param max_dist maximum Jaro-Winkler distance for a fuzzy match
#' @return matched vocabulary terms, NA where nothing matched
match_vocab <- function(x, vocab, max_dist = 0.06) {
  vapply(x, function(term) {
    if (is.na(term) || !nzchar(term)) return(NA_character_)
    words <- strsplit(term, " ", fixed = TRUE)[[1]]
    for (start in seq_along(words)) {
      cand <- paste(words[start:length(words)], collapse = " ")
      variants <- unique(c(cand, paste0(cand, "s"), sub("s$", "", cand),
                           sub("es$", "", cand)))
      hit <- variants[variants %in% vocab]
      if (length(hit)) return(hit[1])
    }
    d <- stringdist::stringdist(term, vocab, method = "jw", p = 0.1)
    if (length(d) && min(d) <= max_dist) return(vocab[which.min(d)])
    NA_character_
  }, character(1), USE.NAMES = FALSE)
}
