# Shared constants and small helpers ---------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

#' Meal types used everywhere in the app (fixed list, so the LLM and the
#' rules can never invent a new category).
MEAL_TYPES <- c("Breakfast", "Main", "Side", "Dessert", "Snack", "Drink", "Other")

#' Okabe-Ito colour-blind-safe palette, one colour per meal type.
MEAL_COLORS <- c(
  Breakfast = "#E69F00", Main = "#0072B2", Side = "#009E73", Dessert = "#CC79A7",
  Snack = "#D55E00", Drink = "#56B4E9", Other = "#999999"
)
#' Plot symbols per meal type, so meaning is never carried by colour alone.
MEAL_SYMBOLS <- c(
  Breakfast = "square", Main = "circle", Side = "triangle-up", Dessert = "star",
  Snack = "x", Drink = "cross", Other = "hexagon"
)

#' Servings assumed for Food.com recipes (the dataset has no servings field).
DEFAULT_SERVINGS <- 4

#' Decode the handful of HTML entities that show up in recipe JSON-LD.
html_unescape <- function(x) {
  if (length(x) == 0) return(character(0))
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&#39;|&#039;|&apos;|&#x27;", "'", x)
  x <- gsub("&nbsp;|&#160;", " ", x)
  x <- gsub("&frac12;", "1/2", x, fixed = TRUE)
  x <- gsub("&frac14;", "1/4", x, fixed = TRUE)
  x <- gsub("&frac34;", "3/4", x, fixed = TRUE)
  x <- gsub("<[^>]+>", "", x)          # stray tags
  trimws(gsub("\\s+", " ", x))
}

#' Build the public Food.com URL for a recipe id and name.
food_com_url <- function(id, name) {
  slug <- gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", tolower(name)))
  paste0("https://www.food.com/recipe/", slug, "-", id)
}

#' Format a low-high dollar range, e.g. "$1.20 to $2.40".
fmt_cost_range <- function(low, high) {
  ifelse(is.na(low) | is.na(high), "Not available",
         sprintf("$%.2f to $%.2f", low, high))
}

#' Title-case a Food.com name ("easy  chicken curry" -> "Easy Chicken Curry").
tidy_name <- function(x) {
  x <- trimws(gsub("\\s+", " ", x))
  gsub("(^|\\s)([a-z])", "\\1\\U\\2", x, perl = TRUE)
}
