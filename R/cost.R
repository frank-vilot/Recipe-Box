# Cost per serving from BLS average prices ---------------------------------
# Each price rule maps an ingredient keyword to a BLS series and an assumed
# amount a typical 4-serving recipe uses (low and high, in the series' unit).
# Ingredients without a rule get a default cost range.

#' Read the latest non-missing value of a FRED series without an API key.
#' @return list(value, date) or NULL on failure
fetch_fred_latest <- function(series_id) {
  url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", series_id)
  df <- tryCatch(utils::read.csv(url, stringsAsFactors = FALSE, na.strings = c(".", "")),
                 error = function(e) NULL)
  if (is.null(df) || ncol(df) < 2) return(NULL)
  names(df)[1:2] <- c("date", "value")
  df$value <- suppressWarnings(as.numeric(df$value))
  df <- df[!is.na(df$value), ]
  if (nrow(df) == 0) return(NULL)
  last <- df[nrow(df), ]
  list(value = last$value, date = as.Date(last$date))
}

#' Price every ingredient name: dollars used per recipe (low, high).
#' @param names cleaned ingredient names
#' @param price_rules data.frame: pattern, exclude, price, amt_low, amt_high
#' @param default_range cost range for an ingredient with no rule
#' @return data.frame(ingredient, low, high, priced)
price_ingredients <- function(names, price_rules, default_range = c(0.15, 0.75)) {
  n <- length(names)
  low <- rep(default_range[1], n)
  high <- rep(default_range[2], n)
  priced <- rep(FALSE, n)
  free <- grepl("^(salt|water|ice|ice cubes|black pepper|pepper|salt and pepper|cold water|boiling water|hot water|kosher salt|sea salt)$", names)
  low[free] <- 0
  high[free] <- 0.05
  done <- free
  for (r in seq_len(nrow(price_rules))) {
    rule <- price_rules[r, ]
    hit <- !done & grepl(rule$pattern, names, perl = TRUE)
    if (!is.na(rule$exclude) && nzchar(rule$exclude)) {
      hit <- hit & !grepl(rule$exclude, names, perl = TRUE)
    }
    if (is.na(rule$price)) next
    low[hit] <- rule$price * rule$amt_low
    high[hit] <- rule$price * rule$amt_high
    priced[hit] <- TRUE
    done <- done | hit
  }
  data.frame(ingredient = names, low = low, high = high, priced = priced,
             stringsAsFactors = FALSE)
}

#' Cost per serving range for each recipe.
#' @param ingredient_lists list of ingredient name vectors
#' @param cost_table output of price_ingredients() covering those names
#' @param servings servings per recipe (scalar or vector)
#' @return data.frame(cost_low, cost_high, share_priced)
recipe_cost <- function(ingredient_lists, cost_table, servings = DEFAULT_SERVINGS) {
  servings <- rep_len(servings, length(ingredient_lists))
  servings[is.na(servings) | servings <= 0] <- DEFAULT_SERVINGS
  idx <- match(unlist(ingredient_lists, use.names = FALSE), cost_table$ingredient)
  rid <- rep(seq_along(ingredient_lists), lengths(ingredient_lists))
  low <- cost_table$low[idx]
  high <- cost_table$high[idx]
  pr <- cost_table$priced[idx]
  low[is.na(low)] <- 0.15
  high[is.na(high)] <- 0.75
  pr[is.na(pr)] <- FALSE
  n <- length(ingredient_lists)
  sum_by <- function(v) {
    s <- numeric(n)
    if (length(v)) s[as.integer(names(tapply(v, rid, sum)))] <- tapply(v, rid, sum)
    s
  }
  cnt <- tabulate(rid, nbins = n)
  data.frame(
    cost_low = round(sum_by(low) / servings, 2),
    cost_high = round(sum_by(high) / servings, 2),
    share_priced = ifelse(cnt > 0, sum_by(as.numeric(pr)) / pmax(cnt, 1), 0)
  )
}
