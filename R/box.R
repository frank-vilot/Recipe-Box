# The user's Recipe Box: rows, CSV save/restore, and share links -----------
# A box is a data.frame with one row per saved recipe. Food.com recipes use
# key "f<id>"; recipes from the web or pasted text use key "u<n>".

BOX_COLUMNS <- c("key", "name", "source", "url", "rating", "meal_type", "minutes",
                 "calories", "cost_low", "cost_high", "ingredients", "ingredients_raw")

empty_box <- function() {
  data.frame(key = character(0), name = character(0), source = character(0),
             url = character(0), rating = numeric(0), meal_type = character(0),
             minutes = numeric(0), calories = numeric(0), cost_low = numeric(0),
             cost_high = numeric(0), ingredients = I(list()), ingredients_raw = I(list()),
             stringsAsFactors = FALSE)
}

#' Box rows for Food.com recipes already in the corpus.
box_rows_from_corpus <- function(corpus, ids, ratings = 5) {
  r <- match(ids, corpus$id)
  ratings <- rep_len(ratings, length(ids))
  keep <- !is.na(r)
  if (!any(keep)) return(empty_box())
  rows <- corpus[r[keep], , drop = FALSE]
  data.frame(
    key = paste0("f", rows$id), name = rows$name, source = "Food.com",
    url = food_com_url(rows$id, rows$name),
    rating = ratings[keep],
    meal_type = rows$meal_type, minutes = rows$minutes,
    calories = rows$calories %||% rep(NA_real_, nrow(rows)),
    cost_low = rows$cost_low, cost_high = rows$cost_high,
    ingredients = I(rows$ingredients), ingredients_raw = I(rows$ingredients),
    stringsAsFactors = FALSE
  )
}

#' One box row for a recipe parsed from a URL or pasted text.
#' @param recipe output of parse_recipe_url()$recipe or parse_recipe_text()
#' @param model list with vocab and cost_table (from data/model.rds)
box_row_from_parsed <- function(recipe, model, rating = 5, key = "u1",
                                meal_type = NULL) {
  cleaned <- clean_ingredient(recipe$ingredients_raw)
  matched <- match_vocab(cleaned, model$vocab)
  # price every cleaned name (matched or not) with the same rules as the corpus
  priced_names <- ifelse(is.na(matched), cleaned, matched)
  priced_names <- priced_names[nzchar(priced_names)]
  cost_tab <- price_ingredients(unique(priced_names), model$price_rules)
  cost <- recipe_cost(list(priced_names), cost_tab, servings = recipe$servings)
  mt <- meal_type %||% categorize_text(recipe$name, recipe$category)
  data.frame(
    key = key, name = recipe$name %||% "Untitled recipe",
    source = if (!is.na(recipe$url %||% NA)) "Web" else "Pasted",
    url = recipe$url %||% NA_character_, rating = rating, meal_type = mt,
    minutes = recipe$minutes %||% NA_real_, calories = NA_real_,
    cost_low = cost$cost_low, cost_high = cost$cost_high,
    ingredients = I(list(unique(matched[!is.na(matched)]))),
    ingredients_raw = I(list(recipe$ingredients_raw)),
    stringsAsFactors = FALSE
  )
}

#' Next free "u<n>" key.
next_user_key <- function(box) {
  n <- suppressWarnings(as.integer(sub("^u", "", box$key[grepl("^u", box$key)])))
  paste0("u", if (length(n) == 0 || all(is.na(n))) 1 else max(n, na.rm = TRUE) + 1)
}

#' Matrix of the box's recipe vectors, in box row order.
box_matrix <- function(box, corpus, M, vocab, idf) {
  if (nrow(box) == 0) return(NULL)
  rows <- lapply(seq_len(nrow(box)), function(i) {
    if (startsWith(box$key[i], "f")) {
      r <- match(as.integer(sub("^f", "", box$key[i])), corpus$id)
      if (!is.na(r)) return(M[r, , drop = FALSE])
    }
    vectorize_recipe(box$ingredients[[i]], vocab, idf)
  })
  do.call(rbind, rows)
}

# --- CSV save / restore ----------------------------------------------------

#' Flatten the box for CSV download (list columns joined with " | ").
box_to_csv_df <- function(box) {
  out <- box
  out$ingredients <- vapply(box$ingredients, paste, character(1), collapse = " | ")
  out$ingredients_raw <- vapply(box$ingredients_raw, paste, character(1), collapse = " | ")
  as.data.frame(lapply(out, function(col) if (is.list(col)) unlist(col) else col),
                stringsAsFactors = FALSE)
}

#' Rebuild a box from an uploaded CSV. Food.com rows are refreshed from the
#' corpus; other rows keep their saved fields.
box_from_csv_df <- function(df, corpus) {
  missing <- setdiff(BOX_COLUMNS, names(df))
  if (length(missing)) stop("This file is missing columns: ", paste(missing, collapse = ", "))
  df$key <- as.character(df$key)
  split_col <- function(x) lapply(as.character(x), function(s) {
    if (is.na(s) || !nzchar(s)) character(0) else trimws(strsplit(s, " | ", fixed = TRUE)[[1]])
  })
  rows <- lapply(seq_len(nrow(df)), function(i) {
    if (startsWith(df$key[i], "f")) {
      r <- box_rows_from_corpus(corpus, as.integer(sub("^f", "", df$key[i])),
                                as.numeric(df$rating[i]))
      if (nrow(r)) return(r)
    }
    data.frame(
      key = df$key[i], name = as.character(df$name[i]), source = as.character(df$source[i]),
      url = as.character(df$url[i]), rating = as.numeric(df$rating[i]),
      meal_type = ifelse(df$meal_type[i] %in% MEAL_TYPES, df$meal_type[i], "Other"),
      minutes = as.numeric(df$minutes[i]), calories = as.numeric(df$calories[i]),
      cost_low = as.numeric(df$cost_low[i]), cost_high = as.numeric(df$cost_high[i]),
      ingredients = I(split_col(df$ingredients[i])),
      ingredients_raw = I(split_col(df$ingredients_raw[i])),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) empty_box() else out
}

# --- Share links --------------------------------------------------------------

#' Encode a box as a URL query string: ?box=123:5,456:4&web=<url>|<url>
encode_box_query <- function(box) {
  f <- box[startsWith(box$key, "f"), , drop = FALSE]
  parts <- character(0)
  if (nrow(f)) parts <- c(parts, paste0("box=", paste0(sub("^f", "", f$key), ":", f$rating, collapse = ",")))
  web <- box$url[box$source == "Web" & !is.na(box$url)]
  if (length(web)) parts <- c(parts, paste0("web=", utils::URLencode(paste(web, collapse = "|"), reserved = TRUE)))
  if (!length(parts)) return("")
  paste0("?", paste(parts, collapse = "&"))
}

#' Parse a share-link query (as given by shiny::parseQueryString).
#' @return list(ids, ratings, web_urls)
parse_box_query <- function(query) {
  ids <- integer(0); ratings <- numeric(0); web <- character(0)
  if (!is.null(query$box) && nzchar(query$box)) {
    pairs <- strsplit(strsplit(query$box, ",", fixed = TRUE)[[1]], ":", fixed = TRUE)
    ids <- suppressWarnings(as.integer(vapply(pairs, `[`, character(1), 1)))
    ratings <- suppressWarnings(as.numeric(vapply(pairs, function(p) p[2] %||% "5", character(1))))
    ratings[is.na(ratings) | ratings < 1 | ratings > 5] <- 5
    ok <- !is.na(ids)
    ids <- ids[ok]; ratings <- ratings[ok]
  }
  if (!is.null(query$web) && nzchar(query$web)) {
    web <- strsplit(utils::URLdecode(query$web), "|", fixed = TRUE)[[1]]
    web <- head(web[vapply(web, is_valid_url, logical(1))], 10)
  }
  list(ids = ids, ratings = ratings, web_urls = web)
}
