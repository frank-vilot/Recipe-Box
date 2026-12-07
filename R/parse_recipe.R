# Read a recipe the user found online --------------------------------------
# Most recipe sites embed schema.org/Recipe data as JSON-LD. We read that
# first; pasted text is the fallback (with the LLM if a key is set).

#' Convert an ISO-8601 duration ("PT1H30M") to minutes.
parse_iso_duration <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  x <- as.character(unlist(x)[1])
  if (is.na(x)) return(NA_real_)
  re <- "^P(?:([0-9.]+)D)?(?:T(?:([0-9.]+)H)?(?:([0-9.]+)M)?(?:([0-9.]+)S)?)?$"
  m <- regmatches(x, regexec(re, x, perl = TRUE))[[1]]
  if (length(m) == 0) return(NA_real_)
  v <- suppressWarnings(as.numeric(m[-1]))
  if (all(is.na(v))) return(NA_real_)
  v[is.na(v)] <- 0
  v[1] * 1440 + v[2] * 60 + v[3] + v[4] / 60
}

#' Find the first JSON-LD node whose @type includes "Recipe".
find_recipe_node <- function(obj) {
  if (!is.list(obj)) return(NULL)
  type <- obj[["@type"]]
  if (!is.null(type) && any(tolower(unlist(type)) == "recipe")) return(obj)
  for (el in obj) {
    found <- find_recipe_node(el)
    if (!is.null(found)) return(found)
  }
  NULL
}

.first_chr <- function(v) {
  v <- unlist(v)
  if (length(v) == 0) NA_character_ else html_unescape(as.character(v[1]))
}

#' Turn a schema.org Recipe node into the app's recipe structure.
recipe_from_node <- function(node, url = NA_character_) {
  ingr <- html_unescape(as.character(unlist(node$recipeIngredient %||% node$ingredients)))
  ingr <- ingr[nzchar(ingr)]
  yield <- paste(unlist(node$recipeYield), collapse = " ")
  servings <- suppressWarnings(as.numeric(regmatches(yield, regexpr("[0-9]+", yield))))
  minutes <- parse_iso_duration(node$totalTime)
  if (is.na(minutes)) {
    parts <- c(parse_iso_duration(node$prepTime), parse_iso_duration(node$cookTime))
    minutes <- if (all(is.na(parts))) NA_real_ else sum(parts, na.rm = TRUE)
  }
  list(
    name = .first_chr(node$name),
    ingredients_raw = ingr,
    servings = if (length(servings) && !is.na(servings) && servings > 0) servings else NA_real_,
    minutes = if (!is.na(minutes) && minutes > 0) round(minutes) else NA_real_,
    category = .first_chr(node$recipeCategory),
    url = url
  )
}

#' Parse recipe JSON-LD from an HTML page.
#' @param html an xml_document or a character string of HTML
#' @return recipe list, or NULL if the page has no Recipe data
parse_jsonld <- function(html, url = NA_character_) {
  doc <- if (inherits(html, "xml_document")) html else xml2::read_html(html)
  scripts <- xml2::xml_find_all(doc, "//script[@type='application/ld+json']")
  for (s in scripts) {
    obj <- tryCatch(jsonlite::fromJSON(xml2::xml_text(s), simplifyVector = FALSE),
                    error = function(e) NULL)
    node <- find_recipe_node(obj)
    if (!is.null(node)) {
      rec <- recipe_from_node(node, url)
      if (length(rec$ingredients_raw) > 0) return(rec)
    }
  }
  NULL
}

#' Check that text looks like a web address before we try to fetch it.
is_valid_url <- function(x) {
  length(x) == 1 && !is.na(x) && grepl("^https?://[^\\s/$.?#].[^\\s]*$", trimws(x), perl = TRUE)
}

#' Download a page and parse its recipe.
#' @return list(ok = TRUE/FALSE, recipe = ..., message = ...)
parse_recipe_url <- function(url, timeout_sec = 15) {
  url <- trimws(url)
  if (!is_valid_url(url)) {
    return(list(ok = FALSE, recipe = NULL,
                message = "That doesn't look like a web address. It should start with https://"))
  }
  resp <- tryCatch(
    httr::GET(url, httr::user_agent("Mozilla/5.0 (RecipeBox student project)"),
              httr::timeout(timeout_sec)),
    error = function(e) NULL
  )
  if (is.null(resp) || httr::status_code(resp) >= 400) {
    return(list(ok = FALSE, recipe = NULL,
                message = "Couldn't open that page (it may block apps or need a login). Paste the recipe text instead."))
  }
  html <- httr::content(resp, as = "text", encoding = "UTF-8")
  rec <- tryCatch(parse_jsonld(html, url), error = function(e) NULL)
  if (is.null(rec)) {
    return(list(ok = FALSE, recipe = NULL,
                message = "Couldn't find a recipe on that page. Paste the recipe text instead."))
  }
  list(ok = TRUE, recipe = rec, message = paste0("Found \"", rec$name, "\"."))
}

#' Parse pasted recipe text: first line is the title, then ingredient lines
#' until a "Directions"/"Instructions"/"Method" heading.
parse_recipe_text <- function(text) {
  lines <- trimws(strsplit(text %||% "", "\n", fixed = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  if (length(lines) < 2) return(NULL)
  name <- sub("^#+\\s*", "", lines[1])
  body <- lines[-1]
  stop_at <- grep("^(directions|instructions|method|steps|preparation)\\b", body,
                  ignore.case = TRUE)
  if (length(stop_at)) body <- body[seq_len(stop_at[1] - 1)]
  body <- body[!grepl("^ingredients:?$", body, ignore.case = TRUE)]
  body <- trimws(sub("^([-*•]|[0-9]+[.)])\\s+", "", body))
  body <- body[nzchar(body)]
  if (length(body) == 0) return(NULL)
  list(name = name, ingredients_raw = body, servings = NA_real_,
       minutes = NA_real_, category = NA_character_, url = NA_character_)
}
