# Optional LLM features (Anthropic Claude via the ellmer package) ----------
# The app works fully without a key. With ANTHROPIC_API_KEY set, the LLM:
#   1. rewrites each pick's computed reason as one friendly sentence,
#   2. extracts a recipe from pasted text the simple parser can't read,
#   3. picks a meal type for a saved recipe from the fixed MEAL_TYPES list.
# The LLM never chooses which recipes to recommend.

llm_available <- function() {
  nzchar(Sys.getenv("ANTHROPIC_API_KEY")) && requireNamespace("ellmer", quietly = TRUE)
}

.llm_chat <- function(system_prompt) {
  ellmer::chat_anthropic(system_prompt = system_prompt, echo = "none")
}

.llm_structured <- function(chat, prompt, type) {
  if ("chat_structured" %in% names(chat)) chat$chat_structured(prompt, type = type)
  else chat$extract_data(prompt, type = type)
}

#' One-sentence reason. Falls back to NULL on any error.
llm_explain <- function(pick_name, closest, shared) {
  if (!llm_available() || is.na(closest) || length(shared) == 0) return(NULL)
  tryCatch({
    chat <- .llm_chat(paste(
      "You write one short, friendly sentence (max 25 words) telling a home cook",
      "why a recipe was recommended. Use ONLY the facts given. Do not add",
      "ingredients, health claims or numbers that are not in the facts."
    ))
    txt <- chat$chat(sprintf(
      "Recommended recipe: %s\nMost similar saved recipe: %s\nShared key ingredients: %s",
      pick_name, closest, paste(shared, collapse = ", ")
    ))
    txt <- trimws(as.character(txt))
    if (nzchar(txt) && nchar(txt) < 300) txt else NULL
  }, error = function(e) NULL)
}

.llm_cache <- new.env(parent = emptyenv())

#' llm_explain() with an in-memory cache, so repeat clicks cost nothing.
llm_explain_cached <- function(pick_name, closest, shared) {
  if (!llm_available()) return(NULL)
  key <- paste(pick_name, closest, paste(shared, collapse = ","), sep = "||")
  if (!is.null(.llm_cache[[key]])) return(.llm_cache[[key]])
  val <- llm_explain(pick_name, closest, shared)
  if (!is.null(val)) assign(key, val, envir = .llm_cache)
  val
}

#' Extract a recipe from messy pasted text. Returns NULL on any error.
llm_extract_recipe <- function(text) {
  if (!llm_available()) return(NULL)
  tryCatch({
    chat <- .llm_chat("You extract recipes from text. Return only what the text says.")
    type <- ellmer::type_object(
      name = ellmer::type_string("Recipe title"),
      ingredients = ellmer::type_array(ellmer::type_string("One ingredient line, as written")),
      servings = ellmer::type_number("Number of servings, if stated", required = FALSE),
      minutes = ellmer::type_number("Total time in minutes, if stated", required = FALSE)
    )
    out <- .llm_structured(chat, text, type)
    ingr <- as.character(unlist(out$ingredients))
    if (!length(ingr)) return(NULL)
    list(name = as.character(out$name %||% "Pasted recipe"), ingredients_raw = ingr,
         servings = as.numeric(out$servings %||% NA), minutes = as.numeric(out$minutes %||% NA),
         category = NA_character_, url = NA_character_)
  }, error = function(e) NULL)
}

#' Meal type chosen from the fixed list. Returns NULL on any error.
llm_meal_type <- function(name, ingredients) {
  if (!llm_available()) return(NULL)
  tryCatch({
    chat <- .llm_chat("You classify recipes into exactly one meal type from a fixed list.")
    type <- ellmer::type_object(meal_type = ellmer::type_enum(values = MEAL_TYPES))
    out <- .llm_structured(chat, sprintf("Recipe: %s\nIngredients: %s", name,
                                         paste(head(ingredients, 20), collapse = ", ")), type)
    mt <- as.character(out$meal_type)
    if (length(mt) == 1 && mt %in% MEAL_TYPES) mt else NULL
  }, error = function(e) NULL)
}
