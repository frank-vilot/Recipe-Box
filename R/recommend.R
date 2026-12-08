# Content-based recommender: TF-IDF on ingredients + cosine similarity ------

#' Scale every row of a sparse matrix to unit length (L2 norm).
l2_normalize <- function(M) {
  norms <- sqrt(Matrix::rowSums(M^2))
  norms[norms == 0] <- 1
  out <- Matrix::Diagonal(x = 1 / norms) %*% M
  methods::as(out, "CsparseMatrix")
}

#' Build a recipe x ingredient TF-IDF matrix with unit-length rows.
#' @param ingredient_lists list of character vectors (already matched to vocab)
#' @param vocab ingredient vocabulary (columns)
#' @param idf optional precomputed idf weights (use the corpus idf for new recipes)
#' @param binary if TRUE, skip idf weighting (used as an ablation in validation)
#' @return list(M = dgCMatrix, idf = numeric)
build_tfidf <- function(ingredient_lists, vocab, idf = NULL, binary = FALSE) {
  n <- length(ingredient_lists)
  cols <- lapply(ingredient_lists, function(v) {
    j <- unique(match(v, vocab))
    j[!is.na(j)]
  })
  M <- Matrix::sparseMatrix(
    i = rep(seq_len(n), lengths(cols)), j = unlist(cols, use.names = FALSE),
    x = 1, dims = c(n, length(vocab))
  )
  if (is.null(idf)) {
    df <- Matrix::colSums(M)
    idf <- log((1 + n) / (1 + df)) + 1          # smoothed idf, always > 0
  }
  if (!binary) M <- M %*% Matrix::Diagonal(x = idf)
  M <- l2_normalize(M)
  colnames(M) <- vocab
  list(M = M, idf = idf)
}

#' Vectorize one new recipe in the corpus space.
vectorize_recipe <- function(ingredients, vocab, idf) {
  build_tfidf(list(ingredients), vocab, idf = idf)$M
}

#' Cosine similarity between two unit-length row vectors (or matrices).
cosine_sim <- function(a, b) {
  as.numeric(Matrix::tcrossprod(a, b))
}

#' Combine the user's saved recipes into one taste profile.
#' Ratings of 1-2 stars get zero weight; 5 stars count three times a 3.
#' @param box_M matrix of the user's saved recipe vectors (rows)
#' @param ratings star ratings 1-5, same order as rows
#' @return unit-length numeric vector over the vocabulary
build_profile <- function(box_M, ratings = NULL) {
  if (is.null(box_M) || nrow(box_M) == 0) return(NULL)
  w <- if (is.null(ratings)) rep(1, nrow(box_M)) else pmax(ratings - 2, 0)
  if (sum(w) == 0) w <- rep(1, nrow(box_M))
  p <- as.numeric(Matrix::crossprod(box_M, w))
  len <- sqrt(sum(p^2))
  if (len == 0) return(NULL)
  p / len
}

#' Cosine similarity of every corpus recipe to the profile.
score_recipes <- function(M, profile) {
  if (is.null(profile)) return(rep(0, nrow(M)))
  as.numeric(M %*% profile)
}

#' Maximal marginal relevance re-ranking.
#' Greedily picks k items, trading relevance against similarity to items
#' already picked. lambda = 1 is pure relevance; lower values add variety.
#' @param cand_idx candidate row indices into M (e.g. the top 100)
#' @param scores relevance score for every row of M
#' @return selected row indices, in pick order
mmr_rerank <- function(cand_idx, scores, M, k = 5, lambda = 1) {
  cand_idx <- as.integer(cand_idx)
  if (length(cand_idx) == 0) return(integer(0))
  k <- min(k, length(cand_idx))
  sims <- as.matrix(Matrix::tcrossprod(M[cand_idx, , drop = FALSE]))
  rel <- scores[cand_idx]
  chosen <- integer(0)
  remaining <- seq_along(cand_idx)
  while (length(chosen) < k) {
    if (length(chosen) == 0) {
      best <- remaining[which.max(rel[remaining])]
    } else {
      max_sim <- apply(sims[remaining, chosen, drop = FALSE], 1, max)
      mmr <- lambda * rel[remaining] - (1 - lambda) * max_sim
      best <- remaining[which.max(mmr)]
    }
    chosen <- c(chosen, best)
    remaining <- setdiff(remaining, best)
  }
  cand_idx[chosen]
}

#' Map the 0-1 "Adventurousness" slider to the MMR lambda.
adventure_to_lambda <- function(a) 1 - 0.7 * min(max(a, 0), 1)

#' Spellings that should find each other in search.
SEARCH_SYNONYMS <- list(
  c("barbecue", "barbeque", "bbq", "bar-b-q"),
  c("chili", "chilli", "chile"),
  c("doughnut", "donut"),
  c("yogurt", "yoghurt"),
  c("macaroni", "mac"),
  c("hamburger", "burger"),
  c("kabob", "kebab", "kebob")
)

#' Which recipes match a search like "banana pancakes"?
#' Every word must appear in the recipe name (or, if no name matches, in its
#' ingredients). Plurals match singulars ("pancakes" finds "pancake").
#' @return logical vector over corpus rows (all TRUE for an empty query)
search_corpus <- function(corpus, query) {
  q <- trimws(gsub("[^a-z0-9 ]", " ", tolower(query %||% "")))
  if (!nzchar(q)) return(rep(TRUE, nrow(corpus)))
  words <- strsplit(q, "\\s+")[[1]]
  stems <- ifelse(nchar(words) > 3, sub("(es|s)$", "", words), words)
  # spelling variants count as the same word ("barbeque" finds "barbecue" and "BBQ")
  patterns <- vapply(stems, function(st) {
    hit <- vapply(SEARCH_SYNONYMS, function(group) any(startsWith(group, st) | startsWith(st, group)), logical(1))
    alts <- if (any(hit)) unique(c(st, unlist(SEARCH_SYNONYMS[hit]))) else st
    paste0("\\b(", paste(alts, collapse = "|"), ")")
  }, character(1))
  name <- tolower(corpus$name)
  hit <- Reduce(`&`, lapply(patterns, function(p) grepl(p, name, perl = TRUE)))
  if (!any(hit)) {
    ing <- vapply(corpus$ingredients, paste, character(1), collapse = " | ")
    hit <- Reduce(`&`, lapply(patterns, function(p) grepl(p, ing, perl = TRUE)))
  }
  hit
}

#' Apply the user's filters to the corpus.
#' @return logical vector, TRUE where a recipe passes every filter
filter_corpus <- function(corpus, meal_types = NULL, diet = NULL,
                          max_cost = Inf, max_minutes = Inf, query = NULL) {
  keep <- search_corpus(corpus, query)
  if (length(meal_types)) keep <- keep & corpus$meal_type %in% meal_types
  for (flag in diet) keep <- keep & corpus[[flag]] %in% TRUE
  mid_cost <- (corpus$cost_low + corpus$cost_high) / 2
  keep <- keep & !is.na(mid_cost) & mid_cost <= max_cost
  keep <- keep & !is.na(corpus$minutes) & corpus$minutes <= max_minutes
  keep
}

#' Which single filter removes the most recipes? Used to suggest what to loosen.
explain_empty <- function(corpus, meal_types, diet, max_cost, max_minutes, query = NULL) {
  base <- search_corpus(corpus, query)
  if (!any(base)) return("search")
  # among recipes that match the search, which single filter removes the most?
  n_pass <- c(
    "meal type" = sum(base & filter_corpus(corpus, meal_types = meal_types)),
    "diet" = sum(base & filter_corpus(corpus, diet = diet)),
    "max cost per serving" = sum(base & filter_corpus(corpus, max_cost = max_cost)),
    "max total time" = sum(base & filter_corpus(corpus, max_minutes = max_minutes))
  )
  names(which.min(n_pass))
}

#' Popularity on a 0-1 scale: log(1 + number of ratings) / max.
#' The log keeps a handful of mega-popular recipes from swamping the rest.
popularity_score <- function(n_ratings) {
  p <- log1p(pmax(n_ratings, 0))
  if (max(p) == 0) return(p)
  p / max(p)
}

#' Hybrid score: (1 - w) x taste similarity + w x popularity.
#' w is chosen on an earlier time period in data-raw/build_all.R.
blend_scores <- function(similarity, popularity, pop_weight) {
  (1 - pop_weight) * similarity + pop_weight * popularity
}

#' Full recommendation step.
#' @param corpus data.frame of Food.com recipes (rows aligned with M)
#' @param M corpus TF-IDF matrix
#' @param profile taste profile from build_profile() (NULL = cold start)
#' @param exclude_ids Food.com ids already in the user's box
#' @param pop_weight weight on popularity in the hybrid score (0 = taste only)
#' @return data.frame of picks with `match` (taste similarity, 0-1) and
#'   `score` (hybrid ranking score), or a zero-row data.frame with
#'   attribute "message" explaining why
recommend <- function(corpus, M, profile, exclude_ids = integer(0),
                      meal_types = NULL, diet = NULL, max_cost = Inf,
                      max_minutes = Inf, k = 5, adventurousness = 0.3,
                      pool = 100, pop_weight = 0, query = NULL) {
  keep <- filter_corpus(corpus, meal_types, diet, max_cost, max_minutes, query)
  keep <- keep & !(corpus$id %in% exclude_ids)
  if (!any(keep)) {
    out <- corpus[0, ]
    culprit <- explain_empty(corpus, meal_types, diet, max_cost, max_minutes, query)
    attr(out, "message") <- if (culprit == "search") {
      sprintf("No recipes in the library match \"%s\". Try a simpler word, such as \"pancake\" or \"chili\".", query)
    } else {
      what <- if (nzchar(trimws(query %||% ""))) sprintf("\"%s\" recipes", trimws(query)) else "recipes"
      paste0("No ", what, " match all your filters. Try loosening the ", culprit, " filter.")
    }
    return(out)
  }
  cold_start <- is.null(profile)
  pop <- popularity_score(corpus$n_ratings)
  similarity <- if (cold_start) rep(0, nrow(corpus)) else score_recipes(M, profile)
  # no saved recipes yet: rank by popularity alone, clearly labeled in the UI
  scores <- if (cold_start) pop else blend_scores(similarity, pop, pop_weight)
  eligible <- which(keep)
  eligible <- eligible[order(-scores[eligible])][seq_len(min(pool, length(eligible)))]
  picked <- mmr_rerank(eligible, scores, M, k = k,
                       lambda = adventure_to_lambda(adventurousness))
  out <- corpus[picked, , drop = FALSE]
  out$match <- if (cold_start) NA_real_ else similarity[picked]
  out$score <- scores[picked]
  out$row <- picked
  attr(out, "cold_start") <- cold_start
  out
}
