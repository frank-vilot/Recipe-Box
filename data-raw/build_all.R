# Rebuild every data file the app uses, from scratch -------------------------
#
# Inputs (download yourself; not committed to GitHub):
#   data-raw/RAW_recipes.csv       Food.com Recipes and User Interactions (Kaggle)
#   data-raw/RAW_interactions.csv  same dataset
#   data-raw/price_rules.csv       our ingredient -> BLS price series map (committed)
# Downloads (no key needed):
#   BLS Average Price Data, latest month, from FRED's public CSV endpoint
# Outputs:
#   data/corpus.rds  data/model.rds  data/validation.rds  data/demo_box.rds
#
# Run from the project root:  source("data-raw/build_all.R")
# Takes about 3-10 minutes on a laptop.

suppressPackageStartupMessages(library(Matrix))

# Everything runs inside local() so no variables are left in your R session
# (names like `tags` would otherwise hide Shiny functions when you run the app).
local({
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, local = TRUE)

MIN_RATINGS <- 3        # keep recipes with at least this many star ratings
MAX_RECIPES <- 40000    # cap corpus size so the app fits in shinyapps.io memory
MIN_DOC_FREQ <- 5       # an ingredient must appear in 5+ recipes to be in the vocabulary
N_VALIDATION_USERS <- 1000

dir.create("data", showWarnings = FALSE)
msg <- function(...) message(format(Sys.time(), "%H:%M:%S "), ...)

# 1. Load Food.com -----------------------------------------------------------
msg("Reading Food.com CSVs")
stopifnot(file.exists("data-raw/RAW_recipes.csv"), file.exists("data-raw/RAW_interactions.csv"))
recipes <- utils::read.csv("data-raw/RAW_recipes.csv", stringsAsFactors = FALSE)
inter <- utils::read.csv("data-raw/RAW_interactions.csv", stringsAsFactors = FALSE)
inter <- inter[, c("user_id", "recipe_id", "date", "rating")]
inter$date <- as.Date(inter$date)
recipes$submitted <- as.Date(recipes$submitted)

# rating 0 = review with no stars; leave those out of averages
stars <- inter[inter$rating > 0, ]
n_ratings <- tapply(stars$rating, stars$recipe_id, length)
avg_rating <- tapply(stars$rating, stars$recipe_id, mean)
recipes$n_ratings <- as.numeric(n_ratings[as.character(recipes$id)])
recipes$avg_rating <- as.numeric(avg_rating[as.character(recipes$id)])
recipes$n_ratings[is.na(recipes$n_ratings)] <- 0

# 2. Filter to a clean corpus -------------------------------------------------
msg("Filtering corpus")
recipes <- recipes[!is.na(recipes$name) & nzchar(trimws(recipes$name)) &
                     !is.na(recipes$minutes) & recipes$minutes > 0 & recipes$minutes <= 1440 &
                     recipes$n_ingredients >= 3 & recipes$n_ratings >= MIN_RATINGS, ]
recipes <- recipes[order(-recipes$n_ratings), ]
recipes <- head(recipes, MAX_RECIPES)
msg("Corpus: ", nrow(recipes), " recipes")

ingredients <- lapply(parse_py_list(recipes$ingredients), function(v) unique(clean_ingredient(v)))
ingredients <- lapply(ingredients, function(v) v[nzchar(v)])
tag_lists <- parse_py_list(recipes$tags)
nutrition <- parse_nutrition(recipes$nutrition)

# 3. Vocabulary and TF-IDF -----------------------------------------------------
msg("Building vocabulary and TF-IDF matrix")
doc_freq <- table(unlist(ingredients))
vocab <- sort(names(doc_freq)[doc_freq >= MIN_DOC_FREQ])
ingredients <- lapply(ingredients, function(v) v[v %in% vocab])
tf <- build_tfidf(ingredients, vocab)
M_binary <- build_tfidf(ingredients, vocab, binary = TRUE)$M
msg("Vocabulary: ", length(vocab), " ingredients")

# 4. Categories and diet flags ------------------------------------------------
meal_type <- categorize_tags(tag_lists)
flags <- diet_flags(ingredients)
flags$vegetarian <- flags$vegetarian | vapply(tag_lists, function(t) any(t %in% c("vegetarian", "vegan")), logical(1))
flags$vegan <- flags$vegan | vapply(tag_lists, function(t) "vegan" %in% t, logical(1))

# 5. BLS prices via FRED --------------------------------------------------------
msg("Downloading BLS average prices from FRED")
price_rules <- utils::read.csv("data-raw/price_rules.csv", stringsAsFactors = FALSE)
price_rules$exclude[is.na(price_rules$exclude)] <- ""
cache_file <- "data-raw/bls_prices_cache.csv"
prices <- lapply(unique(price_rules$series_id), function(s) {
  p <- fetch_fred_latest(s)
  if (is.null(p)) NULL else data.frame(series_id = s, price = p$value, price_date = p$date)
})
prices <- do.call(rbind, prices)
if (is.null(prices) || nrow(prices) == 0) {
  if (file.exists(cache_file)) {
    msg("FRED unreachable; using cached prices from ", cache_file)
    prices <- utils::read.csv(cache_file, stringsAsFactors = FALSE)
    prices$price_date <- as.Date(prices$price_date)
  } else {
    warning("Could not reach FRED and no cached prices exist: every ingredient gets the default cost range.")
    prices <- data.frame(series_id = unique(price_rules$series_id), price = NA_real_,
                         price_date = as.Date(NA))
  }
} else {
  utils::write.csv(prices, cache_file, row.names = FALSE)
}
price_rules <- merge(price_rules, prices, by = "series_id", all.x = TRUE, sort = FALSE)
price_rules <- price_rules[order(match(price_rules$pattern, utils::read.csv("data-raw/price_rules.csv")$pattern)), ]
msg("Priced ", sum(!is.na(price_rules$price)), " of ", nrow(price_rules), " BLS series")

cost_table <- price_ingredients(vocab, price_rules)
cost <- recipe_cost(ingredients, cost_table)

# 6. Assemble corpus ------------------------------------------------------------
corpus <- data.frame(
  id = recipes$id, name = tidy_name(recipes$name), minutes = recipes$minutes,
  submitted = recipes$submitted, n_ratings = recipes$n_ratings,
  avg_rating = round(recipes$avg_rating, 2), calories = round(nutrition$calories),
  meal_type = meal_type, flags, cost, stringsAsFactors = FALSE
)
corpus$ingredients <- I(ingredients)
rownames(corpus) <- NULL

# 7. Demo box: well-rated, popular recipes across meal types ----------------------
pick_demo <- function(type, n) {
  cand <- corpus[corpus$meal_type == type & corpus$avg_rating >= 4.5, ]
  head(cand$id[order(-cand$n_ratings)], n)
}
demo_ids <- c(pick_demo("Main", 3), pick_demo("Side", 1), pick_demo("Dessert", 2),
              pick_demo("Breakfast", 1), pick_demo("Snack", 1))
demo_box <- box_rows_from_corpus(corpus, demo_ids, ratings = c(5, 4, 5, 4, 5, 4, 5, 4))

# 8. Validation ---------------------------------------------------------------------
msg("Running validation")
inter_c <- inter[inter$recipe_id %in% corpus$id & inter$rating > 0, ]
inter_c$row <- match(inter_c$recipe_id, corpus$id)
q_date <- function(p) as.Date(stats::quantile(as.numeric(inter_c$date), p, type = 1), origin = "1970-01-01")
cutoff <- q_date(0.8)        # test period: last 20% of ratings
tune_cutoff <- q_date(0.6)   # tuning period: 60th-80th percentile, before the test period

# 8a. Choose the popularity weight using ONLY data from before the test cutoff.
# Capped at 0.7 so the user's own taste always carries at least 30% of the score.
weights <- c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7)
labels <- sprintf("Popularity weight %.1f", weights)
msg("Tuning popularity weight on ratings before ", cutoff)
tuning <- evaluate_recommender(
  inter_c[inter_c$date < cutoff, ], list(tfidf = tf$M), cutoff = tune_cutoff,
  cand_ok = corpus$submitted < tune_cutoff, n_users = N_VALIDATION_USERS,
  hybrid = list(M = "tfidf", weights = weights, labels = labels)
)
tuning <- tuning[tuning$method %in% labels, ]
pop_weight <- choose_pop_weight(tuning, weights, labels)
msg("Chosen popularity weight: ", pop_weight)

# 8b. Final test on the held-out period, never used for any choice above.
msg("Testing on ratings after ", cutoff)
hybrid_label <- sprintf("Hybrid: taste + popularity, weight %.1f (our engine)", pop_weight)
hits <- evaluate_recommender(
  inter_c, list("Taste only: TF-IDF + cosine" = tf$M, "Taste only: binary ingredients (no TF-IDF)" = M_binary),
  cutoff = cutoff, cand_ok = corpus$submitted < cutoff, n_users = N_VALIDATION_USERS,
  hybrid = list(M = "Taste only: TF-IDF + cosine", weights = pop_weight, labels = hybrid_label)
)

# 8c. Variety check: average similarity among 5 picks, with and without MMR
set.seed(7)
sample_users <- sample(unique(inter_c$user_id[inter_c$rating == 5]), 200)
pop_all <- popularity_score(corpus$n_ratings)
sim_mat <- t(vapply(sample_users, function(u) {
  rows <- unique(inter_c$row[inter_c$user_id == u & inter_c$rating == 5])
  s <- blend_scores(score_recipes(tf$M, build_profile(tf$M[rows, , drop = FALSE])), pop_all, pop_weight)
  s[rows] <- -Inf
  top <- order(-s)[1:100]
  c(intra_list_similarity(tf$M, mmr_rerank(top, s, tf$M, 5, lambda = 1)),
    intra_list_similarity(tf$M, mmr_rerank(top, s, tf$M, 5, lambda = adventure_to_lambda(0.5))))
}, numeric(2)))
diversity <- data.frame(setting = c("Adventurousness 0 (no MMR)", "Adventurousness 0.5 (MMR)"),
                        avg_similarity_among_picks = round(colMeans(sim_mat, na.rm = TRUE), 3))
validation <- list(hit_rates = hits, tuning = tuning, pop_weight = pop_weight,
                   diversity = diversity, cutoff = cutoff, tune_cutoff = tune_cutoff,
                   n_interactions = nrow(inter_c))
print(tuning)
print(hits)
print(diversity)

# 9. Save ------------------------------------------------------------------------------
model <- list(
  M = tf$M, vocab = vocab, idf = tf$idf, pop_weight = pop_weight, price_rules = price_rules, cost_table = cost_table,
  meta = list(
    built_at = Sys.time(), n_recipes = nrow(corpus), n_vocab = length(vocab),
    review_dates = range(inter$date, na.rm = TRUE),
    price_month = if (any(!is.na(price_rules$price_date))) max(price_rules$price_date, na.rm = TRUE) else as.Date(NA)
  )
)
saveRDS(corpus, "data/corpus.rds", compress = "xz")
saveRDS(model, "data/model.rds", compress = "xz")
saveRDS(validation, "data/validation.rds")
saveRDS(demo_box, "data/demo_box.rds")
msg("Done. Files written to data/")
})
