library(testthat)

vocab <- c("chili powder", "cumin", "eggs", "flour", "garam masala", "ground beef",
           "kidney beans", "onion", "red onion", "salt", "sugar", "yogurt")

test_that("Food.com list columns parse, including apostrophes", {
  out <- parse_py_list(c("['salt', 'eggs']", "[\"baker's chocolate\", 'flour']", "[]", NA))
  expect_equal(out[[1]], c("salt", "eggs"))
  expect_equal(out[[2]], c("baker's chocolate", "flour"))
  expect_length(out[[3]], 0)
  expect_length(out[[4]], 0)
  nut <- parse_nutrition("[51.5, 0.0, 13.0, 0.0, 2.0, 0.0, 4.0]")
  expect_equal(nut$calories, 51.5)
})

test_that("ingredient lines are cleaned and matched to the vocabulary", {
  expect_equal(clean_ingredient("2 cups chopped red onion"), "red onion")
  expect_equal(clean_ingredient("1 (15 oz) can kidney beans, drained"), "kidney beans")
  expect_equal(clean_ingredient("3 large eggs"), "eggs")
  expect_equal(match_vocab(c("red onion", "sweet onion", "egg", "garam masla", "unicorn dust"), vocab),
               c("red onion", "onion", "eggs", "garam masala", NA))
})

test_that("JSON-LD recipe is read from a saved web page", {
  html <- paste(readLines(test_path("fixtures", "recipe_page.html")), collapse = "\n")
  rec <- parse_jsonld(html, url = "https://example.com/chili")
  expect_equal(rec$name, "Weeknight Chili")
  expect_length(rec$ingredients_raw, 7)
  expect_equal(rec$servings, 6)
  expect_equal(rec$minutes, 70)
  expect_true(grepl("Salt & pepper", rec$ingredients_raw[7], fixed = TRUE))
  expect_null(parse_jsonld("<html><body>No recipe here</body></html>"))
  expect_equal(parse_iso_duration("PT1H30M"), 90)
  expect_true(is.na(parse_iso_duration("soon")))
})

test_that("bad input is rejected without an error", {
  expect_false(is_valid_url("not a url"))
  expect_false(is_valid_url(""))
  expect_true(is_valid_url("https://www.example.com/recipe/1"))
  expect_false(parse_recipe_url("hello")$ok)
  expect_null(parse_recipe_text("Just a title"))
  rec <- parse_recipe_text("Chili\nIngredients:\n- 1 lb ground beef\n- 1 onion\nDirections\nCook it.")
  expect_equal(rec$ingredients_raw, c("1 lb ground beef", "1 onion"))
})

test_that("cosine similarity is 1 for identical and 0 for disjoint recipes", {
  tf <- build_tfidf(list(c("eggs", "flour", "sugar"), c("eggs", "flour", "sugar"),
                         c("cumin", "chili powder")), vocab)
  expect_equal(cosine_sim(tf$M[1, , drop = FALSE], tf$M[2, , drop = FALSE]), 1)
  expect_equal(cosine_sim(tf$M[1, , drop = FALSE], tf$M[3, , drop = FALSE]), 0)
  expect_equal(as.numeric(Matrix::rowSums(tf$M^2)), c(1, 1, 1))
})

test_that("TF-IDF down-weights an ingredient every recipe shares", {
  lists <- list(c("salt", "eggs"), c("salt", "flour"), c("salt", "sugar"), c("salt", "cumin"))
  tf <- build_tfidf(lists, vocab)
  expect_lt(tf$idf[vocab == "salt"], tf$idf[vocab == "eggs"])
})

# a small corpus shared by the recommender tests
make_corpus <- function() {
  ing <- list(c("eggs", "flour", "sugar"), c("eggs", "flour", "salt"), c("cumin", "chili powder", "ground beef"),
              c("cumin", "chili powder", "kidney beans"), c("garam masala", "yogurt", "onion"), c("eggs", "sugar", "yogurt"))
  data.frame(id = 1:6, name = paste("Recipe", 1:6), minutes = c(30, 40, 60, 45, 50, 20),
             meal_type = c("Dessert", "Breakfast", "Main", "Main", "Main", "Dessert"),
             vegetarian = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE), vegan = FALSE,
             gluten_free = c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE), dairy_free = TRUE,
             cost_low = c(1, 1, 3, 2, 2, 1), cost_high = c(2, 2, 5, 3, 3, 2),
             n_ratings = c(10, 50, 30, 5, 8, 2), ingredients = I(ing))
}

test_that("recommend() never returns saved recipes and respects filters", {
  corp <- make_corpus()
  tf <- build_tfidf(corp$ingredients, vocab)
  prof <- build_profile(tf$M[3, , drop = FALSE])
  res <- recommend(corp, tf$M, prof, exclude_ids = 3, k = 3)
  expect_false(3 %in% res$id)
  expect_equal(res$id[1], 4)                      # the other chili-spiced recipe
  res2 <- recommend(corp, tf$M, prof, exclude_ids = 3, meal_types = "Main", diet = "vegetarian", k = 5)
  expect_true(all(res2$meal_type == "Main" & res2$vegetarian))
})

test_that("filters that match nothing return an empty result with advice", {
  corp <- make_corpus()
  tf <- build_tfidf(corp$ingredients, vocab)
  res <- recommend(corp, tf$M, NULL, max_cost = 0.5)
  expect_equal(nrow(res), 0)
  expect_match(attr(res, "message"), "max cost per serving")
})

test_that("MMR with adventurousness 0 keeps the pure similarity order", {
  corp <- make_corpus()
  tf <- build_tfidf(corp$ingredients, vocab)
  s <- c(0.9, 0.8, 0.7, 0.6, 0.5, 0.4)
  expect_equal(mmr_rerank(1:6, s, tf$M, k = 4, lambda = adventure_to_lambda(0)), 1:4)
  varied <- mmr_rerank(1:6, s, tf$M, k = 2, lambda = 0.3)
  expect_equal(varied[1], 1)
  expect_false(varied[2] == 2)                     # 2 is nearly a copy of 1
})

test_that("cost per serving divides by servings and low <= high", {
  rules <- data.frame(pattern = "\\beggs?\\b", exclude = "eggplant", price = 3.6,
                      amt_low = 1 / 6, amt_high = 1 / 3)
  tab <- price_ingredients(c("eggs", "eggplant", "salt", "saffron"), rules)
  expect_equal(tab$low[1], 0.6)
  expect_false(tab$priced[2])
  expect_equal(tab$high[3], 0.05)
  cost <- recipe_cost(list(c("eggs", "saffron"), character(0)), tab, servings = c(2, 4))
  expect_equal(cost$cost_low[1], round((0.6 + 0.15) / 2, 2))
  expect_true(all(cost$cost_low <= cost$cost_high))
  expect_equal(cost$cost_low[2], 0)
})

test_that("categories always come from the fixed list", {
  types <- categorize_tags(list(c("main-dish", "easy"), c("desserts"), c("weeknight")))
  expect_equal(types, c("Main", "Dessert", "Other"))
  expect_true(all(c(categorize_text("Fudgy Brownies"), categorize_text("Green Smoothie"),
                    categorize_text("Grandma's thing")) %in% MEAL_TYPES))
  flags <- diet_flags(list(c("chicken broth", "rice"), c("vegetable broth", "rice"), c("peanut butter", "bread")))
  expect_equal(flags$vegetarian, c(FALSE, TRUE, TRUE))
  expect_equal(flags$dairy_free[3], TRUE)
  expect_equal(flags$gluten_free[3], FALSE)
})

test_that("explanations add up to the match score", {
  corp <- make_corpus()
  tf <- build_tfidf(corp$ingredients, vocab)
  prof <- build_profile(tf$M[c(1, 6), , drop = FALSE])
  sh <- shared_ingredients(tf$M[2, , drop = FALSE], prof, n = 10)
  expect_equal(sum(sh$contribution), score_recipes(tf$M, prof)[2], tolerance = 1e-8)
  expect_match(explain_template("Recipe 1", c("eggs", "flour")), "shares eggs and flour")
})

test_that("box survives a CSV round trip and a share link", {
  corp <- make_corpus()
  box <- box_rows_from_corpus(corp, c(1, 3), c(5, 4))
  box <- rbind(box, data.frame(key = "u1", name = "My Chili", source = "Web",
                               url = "https://example.com/chili", rating = 3, meal_type = "Main",
                               minutes = 70, calories = NA, cost_low = 2, cost_high = 4,
                               ingredients = I(list(c("cumin", "onion"))),
                               ingredients_raw = I(list(c("1 tsp cumin", "1 onion"))),
                               stringsAsFactors = FALSE))
  f <- tempfile(fileext = ".csv")
  utils::write.csv(box_to_csv_df(box), f, row.names = FALSE)
  back <- box_from_csv_df(utils::read.csv(f, stringsAsFactors = FALSE), corp)
  expect_equal(back$key, box$key)
  expect_equal(back$rating, c(5, 4, 3))
  expect_equal(back$ingredients[[3]], c("cumin", "onion"))

  q <- encode_box_query(box)
  parsed <- parse_box_query(shiny::parseQueryString(q))
  expect_equal(parsed$ids, c(1L, 3L))
  expect_equal(parsed$ratings, c(5, 4))
  expect_equal(parsed$web_urls, "https://example.com/chili")
})

test_that("recipe card PDF is written", {
  corp <- make_corpus()
  row <- box_rows_from_corpus(corp, 1, 5)
  f <- tempfile(fileext = ".pdf")
  make_recipe_card_pdf(row[1, ], f, reason = "Because you like eggs.")
  expect_true(file.exists(f))
  expect_gt(file.size(f), 1000)
})

test_that("validation ranks targets correctly", {
  expect_equal(rank_of(c(0.9, 0.5, 0.1), target = 2, candidates = 1:3), 2)
  expect_equal(rank_of(c(0.5, 0.5, 0.1), target = 1, candidates = 1:3), 1.5)
})

test_that("hybrid score blends taste and popularity as weighted", {
  pop <- popularity_score(c(0, 9, 99))
  expect_equal(pop, c(0, log(10) / log(100), 1))
  expect_equal(blend_scores(c(1, 0), c(0, 1), 0), c(1, 0))
  expect_equal(blend_scores(c(1, 0), c(0, 1), 0.7), c(0.3, 0.7))
  corp <- make_corpus()
  tf <- build_tfidf(corp$ingredients, vocab)
  prof <- build_profile(tf$M[3, , drop = FALSE])
  taste_only <- recommend(corp, tf$M, prof, exclude_ids = 3, k = 1, pop_weight = 0)
  mostly_pop <- recommend(corp, tf$M, prof, exclude_ids = 3, k = 1, pop_weight = 0.99)
  expect_equal(taste_only$id, 4)          # closest in taste
  expect_equal(mostly_pop$id, 2)          # most ratings
  expect_equal(choose_pop_weight(
    data.frame(method = rep(c("w0", "w5"), 2), k = c(10, 10, 50, 50), hit_rate = c(0.01, 0.02, 0.05, 0.04)),
    c(0, 0.5), c("w0", "w5")), 0.5)
})

test_that("search finds dishes by name, handles plurals, and explains no-match", {
  corp <- make_corpus()
  corp$name <- c("Fluffy Pancakes", "Banana Pancake", "Texas Chili", "Bean Chili", "Chicken Curry", "Yogurt Cake")
  expect_equal(which(search_corpus(corp, "pancakes")), c(1, 2))
  expect_equal(which(search_corpus(corp, "banana pancakes")), 2)
  expect_equal(which(search_corpus(corp, "Garam masala!")), 5)      # falls back to ingredients
  expect_true(all(search_corpus(corp, "")))
  tf <- build_tfidf(corp$ingredients, vocab)
  res <- recommend(corp, tf$M, NULL, query = "pancakes", k = 5)
  expect_true(all(grepl("Pancake", res$name)))
  none <- recommend(corp, tf$M, NULL, query = "lasagna")
  expect_equal(nrow(none), 0)
  expect_match(attr(none, "message"), "lasagna")
})

test_that("search treats spelling variants as the same word", {
  corp <- make_corpus()
  corp$name <- c("Barbecue Chicken", "BBQ Ribs", "Barbeque Eggs", "Chili Dogs", "Chilli Con Carne", "Plain Cake")
  expect_equal(which(search_corpus(corp, "barbeque")), 1:3)
  expect_equal(which(search_corpus(corp, "bbq")), 1:3)
  expect_equal(which(search_corpus(corp, "chili")), 4:5)
  expect_equal(which(search_corpus(corp, "cake")), 6)
})

test_that("search respects meal type and explains which filter to loosen", {
  corp <- make_corpus()
  corp$name <- c("Pancake Stack", "Banana Pancakes", "Bbq Chili", "Bbq Beans", "Bbq Sauce", "Pancake Cake")
  corp$meal_type <- c("Breakfast", "Breakfast", "Main", "Main", "Other", "Dessert")
  tf <- build_tfidf(corp$ingredients, vocab)
  res <- recommend(corp, tf$M, NULL, query = "barbeque", meal_types = "Main", k = 5)
  expect_true(all(res$meal_type == "Main"))
  expect_false("Bbq Sauce" %in% res$name)
  none <- recommend(corp, tf$M, NULL, query = "pancakes", meal_types = "Main", k = 5)
  expect_equal(nrow(none), 0)
  expect_match(attr(none, "message"), "\"pancakes\" recipes.*meal type")
})
