# Offline validation of the recommender ------------------------------------
# Time-based hold-out: build each user's profile from the recipes they rated
# 5 stars BEFORE a cutoff date, hide the first recipe they rated 5 stars
# AFTER it, and check where each method ranks that hidden recipe.

#' Rank of a target among candidates (1 = best). Ties count as half.
rank_of <- function(scores, target, candidates) {
  s <- scores[candidates]
  t <- scores[target]
  1 + sum(s > t) + 0.5 * (sum(s == t) - 1)
}

#' Hit rate at k for several methods.
#' @param inter data.frame(user_id, row, date, rating): interactions mapped to corpus rows.
#'   Pass only interactions you are allowed to see (for tuning, drop the test period).
#' @param M_list named list of corpus matrices scored by cosine similarity
#' @param cutoff Date splitting train and test
#' @param cand_ok logical over corpus rows: recipe existed before the cutoff
#' @param hybrid optional list(M = name in M_list, weights = numeric, labels = character):
#'   also score blend_scores(similarity, popularity, w) for each weight
#' @return data.frame(method, k, hit_rate, n_users, n_candidates)
evaluate_recommender <- function(inter, M_list, cutoff, cand_ok, ks = c(10, 50),
                                 min_train = 5, n_users = 500, seed = 42,
                                 hybrid = NULL) {
  liked <- inter[inter$rating == 5, ]
  train <- liked[liked$date < cutoff, ]
  test <- liked[liked$date >= cutoff & cand_ok[liked$row], ]
  test <- test[order(test$user_id, test$date), ]
  test <- test[!duplicated(test$user_id), ]
  n_train <- table(train$user_id)
  users <- intersect(names(n_train)[n_train >= min_train], as.character(test$user_id))
  if (length(users) == 0) stop("No users have enough ratings on both sides of the cutoff.")
  set.seed(seed)
  users <- sample(users, min(n_users, length(users)))

  # popularity uses only ratings before the cutoff (no peeking)
  n_before <- tabulate(inter$row[inter$date < cutoff], nbins = nrow(M_list[[1]]))
  pop <- popularity_score(n_before)
  candidates_all <- which(cand_ok)
  results <- list()
  add <- function(u, method, r) results[[length(results) + 1]] <<- data.frame(user = u, method = method, rank = r)
  for (u in users) {
    tr <- unique(train$row[train$user_id == u])
    target <- test$row[as.character(test$user_id) == u][1]
    if (target %in% tr) next
    cands <- setdiff(candidates_all, tr)
    for (m in names(M_list)) {
      M <- M_list[[m]]
      sim <- score_recipes(M, build_profile(M[tr, , drop = FALSE]))
      add(u, m, rank_of(sim, target, cands))
      if (!is.null(hybrid) && m == hybrid$M) {
        for (i in seq_along(hybrid$weights)) {
          add(u, hybrid$labels[i], rank_of(blend_scores(sim, pop, hybrid$weights[i]), target, cands))
        }
      }
    }
    add(u, "Most popular", rank_of(pop, target, cands))
    add(u, "Random", (length(cands) + 1) / 2)
  }
  res <- do.call(rbind, results)
  n_c <- length(candidates_all)
  out <- do.call(rbind, lapply(ks, function(k) {
    agg <- stats::aggregate(rank ~ method, res, function(r) mean(r <= k))
    names(agg)[2] <- "hit_rate"
    agg$hit_rate[agg$method == "Random"] <- k / n_c   # exact expectation
    agg$k <- k
    agg
  }))
  out$n_users <- length(unique(res$user))
  out$n_candidates <- n_c
  out <- out[order(out$k, -out$hit_rate), c("method", "k", "hit_rate", "n_users", "n_candidates")]
  rownames(out) <- NULL
  out
}

#' Pick the popularity weight with the best hit rate at 10 (ties: at 50).
#' @param tuning output of evaluate_recommender() with hybrid labels
#' @param weights the weights tried, in the same order as labels
choose_pop_weight <- function(tuning, weights, labels) {
  h10 <- vapply(labels, function(l) tuning$hit_rate[tuning$k == 10 & tuning$method == l], numeric(1))
  h50 <- vapply(labels, function(l) tuning$hit_rate[tuning$k == 50 & tuning$method == l], numeric(1))
  best <- order(-h10, -h50)[1]
  weights[best]
}

#' Average pairwise cosine similarity within a list (lower = more varied).
intra_list_similarity <- function(M, idx) {
  if (length(idx) < 2) return(NA_real_)
  S <- as.matrix(Matrix::tcrossprod(M[idx, , drop = FALSE]))
  mean(S[upper.tri(S)])
}
