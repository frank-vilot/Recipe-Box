# Why each pick was recommended --------------------------------------------

#' Ingredients that drive a pick's match with the taste profile.
#' Contribution of ingredient j = pick weight j x profile weight j; these sum
#' to the cosine similarity, so the explanation adds up to the match score.
#' @param pick_row 1-row sparse matrix (unit length)
#' @param profile taste profile vector
#' @param n how many to return
#' @return data.frame(ingredient, contribution), largest first
shared_ingredients <- function(pick_row, profile, n = 3) {
  if (is.null(profile)) return(data.frame(ingredient = character(0), contribution = numeric(0)))
  v <- as.numeric(pick_row)
  contrib <- v * profile
  keep <- which(contrib > 0)
  if (!length(keep)) return(data.frame(ingredient = character(0), contribution = numeric(0)))
  keep <- keep[order(-contrib[keep])][seq_len(min(n, length(keep)))]
  data.frame(ingredient = colnames(pick_row)[keep], contribution = contrib[keep],
             stringsAsFactors = FALSE)
}

#' The saved recipe most similar to a pick.
closest_saved <- function(pick_row, box_M, box_names) {
  if (is.null(box_M) || nrow(box_M) == 0) return(NA_character_)
  sims <- cosine_sim(pick_row, box_M)
  box_names[which.max(sims)]
}

#' Plain-language reason built only from computed facts.
explain_template <- function(closest, shared) {
  if (length(shared) == 0 || is.na(closest)) {
    return("A popular, well-rated recipe that fits your filters.")
  }
  ing <- if (length(shared) == 1) shared else
    paste0(paste(shared[-length(shared)], collapse = ", "), " and ", shared[length(shared)])
  sprintf("Similar to your saved \"%s\": shares %s.", closest, ing)
}
