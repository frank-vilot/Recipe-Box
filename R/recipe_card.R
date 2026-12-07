# One-page PDF recipe card (base R graphics, so no LaTeX is needed) ---------

#' Write a printable recipe card to a PDF file.
#' @param recipe one box row (or a list with the same fields)
#' @param file output path
#' @param reason optional "why this was recommended" sentence
make_recipe_card_pdf <- function(recipe, file, reason = NULL) {
  grDevices::pdf(file, width = 8.5, height = 11)
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::grid.newpage()
  y <- 0.94
  line <- function(text, size = 11, bold = FALSE, col = "black", gap = 0.022, width = 85) {
    for (piece in strwrap(text, width = width)) {
      grid::grid.text(piece, x = 0.08, y = y, just = "left",
                      gp = grid::gpar(fontsize = size, fontface = if (bold) "bold" else "plain", col = col))
      y <<- y - gap
    }
  }
  line(recipe$name, size = 20, bold = TRUE, gap = 0.04, width = 50)
  meta <- c(
    if (!is.na(recipe$meal_type)) recipe$meal_type,
    if (!is.na(recipe$minutes)) paste0(recipe$minutes, " minutes"),
    paste0("Est. cost per serving: ", fmt_cost_range(recipe$cost_low, recipe$cost_high)),
    if (!is.null(recipe$calories) && !is.na(recipe$calories)) paste0(round(recipe$calories), " kcal per serving")
  )
  line(paste(meta, collapse = "  |  "), size = 11, col = "#444444", gap = 0.035)
  if (!is.null(reason) && nzchar(reason)) line(paste("Why it's here:", reason), size = 11, col = "#0072B2", gap = 0.03)
  line("Ingredients", size = 14, bold = TRUE, gap = 0.03)
  ingr <- unlist(recipe$ingredients_raw)
  if (!length(ingr)) ingr <- "(not available)"
  for (i in ingr) {
    if (y < 0.12) { line("... (see full recipe online)", size = 10); break }
    line(paste0("• ", i), size = 11)
  }
  y <- y - 0.01
  if (!is.na(recipe$url %||% NA)) {
    line("Full instructions and photos:", size = 11, bold = TRUE)
    line(recipe$url, size = 10, col = "#0072B2", width = 95)
  }
  grid::grid.text("Shared from Recipe Box. Cost is an estimate from BLS average prices; not nutrition advice.",
                  x = 0.08, y = 0.04, just = "left", gp = grid::gpar(fontsize = 8, col = "#777777"))
  invisible(file)
}
