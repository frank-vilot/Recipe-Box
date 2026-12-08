# Recipe Box: save recipes you find online and get new ones you'll like.
# Functions live in R/ (Shiny loads that folder automatically).
# Data files in data/ are built by data-raw/build_all.R.

library(shiny)
library(bslib)
library(Matrix)
library(plotly)
library(DT)

# Optional AI key: read from .Renviron in the app folder (never committed to GitHub)
if (!nzchar(Sys.getenv("ANTHROPIC_API_KEY")) && file.exists(".Renviron")) readRenviron(".Renviron")

corpus <- readRDS("data/corpus.rds")
model <- readRDS("data/model.rds")
validation <- readRDS("data/validation.rds")
demo_box <- readRDS("data/demo_box.rds")
M <- model$M

theme <- bs_theme(version = 5, primary = "#0072B2", secondary = "#5A6470",
                  "font-size-base" = "0.95rem")

# label with an (i) tooltip
tip <- function(label, text) {
  tagList(label, " ", tooltip(span("ⓘ", class = "text-muted", style = "cursor:help;"), text))
}
# Email and text links for one recipe (text links open the messaging app on phones)
share_links <- function(name, url) {
  body <- utils::URLencode(sprintf("I think you'd like this recipe: %s %s", name, url), reserved = TRUE)
  subj <- utils::URLencode(paste("Recipe:", name), reserved = TRUE)
  div(class = "small mt-2 pt-2 border-top",
      "Send it: ",
      tags$a(href = paste0("mailto:?subject=", subj, "&body=", body), "Email"), " · ",
      tags$a(href = paste0("sms:?&body=", body), "Text"), " · ",
      tags$a(href = url, target = "_blank", "Open recipe"))
}
meal_badge <- function(type) {
  span(class = "badge text-bg-light border",
       span(style = sprintf("color:%s;", MEAL_COLORS[[type]]), "■"), " ", type)
}

# --- UI ----------------------------------------------------------------------

picks_tab <- nav_panel(
  "This week's picks", icon = icon("utensils"),
  layout_sidebar(
    sidebar = sidebar(
      width = 290, title = "Your filters",
      textInput("query", tip("What do you want to make?", "Optional. Searches your recommendations for a dish or ingredient, like pancakes or banana bread. Results are ranked by your taste and follow your other filters. To add one specific recipe to your box, use My Recipe Box instead."),
                placeholder = "e.g. pancakes, chili, banana bread"),
      selectizeInput("meal", tip("Meal type", "Leave empty to allow any meal type."),
                     choices = setdiff(MEAL_TYPES, "Other"), selected = "Main", multiple = TRUE,
                     options = list(placeholder = "Any meal type")),
      checkboxGroupInput("diet", tip("Diet", "Estimated from ingredient names. Always read labels if you have an allergy."),
                         choices = c("Vegetarian" = "vegetarian", "Vegan" = "vegan",
                                     "Gluten-free" = "gluten_free", "Dairy-free" = "dairy_free")),
      sliderInput("max_cost", tip("Max cost per serving ($)", "Estimated from U.S. average grocery prices (BLS). Compared with the middle of each recipe's cost range."),
                  min = 1, max = 15, value = 8, step = 0.5, pre = "$", ticks = FALSE),
      sliderInput("max_minutes", "Max total time (minutes)", min = 10, max = 180, value = 90, step = 5),
      sliderInput("adventure", tip("Adventurousness (variety between picks)", "Low = picks that all closely match what you saved. High = picks that differ more from each other, so you see different kinds of dishes."),
                  min = 0, max = 1, value = 0.3, step = 0.1, ticks = FALSE),
      div(class = "d-flex justify-content-between small text-muted mt-n2 mb-3",
          span("Similar picks"), span("More variety")),
      sliderInput("n_picks", "Number of picks", min = 3, max = 8, value = 5),
      actionButton("go", "Get recommendations", class = "btn-primary w-100", icon = icon("wand-magic-sparkles")),
      uiOutput("stale_note")
    ),
    uiOutput("headline"),
    uiOutput("pick_cards"),
    card(
      card_header("Save or print a pick"),
      layout_columns(
        col_widths = c(5, 3, 4),
        selectInput("pick_choice", "Pick", choices = NULL),
        selectInput("pick_rating", "Rating if you save it", choices = c("5 stars" = 5, "4 stars" = 4, "3 stars" = 3)),
        div(class = "pt-4",
            actionButton("save_pick", "Save to my box", class = "btn-outline-primary", icon = icon("bookmark")),
            downloadButton("pick_pdf", "Recipe card (PDF)", class = "btn-outline-secondary"))
      )
    )
  )
)

box_tab <- nav_panel(
  "My Recipe Box", icon = icon("box-archive"),
  layout_columns(
    col_widths = c(5, 7),
    card(
      card_header("Add a recipe"),
      navset_tab(
        id = "add_mode",
        nav_panel("From a website",
                  textInput("url", "Recipe web address", placeholder = "https://www.example.com/best-chili"),
                  uiOutput("url_feedback"),
                  actionButton("add_url", "Read and save recipe", class = "btn-primary", icon = icon("link"))),
        nav_panel("Paste text",
                  textAreaInput("paste", "Title on the first line, then one ingredient per line", rows = 8,
                                placeholder = "Weeknight Chili\n1 lb ground beef\n1 onion, chopped\n2 cans kidney beans\n..."),
                  actionButton("add_text", "Save recipe", class = "btn-primary", icon = icon("paste"))),
        nav_panel("Find a recipe to save",
                  selectizeInput("lib_pick", "Search the Food.com library for a specific recipe to add to your box", choices = NULL,
                                 options = list(placeholder = "Type a recipe name")),
                  actionButton("add_lib", "Save recipe", class = "btn-primary", icon = icon("plus")))
      ),
      selectInput("new_rating", "How much do you like it?",
                  choices = c("5 stars: love it" = 5, "4 stars" = 4, "3 stars: it's fine" = 3,
                              "2 stars" = 2, "1 star: not for me" = 1)),
      p(class = "small text-muted",
        "Your ratings steer the picks: 5-star recipes count most; 1 and 2 stars are ignored.")
    ),
    card(
      card_header("Saved recipes"),
      card_body(fillable = FALSE,
      DTOutput("box_table"),
      tags$hr(),
      p(class = "small text-muted mb-1", "Click a row, then change its rating or meal type, or remove it."),
      layout_columns(
        col_widths = c(3, 4, 5),
        selectInput("edit_rating", "Rating", choices = 5:1),
        selectInput("edit_meal", "Meal type", choices = MEAL_TYPES),
        div(class = "pt-4",
            actionButton("apply_edit", "Update selected", class = "btn-sm btn-outline-primary"),
            actionButton("remove", "Remove selected", class = "btn-sm btn-outline-danger"))
      ),
      div(class = "small",
          actionButton("load_demo", "Load demo box", class = "btn-sm btn-link"),
          actionButton("clear_box", "Empty my box", class = "btn-sm btn-link"))
    ))
  )
)

why_tab <- nav_panel(
  "Why these picks", icon = icon("magnifying-glass-chart"),
  layout_columns(
    col_widths = c(6, 6),
    card(
      card_header("Ingredients this pick shares with your box"),
      selectInput("why_pick", "Pick", choices = NULL),
      plotlyOutput("contrib_plot", height = "320px"),
      p(class = "small text-muted",
        "Longer bars are the ingredients that make this pick most like what you saved. Rare ingredients count more",
        "than common ones like salt. Together the bars add up to the ingredient match %.")
    ),
    card(
      card_header("How this week's picks compare to your saved recipes"),
      plotlyOutput("taste_map", height = "380px"),
      p(class = "small text-muted",
        "Recipes with similar ingredients sit close together. Circles are recipes you saved; diamonds are this week's picks.",
        "Hover a point to see its name. (Method: the two main patterns in the ingredient data, found with principal component analysis.)")
    )
  )
)

share_tab <- nav_panel(
  "Share", icon = icon("share-nodes"),
  layout_columns(
    col_widths = c(6, 6),
    card(
      card_header("Share link"),
      p("Anyone with this link can open a copy of your box. Recipes you pasted as text are not in the link; share those as PDF cards.",
        "To send a single pick, use the Email or Text links on its card."),
      verbatimTextOutput("share_link"),
      p(class = "small text-muted", "Select the link and copy it.")
    ),
    card(
      card_header("Recipe card (PDF)"),
      selectInput("card_pick", "Recipe from your box", choices = NULL),
      downloadButton("box_pdf", "Download recipe card", class = "btn-outline-primary")
    ),
    card(
      card_header("Back up or move your box"),
      p("This app doesn't keep accounts. Download your box as a CSV file and upload it next time to pick up where you left off."),
      downloadButton("box_csv", "Download box (CSV)", class = "btn-outline-primary"),
      tags$hr(),
      fileInput("box_upload", "Restore a box from CSV", accept = ".csv")
    )
  )
)

validation_tab <- nav_panel(
  "Validation", icon = icon("check-double"),
  card(
    card_header("Does the recommender beat simple alternatives?"),
    uiOutput("validation_text"),
    plotlyOutput("validation_plot", height = "340px"),
    DTOutput("validation_table")
  ),
  card(
    card_header("How the popularity weight was chosen"),
    p("Hit rates on the tuning period only (ratings before the test cutoff). The best weight at top 10 was used in the app; weights above 0.7 were not allowed, so your own taste always counts for at least 30%."),
    tableOutput("tuning_table")
  ),
  card(
    card_header("Does Adventurousness add variety?"),
    p("Average ingredient similarity among the 5 picks for 200 sample users (lower = more varied)."),
    tableOutput("diversity_table")
  )
)

about_tab <- nav_panel(
  "About", icon = icon("circle-info"),
  card(card_body(uiOutput("about")))
)

ui <- page_navbar(
  title = "Recipe Box", theme = theme, id = "nav", fillable = FALSE,
  picks_tab, box_tab, why_tab, share_tab, validation_tab, about_tab
)

# --- Server --------------------------------------------------------------------

server <- function(input, output, session) {
  box <- reactiveVal(demo_box)
  reload <- reactiveVal(0)   # bumps when a shared or uploaded box replaces the current one

  box_M <- reactive(box_matrix(box(), corpus, M, model$vocab, model$idf))
  box_ids <- reactive({
    k <- box()$key
    as.integer(sub("^f", "", k[startsWith(k, "f")]))
  })

  add_rows <- function(rows) {
    b <- box()
    dup <- rows$key %in% b$key | (!is.na(rows$url) & rows$url %in% b$url)
    if (all(dup)) {
      showNotification("That recipe is already in your box.", type = "warning")
      return(invisible(FALSE))
    }
    box(rbind(b, rows[!dup, , drop = FALSE]))
    showNotification(sprintf("Saved \"%s\". Press Get recommendations to refresh your picks.",
                             rows$name[!dup][1]), type = "message")
    invisible(TRUE)
  }

  # Shared link: load the box in the URL once, when the app opens
  observeEvent(session$clientData$url_search, once = TRUE, {
    q <- parseQueryString(session$clientData$url_search)
    if (is.null(q$box) && is.null(q$web)) return()
    parsed <- parse_box_query(q)
    new <- box_rows_from_corpus(corpus, parsed$ids, parsed$ratings)
    if (length(parsed$web_urls)) {
      withProgress(message = "Loading shared recipes", value = 0, {
        for (u in parsed$web_urls) {
          incProgress(1 / length(parsed$web_urls))
          res <- parse_recipe_url(u)
          if (res$ok) new <- rbind(new, box_row_from_parsed(res$recipe, model, 5, next_user_key(new)))
        }
      })
    }
    if (nrow(new)) {
      box(new)
      reload(reload() + 1)
      showNotification(sprintf("Opened a shared Recipe Box with %d recipes.", nrow(new)), type = "message")
    }
  })

  # --- Recommendations (run on load, on the button, or after a new box loads)
  current_state <- reactive(paste(c(input$query, "|", input$meal, "|", input$diet, input$max_cost, input$max_minutes,
                                    input$adventure, input$n_picks, box()$key, box()$rating), collapse = ","))
  computed_state <- reactiveVal("")

  picks <- eventReactive(list(input$go, reload()), {
    b <- box()
    bm <- box_M()
    prof <- build_profile(bm, b$rating)
    computed_state(isolate(current_state()))
    withProgress(message = "Finding recipes you'll like", value = 0.2, {
      q <- trimws(input$query %||% "")
      res <- recommend(corpus, M, prof, exclude_ids = box_ids(),
                       meal_types = input$meal, diet = input$diet,
                       query = q,
                       max_cost = input$max_cost, max_minutes = input$max_minutes,
                       k = input$n_picks, adventurousness = input$adventure,
                       pop_weight = model$pop_weight %||% 0)
      if (nrow(res)) {
        incProgress(0.4, detail = if (llm_available()) "Writing reasons" else NULL)
        res$reason <- vapply(seq_len(nrow(res)), function(i) {
          pr <- M[res$row[i], , drop = FALSE]
          shared <- shared_ingredients(pr, prof, 3)$ingredient
          closest <- closest_saved(pr, bm, b$name)
          llm_explain_cached(res$name[i], closest, shared) %||% explain_template(closest, shared)
        }, character(1))
      }
    })
    list(res = res, profile = prof, box = b, box_M = bm)
  }, ignoreNULL = FALSE)

  output$stale_note <- renderUI({
    req(computed_state() != "")
    if (current_state() != computed_state()) {
      div(class = "alert alert-info small mt-3 mb-0 p-2",
          "Filters or your box changed. Press Get recommendations to update.")
    }
  })

  observe({
    res <- picks()$res
    ch <- if (nrow(res)) setNames(res$id, res$name) else character(0)
    updateSelectInput(session, "pick_choice", choices = ch)
    updateSelectInput(session, "why_pick", choices = ch)
  })

  output$headline <- renderUI({
    res <- picks()$res
    if (!nrow(res)) {
      return(card(class = "border-warning", card_body(
        h5("No recipes match"), p(attr(res, "message") %||% "Try loosening a filter.")
      )))
    }
    top <- res[1, ]
    cold <- isTRUE(attr(res, "cold_start"))
    q <- trimws(isolate(input$query) %||% "")
    n_wanted <- isolate(input$n_picks)
    few <- nrow(res) < n_wanted
    search_note <- if (nzchar(q) || few) div(class = "alert alert-light border small py-2 mb-3",
      if (nzchar(q)) sprintf("Showing %s recipes, ranked by your taste. Clear the search box to see all picks. ", htmltools::htmlEscape(q)),
      if (few) sprintf("Only %d recipe%s matched all your filters (you asked for %d). To see more, raise the max time or cost, remove a diet filter, or try a simpler search word.",
                       nrow(res), if (nrow(res) == 1) "" else "s", n_wanted))
    tagList(search_note, layout_columns(
      col_widths = c(6, 3, 3),
      value_box(
        title = if (cold) "Most popular pick (save a few recipes to personalize)" else if (nzchar(q)) "Your best match" else "Your top pick this week",
        value = tags$a(href = food_com_url(top$id, top$name), target = "_blank",
                       style = "font-size:1.35rem; color:inherit;", top$name),
        p(top$reason), theme = "primary"
      ),
      value_box(
        title = tip("Ingredient match with your box", "How much this recipe's ingredients overlap with the recipes you saved, from 0% to 100% (cosine similarity). It is not a prediction of how much you'll enjoy it. Picks are ranked by a blend of this and popularity."),
        value = if (cold) "n/a" else sprintf("%d%%", round(100 * top$match)),
        p(sprintf("Ingredient overlap with the %d recipes in your box, not a rating", nrow(picks()$box)))
      ),
      value_box(
        title = tip("Est. cost per serving", "Range from U.S. average prices (BLS via FRED) and typical amounts, assuming 4 servings."),
        value = tags$span(style = "font-size:1.35rem;", fmt_cost_range(top$cost_low, top$cost_high)),
        p(sprintf("%s min, %s kcal per serving", top$minutes, top$calories))
      )
    ))
  })

  output$pick_cards <- renderUI({
    res <- picks()$res
    if (!nrow(res)) return(NULL)
    cards <- lapply(seq_len(nrow(res)), function(i) {
      r <- res[i, ]
      card(
        card_header(class = "d-flex justify-content-between align-items-start gap-2",
                    tags$a(href = food_com_url(r$id, r$name), target = "_blank", r$name),
                    meal_badge(r$meal_type)),
        p(class = "small", r$reason),
        tags$ul(class = "list-unstyled small mb-0",
                tags$li(strong("Ingredient match: "), if (is.na(r$match)) "popular pick" else sprintf("%d%%", round(100 * r$match))),
                tags$li(strong("Cost per serving: "), fmt_cost_range(r$cost_low, r$cost_high)),
                tags$li(strong("Calories: "), sprintf("%s kcal per serving", r$calories)),
                tags$li(strong("Time: "), sprintf("%s min", r$minutes)),
                tags$li(strong("Food.com rating: "), sprintf("%.1f of 5 (%d ratings)", r$avg_rating, as.integer(r$n_ratings)))),
        share_links(r$name, food_com_url(r$id, r$name))
      )
    })
    do.call(layout_column_wrap, c(list(width = "250px", fill = FALSE), cards))
  })

  observeEvent(input$save_pick, {
    req(input$pick_choice)
    add_rows(box_rows_from_corpus(corpus, as.integer(input$pick_choice), as.numeric(input$pick_rating)))
  })

  output$pick_pdf <- downloadHandler(
    filename = function() {
      r <- corpus[match(as.integer(input$pick_choice), corpus$id), ]
      paste0(gsub("[^A-Za-z0-9]+", "-", r$name), ".pdf")
    },
    content = function(file) {
      id <- as.integer(input$pick_choice)
      row <- box_rows_from_corpus(corpus, id, 5)
      res <- picks()$res
      make_recipe_card_pdf(row[1, ], file, reason = res$reason[match(id, res$id)])
    }
  )

  # --- My Recipe Box -------------------------------------------------------------
  updateSelectizeInput(session, "lib_pick", choices = setNames(corpus$id, corpus$name),
                       server = TRUE, selected = character(0))

  output$url_feedback <- renderUI({
    u <- trimws(input$url)
    if (!nzchar(u)) return(NULL)
    if (!is_valid_url(u)) p(class = "small text-danger", "Enter a full web address starting with https://")
  })

  add_parsed <- function(recipe) {
    b <- box()
    meal <- llm_meal_type(recipe$name, recipe$ingredients_raw)
    row <- box_row_from_parsed(recipe, model, as.numeric(input$new_rating), next_user_key(b), meal)
    if (length(row$ingredients[[1]]) == 0) {
      showNotification("Saved, but none of its ingredients matched our list, so it won't affect your picks yet.",
                       type = "warning", duration = 8)
    }
    add_rows(row)
  }

  observeEvent(input$add_url, {
    u <- trimws(input$url)
    if (!is_valid_url(u)) {
      showNotification("Enter a full web address starting with https://", type = "error")
      return()
    }
    res <- withProgress(message = "Reading recipe page", value = 0.5, parse_recipe_url(u))
    if (!res$ok) {
      showNotification(res$message, type = "warning", duration = 8)
      return()
    }
    if (add_parsed(res$recipe)) updateTextInput(session, "url", value = "")
  })

  observeEvent(input$add_text, {
    rec <- parse_recipe_text(input$paste)
    if (is.null(rec) || length(rec$ingredients_raw) < 2) {
      rec <- withProgress(message = "Reading pasted text", value = 0.5, llm_extract_recipe(input$paste))
    }
    if (is.null(rec) || length(rec$ingredients_raw) < 2) {
      showNotification("Put the recipe title on the first line and at least two ingredients below it, one per line.",
                       type = "warning", duration = 8)
      return()
    }
    if (add_parsed(rec)) updateTextAreaInput(session, "paste", value = "")
  })

  observeEvent(input$add_lib, {
    req(input$lib_pick)
    add_rows(box_rows_from_corpus(corpus, as.integer(input$lib_pick), as.numeric(input$new_rating)))
  })

  output$box_table <- renderDT({
    b <- box()
    if (!nrow(b)) {
      return(datatable(data.frame(Message = "Your box is empty. Add a recipe on the left, or load the demo box."),
                       rownames = FALSE, options = list(dom = "t")))
    }
    name_html <- ifelse(is.na(b$url), htmltools::htmlEscape(b$name),
                        sprintf("<a href='%s' target='_blank'>%s</a>", b$url, htmltools::htmlEscape(b$name)))
    df <- data.frame(
      Recipe = name_html, Source = b$source, `Meal type` = b$meal_type,
      Rating = strrep("★", b$rating), `Time (min)` = b$minutes,
      `Cost per serving` = fmt_cost_range(b$cost_low, b$cost_high),
      check.names = FALSE
    )
    datatable(df, escape = -1, rownames = FALSE, selection = "single",
              options = list(pageLength = 8, dom = "ftip", scrollX = TRUE))
  })

  observeEvent(input$box_table_rows_selected, {
    i <- input$box_table_rows_selected
    b <- box()
    req(length(i) == 1, i <= nrow(b))
    updateSelectInput(session, "edit_rating", selected = b$rating[i])
    updateSelectInput(session, "edit_meal", selected = b$meal_type[i])
  })

  observeEvent(input$apply_edit, {
    i <- input$box_table_rows_selected
    if (length(i) != 1) { showNotification("Click a row in the table first.", type = "warning"); return() }
    b <- box()
    b$rating[i] <- as.numeric(input$edit_rating)
    b$meal_type[i] <- input$edit_meal
    box(b)
  })

  observeEvent(input$remove, {
    i <- input$box_table_rows_selected
    if (length(i) != 1) { showNotification("Click a row in the table first.", type = "warning"); return() }
    box(box()[-i, , drop = FALSE])
  })

  observeEvent(input$load_demo, { box(demo_box); reload(reload() + 1) })
  observeEvent(input$clear_box, {
    box(empty_box())
    showNotification("Box emptied. Until you save recipes, picks show popular recipes.", type = "message")
  })

  # --- Why these picks ---------------------------------------------------------------
  output$contrib_plot <- renderPlotly({
    p <- picks()
    req(input$why_pick, nrow(p$res) > 0)
    i <- match(as.integer(input$why_pick), p$res$id)
    req(!is.na(i))
    sh <- shared_ingredients(M[p$res$row[i], , drop = FALSE], p$profile, n = 8)
    if (!nrow(sh)) {
      return(plotly_empty(type = "bar") |>
               layout(title = list(text = "No shared ingredients: this is a popular pick", font = list(size = 13))))
    }
    sh <- sh[order(sh$contribution), ]
    plot_ly(sh, x = ~contribution, y = ~factor(ingredient, levels = ingredient), type = "bar",
            orientation = "h", marker = list(color = "#0072B2"),
            hovertemplate = "%{y}: %{x:.3f}<extra></extra>") |>
      layout(xaxis = list(title = "Contribution to match (cosine similarity)"),
             yaxis = list(title = ""), margin = list(l = 10))
  })

  output$taste_map <- renderPlotly({
    p <- picks()
    req(!is.null(p$box_M), nrow(p$res) > 0)
    X <- as.matrix(rbind(p$box_M, M[p$res$row, , drop = FALSE]))
    X <- X[, apply(X, 2, stats::var) > 0, drop = FALSE]
    validate(need(nrow(X) >= 3 && ncol(X) >= 2, "Save at least 2 recipes to see your taste map."))
    pc <- stats::prcomp(X, center = TRUE)$x
    df <- data.frame(
      x = pc[, 1], y = pc[, 2],
      name = c(p$box$name, p$res$name),
      group = c(rep("Saved", nrow(p$box)), rep("This week's pick", nrow(p$res))),
      meal = c(p$box$meal_type, p$res$meal_type)
    )
    df$label <- sprintf("%s<br>%s, %s", htmltools::htmlEscape(df$name), df$group, df$meal)
    plot_ly(df, x = ~x, y = ~y, color = ~meal, colors = MEAL_COLORS, symbol = ~group,
            symbols = c("circle", "diamond"), text = ~label, hoverinfo = "text",
            type = "scatter", mode = "markers", marker = list(size = 13, line = list(width = 1, color = "#333"))) |>
      layout(xaxis = list(title = "Taste dimension 1", zeroline = FALSE),
             yaxis = list(title = "Taste dimension 2", zeroline = FALSE),
             legend = list(orientation = "h", y = -0.2))
  })

  # --- Share ----------------------------------------------------------------------------
  output$share_link <- renderText({
    q <- encode_box_query(box())
    if (!nzchar(q)) return("Save a Food.com or website recipe first.")
    cd <- session$clientData
    port <- if (nzchar(cd$url_port) && !cd$url_port %in% c("80", "443")) paste0(":", cd$url_port) else ""
    paste0(cd$url_protocol, "//", cd$url_hostname, port, cd$url_pathname, q)
  })

  observe({
    b <- box()
    updateSelectInput(session, "card_pick", choices = setNames(b$key, b$name))
  })

  output$box_pdf <- downloadHandler(
    filename = function() {
      b <- box()
      paste0(gsub("[^A-Za-z0-9]+", "-", b$name[match(input$card_pick, b$key)] %||% "recipe"), ".pdf")
    },
    content = function(file) {
      b <- box()
      i <- match(input$card_pick, b$key)
      req(!is.na(i))
      make_recipe_card_pdf(b[i, ], file)
    }
  )

  output$box_csv <- downloadHandler(
    filename = function() paste0("my-recipe-box-", Sys.Date(), ".csv"),
    content = function(file) utils::write.csv(box_to_csv_df(box()), file, row.names = FALSE)
  )

  observeEvent(input$box_upload, {
    df <- tryCatch(utils::read.csv(input$box_upload$datapath, stringsAsFactors = FALSE),
                   error = function(e) NULL)
    new <- tryCatch(box_from_csv_df(df, corpus), error = function(e) {
      showNotification(paste("Couldn't read that file.", conditionMessage(e)), type = "error")
      NULL
    })
    if (!is.null(new)) {
      box(new)
      reload(reload() + 1)
      showNotification(sprintf("Restored %d recipes.", nrow(new)), type = "message")
    }
  })

  # --- Validation ------------------------------------------------------------------------
  output$validation_text <- renderUI({
    h <- validation$hit_rates
    ours <- h$hit_rate[h$k == 10 & grepl("our engine", h$method)]
    taste <- h$hit_rate[h$k == 10 & h$method == "Taste only: TF-IDF + cosine"]
    pop <- h$hit_rate[h$k == 10 & h$method == "Most popular"]
    rnd <- h$hit_rate[h$k == 10 & h$method == "Random"]
    tagList(
      p(sprintf(paste(
        "Test: for %s Food.com users, we built a taste profile from recipes they rated 5 stars before %s,",
        "then hid the first recipe they rated 5 stars after that date. A hit means the hidden recipe",
        "ranked in the top 10 (or top 50) of %s candidate recipes."),
        format(h$n_users[1], big.mark = ","), format(validation$cutoff, "%B %Y"),
        format(h$n_candidates[1], big.mark = ",")
      )),
      p(strong(sprintf("Result: our hybrid engine finds the hidden recipe in its top 10 for %.1f%% of users, versus %.1f%% for most-popular, %.1f%% for taste similarity alone and %.2f%% for random.",
                       100 * ours, 100 * pop, 100 * taste, 100 * rnd))),
      p(sprintf(paste(
        "Taste similarity alone loses to popularity on this data, because Food.com users mostly rate recipes that are already popular.",
        "So the engine blends the two. The popularity weight (%.1f) was chosen using only ratings from before %s, then tested once on the later period."),
        validation$pop_weight %||% 0, format(validation$cutoff, "%B %Y"))),
      p(class = "small text-muted",
        "Training only uses ratings before the cutoff date, and only recipes posted before it are candidates, so the test never sees the future.")
    )
  })

  output$validation_plot <- renderPlotly({
    h <- validation$hit_rates
    h$k_label <- paste0("Top ", h$k)
    lv <- c(grep("our engine", unique(h$method), value = TRUE), "Most popular",
            grep("^Taste only", unique(h$method), value = TRUE), "Random")
    h$method <- factor(h$method, levels = lv)
    plot_ly(h, x = ~method, y = ~ 100 * hit_rate, color = ~k_label, colors = c("#0072B2", "#E69F00"),
            type = "bar", text = ~sprintf("%.2f%%", 100 * hit_rate), textposition = "outside",
            hovertemplate = "%{x}<br>%{y:.2f}%<extra></extra>") |>
      layout(barmode = "group", xaxis = list(title = ""),
             yaxis = list(title = "Hit rate (% of users)", range = c(0, 118 * max(h$hit_rate))), legend = list(orientation = "h", y = 1.12))
  })

  output$validation_table <- renderDT({
    h <- validation$hit_rates
    datatable(data.frame(Method = h$method, `Top k` = h$k, `Hit rate` = sprintf("%.2f%%", 100 * h$hit_rate),
                         Users = h$n_users, check.names = FALSE),
              rownames = FALSE, options = list(dom = "t", pageLength = 20))
  })

  output$tuning_table <- renderTable({
    t <- validation$tuning
    req(!is.null(t))
    w <- reshape(t[, c("method", "k", "hit_rate")], idvar = "method", timevar = "k", direction = "wide")
    data.frame(`Setting` = w$method, `Hit rate, top 10` = sprintf("%.2f%%", 100 * w$hit_rate.10),
               `Hit rate, top 50` = sprintf("%.2f%%", 100 * w$hit_rate.50), check.names = FALSE)
  })

  output$diversity_table <- renderTable(
    setNames(validation$diversity, c("Setting", "Avg. similarity among picks"))
  )

  # --- About ---------------------------------------------------------------------------------
  output$about <- renderUI({
    m <- model$meta
    pr <- model$price_rules
    tagList(
      h4("What Recipe Box does"),
      p("Recipe Box is for home cooks who save recipes from all over the web and then never use them.",
        "Save the recipes you like, rate them, and the app recommends new recipes that match your taste,",
        "within your budget per serving and your time limit, and says why it picked each one."),
      h4("How it works"),
      tags$ol(
        tags$li("Every recipe becomes a list of ingredients weighted by TF-IDF, so rare, defining ingredients (garam masala) count more than common ones (salt)."),
        tags$li("Your taste profile is the rating-weighted average of the recipes in your box."),
        tags$li("Every library recipe is scored by cosine similarity to your profile (the match %)."),
        tags$li(sprintf("The ranking blends that similarity with popularity (log of the number of Food.com ratings), with popularity weighted %.1f. The weight was tuned on past ratings; see the Validation tab. Then your filters apply.", model$pop_weight %||% 0)),
        tags$li("Maximal marginal relevance (MMR) picks the final list so it isn't five versions of one dish. The Adventurousness slider controls this trade-off."),
        tags$li("Each reason names your most similar saved recipe and the ingredients they share. If an AI key is set, Claude rewrites that reason as one sentence, but it never chooses the recipes.")
      ),
      h4("Data"),
      tags$ul(
        tags$li(sprintf("Food.com Recipes and Interactions (Majumder et al., 2019): %s recipes with at least %d ratings; reviews from %s to %s.",
                        format(m$n_recipes, big.mark = ","), 3, format(m$review_dates[1], "%Y"), format(m$review_dates[2], "%Y"))),
        tags$li(sprintf("U.S. Bureau of Labor Statistics Average Price Data, via FRED: %d staple foods, latest month %s.",
                        sum(!is.na(pr$price)), format(m$price_month, "%B %Y"))),
        tags$li("Recipes you add yourself, read from the recipe data that most recipe websites publish.")
      ),
      h4("Assumptions and limitations"),
      tags$ul(
        tags$li("Cost per serving is a rough range: U.S. city averages, typical amounts per ingredient, 4 servings per Food.com recipe, and a $0.15 to $0.75 placeholder for ingredients BLS doesn't price. It assumes you buy every ingredient, so groceries you already have aren't subtracted."),
        tags$li("Diet labels are estimated from ingredient names. They are not allergy-safe. Always check labels."),
        tags$li("Calories come from Food.com and are per serving. This app is not nutrition or medical advice."),
        tags$li("Food.com data ends in 2018, and its ratings lean heavily toward 4 and 5 stars."),
        tags$li("Some websites block apps or don't publish recipe data; paste the text instead."),
        tags$li("There are no accounts. Your box lives in your browser session; use the CSV download or share link to keep it.")
      ),
      p(class = "small text-muted", sprintf("Data built %s.", format(m$built_at, "%B %d, %Y")))
    )
  })
}

shinyApp(ui, server)
