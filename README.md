# Recipe Box

**Save the recipes you find online, and get new ones you'll actually cook, within your budget per serving, with a reason for every pick.**

Recipe Box is an R Shiny app for home cooks who save recipes from blogs and social media and then never use them. You save and rate recipes; the app recommends new recipes from a library of 40,000 Food.com recipes that match your taste, your time limit and your budget per serving, and says which of your saved recipes each pick resembles and why.

- **User:** a home cook (about 22 to 35) who cooks several nights a week, saves recipes online, and has no technical background.
- **Decision:** which recipes to cook this week.
- **Output they act on:** a ranked shortlist of 3 to 8 recipes, each with a match score, the ingredients it shares with recipes they love, estimated cost per serving and calories.

Live app: https://frank-vilot.shinyapps.io/recipe-box/

## How it works

1. Each recipe becomes a vector of its ingredients, weighted by **TF-IDF** so defining ingredients (garam masala) count more than common ones (salt).
2. Your **taste profile** is the rating-weighted average of the recipes in your box (5 stars count most; 1 and 2 stars are ignored).
3. Every library recipe is scored by **cosine similarity** to your profile (the match %). The ranking blends that similarity with **popularity** (log number of Food.com ratings). The popularity weight is tuned on an earlier time period and capped at 0.7, so your own taste always counts for at least 30%.
4. Filters: an optional **search** ("pancakes" returns pancake recipes ranked by your taste; spelling variants like barbeque, barbecue and BBQ match each other), meal type, diet, max cost per serving and max time. Search respects every filter, including meal type.
5. **Maximal marginal relevance (MMR)** chooses the final list so it isn't five versions of one dish. The Adventurousness slider sets the trade-off.
6. Each pick's reason is computed: your most similar saved recipe plus the ingredients that contribute most to the match. If an Anthropic API key is set, Claude rewrites that reason as one sentence, extracts recipes from messy pasted text, and picks a meal type for recipes you add. **The LLM never chooses which recipes to recommend.**

**Validation** (Validation tab): a time-based hold-out on Food.com ratings. For each test user we build a profile from recipes they rated 5 stars before a cutoff date, hide the first recipe they rated 5 stars after it, and check whether the engine ranks it in the top 10 / top 50. We compare against most-popular, random, taste-only (no popularity), and taste-only without TF-IDF weighting. On real Food.com data, taste similarity alone loses to most-popular, because users mostly rate already-popular recipes; that finding is why the engine is a hybrid. The popularity weight is chosen on the 60th to 80th percentile period of ratings and tested once on the last 20%.

## Data sources

| Source | Fields used | Frequency and range | Known gaps |
| --- | --- | --- | --- |
| [Food.com Recipes and User Interactions](https://www.kaggle.com/datasets/shuyangli94/food-com-recipes-and-user-interactions) (Majumder et al., 2019) | Recipe name, id, minutes, submitted date, tags, ingredients, nutrition (calories per serving); user ratings with dates | One-time snapshot; reviews 2000 to 2018 | Ends in 2018; ratings skew to 4 to 5 stars; no servings field (we assume 4); ingredient names without quantities |
| [BLS Average Price Data](https://www.bls.gov/cpi/factsheets/average-prices.htm) via FRED | U.S. city average price for 17 staple foods (series listed in `data-raw/price_rules.csv`) | Monthly; latest available month used | Only staples are priced; other ingredients get a $0.15 to $0.75 placeholder; national averages; some months missing |
| Recipes users add | Title, ingredients, servings, time, category from schema.org Recipe JSON-LD, or pasted text | Live | Paywalled or social media pages; sites without recipe data |

## Run it locally

1. Install R (4.3+) and RStudio. In R:
   ```r
   install.packages(c("shiny", "bslib", "Matrix", "plotly", "DT", "jsonlite", "xml2",
                      "httr", "stringdist", "testthat", "rsconnect", "renv", "ellmer"))
   ```
2. Download `RAW_recipes.csv` and `RAW_interactions.csv` from the Kaggle link above into `data-raw/`.
3. Build the data (3 to 10 minutes): `source("data-raw/build_all.R")`
4. Run the tests: `testthat::test_dir("tests/testthat")`
5. Run the app: `shiny::runApp()`
6. Optional AI features: create a file named `.Renviron` in the project folder containing one line, `ANTHROPIC_API_KEY=your-key-here`, then restart R. The app works fully without it.

To deploy, see `deploy.R`. Package versions are pinned with `renv` (`renv.lock`); run `renv::restore()` to reproduce them.

## Project structure

```
app.R                    UI and server (Shiny loads R/ automatically)
R/                       all computation, as plain tested functions
  parse_foodcom.R        Food.com list and nutrition columns
  clean_ingredients.R    ingredient-line cleaning and vocabulary matching
  parse_recipe.R         JSON-LD and pasted-text recipe parsing
  recommend.R            TF-IDF, taste profile, cosine scoring, filters, MMR
  categorize.R           meal types and estimated diet flags
  cost.R                 BLS prices and cost per serving
  explain.R              shared-ingredient explanations
  llm.R                  optional Claude features (via ellmer)
  box.R                  the user's box, CSV backup, share links
  recipe_card.R          one-page PDF recipe card
  validate.R             hold-out evaluation
data-raw/build_all.R     rebuilds every file in data/ from scratch
data-raw/price_rules.csv ingredient -> BLS series map with typical amounts
tests/testthat/          18 tests
deploy.R                 deploy to shinyapps.io
```

## Licensing and secrets

- No API keys are stored in code or in this repository; `.Renviron` is in `.gitignore`.
- Raw Food.com files and the derived `data/*.rds` are not committed; `data-raw/build_all.R` rebuilds them. The dataset is used for academic purposes; a commercial version would use a licensed recipe source.

## Team

Frank Vilot: sole team member. Problem definition, user interviews, data pipeline, modeling, app, testing, deployment and write-up.

## AI tools used

Claude (Anthropic) was used as a coding assistant to draft the R functions, tests, Shiny app and documentation, and to review the design against the course rubric. All code was run, tested and reviewed by the author. In the app, Claude (through the `ellmer` package) optionally rewrites explanations and parses pasted recipes.

## References

- Majumder, B. P., Li, S., Ni, J., & McAuley, J. (2019). Generating Personalized Recipes from Historical User Preferences. EMNLP.
- U.S. Bureau of Labor Statistics, Average Price Data, retrieved from FRED, Federal Reserve Bank of St. Louis.
- Carbonell, J., & Goldstein, J. (1998). The use of MMR, diversity-based reranking for reordering documents and producing summaries. SIGIR.
- R packages: shiny, bslib, Matrix, plotly, DT, jsonlite, xml2, httr, stringdist, testthat, rsconnect, renv, ellmer.
