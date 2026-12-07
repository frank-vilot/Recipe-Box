# Categories and diet flags ------------------------------------------------

#' Meal type from Food.com tags (corpus recipes).
#' Checked in priority order; anything unmatched is "Other".
categorize_tags <- function(tag_lists) {
  rules <- list(
    Drink = "^beverages$|^cocktails$|^smoothies$|^shakes$",
    Dessert = "^desserts$|^cakes$|^cookies-and-brownies$|^pies$",
    Breakfast = "^breakfast$|^brunch$",
    Main = "^main-dish$",
    Side = "^side-dishes$|^salads$",
    Snack = "^appetizers$|^snacks$|^dips$"
  )
  vapply(tag_lists, function(tags) {
    for (type in names(rules)) if (any(grepl(rules[[type]], tags))) return(type)
    "Other"
  }, character(1), USE.NAMES = FALSE)
}

#' Meal type from a recipe's name and the site's own category (user recipes).
categorize_text <- function(name, category_hint = NA_character_) {
  txt <- tolower(paste(name, ifelse(is.na(category_hint), "", category_hint)))
  rules <- list(
    Drink = "smoothie|cocktail|lemonade|latte|punch|drink|beverage|margarita|tea\\b|coffee\\b",
    Dessert = "dessert|cake|cookie|brownie|\\bpie\\b|pudding|ice cream|cupcake|tart\\b|cheesecake|fudge|cobbler|frosting|candy",
    Breakfast = "breakfast|brunch|pancake|waffle|omelet|oatmeal|granola|french toast|frittata|muffin|scrambled",
    Side = "side|salad|slaw|roasted vegetables|mashed|rice pilaf|coleslaw",
    Snack = "snack|appetizer|dip\\b|salsa|hummus|bites|wings|nachos|guacamole",
    Main = "main|dinner|entree|chicken|beef|pork|pasta|curry|stew|chili|tacos?|burger|salmon|soup|lasagna|stir.?fry|casserole|pizza"
  )
  for (type in names(rules)) if (grepl(rules[[type]], txt)) return(type)
  "Main"
}

.MEAT_RE <- "\\b(beef|chicken|pork|bacon|ham|sausages?|turkey|lamb|veal|steaks?|fish|salmon|tuna|shrimps?|prawns?|crab|lobster|anchov|prosciutto|pepperoni|salami|meat|chorizo|duck|clams?|mussels?|scallops?|tilapia|cod|halibut|broth|stock|bouillon|gelatin|lard|venison|pancetta)"
.ANIMAL_RE <- "\\b(eggs?|egg whites?|egg yolks?|honey|mayonnaise|milk|butter|cheese|cream|yogurt|ghee|whey|buttermilk)"
.DAIRY_RE <- "\\b(milk|butter|cheese|cream|yogurt|yoghurt|ghee|whey|buttermilk|parmesan|mozzarella|cheddar|ricotta|half-and-half|feta|brie)"
.DAIRY_SAFE <- "peanut butter|almond butter|almond milk|coconut milk|soy milk|oat milk|rice milk|cocoa butter|apple butter|cream of tartar|coconut cream|cashew milk"
.GLUTEN_RE <- "\\b(flour|bread|breadcrumbs?|pasta|spaghetti|macaroni|noodles?|wheat|barley|rye|couscous|crackers?|biscuits?|tortillas?|pie crust|soy sauce|beer|cake mix|bisquick|penne|lasagna|pita|bagels?|croutons?|semolina|orzo|graham|pretzels?|panko|bulgur|farro)"
.GLUTEN_SAFE <- "rice flour|almond flour|corn tortillas?|coconut flour|cornstarch|gluten-free|tamari|rice noodles?|corn flour|chickpea flour"
.VEG_STOCK <- "vegetable (broth|stock|bouillon)"

#' Estimated diet flags from a recipe's ingredient names.
#' These are keyword estimates, labeled as such in the app.
#' @return data.frame with vegetarian, vegan, gluten_free, dairy_free
diet_flags <- function(ingredient_lists) {
  flags <- lapply(ingredient_lists, function(ing) {
    ing <- tolower(ing)
    no_veg_stock <- gsub(.VEG_STOCK, "", ing)
    veg <- !any(grepl(.MEAT_RE, no_veg_stock))
    dairy_check <- gsub(.DAIRY_SAFE, "", ing)
    dairy_free <- !any(grepl(.DAIRY_RE, dairy_check))
    vegan <- veg && !any(grepl(.ANIMAL_RE, dairy_check))
    gluten_free <- !any(grepl(.GLUTEN_RE, gsub(.GLUTEN_SAFE, "", ing)))
    c(veg, vegan, gluten_free, dairy_free)
  })
  out <- as.data.frame(do.call(rbind, flags))
  names(out) <- c("vegetarian", "vegan", "gluten_free", "dairy_free")
  out
}
