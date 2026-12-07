# Deploy Recipe Box to shinyapps.io -----------------------------------------
# Before running:
#   1. source("data-raw/build_all.R") has created the files in data/
#   2. testthat::test_dir("tests/testthat") passes
#   3. You connected your account once (shinyapps.io > Account > Tokens > Show):
#        rsconnect::setAccountInfo(name = "...", token = "...", secret = "...")
#
# The optional .Renviron (your AI key) is uploaded with the app so shinyapps.io
# can read it. It is listed in .gitignore, so it never goes to GitHub.

files <- c("app.R",
           list.files("R", full.names = TRUE),
           list.files("data", pattern = "\\.rds$", full.names = TRUE))
if (file.exists(".Renviron")) files <- c(files, ".Renviron")

rsconnect::deployApp(
  appFiles = files,
  appName = "recipe-box",
  appTitle = "Recipe Box",
  launch.browser = TRUE
)
