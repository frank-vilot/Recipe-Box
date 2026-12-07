# Load the app's functions for testing (tests run from tests/testthat/)
for (f in list.files(file.path("..", "..", "R"), pattern = "\\.R$", full.names = TRUE)) source(f)
