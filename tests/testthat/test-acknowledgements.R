test_that("the page credits the authors, contributors and funder", {
  html <- as.character(acknowledgements())
  for (credit in c("Xiaoran Lai", "Christina Yap", "Zhulin Yin",
                   "Yi Chen", "Ken Cheung", "Shing Lee", "NIHR500663",
                   "10.5281/zenodo.10638989")) {
    expect_match(html, credit, fixed = TRUE)
  }
  expect_match(as.character(app_ui()), 'id="acknowledgements"', fixed = TRUE)
})
