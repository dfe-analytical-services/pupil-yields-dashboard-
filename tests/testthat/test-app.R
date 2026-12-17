library(testthat)
library(shinytest2)

test_that("Shiny application starts successfully", {
  
  app <- AppDriver$new(
    app_dir = "../..",
    name = "initial_load_test",
    load_timeout = 120000
  )
  
  expect_true(!is.null(app))
  
})