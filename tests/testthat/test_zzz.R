test_that(".onLoad sets rgl.useNULL in non-interactive mode", {
  # In test mode (non-interactive), rgl.useNULL should be TRUE
  # The package is already loaded by testthat, so we check the option
  expect_true(getOption("rgl.useNULL", FALSE))
})

test_that(".onLoad leaves a device the user chose alone", {
  on_load <- function() neurosurf:::.onLoad(NULL, "neurosurf")
  withr::local_envvar(RGL_USE_NULL = NA)
  withr::local_options(rgl.useNULL = FALSE)
  on_load()
  expect_false(getOption("rgl.useNULL"))
  withr::local_options(rgl.useNULL = NULL)
  on_load()
  expect_identical(getOption("rgl.useNULL"), if (interactive()) NULL else TRUE)
  withr::local_options(rgl.useNULL = NULL)
  withr::local_envvar(RGL_USE_NULL = "FALSE")
  on_load()
  expect_null(getOption("rgl.useNULL"))
})
