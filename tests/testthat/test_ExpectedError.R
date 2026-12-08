test_that("Function error handling", {
  expect_error(CountryPopulation("United States"))
  expect_error(CountryPopulation("Oceana"))
  expect_error(CountryPopulation("Europe"))
})
