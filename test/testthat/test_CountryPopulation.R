testthat::test_that("CountryPopulation returns a ggplot for a valid country", {
  china <- CountryPopulation("China")
  expect_s3_class(china, "ggplot")
})

testthat::test_that("CountryPopulation errors when country is not in WorldPopulation", {
  expect_error(CountryPopulation("NotACountry"))
  expect_error(CountryPopulation("Atlantis"))
  expect_error(CountryPopulation(""))
})




