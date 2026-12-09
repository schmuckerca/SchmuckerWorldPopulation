#Unit test to make sure that we receive errors when an country name input not listed in the WorldPopulation data frame is passed to the function.

test_that('Country Not Found Returns Error', {
  expect_error(CountryPopulation(WorldPopulation, "Arizona"))
  expect_error(CountryPopulation(WorldPopulation, "Europe"))
})

