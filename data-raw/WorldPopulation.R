#Read in the World Population data. Do some cleaning

WorldPopulation <- readxl::read_excel('data-raw/World_Population.xlsx', sheet = 1, skip = 16)

WorldPopulation <- WorldPopulation %>%
  filter(Type == "Country/Area") %>%
  rename(Country = `Region, subregion, country or area *`) %>%
  select(Country, `1950`:`2020`) %>%
  pivot_longer(cols = `1950`:`2020`, names_to = "Year", values_to = "Population") %>%
  mutate(
    Year = as.numeric(Year),
    Population = as.numeric(Population))

# Save the data frame to the data/ directory as WorldPopulation.rda
usethis::use_data(WorldPopulation, overwrite = TRUE)
