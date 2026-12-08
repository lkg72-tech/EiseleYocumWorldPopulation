library(readxl)
worldpop <- read_xlsx("./data-raw/World_Population.xlsx", sheet = "ESTIMATES", skip=16)

WorldPopulation <- worldpop %>%
  filter(str_detect(Type, "Country")) %>%
  rename(Country = `Region, subregion, country or area *`) %>%
  select(Country, matches("^[0-9]{4}$")) %>%
  pivot_longer(cols = -Country,
               names_to = "Year",
               values_to = "Population") %>%
  mutate(Year = as.numeric(Year)) %>%
  mutate(Population = as.numeric(Population))

usethis::use_data(WorldPopulation, overwrite = TRUE)
