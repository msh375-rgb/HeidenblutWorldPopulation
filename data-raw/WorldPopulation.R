
library(readxl)
library(tidyverse)

world_population <- read_excel("data-raw/World_Population.xlsx", sheet = "ESTIMATES", skip = 16)


world_population <- world_population.raw %>%
  select(-Index, -Variant, -Notes, -`Country code`, -`Parent code`)%>%
  filter(Type == "Country/Area") %>%
  pivot_longer(cols = matches("^[0-9]{4}$"), names_to = "Year", values_to = "Population")

world_population_clean <- world_population %>%
  select(c(-Type)) %>%
  rename(Country = c(1)) %>%
  mutate(Year = as.numeric(Year))%>%
  mutate(Population = as.numeric(Population))

WorldPopulation <- world_population_clean %>%
  mutate(Population = as.integer(round(Population)))

usethis::use_data(WorldPopulation)

