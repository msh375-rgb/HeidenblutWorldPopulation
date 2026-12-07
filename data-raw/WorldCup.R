

library(tidyverse)
library(readxl)
library(rvest)
library(lubridate)
url<- 'https://en.wikipedia.org/wiki/FIFA_World_Cup_records_and_statistics'
page <- read_html(url)

page%>% html_nodes('table')

hosts <-
  page %>%
  html_nodes('table') %>%
  .[[1]] %>%
  html_table(header=FALSE, fill=TRUE)
head(hosts)

tournament_goals <-
  page %>%
  html_nodes('table') %>%
  .[[12]] %>%
  html_table(header=FALSE, fill=TRUE)
head(tournament_goals)

attendance <-
  page %>%
  html_nodes('table') %>%
  .[[17]] %>%
  html_table(header=FALSE, fill=TRUE)
head(attendance)



hosts.clean <- hosts%>%
  select(Year = 1, Hosts = 2) %>%
  slice(-c(1))%>%
  mutate(Year = as.numeric(Year))




goals.clean <- tournament_goals%>%
  select(Year = 1, Goals = 3) %>%
  slice(-c(1))%>%
  mutate(Year = as.numeric(Year)) %>%
  mutate(Goals = str_remove_all(Goals, "[^0-9]"),
         Goals = as.numeric(Goals))



attendance.clean <- attendance%>%
  select(Year = 1, Matches = 2, Totalattendance = 3) %>%
  slice(-c(1,2))%>%
  mutate(Year = as.numeric(Year)) %>%
  mutate(Matches = str_remove_all(Matches, "[^0-9]"),
         Matches = as.numeric(Matches),
         Totalattendance = str_remove_all(Totalattendance, "[^0-9]"),
         Totalattendance = as.numeric(Totalattendance)) %>%
  mutate(Averageattendance = Totalattendance/Matches)

attendance.clean <- attendance.clean %>%
  drop_na() %>%
  mutate(Averageattendance = as.integer(Averageattendance))

World_Cup <- hosts.clean %>%
  left_join(goals.clean, by = "Year") %>%
  left_join(attendance.clean, by = "Year")%>%
  drop_na() %>%
  distinct(Year, .keep_all = TRUE)


usethis::use_data(World_Cup)





