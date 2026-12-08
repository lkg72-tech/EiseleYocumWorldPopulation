#Data Scraping

worldcupurl <- "https://en.wikipedia.org/wiki/FIFA_World_Cup_records_and_statistics"

page <- read_html(worldcupurl)

#Table 1
worldcup_tourn <- page %>%
  html_nodes('table') %>%
  .[[1]] %>%
  html_table(header=FALSE, fill=TRUE)

#Table 12
worldcup_goals <- page %>%
  html_nodes('table') %>%
  .[[12]] %>%
  html_table(header=FALSE, fill=TRUE)

#Table 17
worldcup_attend <- page %>%
  html_nodes('table') %>%
  .[[17]] %>%
  html_table(header=FALSE, fill=TRUE)

#Initial Cleaning of Tables
worldcup_tourn_clean <- worldcup_tourn %>%
  select(X1, X2, X3) %>%
  rename(Year = X1, Hosts = X2, Champions = X3) %>%
  slice (-1, -25) #Removes header row and 2030

worldcup_goals_clean <- worldcup_goals %>%
  rename(Year = X1, Matches = X2, Total_Goals = X3, Avg_goals = X4, Top_Team = X5, TopTeamGoals = X6) %>%
  slice(-13, -1, -26) # getting rid of first row, 1978 duplicate, and 2026 duplicate

worldcup_attend_clean <- worldcup_attend %>%
  select(X1:X3) %>%
  rename(Year = X1, Matches = X2, Totalattendance = X3) %>%
  slice(-26, -27, -1, -2) #Getting rid of redundant headers and empty rows b/c there is no data for 2030 or 2034

#Merging Tables into Dataset

tourn <- worldcup_tourn_clean %>%
  mutate(Year  = as.numeric(str_extract(Year, "\\d{4}")),
         Hosts = str_remove_all(Hosts, "\\[.*?\\]"),   # remove footnotes like [a]
         Hosts = str_replace_all(Hosts, "\\s+", " "),  # collapse repeated spaces
         Hosts = str_trim(Hosts)) %>%                  # trim the ends
  select(Year, Hosts)

goals <- worldcup_goals_clean %>%
  mutate(Year  = as.numeric(str_extract(Year, "\\d{4}")),
         Goals = as.numeric(str_remove_all(str_remove_all(Total_Goals, "\\[.*?\\]|,|†"), ","))) %>%
  select(Year, Goals)

attend <- worldcup_attend_clean %>%
  mutate(Year            = as.numeric(str_extract(Year, "\\d{4}")),
         Matches         = as.numeric(str_remove_all(Matches, "\\[.*?\\]|,|†")),
         Totalattendance = as.numeric(str_remove_all(Totalattendance, "\\[.*?\\]|,|†"))) %>%
  select(Year, Matches, Totalattendance)

World_Cup <- tourn %>%
  inner_join(attend, by = "Year") %>%
  inner_join(goals,  by = "Year") %>%
  mutate(Averageattendance = Totalattendance / Matches) %>%
  select(Year, Hosts, Matches, Goals, Totalattendance, Averageattendance)

usethis::use_data(World_Cup, overwrite = TRUE)




