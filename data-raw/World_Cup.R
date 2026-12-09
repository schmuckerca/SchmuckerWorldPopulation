#Read in the World Population data. Do some cleaning

#WebScraping
#Loading the Table of Tournaments (Table 1)
url <- "https://en.wikipedia.org/wiki/FIFA_World_Cup_records_and_statistics"
tournament <- read_html(url)

tournament <- tournament %>%
  html_nodes("table") %>%
  .[[1]] %>%
  html_table(header = FALSE, fill = TRUE)

#Loading the Tournament Goal Scoring Table (Table 12)
goals <- read_html(url)

goals <- goals %>%
  html_nodes("table") %>%
  .[[12]] %>%
  html_table(header = FALSE, fill = TRUE)

#Loading the Attendance Statistics Table (Table 17)
attendance <- read_html(url)

attendance <- attendance %>%
  html_nodes("table") %>%
  .[[17]] %>%
  html_table(header = FALSE, fill = TRUE)

#Cleaning the Table of Tournaments data
tournament <- tournament %>%
  filter(!str_detect(X1, "Year")) %>% #to remove the header row
  filter(!str_detect(X1, "2030")) %>% #to remove the 2030 row as it has not occurred yet
  select(c(1,2)) %>% #to get just the first and second column, Year and Host
  rename("Year" = X1, "Host" = X2) %>%
  mutate(Year = as.numeric(Year)) #to make the Year column numeric)

#Cleaning the Tournament Goal Scoring Table
goals <- goals %>%
  filter(!str_detect(X1, "Year")) %>% #to remove the header row
  mutate(
    X6 = str_remove(X6, "\\W$")) %>%
  select(c(1,3)) %>% #to get just the first and sixth, Year and Goals
  rename("Year" = X1, "Goals" = X3) %>%
  distinct(Year, .keep_all = TRUE) %>% #to remove the duplicate 1978 and 2026 rows for top scorers
  mutate(
    Year = as.numeric(Year),
    Goals = as.numeric(Goals))

#Cleaning the Attendance Statistics Table
attendance <- attendance %>%
  filter(!str_detect(X1, "Year")) %>% #to remove the header row
  filter(!str_detect(X1, "2030")) %>% #to remove the 2030 row
  filter(!str_detect(X1, "2034")) %>% #to remove the 2034 row
  mutate(
    X3 = str_remove(X3, "\\W$"), #removes the cross
    X4 = str_remove(X4, "\\W$"),
    X3 = str_remove_all(X3, ","), #removes the commas
    X4 = str_remove_all(X4, ",")) %>%
  select(c(1,2,3,4)) %>% #to get just the first four columns
  rename("Year" = X1, "Matches" = X2, "Totalattendance" = X3, "Averageattendance" = X4) %>%
  mutate(
    Year = as.numeric(Year),
    Matches = as.numeric(Matches),
    Totalattendance = as.numeric(Totalattendance),
    Averageattendance = as.numeric(Averageattendance))

#joining tournament, goals, and attendance to make World Cup data
World_Cup <- tournament %>%
  left_join(goals, by = "Year") %>%
  left_join(attendance, by = "Year") %>%
  mutate(Averageattendance = Totalattendance / Matches)
str(World_Cup)

#creating unique identifier for each World Cup because some countries have hosted multople times
World_Cup <- World_Cup %>%
  mutate(WorldCup = paste0(Host, Year)) %>%
  mutate(WorldCup = str_remove_all(WorldCup, " ")) %>%
  select(-c(Host, Year)) %>%
  relocate(WorldCup)
str(World_Cup)

# Save the data frame to the data/ directory as World_Cup.rda
usethis::use_data(World_Cup, overwrite = TRUE)
