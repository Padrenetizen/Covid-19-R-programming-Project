library(tidyverse)
library(lubridate)
library(ggplot2)

# loading the dataset
covid <- read.csv("covid_19.csv")
head(covid)
col(covid)
str(covid)

#removing missing values
covid <- covid %>% drop_na(country, continent, population, day, time,
                           Cases, Recovered, Deaths)

# removing negative quantities
covid <- covid %>% filter(Cases > 0)
covid <- covid %>% filter(Recovered > 0)
covid <- covid %>% filter(Deaths > 0)
covid <- covid %>% filter(Tests > 0)

head(covid$day)

# checking the data format
str(covid$day)


covid$day <- as.Date(covid$day)

# fixing the time column, and adding a time only coluymn to our table
head(covid$time)

# checking the data format
str(covid$time)

covid$time <- ymd_hms(covid$time, tz = "UTC")
covid$time_only <- format(covid$time, "%H:%M:%S")
head(covid$time_only)

# extracting month and year from the date column
covid <- covid %>% mutate(Month = month(day, label = TRUE),
                          Year = year(day))

head(covid$Month)
head(covid$Year)
head(covid)
# fatality by country
deaths_by_country <- covid %>%
  group_by(country) %>%
  summarise(Total_deaths = sum(Deaths)) %>%
  arrange(desc(Total_deaths)) %>%
  head(10)
deaths_by_country

# cases by country
cases_by_country <- covid %>%
  group_by(country) %>%
  summarise(Total_cases = sum(Cases)) %>%
  arrange(desc(Total_cases)) %>%
  head(10)
cases_by_country

# cases by continent
cases_by_continent <- covid %>%
  group_by(continent) %>%
  summarise(Total_cases = sum(Cases)) %>%
  arrange(desc(Total_cases)) %>%
  head(10)
cases_by_continent

# top 5 countries with the hightest tested individuals
tested_by_country <- covid %>%
  group_by(country) %>%
  summarise(Total_tested = sum(Tests)) %>%
  arrange(desc(Total_tested)) %>%
  head(5)
tested_by_country



### VISUALIZATIONS
#cases and fatality
plot(covid$Cases, covid$Deaths,
     pch = 19,
     col = "red",
     main = "Fatality By Cases",
     xlab = "No Of Cases",
     ylab = "No Of Fatalities")

# cases and recovered
plot(covid$Cases, covid$Recovered,
     pch = 19,
     col = "green",
     main = "Recovered Individuals By Cases",
     xlab = "No Of Cases",
     ylab = "No Of Fatalities")

#cases and tested
plot(covid$Cases, covid$Tests,
     pch = 19,
     col = "black",
     main = "Cases And Tested Population",
     xlab = "No Of Cases",
     ylab = "Tested Count")

# tested by country
ggplot(tested_by_country, aes(x = country, y = Total_tested)) +
  geom_col(fill = "red") +
  labs(title = "Tested By Top 5 Countries",
       x = "Country",
       y = "Tested Count") +
  theme_minimal() +
  theme(axis.title.x = element_text(angle = 45, hjust = 1))
  
# recorded deaths by country
ggplot(deaths_by_country, aes(x = country, y = Total_deaths)) +
  geom_col(fill = "red") +
  labs(title = "Recorded Deaths By Country")
write.csv(covid, "covid_cleaned.csv", row.names = FALSE)
