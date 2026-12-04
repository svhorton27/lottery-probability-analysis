
library(tidyverse)
library(janitor)
library(lubridate)
library(skimr)
library(scales)

theme_set(theme_minimal())

# Load Data

powerball <- read_csv(file.path("../data", "Lottery_Powerball_Winning_Numbers__Beginning_2010_20240421.csv"))

mega <- read_csv(file.path("../data", "Lottery_Mega_Millions_Winning_Numbers__Beginning_2002_20240421.csv"))

pick10 <- read_csv(file.path("../data", "Lottery_Pick_10_Winning_Numbers__Beginning_1987_20240421.csv"))

glimpse(powerball)
glimpse(mega)
glimpse(pick10)

names(powerball)
names(mega)
names(pick10)

dim(powerball)
dim(mega)
dim(pick10)

colSums(is.na(powerball))

colSums(is.na(mega))

colSums(is.na(pick10))

powerball <- clean_names(powerball)
mega <- clean_names(mega)
pick10 <- clean_names(pick10)

powerball <- powerball %>%
  mutate(draw_date = mdy(draw_date))

mega <- mega %>%
  mutate(draw_date = mdy(draw_date))

pick10 <- pick10 %>%
  mutate(draw_date = mdy(draw_date))

powerball <- powerball %>%
  mutate(
    year = year(draw_date),
    month = month(draw_date, label = TRUE),
    weekday = wday(draw_date, label = TRUE)
  )

mega <- mega %>%
  mutate(
    year = year(draw_date),
    month = month(draw_date, label = TRUE),
    weekday = wday(draw_date, label = TRUE)
  )

pick10 <- pick10 %>%
  mutate(
    year = year(draw_date),
    month = month(draw_date, label = TRUE),
    weekday = wday(draw_date, label = TRUE)
  )

skim(powerball)

skim(mega)

skim(pick10)

summary(powerball)

summary(mega)

summary(pick10)

nrow(powerball)

nrow(mega)

nrow(pick10)

range(powerball$draw_date)

range(mega$draw_date)

range(pick10$draw_date)

powerball %>%
  count(year)

mega %>%
  count(year)

pick10 %>%
  count(year)

#EDA
powerball %>%
  count(year) %>%
  ggplot(aes(year, n)) +
  geom_line(size = 1.2) +
  labs(
    title = "Powerball Drawings by Year",
    x = NULL,
    y = "Number of Drawings"
  )

mega %>%
  count(year) %>%
  ggplot(aes(year, n)) +
  geom_line(size = 1.2) +
  labs(
    title = "Mega Drawings by Year",
    x = NULL,
    y = "Number of Drawings"
  )

pick10 %>%
  count(year) %>%
  ggplot(aes(year, n)) +
  geom_line(size = 1.2) +
  labs(
    title = "Pick10 Drawings by Year",
    x = NULL,
    y = "Number of Drawings"
  )

#drawings by month
powerball %>%
  count(month) %>%
  ggplot(aes(month, n)) +
  geom_col(fill = "#2C7FB8") +
  labs(
    title = "Powerball Drawings by Month",
    x = NULL,
    y = "Drawings"
  )

mega %>%
  count(month) %>%
  ggplot(aes(month, n)) +
  geom_col(fill = "#2C7FB8") +
  labs(
    title = "Mega Drawings by Month",
    x = NULL,
    y = "Drawings"
  )

pick10 %>%
  count(month) %>%
  ggplot(aes(month, n)) +
  geom_col(fill = "#2C7FB8") +
  labs(
    title = "Pick10 Drawings by Month",
    x = NULL,
    y = "Drawings"
  )

#mon, weds, sat
powerball %>%
  count(weekday) %>%
  ggplot(aes(weekday, n)) +
  geom_col(fill = "#31A354")

#tues fri
mega %>%
  count(weekday) %>%
  ggplot(aes(weekday, n)) +
  geom_col(fill = "#31A354")

#all weekdays
pick10 %>%
  count(weekday) %>%
  ggplot(aes(weekday, n)) +
  geom_col(fill = "#31A354")

#Parse winning numbers
powerball_long <-
  
  powerball %>%
  separate_rows(winning_numbers, sep = " ") %>%
  mutate(
    winning_numbers = as.numeric(winning_numbers)
  )

mega_long <-
  
  mega %>%
  separate_rows(winning_numbers, sep = " ") %>%
  mutate(
    winning_numbers = as.numeric(winning_numbers)
  )

pick10_long <-
  
  pick10 %>%
  separate_rows(winning_numbers, sep = " ") %>%
  mutate(
    winning_numbers = as.numeric(winning_numbers)
  )

#freq table
powerball_long %>%
  count(winning_numbers, sort = TRUE)

mega_long %>%
  count(winning_numbers, sort = TRUE)

pick10_long %>%
  count(winning_numbers, sort = TRUE)

#distribution
powerball_long %>%
  ggplot(aes(winning_numbers)) +
  geom_histogram(
    bins = 20,
    fill = "#3182BD",
    color = "white"
  ) +
  labs(
    title = "Distribution of Winning Numbers - powerball"
  )

mega_long %>%
  ggplot(aes(winning_numbers)) +
  geom_histogram(
    bins = 20,
    fill = "#3182BD",
    color = "white"
  ) +
  labs(
    title = "Distribution of Winning Numbers - mega"
  )

pick10_long %>%
  ggplot(aes(winning_numbers)) +
  geom_histogram(
    bins = 20,
    fill = "#3182BD",
    color = "white"
  ) +
  labs(
    title = "Distribution of Winning Numbers - pick10"
  )

#top numbers
powerball_long %>%
  count(winning_numbers) %>%
  arrange(desc(n)) %>%
  slice(1:10)

mega_long %>%
  count(winning_numbers) %>%
  arrange(desc(n)) %>%
  slice(1:10)


pick10_long %>%
  count(winning_numbers) %>%
  arrange(desc(n)) %>%
  slice(1:10)

#bottom numbers
powerball_long %>%
  count(winning_numbers) %>%
  arrange(n) %>%
  slice(1:10)

mega_long %>%
  count(winning_numbers) %>%
  arrange(n) %>%
  slice(1:10)

pick10_long %>%
  count(winning_numbers) %>%
  arrange(n) %>%
  slice(1:10)