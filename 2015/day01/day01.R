library(tidyverse)

input <- readLines('2015/day01/input.txt') |>
  str_split('') |> unlist()

tibble(input=input) |>
  mutate(count = ifelse(input == '(', 1, -1)) |>
  summarise(sum(count))

tibble(input=input) |>
  mutate(count = ifelse(input == '(', 1, -1)) |>
  mutate(floor = cumsum(count)) |>
  tibble::rowid_to_column() |>
  filter(floor == -1)
  summarise(sum(count))
