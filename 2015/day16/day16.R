library(tidyverse)

input <- readLines('2015/day16/input.txt')

aunts <- tibble(input=input) |>
  extract(input, into=c('sue', 'prop'),
          regex="Sue ([0-9]+): (.*)", convert=TRUE) |>
  mutate(prop = str_split(prop, ', ')) |>
  unnest(prop) |>
  extract(prop, into=c('which', 'num'), regex="(.*): ([0-9]+)", convert=TRUE) |>
  add_count(sue)

# output
MFCSAM <- 'children: 3
cats: 7
samoyeds: 2
pomeranians: 3
akitas: 0
vizslas: 0
goldfish: 5
trees: 3
cars: 2
perfumes: 1' |> str_split('\n') |> unlist()
scan <- tibble(input = MFCSAM) |>
  extract(input, into=c('which', 'num'), regex="(.*): ([0-9]+)", convert=TRUE)

# OK, now just a semi join I think?
aunts |> semi_join(scan) |>
  add_count(sue) |>
  filter(n == nn)

# In particular, the cats and trees readings indicates that there are greater than that many
# (due to the unpredictable nuclear decay of cat dander and tree pollen),
# while the pomeranians and goldfish readings indicate that there are fewer
# than that many (due to the modial interaction of magnetoreluctance).
aunts |> left_join(scan, by='which') |>
  mutate(ok = case_when(which %in% c('cats', 'trees') ~ num.x > num.y,
                        which %in% c('pomeranians', 'goldfish') ~ num.x < num.y,
                        TRUE ~ num.x == num.y)) |>
  group_by(sue, n) |>
  summarise(test = sum(ok)) |>
  filter(n == test)

