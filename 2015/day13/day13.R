library(tidyverse)

input <- readLines('2015/day13/input.txt')

gains <- tibble(input = input) |>
  extract(input, into=c('from', 'from_dir', 'from_amt', 'to'),
          regex="(.*) would (lose|gain) ([0-9]+) happiness units by sitting next to (.*)\\.",
          convert=TRUE) |>
  mutate(amount = if_else(from_dir == "lose", -from_amt, from_amt)) |>
  select(from, to, amount)

people <- gains |> pull(from) |> unique()

costs <- matrix(0, nrow=length(people), ncol=length(people), dimnames = list(people, people))
costs[gains |> select(from, to) |> as.matrix()] <- gains |> pull(amount)
costs[gains |> select(to, from) |> as.matrix()] <- gains |> pull(amount)
offsets <- costs + t(costs)
# generate all possible combinations of people, noting
# that we don't care what position the first one is in, so can
# be Alice. Technically we don't care about order either, so
# there'll be twice as many as we need.
library(combinat)

all_perms <- permn(people[-1]) |>
  map(\(x) c(people[1], x))

calc_happiness <- function(people, offsets) {
  happiness <- 0
  for (i in seq_len(length(people)-1)) {
    happiness <- happiness + offsets[people[i], people[i+1]]
  }
  happiness <- happiness + offsets[people[length(people)], people[1]]
  return(happiness)
}

all_perms |>
  map_int(\(x) calc_happiness(x, offsets)) |>
  max()

# part 2: add in me!
all_perms2 <- permn(people) |>
  map(\(x) c("me", x))

offsets2 <- rbind(me=0, cbind(me=0, offsets))

all_perms2 |>
  map_int(\(x) calc_happiness(x, offsets2)) |>
  max()
