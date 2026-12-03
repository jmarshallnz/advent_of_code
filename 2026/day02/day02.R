library(tidyverse)

program <- readLines('2026/day02/input.txt') |>
  str_split_fixed("", n=Inf) |>
  as.vector()

# OK, now robot starts at red. We need to accumulate the moves
indices <- 'roygbv' |> str_split_fixed('', n=6) |> as.vector() |> enframe(value = 'colour', name='index')

lut <- cross_join(indices, indices) |>
  mutate(d = (index.y - index.x) %% 6) |>
  mutate(d = if_else(d == 0, 6, d)) |>
  select(-index.x, -index.y) |>
  pivot_wider(names_from=colour.y, values_from=d) |>
  column_to_rownames('colour.x') |>
  as.matrix()

dist <- function(cur, nex) {
  cur + lut[(cur %% 6) + 1, nex]
}

reduce(program, dist, .init=0)

# Part 2: rearrange the program for optimal length. Seems the 'easy' idea here is to just sort
# so that all the r's are first, then all the v's (5 then 6) then all the b's etc.

rearranged <- data.frame(colour = program) |>
  left_join(indices, by=join_by(colour)) |>
  mutate(order = if_else(index == 1, 7, index)) |>  # r first
  arrange(desc(order)) |>
  pull(colour)

reduce(rearranged, dist, .init=0) # 5407


# the 'maths' way of doing this is just to add them up instead, noting that you get
# n-1 moves of 6 plus the first move. We could just hardcode the first move to each
# new colour, or alternatively arrange things as above and use our lut
data.frame(colour = program) |>
  count(colour) |>
  left_join(indices) |>
  mutate(order = if_else(index == 1, 7, index)) |>  # r first
  arrange(desc(order)) |>
  mutate(jump = lut[cbind(lag(colour, default='r'), colour)]) |>
  summarise(moves = sum((n-1)*6 + jump))

