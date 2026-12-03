library(tidyverse)

input <- readLines('2015/day14/input.txt')

deer <- tibble(input = input) |>
  extract(input, into=c('reindeer', 'speed', 'fly_time', 'rest_time'),
          regex="(.*) can fly ([0-9]+) km/s for ([0-9]+) seconds, but then must rest for ([0-9]+) seconds\\.",
          convert=TRUE)

deer_loops <- deer |> mutate(loop_time = rest_time+fly_time, loop_dist = speed*fly_time) |>
  mutate(num_loops = 2503 %/% loop_time, rem_time = 2503 %% loop_time)

deer_loops |>
  mutate(total_dist = loop_dist*num_loops + pmin(rem_time, fly_time)*speed) |>
  arrange(desc(total_dist))

# part 2
# need to expand out our distances by time I guess?
speed_time <- function(speed, fly_time, rest_time, total_time = 2503) {
  num_loops = total_time %/% (fly_time+rest_time) + 1
  data.frame(time=1:total_time,
             speed=rep(c(rep(speed, fly_time), rep(0, rest_time)), times=num_loops+1)[1:total_time])
}

deer_loops |>
  mutate(speed_time = pmap(list(speed, fly_time, rest_time), speed_time)) |>
  select(-speed) |>
  unnest(speed_time) |>
  group_by(reindeer) |>
  mutate(distance = cumsum(speed)) |>
  group_by(time) |>
  mutate(winner = if_else(distance == max(distance), 1, 0)) |>
  group_by(reindeer) |>
  mutate(points = cumsum(winner)) |>
  ungroup() |>
  slice_max(points, n=1)

