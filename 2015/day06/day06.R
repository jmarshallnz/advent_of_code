library(tidyverse)

input <- readLines('2015/day06/input.txt')
actions <- tibble(input=input) |>
  extract(input, into=c('action', 'x1', 'y1', 'x2', 'y2'), regex="(.*) ([0-9]+),([0-9]+) through ([0-9]+),([0-9]+)", convert=TRUE) |>
  mutate(across(x1:y2, \(x) x+1)) |>
  rowwise() |> group_split() |> map(as.list)

lights <- matrix(FALSE, nrow=1000, ncol=1000)
for (a in actions) {
  if (a$action == "turn on") {
    lights[a$x1:a$x2, a$y1:a$y2] <- TRUE
  } else if (a$action == "turn off") {
    lights[a$x1:a$x2, a$y1:a$y2] <- FALSE
  } else if (a$action == "toggle") {
    lights[a$x1:a$x2, a$y1:a$y2] <- !lights[a$x1:a$x2, a$y1:a$y2]
  }
}
sum(lights)

# part 2
lights <- matrix(0, nrow=1000, ncol=1000)
for (a in actions) {
  if (a$action == "turn on") {
    lights[a$x1:a$x2, a$y1:a$y2] <- lights[a$x1:a$x2, a$y1:a$y2] + 1
  } else if (a$action == "turn off") {
    lights[a$x1:a$x2, a$y1:a$y2] <- pmax(lights[a$x1:a$x2, a$y1:a$y2]-1, 0)
  } else if (a$action == "toggle") {
    lights[a$x1:a$x2, a$y1:a$y2] <- lights[a$x1:a$x2, a$y1:a$y2] + 2
  }
}
sum(lights)
