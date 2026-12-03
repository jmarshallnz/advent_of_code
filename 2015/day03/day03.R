library(tidyverse)
library(collections)

input <- readLines('2015/day03/input.txt') |>
  str_split('') |> unlist()

#input <- '^v^v^v^v^v' |> str_split('') |> unlist()
#input <- '^>v<' |> str_split('') |> unlist()

dirs <- list('>' = c(1, 0), '<' = c(-1, 0), 'v' = c(0, 1), '^' = c(0, -1))
pos <- c(0, 0)

pos_list <- dict()
pos_list$set(pos, 1)
for (s in input) {
  pos <- pos + dirs[[s]]
  pos_list$set(pos, pos_list$get(pos, default=0) + 1)
}
pos_list$size()

# Part 2: RoboSanta does every second
santas <- list(input[c(TRUE, FALSE)], input[c(FALSE, TRUE)])

pos_list <- dict()
for (i in 1:length(santas)) {
  pos <- c(0, 0)
  pos_list$set(pos, 1)
  for (s in santas[[i]]) {
    pos <- pos + dirs[[s]]
    pos_list$set(pos, pos_list$get(pos, default=0) + 1)
  }
}
pos_list$size()
