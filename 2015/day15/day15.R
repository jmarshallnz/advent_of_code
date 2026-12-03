library(tidyverse)

input <- readLines('2015/day15/input.txt')

ingredients <- tibble(input = input) |>
  extract(input, into=c('ingredient', 'capacity', 'durability', 'flavour', 'texture', 'calories'),
          regex="(.*): capacity ([-0-9]+), durability ([-0-9]+), flavor ([-0-9]+), texture ([-0-9]+), calories ([-0-9]+)",
          convert=TRUE) |>
  tibble::column_to_rownames('ingredient') |>
  as.matrix()

# how many combos are there?
# I guess x1 can be 0..100
# x2 can be 0:(100-x1)
# x3 can be 0:(100-(x1+x2))

# so something like 33^3, definitely brute-forceable.
cookie_score <- function(x) {
  # multiply by x (quantities)
  totals <- x %*% ingredients
  score <- prod(pmax(totals[-5], 0))
  return(score)
}

xsimplex(4, 100, fun=cookie_score) |>
  max()

# Part 2: we now want exactly 500 calories per cookie
# check calories
cookie_score2 <- function(x) {
  # multiply by x (quantities)
  totals <- x %*% ingredients
  score <- prod(pmax(totals[-5], 0))
  cal <- totals[5] == 500
  return(score*cal)
}

xsimplex(4, 100, fun=cookie_score2) |>
  max()
