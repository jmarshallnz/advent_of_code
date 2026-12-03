library(tidyverse)

input <- '1321131112' |> str_split('') |> unlist() |> as.integer()

# need to COUNT the number in sequence: rle
play_round <- function(input) {
  r <- rle(input)
  # interleave the length and values
  t(matrix(c(r$lengths, r$values), ncol=2)) |> as.integer()
}

start <- input
for (i in 1:40) {
  start <- play_round(start)
}

# Part 2: 50 times. My guess is another 10 times hits the bounds of reality ;)

# Really we need to know how things actually transition here?

for (i in 1:10) {
  cat("up to i", i, 'length=', length(i), '\n')
  start <- play_round(start)
}
