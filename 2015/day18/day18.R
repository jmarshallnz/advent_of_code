library(tidyverse)

input <- readLines('2015/day18/input.txt') |>
  str_split_fixed('', n=Inf) |>
  apply(2, \(x) x == "#")

update_lights <- function(exp_input) {
  # iterate across the grid adding stuff up. Technically this is a convolution
  nr <- nrow(exp_input)-2
  nc <- ncol(exp_input)-2
  nb <- matrix(0, nrow=nr, ncol=nc)
  for (k in -1:1) {
    for (l in -1:1) {
      if (k != 0 || l != 0) {
        nb = nb + exp_input[1+seq_len(nr) + k,
                            1+seq_len(nc) + l]
      }
    }
  }
  # A light which is on stays on when 2 or 3 neighbors are on, and turns off otherwise.
  # A light which is off turns on if exactly 3 neighbors are on, and stays off otherwise.
  on_still_on <- exp_input[1+seq_len(nr),
                           1+seq_len(nc)] & (nb == 2 | nb == 3)
  off_now_on  <- !exp_input[1+seq_len(nr),
                           1+seq_len(nc)] & nb == 3
  out <- matrix(FALSE, nrow=nrow(exp_input), ncol=ncol(exp_input))
  out[1+seq_len(nr), 1+seq_len(nc)] <- on_still_on | off_now_on
  return(out)
}

exp_input <- matrix(FALSE, nrow=nrow(input)+2, ncol=ncol(input)+2)
exp_input[1+seq_len(nrow(input)), 1+seq_len(ncol(input))] <- input
for (i in 1:100) {
  exp_input <- update_lights(exp_input)
}
sum(exp_input[1+seq_len(nrow(input)), 1+seq_len(ncol(input))])

# Part 2: The top corner is always on regardless
exp_input <- matrix(FALSE, nrow=nrow(input)+2, ncol=ncol(input)+2)
exp_input[1+seq_len(nrow(input)), 1+seq_len(ncol(input))] <- input
corners <- matrix(c(1,1,1,ncol(input), nrow(input), 1, nrow(input), ncol(input)), nrow=4, byrow=TRUE)+1
for (i in 1:100) {
  exp_input[corners] <- TRUE
  exp_input <- update_lights(exp_input)
}
exp_input[corners] <- TRUE
sum(exp_input[1+seq_len(nrow(input)), 1+seq_len(ncol(input))])

