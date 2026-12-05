library(tidyverse)

mult <- function(x, number) { x*number }
number <- function(x, number) { x*10 + number }
oct <- function(x) {
  sprintf('%o', x) |> as.integer()
}
div <- function(x, number) { x %/% number }
swap <- function(x, u, v) {
  # hyper inefficient splitting...
  split <- sprintf('%i', x) |> str_split('') |> unlist() |> as.integer()
  out <- split
  out[split == u] <- v
#  out[split == v] <- u
  paste0(out, collapse='') |> as.integer()
}

functions <- list(mult8 = \(x) mult(x, 8),
                  eight = \(x) number(x, 8),
                  oct = oct,
                  div2 = \(x) div(x, 2),
                  mult9 = \(x) mult(x, 9),
                  swap19 = \(x) swap(x, 1, 9),
                  swap09 = \(x) swap(x, 0, 9),
                  bksp = \(x) div(x, 10),
                  two = \(x) number(x, 2))

# ok, now just do every possibility of 3 numbers
poss <- expand_grid(b1 = names(functions),
            b2 = names(functions),
            b3 = names(functions)) |>
  pmap(c)

run <- function(funcs) {
  reduce(funcs, \(x, y) { do.call(functions[[y]], args=list(x)) }, .init=0)
}

map_int(poss, run) |>
  unique() |>
  sum()

# part 2: probably need some analysis of what each function does with each
# number and/or use memoisation?

# given a number X, do all possible functions to it to produce new numbers
# [y]. Repeat accordingly until we get a new number. If no new number, we're done
# run each function on each list of possibles to get new potential numbers,
# storing them accordingly

library(collections)

todo <- stack(items = list(0)) # todo stack
processed <- logical(10000) # lookup for processed
reachable <- logical(10000) # list of reachable numbers

while(todo$size()) {
  x <- todo$pop()
  if (processed[x+1]) {
    next # already done
  }
  cat("processing", x, "\n")
  processed[x+1] <- TRUE
  # run each of our functions on x
  y <- map_int(functions, \(f) do.call(f, args=list(x=x)))
  y <- y[y <= 9999]
  reachable[y+1] <- TRUE
  # push anything we haven't seen before to the process stack
  new <- y[!processed[y+1]]
  walk(new, todo$push)
}

sum(which(reachable)-1)
