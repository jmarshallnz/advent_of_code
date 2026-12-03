library(tidyverse)

input <- readLines('2015/day23/input.txt')

program <- tibble(input = input) |>
  extract(input, into=c('instruction', 'register', 'offset'),
          regex = "([a-z]+) ?([a:b]?),? ?([0-9+-]*)",
          convert=TRUE) |>
  print(n=50)

# OK, now execute our program
state <- list(line = 1, a = 0, b = 0)

run <- function(state) {
  # grab our line
  line <- program[state$line,]
  if (line$instruction == "hlf") {
    # hlf r sets register r to half its current value, then continues with the next instruction.
    state[[line$register]] <- state[[line$register]] %/% 2
    state$line <- state$line + 1
  } else if (line$instruction == "tpl") {
    # tpl r sets register r to triple its current value, then continues with the next instruction.
    state[[line$register]] <- state[[line$register]] * 3
    state$line <- state$line + 1
  } else if (line$instruction == "inc") {
    #inc r increments register r, adding 1 to it, then continues with the next instruction.
    state[[line$register]] <- state[[line$register]] + 1
    state$line <- state$line + 1
  } else if (line$instruction == "jmp") {
    # jmp offset is a jump; it continues with the instruction offset away relative to itself.
    state$line <- state$line + line$offset
  } else if (line$instruction == "jie") {
    #jie r, offset is like jmp, but only jumps if register r is even ("jump if even").
    if (state[[line$register]] %% 2 == 0) {
      state$line <- state$line + line$offset
    } else {
      state$line <- state$line + 1
    }
  } else if (line$instruction == "jio") {
    # jio r, offset is like jmp, but only jumps if register r is 1 ("jump if one", not odd).
    if (state[[line$register]] == 1) {
      state$line <- state$line + line$offset
    } else {
      state$line <- state$line + 1
    }
  }
  return(state)
}

curr <- state
for (i in 1:10000) {
  curr <- run(curr)
  if (curr$line > nrow(program)) {
    break
  }
}

# Part 2: Now a starts at 1. I wonder if it's going to take a very, very long time?
curr <- state; curr$a = 1
for (i in 1:10000) {
  curr <- run(curr)
  if (curr$line > nrow(program)) {
    break
  }
}
# weird, TOO EASY!
