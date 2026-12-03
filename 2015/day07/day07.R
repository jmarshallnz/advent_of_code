library(tidyverse)

part1 <- 0

input <- '123 -> x
456 -> y
x AND y -> d
x OR y -> e
x LSHIFT 2 -> f
y RSHIFT 2 -> g
NOT x -> h
NOT y -> i' |> str_split('\n') |> unlist()

input <- readLines("2015/day07/input.txt")

wires <- tibble(input=input) |>
  extract(input, into=c('left', 'op', 'right', 'to'),
          regex='([a-z0-9]*?) ?([A-Z]*) ?([a-z0-9]+) -> ([a-z]+)')

# OK, now convert from infix
expressions <- tibble(input=input) |>
  extract(input, into=c('left', 'op', 'right', 'to'),
          regex='([0-9a-z]*?) ?([A-Z]*?) ?([a-z0-9]+) -> ([a-z]+)') |>
  mutate(across(c(left, right, to), toupper)) |>
  mutate(expression = case_when(op == "NOT" ~ paste0(op, "(", right, ")"),
                          left == "" ~ right,
                          TRUE ~ paste0(op, "(", left, ",", right, ")"))) |>
  mutate(expression = paste0(to, "<-", expression))

# if part2
if (part1) {
  expressions <- expressions |>
    mutate(expression = if_else(to == "B", paste0("B <- ", part1), expression))
}

run_this <- expressions |>
  mutate(runme = map(expression, str2expression)) |>
  pull(runme)

# OK, now progressively run each expression
rm(list=setdiff(ls(), 'run_this'))

b2i <- function(b) {
  sum(2^rev(seq_along(b)-1)*b)
}

i2b <- function(i) {
  (intToBits(i)[16:1]) |> as.logical()
}

NOT <- function(x) {
  b2i(!i2b(x))
}

AND <- function(x, y) {
  b2i(i2b(x) & i2b(y))
}

OR <- function(x, y) {
  b2i(i2b(x) | i2b(y))
}

LSHIFT <- function(x, y) {
  x <- i2b(x)
  b2i(c(x[y+seq_len(length(x)-y)], rep(FALSE, y)))
}

RSHIFT <- function(x, y) {
  x <- i2b(x)
  b2i(c(rep(FALSE, y), x[seq_len(length(x)-y)]))
}

env <- environment()
env
while(sum(ls() == "A") == 0) {
  for (e in run_this) {
    tryCatch(eval(e, envir = env), error = function(e) e)
  }
  ls() |> length()
}
part1 <- A

# Part 2: B now becomes 3176
wires |> filter(to = 'b')
