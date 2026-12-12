library(tidyverse)
options(digits = 22,
        pillar.max_dec_width = 22)

in_raw <- 'acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359' |> str_split('\n') |> unlist()

in_raw <- readLines('2026/day11/input.txt')

input <- in_raw |>
  str_split(' if ') |>
  map(enframe) |>
  bind_rows(.id='operation') |>
  mutate(name = if_else(name == 1, 'command', 'condition')) |>
  mutate(operation = as.integer(operation)) |>
  pivot_wider(names_from=name, values_from=value) |>
  group_split(operation)

eval_command <- function(acc, cmd) {
  if (!is.na(cmd$condition)) {
    cond <- str2expression(cmd$condition)
    ans <- eval(cond)
    cat('evaluating', cmd$condition, "with", acc, "got", ans, "\n")
    if (!ans) {
      return(acc)
    }
  }
  cat('evaluating', cmd$command, "with", acc)
  expr <- str2expression(cmd$command)
  eval(expr)
  cat(" got", acc, "\n")
  return(acc)
}

reduce(input, eval_command, .init=2026)

# classic part 2: invert this "function" across the integers
invert_command <- function(cmd) {
  # there's two forms: acc = acc + (digit) or acc = (digit) - acc
  cmd |> extract(command, into="add", regex='acc = acc \\+ ([-0-9]+)', remove=FALSE, convert=TRUE) |>
    extract(command, into="negate", regex='acc = ([-0-9]+) - acc', convert=TRUE, remove=FALSE) |>
    mutate(inverse = if_else(is.na(negate), paste0('acc = acc + ', -add), command)) |>
    select(operation, inverse, condition)
}

inverses <- map(input, invert_command) |> rev()

# ok, it blows up pretty fast, so we're going to need to store _ranges_ of values
# instead of the values themselves, and instead of just evaluating everything we're
# gonna have to invert the ranges ourselves.... FUN!

accumulate(inverses[1:60], eval_inverse_list, .init=2026) |>
  map(sort) |> map(diff) |> map(unique)

# it *looks* like we always have just a single range. We might not though (the
# first example didn't, right?)

# so we should support ranges and each range may invert into separate ranges.

eval_inverse_range <- function(r, inv) {
  # applying inverse function to the range r_min:r_max (inclusive)
  acc <- r; eval(str2expression(inv$inverse)); in_r <- sort(acc);
  # OK, see if we need to accept just a portion of this (previous) range
  # along with some of our existing range.
  if (!is.na(inv$condition)) {
    # do something?
    intersect_range <- function(r, lt, limit) {
      if (lt) { # less than: check
        if (r[2] < limit) { # whole range is good
          return(r)
        } else if (r[1] < limit) { # partial range
          return(c(r[1], limit-1))
        }
      } else { # greater than
        if (r[1] > limit) { # whole range is good
          return(r)
        } else if (r[2] > limit) { # partial range
          return(c(limit+1, r[2]))
        }
      }
    }
    # the set of values coming out of the command as r
    # are the portion of in_r that satisfy the condition,
    # plus the portion of r that don't satisfy the condition
    # so decode the condition and operate on the range
    lt <- str_detect(inv$condition, "<") # less than
    limit <- str_extract(inv$condition, "([-0-9]+)") |> as.numeric()
    in_ranges <- rbind(intersect_range(in_r, lt, limit),
                       intersect_range(r, !lt, if_else(lt, limit-1, limit+1)))
    return(in_ranges)
  }
  # no condition, so range just gets returned as-is
  return(in_r)
}

eval_inverse_range(r=c(2026,2026), inverses[[1]])

union_sequences <- function(seq) {
  # long-form, with close expanded by 1 (so we get overlaps)
  red_seq <- seq |> as.data.frame() |> set_names(nm=c('open', 'close')) |>
    mutate(close = close + 1) |>
    tibble::rowid_to_column('id') |>
    pivot_longer(-id) |>
    arrange(value, desc(name)) |> # open before close
    mutate(open_close = if_else(name == 'open', 1, -1)) |>
    mutate(is_open = cumsum(open_close) > 0) |>
    mutate(changed = is_open != lag(is_open, default = FALSE)) |>
    filter(changed) |>
    select(id, name, value)
  cbind(red_seq |> filter(name == 'open') |> select(value),
        red_seq |> filter(name == 'close') |> mutate(value = value-1) |> select(value)) |>
    as.matrix()
}

eval_inverse_range_list <- function(x, inv) {
#  cat("at command", inv$operation, "options are", length(x), "\n")
  cat("up to id=", inv$operation, "\n")
  lst <- map(seq_len(nrow(x)), \(r) eval_inverse_range(x[r,], inv))

  # simplify the nswer
  ans <- do.call(rbind, lst) |>
    union_sequences()
  return(ans)
}

start <- matrix(2026, nrow=1, ncol=2)
ans <- reduce(inverses, eval_inverse_range_list, .init=start)
sum(apply(ans, 1, diff) + 1)
