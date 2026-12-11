library(tidyverse)

input <- "..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
.........." |> str_split("\n") |> unlist() |>
  str_split_fixed('', n=Inf)
input <- readLines('2026/day09/input.txt') |>
  str_split_fixed('', n=Inf)

# expand
map <- matrix('#', nrow=nrow(input) + 2, ncol=ncol(input) + 2)
map[1+seq_len(nrow(input)), 1+seq_len(ncol(input))] <- input

# ok, now we have positive constraints (e.g. left/right contain a trace -> need a horizontal)
# and negative constraints (left/up contain something but neither are a trace -> need corner)

pos_J <- list(list(drow = 0,  dcol = -1, allowed = c('F', '-', 'L')),
              list(drow = -1, dcol = 0,  allowed = c('F', '7', '|')),
              list(drow = 0,  dcol = 1,  allowed = c('#', 'F', '|', 'L')),
              list(drow = 1,  dcol = 0,  allowed = c('#', 'F', '7', '-')))
pos_7 <- list(list(drow = 0,  dcol = -1, allowed = c('F', '-', 'L')),
              list(drow = 1,  dcol = 0,  allowed = c('J', 'L', '|')),
              list(drow = 0,  dcol = 1,  allowed = c('#', 'F', '|', 'L')),
              list(drow = -1, dcol = 0,  allowed = c('#', 'L', 'J', '-')))
pos_F <- list(list(drow = 0,  dcol = 1,  allowed = c('J', '-', '7')),
              list(drow = 1,  dcol = 0,  allowed = c('J', 'L', '|')),
              list(drow = 0,  dcol = -1, allowed = c('#', 'J', '|', '7')),
              list(drow = -1, dcol = 0,  allowed = c('#', 'L', '-', 'J')))
pos_L <- list(list(drow = 0,  dcol = 1,  allowed = c('J', '-', '7')),
              list(drow = -1, dcol = 0,  allowed = c('F', '7', '|')),
              list(drow = 0,  dcol = -1, allowed = c('#', 'J', '|', '7')),
              list(drow = 1,  dcol = 0,  allowed = c('#', 'F', '-', '7')))

pos_dash <- list(list(drow = 0,  dcol = -1, allowed = c('F', '-', 'L')),
                 list(drow = 0,  dcol = 1,  allowed = c('7', 'J', '-')),
                 list(drow = -1, dcol = 0,  allowed = c('#', 'J', '-', 'L')),
                 list(drow = 1,  dcol = 0,  allowed = c('#', 'F', '-', '7')))
pos_pipe <- list(list(drow = -1, dcol = 0,  allowed = c('F', '|', '7')),
                 list(drow = 1,  dcol = 0,  allowed = c('J', '|', 'L')),
                 list(drow = 0,  dcol = -1, allowed = c('#', '7', '|', 'J')),
                 list(drow = 0,  dcol = 1,  allowed = c('#', 'F', '|', 'L')))

pos <- list('J' = pos_J, '7' = pos_7, 'F' = pos_F, 'L' = pos_L, '-' = pos_dash, '|' = pos_pipe)

fill_grid <- function(map) {
  while(TRUE) {
    prev_map <- map

    # negative constraints: no other part can fit there
    fillable <- map[1 + seq_len(nrow(input)),
                    1 + seq_len(ncol(input))] == "."
    fill_options <- array(FALSE, dim=c(nrow(input), ncol(input), length(pos)), dimnames=list(row = NULL, col = NULL, wch = names(pos)))
    for (fill in names(pos)) {
      # check whether we can fill with this fill type, considering '.' as a wildcard
      can_fill <- fillable
      for (cond in pos[[fill]]) {
        entries <- map[1 + cond$drow + seq_len(nrow(input)),
                       1 + cond$dcol + seq_len(ncol(input))]
        can_fill = can_fill & (entries %in% c(cond$allowed, '.'))
      }
      fill_options[,,fill] <- can_fill
    }
    # anything with a unique fill option can be filled
    fill_this <- apply(fill_options, 1:2, sum) == 1
    for (fill in names(pos)) {
      map[1 + seq_len(nrow(input)),
          1 + seq_len(ncol(input))][fill_this & fill_options[,,fill]] <- fill
    }

    # positive constraints
    for (fill in names(pos)) {
      # only fill if empty
      fillable <- map[1 + seq_len(nrow(input)),
                      1 + seq_len(ncol(input))] == "."
      # fill if we match an allowed condition on BOTH requirements (just first two conditions)
      for (cond in pos[[fill]][1:2]) {
        fillable = fillable & (map[1 + cond$drow + seq_len(nrow(input)),
             1 + cond$dcol + seq_len(ncol(input))] %in% cond$allowed)
      }
      # fill
      map[1 + seq_len(nrow(input)),
          1 + seq_len(ncol(input))][fillable] <- fill
    }
    if (all(map == prev_map))
      break # done!
  }
  return(map)
}

check_map <- function(map) {
  # check if all entries are OK in our map
  for (entry in names(pos)) {
    # find our entries
    locations <- map[1 + seq_len(nrow(input)),
                     1 + seq_len(ncol(input))] == entry
    # ok, check our conditions are satisfied
    satisfied <- locations;
    for (cond in pos[[entry]][1:2]) {
      questionable <- locations & !map[1 + cond$drow + seq_len(nrow(input)),
                                       1 + cond$dcol + seq_len(ncol(input))] %in% c(cond$allowed, '.')
      if (any(questionable))
        return(FALSE)
    }
  }
  return(TRUE)
}

complete <- fill_grid(map)

print_time <- function(complete) {
  costs <- tribble(~token, ~price,
                   '|', 2,
                   '-', 3,
                   'F', 5,
                   '7', 7,
                   'L', 11,
                   'J', 13)
  long_map <- complete |> as.data.frame() |>
    tibble::rowid_to_column('row') |>
    pivot_longer(-row, names_to='col', values_to='token') |>
    extract(col, into='col', regex="V([0-9]+)", convert=TRUE)
  long_map |> left_join(costs) |>
    mutate(cost = (1 + row-1 + (col-1)*1000)*price) |>
    summarise(total = sum(cost, na.rm=TRUE)) |>
    pull(total)
}

print_time(
  complete[1 + seq_len(nrow(input)), 1 + seq_len(ncol(input))]
)

# Part 2: We now need to finish things off so we have a single closed loop.

# Idea:

# 1. Find constrained cells: Cells with few candidates.
# 2. For each candidate:
#  a. Fill grid from candidate
#  b. Check for loops involving candidate. Use loop length vs number of non-'#' cells.
# 3. If only one candidate results in a loop, move on.


has_short_loop <- function(map, row, col) { # always clockwise around loop

  # right, run around from one neighbour to the S, counting our length
  moves <- tribble(~letter, ~direction, ~nd,
                   'L', 'D', 'R',
                   'L', 'L', 'U',
                   'F', 'U', 'R',
                   'F', 'L', 'D',
                   '7', 'R', 'D',
                   '7', 'U', 'L',
                   'J', 'D', 'L',
                   'J', 'R', 'U',
                   '-', 'R', 'R',
                   '-', 'L', 'L',
                   '|', 'U', 'U',
                   '|', 'D', 'D')

  moves <- moves |> pivot_wider(names_from='direction', values_from='nd') |>
    tibble::column_to_rownames('letter') |>
    as.matrix()

  dpos <- list('D' = c(1, 0), 'U' = c(-1, 0), 'L' = c(0, -1), 'R' = c(0, 1))

  initial_dir <- list('L' = 'L',
                      'F' = 'U',
                      '7' = 'R',
                      'J' = 'D',
                      '-' = 'R',
                      '|' = 'U')

  # ok, now traverse
  pos <- cbind(row, col)
  dir <- initial_dir[[map[pos+1]]]

  # check if this map has a short loop by following the path from row/col around
  long_len <- sum(map != '#') # length of a full loop
  p <- pos
  loop_len <- 0
  while (TRUE) {
    # make a move
 #   cat("current position:", p, "map is", map[p+1], ", dir is", dir, "\n")
    dir <- moves[map[p+1], dir]
#    cat("move is", dir, "to dpos", dpos[[dir]], "\n")
    p   <- p + dpos[[dir]]
    loop_len <- loop_len + 1
    if (map[p+1] == '.') {
      return(FALSE) # off the end of the path
    }
    if (all(p == pos)) { # completed a loop
      return(loop_len < long_len)
    }
  }
  return(FALSE) # full length??
}

# 1. Find constrained cells
cur <- fill_grid(map)

while(TRUE) {
  made_change <- FALSE
# find constrained cells
  fillable <- cur[1 + seq_len(nrow(input)),
                  1 + seq_len(ncol(input))] == "."
  fill_options <- array(FALSE, dim=c(nrow(input), ncol(input), length(pos)), dimnames=list(row = NULL, col = NULL, wch = names(pos)))
  for (fill in names(pos)) {
    # check whether we can fill with this fill type, considering '.' as a wildcard
    can_fill <- fillable
    for (cond in pos[[fill]]) {
      entries <- cur[1 + cond$drow + seq_len(nrow(input)),
                     1 + cond$dcol + seq_len(ncol(input))]
      can_fill = can_fill & (entries %in% c(cond$allowed, '.'))
    }
    fill_options[,,fill] <- can_fill
  }
  # anything with a unique fill option can be filled
  fill_this <- apply(fill_options, 1:2, sum)
  fill_this[fill_this == 0] <- Inf
  wch <- arrayInd(which(fill_this == min(fill_this)), .dim=dim(fill_this))

  cat("Have ", nrow(wch), "options with", min(fill_this), "candidates\n")
  # iterate over these candidates, and find any where we have a single fill
  for (i in seq_len(nrow(wch))) {
    row <- wch[i,1]; col <- wch[i,2]
    options <- names(which(fill_options[row, col,]))
    work <- list()
    # try these in turn
    for (option in options) {
      attempt <- cur
      attempt[1+row, 1+col] <- option
      attempt <- fill_grid(attempt)
      # count loops
      if (check_map(attempt) && !has_short_loop(attempt, row, col)) {
        work <- c(work, option)
      }
    }
    if (length(work) == 1) { # only one option, fill it in
      cur[1+row, 1+col] <- unlist(work)
      cur <- fill_grid(cur)
      made_change <- TRUE
      break # only one change as our list will be invalidated
    }
  }
  if (!made_change)
    break
}

sum(cur == '.')
print_time(cur[1 + seq_len(nrow(input)), 1 + seq_len(ncol(input))])
