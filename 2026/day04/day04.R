library(tidyverse)

# naive method for part 1: just build up our pattern matching.
# this will only work for little ones. A longer one will be infeasible.
patterns <- readLines('2026/day04/input.txt') |>
  str_split("")

find_match <- function(pattern) {
  pattern_matches <- function(pattern, barcode) {
    rep_pattern <- rep(pattern, length(barcode))[1:length(barcode)]
    all(barcode == '?' | rep_pattern == barcode)
  }
  letters <- unique(pattern[pattern != "?"])
  # one or fewer letters can just hit that letter repeated
  if (length(letters) <= 1)
    return(1)
  # need at least a length 2 pattern, so construct them all from smallest
  # to largest
  patterns <- letters |> as.list()
  for (i in seq_len(length(pattern))) {
    # check if we've found anything
    matches <- map_lgl(patterns, \(x) pattern_matches(x, barcode = pattern))
    if (any(matches))
      return(i) # found a length i match
    # no match, so make our patterns longer
    patterns <- expand_grid(patterns, letters) |>
      pmap(c)
  }
  return(0) # error?
}

lengths <- map_int(patterns, find_match)
sum(lengths)

# part 2: haha, just a single gigantic one. the above won't work at all anymore

# instead we need to find where the letters are in different bases to find
# a common modulo such that all letter positions are unique to a letter

barcode <- reduce(patterns, c)

match_barcode <- function(requirements, length) {

  # for a given length, wrap the positions to modulo that length
  wrapped_req <- map(requirements, \(x) unique((x-1) %% length + 1))

  # check if it is unique: it's unique if the intersection of positions
  # between letters is empty
  check_intersect <- function(x, y) {
    out <- union(x, y)
    if (length(intersect(x, y)) > 0) # not empty, break
      return(done(integer()))
    return(out)
  }
  out <- reduce(wrapped_req, check_intersect)
  return(length(out) > 0)
}

# find the positions of each unique letter
letters <- barcode[barcode != "?"] |> unique()

requirements <- letters |>
  set_names() |>
  map(function(x) which(barcode == x))

# mayaswell just run for all of them - it's fast enough
map_lgl(seq_along(barcode), \(x) match_barcode(requirements, length=x)) |>
  which() |>
  min()
