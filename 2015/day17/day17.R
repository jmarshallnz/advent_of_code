library(tidyverse)

containers <- read.table('2015/day17/input.txt', header=FALSE) |>
  pull(V1)

# OK we want to find all subsets such that the sum is 150.
# now, this is generally a very large problem?

# basically each container can either be in or out, so we have 2^20
# possibilities. Actually, that's fine?
#library(sets)

#all_possible <- sets::set_power(1:20) |>
#  as.list()

# Seems this package is way too slow for what we want (it should be fast!)
poss <- seq_len(2^length(containers)-1) |>
  map(\(x) (intToBits(x) |> as.logical())[seq_along(containers)])

poss |> map_lgl(\(x) sum(containers[x]) == 150) |>
  sum()

# Part 2: find the containers that match
wch_do_the_trick <- poss |> map_lgl(\(x) sum(containers[x]) == 150) |>
  which()

container_num <- poss[wch_do_the_trick] |> map_int(sum)

# find how many there are
sum(container_num == min(container_num))
