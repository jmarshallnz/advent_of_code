library(tidyverse)

d <- read.table('2026/day01/input.txt', header=FALSE)

d |> count(V1) |> slice_max(order_by=n, n=3) |>
  summarise(ans = prod(V1))

d |> count(V1) |> slice_min(order_by=n, n=3) |>
  summarise(ans = prod(V1))
