library(tidyverse)
library(igraph)

# if we view the grid as a graph, then we could identify corners (only connected
# to two other lights) and find the minimal path between them. Half way along
# that path is the middle of the edge.

# could just "walk" the two paths directly from 3 connected node to 3 connected
# node. Once we've found the 'middle' of each side, find the minimal path between
# them and half way along we're done.

# alternatively could 'walk' a diagonal: From any corner, find the adjacent
# nodes. Find their neighbours and find the one that's common. Walk there.
# Repeat, ignoring the nodes you've already been to.

# Or, the middle is the light that is same distance away from all four corners?
# So find (shortest) distances between corners and non-corners. Which one has
# identical distances?

input <- readLines('2026/day06/input.txt')
input <- '7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3' |> str_split("\n") |> unlist()

edges <- tibble(input=input) |>
  extract(input, into=c("from", "tolist"), regex="(.*)-(.*)", convert=TRUE) |>
  mutate(to = str_split(tolist, ","), .keep='unused') |>
  unnest(to) |> mutate(to = as.integer(to))

graph <- edges |> select(from, to) |>
  as.matrix() |> graph_from_edgelist(directed = FALSE)

corners <- V(graph)[degree(graph) == 2]
internal <- V(graph)[degree(graph) == 4]
dist <- distances(graph, v=corners, to = internal)
dist_to_corner <- apply(dist, 2, \(x) unique(x) |> length())
middle <- internal[dist_to_corner == 1] |> as.integer()

# OK, now find the coordinates of a particular light.
# we can do this by triangulating I think? We have three known light coordinates
# and assuming they're not co-linear we can just use the distances
d <- tribble(~light, ~x, ~y,
             1, 47, 30,
             2, 29, 59,
             3, 56, 35) |>
  cross_join(tibble(corner = c(corners |> as.integer(), middle))) |>
  mutate(dist = map2_int(light, corner, \(x, y) distances(graph, v=x, to=y) |> as.vector()))

# OK, now we're triangulating using the manhattan distance to three points
# so if (x,y) is the location of 2026 we can solve:

# abs(x - d$y) + abs(y - d$y) = d

# how to do that efficiently? I guess use light 2 which has the smallest distance?
closest <- d |>
  group_by(light, corner) |>
  mutate(pos_x = list(seq(x-dist,x+dist)), pos_y = list(seq(y-dist, y+dist))) |>
  ungroup() |>
  select(pos_x, pos_y) |>
  unnest(cols = everything())

possibles <- expand_grid(!!!closest) |> cross_join(d) |>
  filter(abs(pos_x-x) + abs(pos_y-y) == dist) |>
  select(pos_x, pos_y)

# ok, join to d now?
foo <- possibles |> cross_join(d) |>
  mutate(dx = abs(pos_x-x), dy=abs(pos_y-y)) |>
  mutate(d = dx+dy) |>
  filter(d == dist) |>
  group_by(corner, pos_x, pos_y) |>
  summarise(n = n_distinct(light)) |>
  filter(n==3) |>
  ungroup()

# OK, now find the square within this region?

# fun!
ggplot(foo) + aes(x=pos_x, y=pos_y, col=as_factor(corner)) + geom_point() +
  geom_point(data=d, aes(x=x, y=y), col='red')

# righto, use the middle to find the actual corner locations (and middle I guess?)
mid <- foo |> filter(corner == middle)
tr_bl  <- foo |> filter(corner %in% c(55, 252))

corner_locs <- tr_bl |> cross_join(mid |> slice(1) |> select(x=pos_x, y=pos_y)) |>
  mutate(d = (pos_x - x)^2 + (pos_y - y)^2) |>
  group_by(corner) |>
  slice_min(d) |>
  select(corner, pos_x, pos_y) |> ungroup()

ggplot(foo) + aes(x=pos_x, y=pos_y, col=as_factor(corner)) + geom_point() +
  geom_point(data=d, aes(x=x, y=y), col='red') +
  geom_point(data=corner_locs, size=4)

# OK, now repeat the same exercise adding in the corners to the triangulation
d <- tribble(~light, ~x, ~y,
             1, 47, 30,
             2, 29, 59,
             3, 56, 35) |>
  bind_rows(corner_locs |> select(light=corner, x=pos_x, y=pos_y)) |>
  mutate(dist = distances(graph, v=light, to=2026) |> as.vector())

closest <- d |>
  group_by(light) |>
  mutate(pos_x = list(seq(x-dist,x+dist)), pos_y = list(seq(y-dist, y+dist))) |>
  ungroup() |>
  select(pos_x, pos_y) |>
  unnest(cols = everything())

possibles <- expand_grid(!!!closest) |> cross_join(d) |>
  filter(abs(pos_x-x) + abs(pos_y-y) == dist) |>
  select(pos_x, pos_y)

# ok, join to d now?
foo <- possibles |> cross_join(d) |>
  mutate(dx = abs(pos_x-x), dy=abs(pos_y-y)) |>
  mutate(d = dx+dy) |>
  filter(d == dist) |>
  group_by(pos_x, pos_y) |>
  summarise(n = n_distinct(light)) |>
  filter(n==5) |>
  ungroup()
