library(tidyverse)
library(igraph)

input <- readLines('2015/day09/input.txt')
edges <- tibble(input = input) |>
  extract(input, into=c('from', 'to', 'dist'), regex="(.*) to (.*) = ([0-9]+)", convert=TRUE)

graph <- edges |> select(from, to) |>
  as.matrix() |> graph_from_edgelist(directed = FALSE) |>
  set_edge_attr(name='weight', value=edges |> pull(dist))

# need all full length paths from all pairs.

cities <- unique(c(edges$from, edges$to))

# probably need to do this directly on the nb matrix
nb <- matrix(0, nrow=length(cities), ncol=length(cities))
dimnames(nb) <- list(cities, cities)

nb[edges |> select(from, to) |> as.matrix()] <- edges |> pull(dist)
nb[edges |> select(to, from) |> as.matrix()] <- edges |> pull(dist)

# OK, now we can just iterate
tsp <- function(from, visited) {
  # otherwise, visit anyone not yet visited
#  cat('visiting', from, 'at pos', sum(visited), '\n')
  visited[from] <- TRUE
  # if we have visited everything we're done
  if (all(visited)) {
 #   cat('finished visiting\n')
    return(0)
  }
  unvisited <- names(visited)[which(!visited)]
  shortest <- Inf
  for (u in unvisited) {
    to_u <- nb[from, u] + tsp(u, visited)
    if (to_u < shortest) {
      shortest <- to_u
  #    cat('found shortest', shortest, '\n')
    }
  }
  return(shortest)
}

visited <- rep(FALSE, length(cities)) |> set_names(cities)

map_int(cities, \(x) tsp(x, visited)) |>
  min()

# OK, now we can just iterate
tsp_long <- function(from, visited) {
  # otherwise, visit anyone not yet visited
  #  cat('visiting', from, 'at pos', sum(visited), '\n')
  visited[from] <- TRUE
  # if we have visited everything we're done
  if (all(visited)) {
    #   cat('finished visiting\n')
    return(0)
  }
  unvisited <- names(visited)[which(!visited)]
  longest <- 0
  for (u in unvisited) {
    to_u <- nb[from, u] + tsp_long(u, visited)
    if (to_u > longest) {
      longest <- to_u
      #    cat('found shortest', shortest, '\n')
    }
  }
  return(longest)
}

map_int(cities, \(x) tsp_long(x, visited)) |>
  max()
