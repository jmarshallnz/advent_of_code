library(tidyverse)
library(collections)

input <- readLines('2026/day10/input.txt')
maps <- tibble(input=input) |>
  mutate(map = cumsum(input == "")+1) |>
  filter(input != "") |>
  group_split(map) |>
  map(pluck('input')) |>
  map(\(x) str_split_fixed(x, '', n=Inf))

# OK, now deal with them one by one
map <- maps[[1]]


# iterate over our robots

robot <- robots[1,,drop=FALSE]

dist_to_safety <- function(map, robot) {

  visited <- matrix(FALSE, nrow(map), ncol(map))
  q <- queue(list(list(pos=robot, dist=0)))
  visited[robot] <- TRUE

  offs <- matrix(c(1,0,-1,0,0,1,0,-1), nrow=4, ncol=2, byrow=TRUE)
  while(q$size()) {
    cur <- q$pop()
#    cat("at", cur$pos, "we have ", map[cur$pos], "\n")
    if (map[cur$pos] == "S") { # done!
      return(cur$dist)
    }
    # find neighbours
    nb <- matrix(1, nrow=4, ncol=1) %*% cur$pos + offs
    nbs <- nb[map[nb] != "#",,drop=FALSE]
    for (i in seq_len(nrow(nbs))) {
      if (!visited[nbs[i,,drop=FALSE]]) { # add to our queue
        q$push(list(pos=nbs[i,,drop=FALSE], dist=cur$dist+1))
        visited[nbs[i,,drop=FALSE]] <- TRUE
      }
    }
  }
  return(Inf) # error
}

dist_to_safety(map, robot)

dist_for_map <- function(map) {
  # do a BFS from each @ to each S
  robots <- which(map == "@", arr.ind=TRUE)
  map_int(seq_len(nrow(robots)), \(x) dist_to_safety(map, robot=robots[x,,drop=FALSE])) |>
    sum()
}

# part 1:
map_int(maps, dist_for_map) |>
  prod()

# part 2: broadcast mode: all robots must move the same way.
# this is still a 'shortest path' problem, but the nodes are
# now the combined robot positions. Our visited matrix is
# thus the combined map size duplicated by robot id.
# it doesn't seem much more difficult though? Presumably
# number of nodes has just increased by number of robots??
# hmm...


dist_to_safety2 <- function(map, robots, safety) {

  # visited is a hashmap indexed by matrix
  visited <- dict()
  q <- priority_queue(list(list(pos=robots, dist=0)))
#  q <- queue(list(list(pos=robots, dist=0)))
  visited$set(robots, TRUE)
  max_safety <- sum(abs(robots-safety))

  offs <- list(c(1,0), c(-1,0), c(0,1), c(0,-1)) |>
    map(\(x) matrix(x, nrow=1))
  max_dist <- 1
  while(q$size()) {
    cur <- q$pop()
##    cat("at", cur$pos, "we have ", map[cur$pos], "\n")
    if (all(map[cur$pos] == "S")) { # done!
      return(cur$dist)
    }
    # find neighbours in sequence
    for (move in offs) {
      # move all robots by this
      nb <- cur$pos + matrix(1, nrow=nrow(robots)) %*% move
      # if we hit a wall, move back
      can_move <- map[nb] != "#"
      nb[!can_move,] <- cur$pos[!can_move,]
      # ok, now add this 'new' location as a possible
      if (!visited$has(nb)) {
        # haven't visited, so add to possible_moves
        priority <- sum(abs(nb-safety))/max_safety # smaller, better
        q$push(list(pos=nb, dist=cur$dist+1), priority=-((cur$dist+1)+priority))
        visited$set(nb, TRUE)
        if (cur$dist+1 > max_dist) {
          max_dist = cur$dist+1
          cat("up to distance", max_dist, "visited=", visited$size(), "\n")
#          pmap <-map
#          pmap[robots] <- "."
#          pmap[nb] <- "@"
#          print(pmap)
        }
      }
    }
    # sort the possible moves by how close they get to safety.
    # could actually use distance on the map, but for now manhattan?
#    dist_to_safety <- map_int(possible_moves, \(x) sum(abs(x-safety))) # manhattan distance
#    cat("moves have dist", dist_to_safety, "\n")
#    possible_moves <- possible_moves[order(dist_to_safety)]
  #  print(possible_moves)
    # iterate through our moves and add to queue
  }
  return(Inf) # error
}

# let's try A*?
dist_to_safety_As <- function(map, robots, safety, optim = 1) {

#  heuristic <- function(nxt) { return(0); } #Dijkstra
  heuristic <- function(nxt) { max(rowSums(abs(nxt-safety)))*optim } #Manhattan heuristic

  # frontier is a priority queue
  frontier <- priority_queue(list(robots), 0)

  # info on nodes explored so far
  cost_so_far <- dict()
  cost_so_far$set(robots, 0)

  offs <- list(c(1,0), c(-1,0), c(0,1), c(0,-1)) |>
    map(\(x) matrix(x, nrow=1))

  max_cost <- 0
  while (frontier$size()) {
    # remove the top priority item from open
    cur <- frontier$pop()

    if (all(map[cur] == "S"))
      return(cost_so_far$get(cur))

    # find our neighbours
    for (move in offs) {
      # move all robots by this move
      nxt <- cur + matrix(1, nrow=nrow(robots)) %*% move
      # if we hit a wall, move back
      can_move <- map[nxt] != "#"
      nxt[!can_move,] <- cur[!can_move,]
      # OK, now compute the new cost
      new_cost <- cost_so_far$get(cur) + 1
      if (!cost_so_far$has(nxt) || new_cost < cost_so_far$get(nxt)) {
        cost_so_far$set(nxt, new_cost)
        priority <- new_cost + heuristic(nxt)
        frontier$push(nxt, -priority)
        if (new_cost > max_cost) {
          cat("up to distance", max_cost, "visited=", cost_so_far$size(), "queue=", frontier$size(), "\n")
          max_cost = new_cost
        }
      }
    }
  }
  return(Inf) # didn't find?!?
}

robots <- which(map == "@", arr.ind=TRUE)
robots

dist_to_safety(map, robots)

# test map
map <- "###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################" |> str_split('\n') |> unlist() |> str_split_fixed('', n=Inf)
robots <- which(map == "@", arr.ind=TRUE)
dist_to_safety(map, robots)

# ok, takes ages on our first map
distmaps

dist_for_map2 <- function(map, optim=1) {
  # do a BFS from each @ to each S
  robots <- which(map == "@", arr.ind=TRUE)
  safety <- which(map == "S", arr.ind=TRUE) # assumption, these are the same order
  dist_to_safety_As(map, robots, safety, optim=optim)
}

d <- map_int(maps, \(m) dist_for_map2(m, optim=1))
