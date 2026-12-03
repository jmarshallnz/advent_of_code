library(tidyverse)

map <- readLines('2026/day03/input.txt') |>
  str_split_fixed("", n=Inf)

map <- matrix('#', nrow=7, ncol=7)
map <- read.table(text='#######
#######
#######
#######
#######
#######
#######', comment.char = "") |>
  pull(V1) |> str_split_fixed("", n=Inf)
# ok, need to count squares (not rectangles, maybe that's part 2?)

# could just iterate over the map easy enough, but maybe there's a different way

# take it to long form to find positions of each tree (x, y)
# join so that we have pairs in the same row (x, y1, y2)
# join this so that y1,y2 match AND x2 = x1 + (y2-y1)

map_long <- which(map == '#', arr.ind=TRUE) |> as.data.frame()

row_pairs <- map_long |> left_join(map_long, by='row', relationship='many-to-many') |>
  filter(col.x < col.y)

row_pairs |>
  left_join(row_pairs, join_by(col.x, col.y), relationship='many-to-many') |>
  filter(row.y == row.x + (col.y-col.x)) |>
  nrow()

# part 2: damnit, now they're rotated :p
# hmm, same idea applies I think we just need to build in an offset?

# I think we just do a full cross-join to form edges and then add the normal
# vector (both directions) to each vertex. This will find all squares four times
all_pairs <- map_long |> cross_join(map_long) |>
  filter(row.x != row.y | col.x != col.y)

has_tree <- function(row, col) {
  if (row >= 1 && col >= 1 &&
      row <= nrow(map) && col <= ncol(map))
    return(map[row, col] == "#")
  return(FALSE)
}

# could have 2 trees from one 'base' vector (we'll be counting each square 4 times)
count_squares <- function(x1, y1, x2, y2) {
  # vector from (x1,y1) to (x2,y2)
  v_x <- x2 - x1
  v_y <- y2 - y1
  # normal
  n_x <- -v_y # signs don't matter, we'll be adding/subtracting
  n_y <- v_x
  # check if these exist. Potentially we might find two? We don't seem to though!
  return (has_tree(x1 + n_x, y1 + n_y) & has_tree(x2 + n_x, y2 + n_y)) +
         (has_tree(x1 - n_x, y1 - n_y) & has_tree(x2 - n_x, y2 - n_y))
}

all_pairs |>
  mutate(squares = pmap_int(list(x1=row.x, y1=col.x, x2=row.y, y2=col.y), count_squares)) |>
  filter(squares != 0) |>
  summarise(sum(squares)/4) # we find 4 squares for each one as we have all four edges
