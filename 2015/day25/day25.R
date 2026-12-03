library(tidyverse)

# just need to convert the coordinates into the number.
row <- 2978; col <- 3083

# order is:

# 1 3 6 10
# 2 5 9
# 4 8
# 7
# 11

# etc.

# So from row 2 col 3 (for eg) we know we're in the (2+3)-1 = 4th diagonal,
# and we're the "col" entry in that diagonal. So we take the 3rd triangle number
# and add the column?
triangle <- function(n) {
  n*(n+1)/2
}

grid_number <- function(row, col) {
  triangle(row+col-2) + col
}

test <- expand_grid(row = 1:4, col=1:4) |>
  mutate(number = grid_number(row, col))

grid <- matrix(0, 8, 8)
grid[test |> select(row, col) |> as.matrix()] <-test$number
grid

num_wanted <- grid_number(row, col)

# OK, now just run our thing up to that
# 20151125. Multiply it by 252533 to get 5088824049625. Then, divide that by 33554393, which leaves a remainder of 31916031

curr <- 20151125
for (i in 2:num_wanted) {
  curr <- (curr * 252533) %% 33554393
}
