library(tidyverse)
library(igraph)
library(jsonlite)

input <- readLines('2015/day12/input.txt')

input |>
  str_extract_all(pattern='([-0-9]+)') |>
  unlist() |>
  as.integer() |> sum()

# part 2: actually need to parse stuff I guess!
all <- fromJSON(txt = input, flatten=FALSE, simplifyVector = FALSE)

json[[1]]
add_numbers <- function(json) {
  cat("looking at item of length", length(json), "\n")
  if (length(json) == 1 && all(lengths(json) == 1)) { # only one object
    num <- unlist(json) |> as.integer()
    if (sum(is.na(num))) num <- 0
    return(num)
  }
  # check if this json object has a 'red' property
  if (!is.null(names(json))) {
    # this object has names, so it's an object not an array.
    # potentially one of the entries could be "red"
    # for this to happen the entry must not itself be a list (it's got to be atomic)
    # and it has to be equal to "red"
    has_red <- map_lgl(json, \(x) length(x) == 1 && !is.list(x) && (x == "red"))
    if (any(has_red)) {
      return(0)
    }
  }
  nums <- 0
  for (j in seq_along(json)) {
    entry <- add_numbers(json[[j]])
    nums <- nums + entry
  }
  return(nums)
}

json <- all[[1]]

add_numbers(fromJSON('{"a":["red"],"e":[1,2,3,4]}', simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE, flatten = FALSE))
add_numbers(fromJSON('{"d":"red","e":[1,2,3,4],"f":5}'))
add_numbers(fromJSON('[1,{"c":"red","b":2},3]'))
add_numbers(fromJSON('[1,"red",5]')) # hmm...
add_numbers(all)
