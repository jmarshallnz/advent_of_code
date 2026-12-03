library(tidyverse)

# noting these are primes
input <- readLines("2015/day24/input.txt") |> as.integer()

# OK, now need to consider three subsets. We know what the "correct"
# weights of these should be: they should be the total divided by 3
subset_weight <- sum(input)/3
subset_weight

# now, we need to select three subsets such that they each have
# subset weight equal to 516. As the maximum number is 113 we know
# all the subsets have to be at least 5 large.
# so we're choosing a subset of size 6 from 28 which sounds like
# a lot of combinations? (376k, yes)
# and then say 10 from 22 (600k, yes that's a lot!)

# we do need an EVEN number though, so that reduces things a bit I think?
# e.g. we can't get an EVEN sum with an odd number. So need only consider
# 6, 8, 14
# 6, 10, 12
# etc.

# still, this seems hard, right? I guess we need only check the secondary things
# if the first is satisfied, and we need only find one for each of the ideal firsts?
choose(28, 8) # 3.1 mill. We needn't care about more than that as otherwise we have
# too many.

# size 6 first...
combs <- combn(input,6)

# 291 possibilities, OK. Let's go through them in the most efficient way possible?
poss <- combs[,which(colSums(combs) == subset_weight)]
o <- apply(poss, 2, prod) |> order()
poss <- poss[,o]

# Right, this is in minimal order. For each one we need to setdiff with input
# and then do choose(remainder, 8) for the second set.
for (i in 1:ncol(poss)) {
  cat("checking i=", i, "\n")
  left <- setdiff(input, poss[,i])
  combs <- combn(left, 8)
  fits <- which(colSums(combs) == subset_weight)
  if (length(fits) > 0) {
    # done!
    cat('best is', i, '\n')
    break
  }
}

# OK, i=1 is just fine
sum(poss[,1])
sum(combs[,fits[1]])
sum(setdiff(input, c(combs[,fits[1]], poss[,1])))

prod(poss[,1])

# Part 2: we now have 4 groups.
subset_weight <- sum(input)/4
subset_weight

# We can get away with size 5 (it must be odd now) in the first group
combs <- combn(input,5)

# 291 possibilities, OK. Let's go through them in the most efficient way possible?
poss <- combs[,which(colSums(combs) == subset_weight)]
o <- apply(poss, 2, prod) |> order()
poss <- poss[,o]

# Right, this is in minimal order. For each one we need to setdiff with input
# and then do choose(remainder, 8) for the second set.
for (i in 1:ncol(poss)) {
  cat("checking i=", i, "\n")
  left <- setdiff(input, poss[,i])
  combs <- combn(left, 7) # could be 7, could be more?
  fits <- combs[,which(colSums(combs) == subset_weight)]
  # OK, now we need a second fit as well!
  satisfied <- FALSE
  for (j in 1:ncol(fits)) {
    left2 <- setdiff(input, c(poss[,i],fits[,j]))
    combs2 <- combn(left2, 7) # could be 7, could be more?
    fits2 <- which(colSums(combs2) == subset_weight)
    if (length(fits2) > 0) {
      # we're done
      cat("best is", i, "\n")
      cat('set1=', poss[,i], "set2=", fits[,j], "set3=", combs2[,fits2[1]], "\n")
      satisfied <- TRUE
      break
    }
  }
  if (satisfied) {
    break
  }
}

# Too easy...
