library(tidyverse)

# the number of presents at house K is the sum of the division by = 1:K times 10.

# if we want to get to 36000000, then the sum of the divisors has to be
# at least 36000000/10 = 3600000

# the sum of it's divisors are something to do with it's prime factorisation
# I think?

# if k has prime factorisation \prod(p_i) then it will be divided
# by all the (subproducts) \prod_{j \subset {1:L}}(p_j) as well as 1
# so it'll be the sum of all the subproducts (including 1)

# e.g. if k = 6 then k = 3.2.1. Subproducts are 1,2,3,6 so sum of them is 12.
# if k = 12 then k = 3.2.2.1. Subproducts are 1,2,3,4,6,12 so sum is 25.

# Hmm, is it going to be a mersenne prime maybe? If k=28 then k = 7.2.2.1
# with subproducts 1,2,4,7,14,28 = 56.
# can we get better under 28? YES, ofc we can.
# What about 24? 1.2.2.2.3 = 1,2,3,4,6,8,12,24=60
# We're going to do best on products of lots of small primes I think?
# Things like "super rectangles" in numberbots :)

# So what we want is a *highly abundant* number. Turns out the first 8 factorials
# are highly abundant, but 9! is not. And we need higher than 9! for this problem
# I think?

# The sum of divisors is \sigma(n) and given by:
# {\displaystyle \sigma _{x}(n)=\prod _{i=1}^{r}{\frac {p_{i}^{(a_{i}+1)x}-1}{p_{i}^{x}-1}}.}

# So if we find the prime divisors we can compute sigma directly.
# By the looks we don't need to go past about 10! to get the answer
# as
factorial(10)

library(primes)

# OK, so for a single number x we need to do:
tibble(p = prime_factors(factorial(9)) |> unlist()) |>
  count(p, name = 'a') |>
  summarise(sigma = prod((p^(a+1)-1)/(p-1)))

# We probably don't have to go too much higher than this.
# and probably need only consider fairly small powers?
tibble(k = c(factorial(9), 360360)) |>
  mutate(p = prime_factors(k)) |>
  unnest(p) |>
  group_by(k) |>
  count(p, name='a')

# So we can do it likely by just considering relatively small primes, up
# to say 19. And then powers thereof up to say 9?

# Not sure of a 'smart' way to do this, but a dumb way is to just
# use brute-force. We know we need to be larger than 360360, but smaller
# than 10! so iterate?
test <- tibble(x = seq((2*360360),(3*360360))) |>
  mutate(p = prime_factors(x)) |>
  unnest(p) |>
  group_by(x) |>
  count(p, name='a')

test |>
  summarise(sigma = prod((p^(a+1)-1)/(p-1))) |>
  filter(sigma >= 3600000) |>
  arrange(x) # not quite enough

# Part 2: Now the elves only deliver to 50 houses. And our multiplier is 11
#         instead.
#
# So now we don't have the nice sigma function to play with: We can only
# count factors up to divisors of at most 50.
# same thing though I think? We still need prime factorisation. But then
# we rule out any subproducts that are smaller than k/50.

test <- tibble(x = 360360) |>
  mutate(p = prime_factors(x)) |>
  unnest(p) |>
  group_by(x) |>
  count(p, name='a')

# so for this one we would want to pick the divisors under 50 I think?
# then the rest are in the product? So need to find subsets
# that are less than 50 without finding all the subsets. Something like
find_subsets <- function(p, a, max_prod = 50) {
  wch <- which(p <= max_prod & a > 0)
  if (length(wch) == 0) # no options
    return(NULL)

  # Possibilities are:
  subs <- list()
  for (i in wch) {
    next_a <- a; next_a[i] <- next_a[i]-1
    subsubs <- find_subsets(p, next_a, floor(max_prod / p[i]))
    if (is.null(subsubs)) {
      subs[[length(subs)+1]] <- c(p[i])
    }
    for (s in subsubs) {
      subs[[length(subs)+1]] <- c(p[i], s)
    }
  }
  return(subs)
}

find_subsets(test$p, test$a, 50)
# OK, now we need to setdiff with that and then sum the products.

# Probably a faster way is to just do our fill-ins directly I think?
# Presumably it's going to be quite a bit larger?
x <- seq(831600, 942480)

# now iterate over all numbers from min/50 to max filling in all
# products from 1:50?
count <- integer(length(x))
for (i in floor(min(x)/50):max(x)) {
  smallest <- min(max(ceiling(min(x)/i), 1),50)
  biggest  <- max(min(floor(max(x)/i), 50),1)
  range <- (smallest:biggest)*i
  range <- range[range >= min(x) & range <= max(x)]
  if (i %% 10000 == 0) { cat("i=", i, "\n")}
  if (length(range) > 0) {
    count[range - min(x)+1] <- count[range - min(x)+1] + i
  }
}
which(count >= 36000000/11) + min(x) - 1

# A better way to do this is to find the range that can multiply by 50 to
# get in range, or by 49, or by 48 ... 1 (full range) then just set them
# all directly?

counts <- integer(length(x))
for (mult in 50:1) {
  times <- (floor(min(x)/mult):ceiling(max(x)/mult))*mult
  times <- times[times >= min(x) & times <= max(x)]
  counts[times - min(x) + 1] <- counts[times - min(x) + 1] + times/mult
}

which(counts >= 36000000/11)[1] + min(x) - 1 # jmm

# OK, lower than 942480
