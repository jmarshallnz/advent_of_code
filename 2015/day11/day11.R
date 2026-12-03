library(tidyverse)

# day 11: solved with pen and paper
input <- 'hxbxwxba'

# we need two distinct pairs and a triple which requires at least 5 digits
# we can use hxb then xx then xyz then zz

part1 <- 'hxbxxyzz'

# part 2: iterate again. We can't keep the x as incrementing will go to xxzaa
# and so we can't have a sequence anymore, so best we can do is increment the
# b to a c, then do the lowest possible set of pairs/triples

part2 <- 'hxcaabcc'

# In code we effectively have a base-23 number.
