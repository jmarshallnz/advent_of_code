library(tidyverse)

input <- readLines("2015/day19/input.txt")

changes <- input[seq_len(length(input)-2)] |>
  str_split_fixed(" => ", n=2) |> as.data.frame() |>
  set_names(c('from', 'to'))

sequence <- input[length(input)]

seq <- tibble(seq = sequence |> str_split('') |> unlist()) |>
  mutate(start = str_detect(seq, "[A-Z]"), wch = cumsum(start)) |>
  group_by(wch) |>
  summarise(seq = paste(seq, collapse='')) |> pull(seq)

# OK, now assess our changes. One of them (Ti) has potential
# to affect the same change in any sequence of Ti's. Same with Ca -> CaCa

# Interestingly, there's an 'e' -> HF which will not be used currently.
# I wonder if that's a part2 thing: any "element" to any other?

# Part 1 is straight forward: there can't be more than nrow(changes)*nrow(seq)
# possibles, and we just need to generate them all then unique-ize

new_seq <- list()
for (i in 1:nrow(changes)) {
  change <- changes[i,]
  # find all instances of change$from in our sequence
  wch <- which(seq == change$from)
  for (j in wch) {
    # change our sequence
    new_seq[[length(new_seq)+1]] <- paste(c(seq[seq_len(j-1)], change$to, seq[j+seq_len(length(seq)-j)]), collapse='')
  }
}
new_seq |> unlist() |> unique() |> length()

# Part 2: Now this is going to be "fun"... We need to go from e to seq, and find the
# smallest number of steps to do so (BFS I guess?)

# This is basically dynamically building a network while finding the shortest path through said
# network. I'm not sure if there's a good way to "trim" the network down, and we probably(?)
# don't want to explore the entire thing as it's VERY deep, so there must be ways to trim
# Perhaps there are some elements that never appear on the left?

split_ch <- changes |> mutate(to_seq = str_split(to, '')) |>
  tibble::rowid_to_column('change') |>
  unnest(to_seq) |>
  group_by(change) |>
  mutate(start = str_detect(to_seq, "[A-Z]"), wch = cumsum(start)) |>
  group_by(from, change, wch) |>
  summarise(seq = paste(to_seq, collapse='')) |>
  ungroup()

from_elm <- split_ch |> pull(from) |> unique()

to_elm <- split_ch |> pull(seq) |> unique()

from_elm |> setdiff(to_elm) # 3 is in from_elm but not in to_elm

static <- to_elm |> setdiff(from_elm) # 3 is in from_elm but not in to_elm

# Rn, Ar, Y and C do not change once we get them in, so we can
# therefore split up our outcome sequence by these in some way
# as once they're generated, they can't be replaced, so much stay as they
# are, with only the bits in-between changing, which might be insertions
# of our statics?
seq %in% static

# Hmm, let's look at these more closely
split_ch |> left_join(tibble(seq = static, static=TRUE)) |>
  group_by(from, change) |>
  mutate(add_static = any(static)) |>
  filter(add_static)

# by the looks there's some interestingness here. Which additional elements
# are NON-static with an insert of a static?
split_ch |> left_join(tibble(seq = static, static=TRUE)) |>
  group_by(from, change) |>
  mutate(add_static = any(static)) |>
  filter(add_static)
  filter(is.na(static)) |> pull(seq) |> unique()

# OK, Th, F, Ti, P, Si, Mg, Al, N, O

# some of these will possibly create new ones?
#  Yes: Al creates new Rn/Ar.
#  Yes: P creates new Rn/Ar.
#  Yes: O creates new Rn/Ar.
#. Yes: N creates new Rn/Ar.
# Note that Ar is always at the END of an insertion, with Rn being an even number earlier
# and possibly another fixed one in-between (e.g. O -> Rn_Y_Ar, H -> Rn_Y_Ar, H -> Rn_Y_Y_Ar, Ca -> Rn_Y_Ar
# HMMM. What are the ones in-between this though?
# Presumably they can create non-statics that eventually create statics?

# I feel we want something like a BFS here (good for "minimal" problems) but need
# to be able to trim the tree pretty aggressively?

# Do we start with trying to generate the left hand side of the sequence?

# i.e. minimal moves to get the first character on the left. Then all moves after
# that must be to the right of it and so on?

# e.g. to get C Rn Ca Ca Ca Si Rn (NOTE: Rn is static), maybe up to the Ar first?

# As Ar is always the last one
split_ch |> left_join(tibble(seq = static, static=TRUE)) |>
  group_by(from, change) |>
  mutate(add_static = any(static)) |>
  filter(add_static) |>
  filter(wch == max(wch))

# Yes, Ar is ALWAYS the last one in the block. So, I think we can always split
# the sequence on Ar as any other inserts are to the left or right of Ar.

# This makes the problem tractable I think?
which(seq == "Ar") |> length()

# Hmm 34 subsequences end in Ar.

# And there are 17 changes that result in an Ar being generated.
# As soon as you play one of these 17 changes, the Ar is fixed.
# After that you no longer have an Ar to play, so lose these 17 options.
split_ch |> left_join(tibble(seq = static, static=TRUE)) |>
  group_by(from, change) |>
  mutate(add_static = any(static)) |>
  filter(is.na(add_static)) |>
  pull(change) |> unique() |> length()

# This also means you never add another static! So only one static
# can generate each block.

# OK so lets have a look at our first subsequence:
# "C"  "Rn" "Ca" "Ca" "Ca" "Si" "Rn" "B"  "P"  "Ti" "Mg" "Ar"

split_ch |> left_join(tibble(seq = static, static=TRUE)) |>
  group_by(from, change) |>
  mutate(add_static = any(static)) |>
  filter(add_static) |>
  print(n=100)

# We note that we have C (fixed), Rn (fixed) ... Rn ... Ar.
# So no Y's here which limit how this has been generated, as it
# must be generated by a split on the left of the Ar.
# Now we know the only way to generate two Rn's on the left of an Ar
# is for a previous static_split to contain this one.

# We have matching numbers of Ar and Rn:
sum(seq == "Ar") == sum(seq == "Rn")

# And I think the pattern thereof gives a unique way to stage the
# insertions of "Ar" ending sequences?

# Also, C is always at the start I think, and Y is always between
# Rn and Ar, so the format of static insertion is always:
# [C] Rn [Y|Y] Ar
# I think from this we can probably figure out the order of static
# insertion, and which ones are possible in that order?

# OK, and there's only ONE C in our sequence, so we don't need
# to care much about that.

static_seq <- tibble(wch = which(seq %in% c("Rn", "Y", "Ar")), static=seq[wch])

# Now, each Ar must pair with an Rn. The trick is that potentially we could insert
# another Ar _before_ the Rn maybe? Yes, a Ca -> P Rn F Ar could then use a P -> Si Rn F Ar
# insertion.

# But maybe there's a unique way to do it? If there's two Rn's between Ar's then that
# means a nested insertion.
# Hmm, maybe we need to deal only with Rn .. Ar subsequences?
# They guarantee a single insertion I think? As you can't have another Rn in-between

# Yeah, I think that Rn .. Ar are like opening and closing brackets. So we can I think
# uniquely define the tree-structure that gave rise to this.

# Next insertions either happen before the Rn OR between the Rn and Ar. No other options.

get_insertion_level <- function(s) {
  level = 0
  levels <- integer(length(s))
  for (i in 1:length(s)) {
    if (s[i] == "Rn") {
      level <- level+1
    }
    levels[i] <- level
    if (s[i] == "Ar") {
      level <- level-1
    }
  }
  levels
}

static_seq |>
  mutate(level = get_insertion_level(static)) |>
  print(n=100)

# OK, so at each level you have a chain of "independent"
# sequences generated by insertion on the left of the Rn.
# Then to go 'up' a level you have to insert between the Rn and the Ar.
# The Y's might also be useful potentially?

# I don't know if you can insert between an Rn and a Y or between a Y and an Ar

# But I'm also not really sure how to 'build' the sequence yet. I guess we could
# start with the insertion of the static that gives rise to the (independent-ish)
# sequence (of which there will be multiple options)?

# We've almost got to reverse the insertions? So given the sequence, make a substitution
# that makes it smaller.

# let's start with an easy 2-base one:
seq[278:293]

# Which sequences give us this? Clearly we need an insertion for the Rn Mg Ar

# We can't use O as this will give us the C on the left which isn't wanted (
# or is it?

# It could be H -> N Rn Mg Ar or
# Ca -> Si Rn Mg Ar. That's it.
# So going back one we have two sub-options:

# "Si" "Th" "Ca" "P"  "Ti" "B"  "P"  "Ti" "B"  "Ca" "Si" "Th" "Si" "Rn" "Mg" "Ar"

# Ca -> Si Rn Mg Ar THEN additional splitting on Si? Si -> Ca Si -> Si Th Si etc.
# OR, it could have resulted from
# "Si" "Th" "Ca" "P"  "Ti" "B"  "P"  "Ti" "B"  "Ca" "Si" "Th" Ca
# if the Ca step happened last.

#
# HMMM. Not really seeing how to crack this nut unless we can figure
# out a small number of things we can evolve our subsequences from maybe?
#

# similarly could have

# <subseq> H -> <subseq> N Rn Mg Ar

# Where <subseq> N later transforms to <subseq'> Si
# at some point? Yes: N can go to H -> Si

# Maybe we do have to just start at the smallest unit and increase slowly?

# Some of the things are interesting. e.g. Si always inserts, but keeps Si
# So does Th (always inserts after)
# Same with P (insert Ca before, or insert Ti after)

# Ti doubles or replaces with BP (grrr)
# O inserts or replaces with HP (grr)
# N replaces with HSi
# Mg inserts or replaces with BF
# H replaces with OB or NTh or inserts Ca to right.
# F replaces with SiAl or PMg or inserts Ca to left.
# Ca replaces with SiTh or PB or doubles Ca
# Al replaces with ThF or terminates

# B inserts Ti on left or Ca on right or terminates (RESTRICTION ON B < count(B)+1)
# P inserts or terminates (RESTRICTION ON P < count(P) +1)
# Si inserts ONLY (RESTRICTION ON Si < count(Si))
# Th inserts only (RESTRICTION ON Th < count(Th))

# All other replacements result in one of B,P,Si,Th so we're limited there.
# OK, so I think we can probably generate a sequence from a small set
# pretty easily just by trying them all out with early-out clauses
# on our BFS/DFS (BFS would be in theory better maybe - would it?!?)

# What are our options for LEFT insertion of another Rn..Ar chunk?

# Early termination on length is easy. What else though?
# Can terminate on count of P or Th or B as we can never
# have more than 1 more of them (or if we have Ar then
# the same number)

# We can early terminate on Y or C obviously.


# Problem: if we're trying to match character 1, we can do so from
# pretty much any starting character, as many of them can insert
# on the left.

# BREAKTHROUGH!?!?

# We don't CARE how it is done. We only care about minimal length.
# It doesn't matter which way it is, as the length will always be
# the same I think? As insertion of an Rn..Ar pair is always length
# 4 (no Y in-between) or length 6 (one Y) or length 8 (two Y's).
# everything else is an increase in length by 1.
# So the only choice we have on changing the minimal length
# is the number of insertions that give rise to our Rn Y Ar pattern

static_seq |>
  mutate(level = get_insertion_level(static)) |>
  print(n=100)

# and the number of insertions just depends on the number of Y,
# Rn and Ar and possibly the order of the Y's as well maybe?
sum(seq == "Y")
# There's only 7 Y's, so either:
# seven insertions each of length 6, plus another 27 of length 4.
# five insertions each of length 6, plus one of length 8 and 28 of length 4
# three insertions of length 6 plus two of length 8 and 29 of length 4
# one insertion of length 6 plus three of length 8 and 30 of length 4

# Plus one for every additional character needed past that I think which
# will also be a bit less depending on the situation...

# So only 4 cases to consider. Some might not be possible perhaps?

# Looking through it seems like Y is always isolated at it's given
# level, so that only the first case can be possible.

# So I think we must have:
# 7 insertions of length 6. This gives 7 Y's, 7Rn's and 7 Ar's, plus 14 additional inserts
# 27 insertions of length 4. This gives 27 Rn's and 27 Ar's plus 27 additional inserts
7*(6-1) + 27*(4-1) #+ <singles>

# if we had some insertions of length 8 how would that change things?
1*(8-1) + 5*(6-1) + 28*(4-1) #+ <singles>

# Ah, this simplifies further, noting that you can do:
7*(6-1) + 27*(4-1) = 7*(2 + 4-1) + 27*(4-1) = 7*2 + 34*(4-1)
1*(8-1) + 8*(6-1) + 28*(4-1) = 1*(2+2 + 4-1) + 5*(2 + 4-1) + 28*(4-1) = 7*2 + 34*(4-1)

# So all we need to do is count the Y's, count the Rn's/Ar's and then figure out
# how many singles we need

ys <- sum(seq == "Y")
rnar <- sum(seq == "Rn")
singles <- length(seq) - 2*ys - (4-1)*rnar - 1

singles + rnar
# general formula is going to be:
length(seq) - 2*ys - 2*rnar - 1

# Reading up on this further, it seems a case of a context-free grammar. So we could
# use the CYK algorithm to check if it's even possible to generate the molecule
# and also then figure out the parse tree (and thus length)
