library(tidyverse)

input <- tibble(input = readLines("2026/day08/input.txt")) |>
  extract(input, into=c("name","value"), regex="(.*): (.*)") |>
  deframe()

seed <- input["Seed"] |> str_split('') |> unlist()
pwd_start <- input["Password start"] |> as.integer()
pwd_length <- input["Password length"] |> as.integer()

# my guess is part two is going to be a way longer thing maybe?

# at any rate our algorithm is pretty straight-forward so mayaswell do easy
# way first given we don't know what part 2 is.

str <- seed
dat <- data.frame(x=0, y=length(str))
i <- 1
while (length(str) < 13486+1000) { #) pwd_start+pwd_length) {
  # extend length by i
  str <- c(str, rev(str[i-1+seq_len(i)]))
  dat <- dat |> add_row(x=i, y=length(str))
  i <- i+1
}
ans <- str[pwd_start+seq_len(pwd_length)-1]

# haha, part 2 is as predicted. So instead of actually generating the thing,
# we need to instead think about what it's going to end up like.
# I'm guessing that we're going to get a cycle in the 16 characters?

# length = 8 + 1/2(i+i^2)
length = 1/2(i+0.5)^2 + 8-1/8
sqrt(100000000000000)

# ok, so need to iterate up to 1e7, i.e. 10mil.
# the _last_ characters in this (giant) string will be the _first_ letters
# from index ~ 10mil or so.
# we could in fact work backwards to find the exact indexes. Then we can repeat
# from there.

pwd_start <- 100000000000000 + input["Password start"] |> as.integer()

# find the previous coordinates of the sequence. Note there may be multiple
# sequences combined I guess?
curr_seq = prev_seq + rev(prev_seq[i:(2*i-1)])

# do we recurse backwards maybe?
pos     <- function(x) { 1/2*(x+0.5)^2 + 8-1/8 }
inv_pos <- function(x) { sqrt(2*(x - 8+1/8))-0.5 }

back_transform <- function(start, end) {
  it_start <- floor(inv_pos(start))
  it_end   <- floor(inv_pos(end))
  if (it_start != it_end) {
    # ok, we have a split here, so break into two segments?
    seg1_start  <- it_start+1 - (start-pos(it_start)) + it_start+1
    seg1_end <- it_start+1
    seg2_start <- it_end + it_end+1
    seg2_end   <- it_end + it_end-(end-pos(it_end))+2
    return(list(list(start=seg1_start, end=seg1_end),
                list(start=seg2_start, end=seg2_end)))
  } else {
    # no split, so all from a single segment
    seg2_start <- it_start+1 - (start-pos(it_start)) + it_start+1
    seg2_end   <- it_end + it_end-(end-pos(it_end))+2
    return(list(list(start=seg2_start, end=seg2_end)))
  }
}

pwd_start
pwd_end  <- pwd_start + pwd_length - 1

step1 <- back_transform(pwd_start, pwd_end)

step2a <- back_transform(step1[[1]]$start, step1[[1]]$end)
step2b <- back_transform(step1[[2]]$start, step1[[2]]$end)

paste_string <- function(steps) {
  ans <- map(steps, \(x) str[x$start:x$end])
  do.call(c, ans)
}

paste_string(step2a)
paste_string(step2b)

part2_start <- 100000000000000 + input["Password start"] |> as.integer()
part2_end <- part2_start + pwd_length-1

p2_step1 <- back_transform(part2_start, part2_end)
p2_step1

p2_step2 <- back_transform(p2_step1[[1]]$start, p2_step1[[1]]$end)

p2_step3 <- back_transform(p2_step2[[1]]$start, p2_step2[[1]]$end)

paste_string(p2_step3) # hmm?

paste_string(p2_step2) |>
  paste(collapse='')

# let's run out that far and see what happens?
