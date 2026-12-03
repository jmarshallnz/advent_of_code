library(tidyverse)

input <- read.table('2015/day02/input.txt', sep='x', header=FALSE) |>
  set_names(c('l', 'w', 'h'))

input |>
  mutate(lw = l*w, lh = l*h, wh = w*h, area = 2*(lw+lh+wh) + pmin(lw,lh,wh)) |>
  summarise(sum(area))

input |>
  mutate(lw = 2*(l+w), lh = 2*(l+h), wh = 2*(w+h), v = l*w*h,
         ribbon = pmin(lw, lh, wh) + v) |>
  summarise(sum(ribbon))
