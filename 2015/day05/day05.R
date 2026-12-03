library(tidyverse)

input <- readLines('2015/day05/input.txt')

is_nice <- function(str) {
  vowels <- sum(str %in% c('a', 'e', 'i', 'o', 'u'))
  doubles <- sum(lag(str) == str, na.rm=TRUE)
  not_allowed <- sum(paste0(lag(str), str) %in% c('ab', 'cd', 'pq', 'xy'))
  return(vowels >= 3 && doubles > 0 && not_allowed == 0)
}

is_nice(str='ugknbfddgicrmopn' |> str_split('') |> unlist())
is_nice('aaa' |> str_split('') |> unlist())
is_nice('jchzalrnumimnmhp' |> str_split('') |> unlist())
is_nice('haegwjzuvuyypxyu' |> str_split('') |> unlist())
is_nice('dvszwmarrgswjxmb' |> str_split('') |> unlist())

tibble(input) |>
  mutate(str = str_split(input, '')) |>
  mutate(nice = map_lgl(str, is_nice)) |>
  summarise(sum(nice))

# part 2:

is_nice2 <- function(str) {
  # It contains a pair of any two letters that appears at least twice in the string without overlapping, like xyxy (xy) or aabcdefgaa (aa), but not like aaa (aa, but it overlaps).
  have_pair <- tibble(pair = paste0(lag(str), str)[-1]) |>
    add_count(pair) |>
    mutate(overlap = ifelse(is.na(pair == lag(pair)), pair == lead(pair), pair == lag(pair))) |>
    group_by(pair) |>
    summarise(count = first(n) - any(overlap)) |>
    filter(count >= 2) |>
    nrow() > 0

  # It contains at least one letter which repeats with exactly one letter between them, like xyx, abcdefeghi (efe), or even aaa.
  have_repeat_with_gap <- sum(lag(str, n=2) == str, na.rm=TRUE) > 0
  return(have_pair && have_repeat_with_gap)
}

is_nice2(str='qjhvhtzxzqqjkmpb' |> str_split('') |> unlist())
is_nice2('xxyxx' |> str_split('') |> unlist())
is_nice2('uurcxstgmygtbstg' |> str_split('') |> unlist())
is_nice2('haegwjzuvuyypxyu' |> str_split('') |> unlist())
is_nice2('ieodomkazucvgmuy' |> str_split('') |> unlist())
is_nice2('aaaa' |> str_split('') |> unlist())

tibble(input) |>
  mutate(str = str_split(input, '')) |>
  mutate(nice = map_lgl(str, is_nice2)) |>
  summarise(sum(nice)) #LOL
