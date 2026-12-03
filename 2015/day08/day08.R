library(tidyverse)

input <- readLines('2015/day08/input.txt')

# OK, now iterate though counting the number of characters
num_characters <- function(str) {
  str <- str_split(str, '') |> unlist()
  pos <- 1
  num_char <- 0
  while (pos <= length(str)) {
    if (str[pos] == "\"" && (pos == 1 || pos == length(str))) {
      # noop
    } else if (str[pos] == "\\") {
      # backslash: check if followed by another
      if (pos < length(str) && str[pos+1] == "\\") {
        # two backslashes
        pos = pos+1
        num_char = num_char+1
      }
      else if (pos < length(str) && str[pos+1] == "\"") {
        # quote
        pos = pos+1
        num_char = num_char+1
      }
      else if ((pos+2) < length(str) && str[pos+1] == "x") {
        # ascii code
        pos = pos+3
        num_char = num_char+1
      }
    } else {
      # normal character
      num_char = num_char+1
    }
    pos <- pos+1
  }
  return(num_char)
}

num_characters('""')
num_characters('"abc"')
num_characters('"aaa\\"aaa"')
num_characters('"\x27"')
num_characters('""')
char_len <- map_int(input, num_characters)
full_len <- map_int(input, nchar)
sum(full_len - char_len)

# Part 2: the other way around
encode_len <- function(str) {
  out_len <- 0
  str <- str_split(str, '') |> unlist()
  for (ch in str) {
    # encode ch
    if (ch == '\"') { # encodes as \\\", so increase by 3
      out_len <- out_len + 2
    } else if (ch == "\\") { # encodes as \\\\, so increase by 2
      out_len <- out_len + 2
    } else
      out_len <- out_len + 1
  }
  out_len + 2 # for end quotes
}

encode_len('""')
encode_len('"abc"')
encode_len('"aaa\\"aaa"') # hmm, should be 16?
encode_len('"\\x27"') # hmm, should be 11?

sum(map_int(input, encode_len) - full_len)
