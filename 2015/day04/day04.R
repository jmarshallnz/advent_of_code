library(tidyverse)
library(digest)

secret <- 'bgvyzdsv'
max_num <- 10000000

zero_hash <- function(secret, num) {
  md5 <- paste0(secret, num) |>
    digest(serialize = FALSE) |> str_sub(1, 5)
  return(md5 == '00000')
}

zero_hash(secret='abcdef', num=609043)
zero_hash(secret='pqrstuv', num=1048970)

for (i in 1:max_num) {
  if (i %% 100000 == 0)
    cat("up to", i, "\n")
  if(zero_hash(secret, i))
    break
}
zero_hash(secret, i)
secret
i

# part 2: 6 zeros

zero_hash6 <- function(secret, num) {
  md5 <- paste0(secret, num) |>
    digest(serialize = FALSE) |> str_sub(1, 6)
  return(md5 == '000000')
}

for (i in 1:max_num) {
  if (i %% 100000 == 0)
    cat("up to", i, "\n")
  if(zero_hash6(secret, i))
    break
}
zero_hash(secret, i)
i
