library(tidyverse)

shop <- read.table(text='Weapons:    Cost  Damage  Armor
Dagger        8     4       0
Shortsword   10     5       0
Warhammer    25     6       0
Longsword    40     7       0
Greataxe     74     8       0

Armor:      Cost  Damage  Armor
Leather      13     0       1
Chainmail    31     0       2
Splintmail   53     0       3
Bandedmail   75     0       4
Platemail   102     0       5

Rings:      Cost  Damage  Armor
Damage+1     25     1       0
Damage+2     50     2       0
Damage+3    100     3       0
Defense+1    20     0       1
Defense+2    40     0       2
Defense+3    80     0       3', fill=TRUE, header=TRUE) |>
  filter(Cost != "Cost") |>
  mutate(across(Cost:Armor, as.integer)) |>
  mutate(Class = c(rep("weapon", 5), rep("armor", 5), rep("rings", 6))) |>
  select(-`Weapons.`) |>
#  group_by(Class) |>
  rowid_to_column('option')

# we must buy exactly one weapon, 0-1 armor and 0-2 rings.

# So there's a low number of options (5 weapons, 6 armor (incl 0), 1+6+30 rings)
weapons <- shop |> filter(Class == "weapon") |> select(-Armor, -Class)
armor   <- shop |> filter(Class == "armor") |> select(-Damage, -Class)
rings   <- shop |> filter(Class == "rings") |> select(-Class)

weapon_opts <- weapons |> pull(option)
armor_opts  <- c(0, armor |> pull(option))
ring_opts   <- c(0, rings |> pull(option))

purchases <- expand_grid(weapon=weapon_opts, armor=armor_opts, ring1=ring_opts, ring2=ring_opts) |>
  filter(ring2 > ring1 | (ring2 == 0 & ring1 == 0))

# OK, now for each option, get our specs
player_spec <- purchases |>
  tibble::rowid_to_column('purchase') |>
  pivot_longer(-purchase, names_to='item', values_to = 'option') |>
  left_join(shop) |>
  group_by(purchase) |>
  summarise(across(Cost:Armor, \(x) sum(x, na.rm=TRUE))) |>
  rowwise() |> group_split() |> map(as.list)

# read in our boss data
boss <- readLines("2015/day21/input.txt") |>
  str_split_fixed(": ", n=2) |> as.data.frame() |>
  mutate(V2 = as.integer(V2))

boss_hp <- boss$V2[1]
boss_spec <- list(Damage = boss$V2[2], Armor = boss$V2[3])

# OK, now run the game for each of these options
run_game <- function(player, boss, player_points=100, boss_points=120) {
  while (boss_points > 0 && player_points > 0) {
    # player gives a hit. It scores the damage minus the boss's defense, minimum 1
    boss_points <- boss_points - max(1, player$Damage - boss$Armor)
    if (boss_points < 0) {
      return(TRUE)
    }
    player_points <- player_points - max(1, boss$Damage - player$Armor)
  }
  return(player_points > 0)
}

wins <- map_lgl(player_spec, \(x) run_game(player = x, boss = boss_spec, player_points = 100, boss_points = boss_hp))

player_spec[wins] |> map_int(pluck("Cost")) |> min()

# part 2:
player_spec[!wins] |> map_int(pluck("Cost")) |> max()

