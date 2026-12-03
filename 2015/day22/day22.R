library(tidyverse)

# Seems like we probably want a BFS on options for
# each spell.

# We MUST case a spell at each move, and if we're
# out of Mana we're dead.

# So we branch on which spell to cast.
# Ideally we'd use a BFS I guess as this makes
# the search space smaller I believe?
eff_shield = list(cost = 113, armor = 7, period = 6)
eff_poison = list(cost = 173, damage = 3, period = 6)
eff_recharge = list(cost = 229, mana = 101, period = 5)

spells <- list(magic_missile = list(cost = 53, damage = 4, heal = 0),
               drain = list(cost = 73, damage = 2, heal = 2))

effects <- list(mm = list(cost = 53, damage = 4, armor = 0, heal = 0, mana = 0, period = 1),
                dn = list(cost = 73, damage = 2, armor = 0, heal = 2, mana = 0, period = 1),
                sh = list(cost = 113, damage = 0, armor = 7, heal = 0, mana = 0, period = 6),
                po = list(cost = 173, damage = 3, armor = 0, heal = 0, mana = 0, period = 6),
                rc = list(cost = 229, damage = 0, armor = 0, heal = 0, mana = 101, period = 5))

apply_effects <- function(state) {
  # update our state(s) accordingly
  state$armor <- 0
  # which timers are active?
  active <- which(state$timers > 0)
  if (length(active) == 0) {
    return(state)
  }
  for (e in effects[active]) {
    state$mana <- state$mana + e$mana
    state$hp   <- state$hp + e$heal
    state$armor <- max(state$armor, e$armor)
    state$boss_hp <- state$boss_hp - e$damage
  }
  state$timers <- pmax(state$timers-1, 0)
  return(state)
}

do_battle <- function(state, least_cost, boss_damage = 8) {

#  cat("doing battle: hp=", hit_points, "mn=", mana, "effects=", shield, poison, recharge, "boss=", boss_hp, "\n")
  min_mana <- 53

  # at best we can hit at a cost of 173/18
  if (state$boss_hp * 173/18 > least_cost) {
    # can't do better
    return(least_cost)
  }

  # Start by applying our effects
  state <- apply_effects(state)
  # Potentially our boss is dead!
  if (state$boss_hp <= 0)
    return(0) # no cost kill FTW

  # Do we have enough money for another round?
  if (state$hp <= 0 || state$mana <= min_mana) {
    return(Inf) # failed :(
  }

  # Can we potentially do better than the current best?
  # Best case scenario is that we smash the boss

#  cat("exploring state: h=",state$hp, 'm=', state$mana, 'a=', state$armor, 't=', state$timers, 'boss=', state$boss_hp, "\n")
  # OK, we need to cast a spell
  mana_cost <- Inf
  allowed <- which(state$timers == 0)
  for (a in allowed) {
    e <- effects[[a]]
    if (e$cost <= state$mana) {
      # can afford this one, so "cast" it
      next_state <- state
      next_state$timers[a] <- e$period
      # apply our effects
      next_state <- apply_effects(next_state)
      # check if we've killed the boss
      if (next_state$boss_hp <= 0 && e$cost <= mana_cost) {
        mana_cost <- e$cost
        next # no need to wait for the boss to hit us
      }
      # now it's the bosses turn
      next_state$hp <- next_state$hp - max(boss_damage - next_state$armor, 1)
      if (next_state$hp <= 0) {
        next # we're dead in this chain. There might be a better one later though?
      }
      # OK, now recurse in for the next hit
      cost <- e$cost + do_battle(next_state, least_cost = mana_cost - e$cost)
      if (cost < mana_cost) {
        mana_cost <- cost
      }
    }
  }

  return(mana_cost)
}

# state of the game
state <- list(hp   = 50,
              mana = 500,
              armor = 0,
              timers = c(0, 0, 0, 0, 0),
              boss_hp = 46) # inf?!? # NEED TO GO TO 55 though...

system.time({
ans = do_battle(state, least_cost = Inf, boss_damage = 8) # quite a long time with 40
})

# 40 takes 6.5s
# 42 takes 28s
# 44 takes 68s
# 46 takes 260s
# 48 takes 4*260
# 50 takes 16*260
# 52 takes 64*260
# 53 takes ~128*260. Too long?

# When we think about it, we have damage 8 being done. So 50 HP is only going to last
# 7 hits from us plus 6 from the boss.
# In those 7 hits we can at best do: Poison: 18, MM:4, MM:4, Poison: 18, MM:4, MM:4
# for a total of 52 hits. If we had enough $ we could do it like that.
# 173*2 + 53*4 > 500 but not much over. We need some more cash.
# Po | Rc | MM | MM | Po | MM | MM | MM gets us 56 hits but we're then dead.
# So we'll need at least one heal or armor. When we do this doesn't matter.
# Rc boosts us to 505-229+500 = 776. We need 173*2 + 53*4 = 558 for hits
# this leaves another 200 odd mana.
# We then need to survive 7 rounds so will need 56 health. We can
# do that with 3 dn at a cost of 3*73 plus reduction of 6 hits (not good tradeoff)
# OR sh at cost of 113
# Po gives 18*2 + 5*4

# So: Rc, Po, MM, Po, SH, MM, MM, MM
# Our HP will go down 5*8 then 1+1

# 1        Po  0 1
# 1    Po1 B   3 3 9
# 2    Po2 Rc  3 6 10
# 2    Po3 B   3 9 18
# 3    Po4 MM  7 16 19
# 3    Po5 B   3 19 27
# 4    Po6 Po  3 22 28
# 4    Po1 B   3 25 36
# 5    Po2 Sh  3 28 37
# 5 S1 Po3 B   3 31 38
# 6 S2 Po4 MM  7 38 39
# 6 S3 Po5 B   3 41 40
# 7 S4 Po6 MM  7 48 41
# 7 S5.    B     48 42
# 8 S6     MM  4 52 43
# 8        B     52 51 (DEAD...)
# 9        MM  4 56 DEAD

# 1        Po  0 1
# 1    Po1 B   3 3 9
# 2    Po2 Rc  3 6 10
# 2    Po3 B   3 9 18
# 3    Po4 MM  7 16 19
# 3    Po5 B   3 19 27
# 4    Po6 Po  3 22 28
# 4    Po1 B   3 25 36
# 5    Po2 Sh  3 28 37
# 5 S1 Po3 B   3 31 38
# 6 S2 Po4 MM  7 38 39
# 6 S3 Po5 B   3 41 40
# 7 S4 Po6 Po  3 44 41
# 7 S5.    B   3 47 42
# 8 S6     DN  5 52 41
# 8        B   3 55 49 (DEAD...)

# I can't see how we can do it any cheaper than that?
# We have to use some sort of shield.

# Between each Po you need two other spells.
# We need our Rc and SH, so that's two. Plus
# two MMs. Still isn't enough though? Maybe
# we can get away with the shield by using a
# couple of dn's instead.

# 1        Po  0 0
# 1    Po1 B   3 3 8
# 2    Po2 Rc  3 6
# 2    Po3 B   3 9 16
# 3    Po4 DN  5 14 14
# 3    Po5 B   3 17 22
# 4    Po6 Po  3 20
# 4    Po1 B   3 23 30
# 5    Po2 DN  5 28 28
# 5 S1 Po3 B   3 31 36
# 6 S2 Po4 DN  5 36 34
# 6 S3 Po5 B   3 39 42
# 7 S4 Po6 MM  4 43
# 7 S5 Po1 B   3 46 50 (ARGH)
# 8 S6     MM  4 50    DEAD
# 8        B     56 27 DEAD
# 9.       MM. 4 54 STILL NOT DEAD!

# We're going to need TWO RCs is the problem...

game <- function(seq) {
  # iterate through the sequence, checking our stats
  state <- list(hp   = 50,
                mana = 500,
                armor = 0,
                timers = c(0, 0, 0, 0, 0),
                boss_hp = 55)
  state_list <- list()
  for (s in seq) {
    # update our timers
    cat("doing move", s, "\n")
    state <- apply_effects(state)
    # Player move
    state$hp <- state$hp - 1 # lose one per round
    if (state$hp <= 0 || state$boss_hp <= 0)
      return(lst(state, state_list))
    # check we've got enough for s
    if (effects[[s]]$cost > state$mana)
      return(lst(state, state_list)) # dead
    state$mana <- state$mana - effects[[s]]$cost
    # turn on the effect
    state$timers[s] <- effects[[s]]$period

    state_list[[length(state_list)+1]] <- state
    # OK, now apply our state again
    state <- apply_effects(state)
    if (state$hp <= 0 || state$boss_hp <= 0) {
      return(lst(state, state_list))
    }
    # and do the boss move
    state$hp <- state$hp - (8 - state$armor)
    if (state$hp <= 0)
      return(lst(state, state_list)) # DEAD
    state_list[[length(state_list)+1]] <- state
  }
  return(state_list) # somehow made it
}

# let's assume we have enough money via a single RC
# Then our cost is
# mm*53 + dn*73 + sh*113 + po*173 + 1*229
#
# Our total damage inflicted (max) is
# mm*4 + dn*2 + sh*0 + po*18
#
# Our total hits are
# 8*(mm+po+rc+sh+dn) - 2*dn - 7*3*sh

mm <- 5
po <- 2
rc <- 1
dn <- 0
sh <- 1
cost <- function(v) {
  sum(c(53, 73, 113, 173, 229)*v)
}
damage <- function(v) {
  direct <- sum(c(4, 2)*v[1:2])
  total_rounds <- sum(v)
  po_rounds <- min(v[4], total_rounds %/% 3) * 18
  if (v[4] > total_rounds %/% 3)
    po_rounds <- po_rounds + (total_rounds %% 3) * 6
  direct + po_rounds
}
hits <- function(v) {
  8*(sum(v)-1) - 2*v[2] - 7*3*v[3] # assumes we kill before...
}
hits2 <- function(v) {
  9*(sum(v)-1) - 2*v[2] - 7*3*v[3] # assumes we kill before...
}
v <- c(mm = 5, dn = 0, sh = 1, po = 2, rc = 1)
cost(v); damage(v); hits(v) #  we're dead? That's not right...
# Hah, maybe we die with 9?
v <- c(mm = 5, dn = 0, sh = 1, po = 2, rc = 1)
cost(v); damage(v); hits2(v) #  we're dead? That's not right...

v <- c(mm = 1, dn = 2, sh = 1, po = 3, rc = 2)
cost(v); damage(v); hits2(v) #  we're dead? That's not right...

o <- game(c(4, 5, 2, 4, 3, 5, 4, 2, 1)) # we die?
# o$state is boss_hp = 1 HMM
o$state #HMM our hp drops to zero with a final hit?

# 1289 is correct

# So what have we learnt here?
# 1. We MUST purchase enough RC to do the job.
# 2. Order is only important in terms of our Poisons.
# 3. We don't care what to do between poisons really?
# So rules are:
# 1. If we can do a poison AND we have more than 12 (4*3) (??) to go, Do poison greedily.
# 2. If we don't have enough cash to do all HP (compute with MM/Poison?) get cash
# 3. If we don't have enough HP using DN, do SH greedily.
# 4. Else, do a MM, DN.

do_battle <- function(state, least_cost, boss_damage = 8, round_damage = 0) {

  #  cat("doing battle: hp=", hit_points, "mn=", mana, "effects=", shield, poison, recharge, "boss=", boss_hp, "\n")
  min_mana <- 53

  # at best we can hit at a cost of 173/18
  if (state$boss_hp * 173/18 > least_cost) {
    # can't do better
    return(least_cost)
  }

  # Start by applying our effects
  state <- apply_effects(state)
  # Potentially our boss is dead!
  if (state$boss_hp <= 0)
    return(0) # no cost kill FTW

  # Do we have enough money for another round?
  if (state$hp <= 0 || state$mana <= min_mana) {
    return(Inf) # failed :(
  }

  # Can we potentially do better than the current best?
  # Best case scenario is that we smash the boss

  #  cat("exploring state: h=",state$hp, 'm=', state$mana, 'a=', state$armor, 't=', state$timers, 'boss=', state$boss_hp, "\n")
  mana_cost <- Inf
  # OK, we need to cast a spell. These are the ones allowed:
  allowed <- which(state$timers == 0)
  # 1. If we can do poison and hits required 4 MM (SAY) then do poison.
  # 2. If we need mana, then throw RC
  if ((4 %in% allowed) && (state$boss_hp >= 4*4)) {
    # need more hits than MM will do, so throw poison
    allowed <- 4
  } else if ((5 %in% allowed) && (state$mana < state$boss_hp/18*173)) {
    # don't have enough cash, so throw RC
    allowed <- 5
  }
  for (a in allowed) {
    e <- effects[[a]]
    if (e$cost <= state$mana) {
      # can afford this one, so "cast" it
      next_state <- state
      next_state$timers[a] <- e$period
      next_state$mana <- next_state$mana - e$cost
      next_state$hp <- next_state$hp - round_damage # per-player round damage for P2
      if (next_state$hp <= 0) {
        cat("we're dead in this round due to player damage\n")
        next # we're dead in this chain. There might be a better one later though?
      }
      # apply our effects
      next_state <- apply_effects(next_state)
      # check if we've killed the boss
      if (next_state$boss_hp <= 0 && e$cost <= mana_cost) {
        cat("killed bost best so far throwing", a, "hp=", next_state$hp, "\n")
        mana_cost <- e$cost
        next # no need to wait for the boss to hit us
      }
      # now it's the bosses turn
      next_state$hp <- next_state$hp - max(boss_damage - next_state$armor, 1)
      if (next_state$hp <= 0) {
        next # we're dead in this chain. There might be a better one later though?
      }
      # OK, now recurse in for the next hit
      cost <- e$cost + do_battle(next_state, least_cost = mana_cost - e$cost, boss_damage = boss_damage, round_damage = round_damage)
      if (cost < mana_cost) {
        cat("best so far throwing", a, "hp=", next_state$hp, "\n")
        mana_cost <- cost
      }
    }
  }

  return(mana_cost)
}

# state of the game
state <- list(hp   = 50,
              mana = 500,
              armor = 0,
              timers = c(0, 0, 0, 0, 0),
              boss_hp = 55)

system.time({
  ans = do_battle(state, least_cost = Inf, boss_damage = 8, round_damage = 0)
}) # 611?

# PART 2: we have per-round damage
state <- list(hp   = 50,
              mana = 500,
              armor = 0,
              timers = c(0, 0, 0, 0, 0),
              boss_hp = 55)

system.time({
  ans = do_battle(state, least_cost = Inf, boss_damage = 8, round_damage = 1)
}) # 611?

# Hmm, 1040 is too low?

# OK, so we need one more layer of protection. It might be OK
# to roll out 3 Po's now? If so we don't need anything else
sum(v) # ATM we have 9 rounds. So we COULD do 3 Pos

v <- c(mm = 3, dn = 0, sh = 1, po = 3, rc = 1)
cost(v); damage(v); hits2(v) #  we're dead? That's not right...

# We make it with 3 MM's and 3 POs apparently. BUT, this is
# probably on the robot hit as we only have 5 in between POs
# so end with PO B MM which only gets 3 hits for the PO?


# OK, we die with 9

v <- c(mm = 4, dn = 0, sh = 0, po = 3, rc = 1)
cost(v); damage(v); hits(v) #  we're dead? That's not right...
#PO, RC, DN, PO, DN, MM, PO #  at best get only 9 for the last po?

# need 611 to kill 'em
# Could do it JUST with poisons for 519, but we need to spend something else
# in between, as I'm pretty sure we HAVE to use a spell each turn?

effects[['rc']]$cost + effects[['sh']]$cost + effects[['po']]$cost*2 + effects[['mm']]$cost*5

# cost is 953 We have 500+505, so cost is OK
# FFS, I typo'd...

effects[['rc']]$damage + effects[['sh']]$damage + effects[['po']]$damage*6*2 + effects[['mm']]$damage*5

# Apparently we can win with LESS than 993 mana

# Po B.  3
# Po MM. 7


# need to trim this a BUNCH

# OK, this is "working" maybe, but takes forever, even for boss_hp = 30.
# Need to have some branch trimming I guess?
# Hmm, can we apply the effect straight away?
# I think we possibly can? Or at least we know if the boss is gonna die
# because of it maybe?
# e.g. poison effect basically reduces boss_hp over 6 rounds if we survive
# can we know if we'll survive?
# we need to trim the tree a whole heap I guess. I presume we just need a "best so far"
# thing?



