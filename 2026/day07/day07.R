library(MASS)
library(tidyverse)
library(igraph)

select <- dplyr::select
raw_input = readLines('2026/day07/input.txt')

input <- tibble(input = raw_input) |>
  extract(input, into=c("node", "command"), regex="(.*) is (.*)")

betweens <- input |> filter(str_detect(command, 'between')) |>
  extract(command, into=c('left', 'right'), regex="between (.*) and (.*)")

positions <- input |> filter(str_detect(command, 'at')) |>
  extract(command, into=c('x', 'y'), regex="at (.*),(.*)", convert=TRUE)

offsets  <- input |> filter(str_detect(command, 'from')) |>
  extract(command, into=c('dx','dy','from'), regex='[+]?([-0-9]+),[+]?([-0-9]+) from (.*)', convert=TRUE)

# if we look at the graph from this:

# maybe we assemble a graph of what connects to what in whichever ways
# and see if it's connected?
edges <- bind_rows(
  offsets |> select(x=node, y=from),
  betweens |> select(x=node, y=left),
  betweens |> select(x=node, y=right),
  betweens |> select(x=left, y=right))

g <- edges |> as.matrix() |> graph_from_edgelist(directed=FALSE)

plot(g, vertex.size=2, vertex.label=NA)

# find components
comp <- components(g)$membership |> enframe()

g <- g |> set_vertex_attr('color', value='red') |> set_vertex_attr('color', positions$node, 'gold')

subg <- subgraph(g, comp %>% filter(value == 2) %>% pull(name))

subg |> plot(vertex.size=1, vertex.label=NA,
             plot.layout=layout_with_drl)

X_nb <- subg |> neighborhood(order=15, nodes="X") |> pluck(1) |> names()

par(bg='black', fg='white', mai=rep(0,4))
subgraph(subg, X_nb) |> plot(vertex.size=3, vertex.label=NA,
                             plot.layout=layout_with_kk,
                             edge.color='white',
                             vertex.frame.color='white')


# notice there are some triangle/rectangle
# blocks. This is where we have two between
# relationships connected by identical
# offsets: we can use that to 'connect'
# across the unknown between links:

betweens <- betweens |> mutate()
# common node, common left OR right
equal1 <- betweens |> inner_join(betweens, join_by(node, left), relationship='many-to-many') |>
  filter(right.x != right.y) |>
  select(eq1 = right.x, eq2 = right.y)

equal2 <- betweens |> inner_join(betweens, join_by(node, right), relationship='many-to-many') |>
  filter(left.x != left.y) |>
  select(eq1 = left.x, eq2 = left.y)

equal3 <- betweens |> inner_join(betweens, join_by(left, right), relationship='many-to-many') |>
  filter(node.x != node.y) |>
  select(eq1 = node.x, eq2 = node.y)

equal4 <- betweens |> inner_join(betweens, join_by(node, left == right), relationship='many-to-many') |>
  filter(right != left.y) |>
  select(eq1 = right, eq2 = left.y)

equal5 <- betweens |> inner_join(betweens, join_by(node, right == left), relationship='many-to-many') |>
  filter(left != right.y) |>
  select(eq1 = left, eq2 = right.y)

equal6 <- betweens |> inner_join(betweens, join_by(left==right, right==left), relationship='many-to-many') |>
  filter(node.x != node.y) |>
  select(eq1 = node.x, eq2 = node.y)

equals <- bind_rows(equal1, equal2, equal3, equal4, equal5, equal6)
equals <- bind_rows(equals, equals |> select(eqt=eq2, eq2=eq1) |> select(eq1=eqt, eq2)) |>
  unique()

# the more interesting one is that there's some between/offset interaction
# this is probably the intended 'gotcha' for this part 2 exercise (which is fun!)
# it's where a node is between two nodes that are each the same offset from
# another pair for which another node is between.

# so the requirement is:
# 1. Identical offsets between _different_ pairs
# 2. Those pairs are each left/right of between pairs
#
# find the identical offsets
back_offs <- offsets |> rename(from2 = node, node = from) |>
  mutate(dx = -dx, dy = -dy) |>
  rename(from = from2)

parallel_offsets <- bind_rows(offsets, back_offs) |>
  group_by(dx, dy) |>
  add_count() |>
  arrange(dx, dy) |>
  filter(n == 2, n_distinct(node) == 2, n_distinct(from) == 2)

# now check how many of these are joined up by betweens. They need
# to join the betweens on left/right I think where we first have to
# transpose the node/from columns, right? Because we want the
# node columns to have a common between and the from column to have
# a common between

node_between <- parallel_offsets |> select(-from) |> mutate(number = paste0('node',row_number())) |>
  pivot_wider(names_from=number, values_from=node) |>
  left_join(betweens, join_by(node1 == left, node2 == right)) |>
  left_join(betweens, join_by(node2 == left, node1 == right)) |>
  mutate(node = if_else(is.na(node.x), node.y, node.x), .keep='unused') |>
  select(dx, dy, node)

from_between <- parallel_offsets |> select(-node) |> mutate(number = paste0('node',row_number())) |>
  pivot_wider(names_from=number, values_from=from) |>
  left_join(betweens, join_by(node1 == left, node2 == right)) |>
  left_join(betweens, join_by(node2 == left, node1 == right)) |>
  mutate(from = if_else(is.na(node.x), node.y, node.x), .keep='unused') |>
  select(dx, dy, from)

extra_offsets <- node_between |> inner_join(from_between) |> ungroup()
offsets <- bind_rows(offsets, extra_offsets)

# OK, so we know a bunch of positions
while (TRUE) {
  # use equals to update our positions
  new_pos <- equals |> inner_join(positions, join_by(eq1==node)) |>
    select(node = eq2, x, y)

  new_positions <- bind_rows(positions, new_pos) |>
    unique()

  # use offsets to update our positions
  new_pos <- offsets |> left_join(new_positions, join_by(from == node)) |>
    mutate(x = x+dx, y=y+dy) |>
    filter(!is.na(x)) |>
    select(node, x, y)
  new_positions <- bind_rows(new_positions, new_pos) |>
    unique()

  # and offsets backwards!
  new_pos <- offsets |> left_join(new_positions, join_by(node == node)) |>
    mutate(x = x-dx, y=y-dy) |>
    filter(!is.na(x)) |>
    select(node=from, x, y)
  new_positions <- bind_rows(new_positions, new_pos) |>
    unique()

  # use betweens to update our positions
  new_pos <- betweens |> left_join(new_positions, join_by(left == node)) |>
    left_join(new_positions, join_by(right == node)) |>
    mutate(x = (x.x+x.y)/2, y = (y.x+y.y)/2) |>
    filter(!is.na(x)) |>
    select(node, x, y)
  new_positions <- bind_rows(new_positions, new_pos) |>
    unique()

  # use betweens backwards (finding left)
  new_pos <- betweens |> left_join(new_positions, join_by(node == node)) |>
    left_join(new_positions, join_by(right == node)) |>
    mutate(x = 2*x.x - x.y, y = 2*y.x - y.y) |>
    filter(!is.na(x)) |>
    select(node=left, x, y)
  new_positions <- bind_rows(new_positions, new_pos) |>
    unique()

  # use betweens backwards (finding right)
  new_pos <- betweens |> left_join(new_positions, join_by(node == node)) |>
    left_join(new_positions, join_by(left == node)) |>
    mutate(x = 2*x.x - x.y, y = 2*y.x - y.y) |>
    filter(!is.na(x)) |>
    select(node=right, x, y)
  new_positions <- bind_rows(new_positions, new_pos) |>
    unique()

  really_new <- new_positions |>
    anti_join(positions)

  cat("adding", nrow(really_new), "rows\n")
  if (nrow(really_new) == 0) {
    break
  }
  positions <- positions |> bind_rows(really_new)
}

positions |> filter(node %in% c("SHOVEL", "X"))

# An alternate to the above 'hand-crafted' approach is to reduce
# it to a system of equations:

all_nodes <- c(betweens |> pull(node),
               betweens |> pull(left),
               betweens |> pull(right),
               offsets |> pull(node),
               offsets |> pull(from),
               positions |> pull(node)) |>
  unique()

nodes <- all_nodes

# ok, re-code things up into a giant matrix
bet_sub <- betweens %>% filter(node %in% nodes)
off_sub <- offsets %>% filter(node %in% nodes)
pos_sub <- positions %>% filter(node %in% nodes)

A = matrix(0, nrow=nrow(bet_sub)+nrow(off_sub)+nrow(pos_sub),ncol=length(nodes))
colnames(A) <- nodes
b = matrix(0, nrow=nrow(A),ncol=2)

bet <- bet_sub |> rowwise() |> group_split()
for (i in seq_along(bet)) {
  A[i, bet[[i]]$node] <- 2
  A[i, bet[[i]]$left] <- -1
  A[i, bet[[i]]$right] <- -1
}

off <- off_sub |> rowwise() |> group_split()
for (i in seq_along(off)) {
  A[i+length(bet), off[[i]]$node] <- 1
  A[i+length(bet), off[[i]]$from] <- -1
  b[i+length(bet), 1] <- off[[i]]$dx
  b[i+length(bet), 2] <- off[[i]]$dy
}

pos <- pos_sub |> rowwise() |> group_split()
for (i in seq_along(pos)) {
  A[i+length(bet) + length(off), pos[[i]]$node] <- 1
  b[i+length(bet) + length(off), 1] <- pos[[i]]$x
  b[i+length(bet) + length(off), 2] <- pos[[i]]$y
}

# now solve A*X = b. The system is underdeterminedsovls'
library(MASS)
Ainv <- ginv(A)
X <- Ainv %*% b
rownames(X) <- colnames(A)
X["X",] # fucked up bro
