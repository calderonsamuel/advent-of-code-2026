input <- readLines("p06.txt")

create_edges <- function(txt) {
  first_split <- strsplit(txt, split = "-")[[1]]
  origin <- first_split[1]
  targets <- strsplit(first_split[2], split = ",")[[1]]

  tibble::tibble(origin = origin, target = targets)
}


create_edges("7-8")
create_edges("6-9,8")
create_edges("5-7,6,2")

edges <- input |> 
  lapply(create_edges) |> 
  purrr::list_rbind()

nodes <- unique(c(edges$origin, edges$target))

# a corner will only have connection to 2 other nodes, so will appear in only 2 edges
# similarly, an outer layer node will only have 3 edges
find_outer_layer <- function(edges) {
  counts <- c(edges$origin, edges$target) |> 
    table()

  counts[counts %in% c(2, 3)] |> 
    names()
}

remove_outer_layer <- function(edges, outer_layer) {
  edges |> 
    subset(!origin %in% outer_layer) |> 
    subset(!target %in% outer_layer)
}

list_nodes <- function(edges) {
  unique(c(edges$origin, edges$target))
}

# loop to solve part 1
edges_part_1 <- edges
central_node <- character()

while(nrow(edges_part_1) > 1) {
  current_nodes <- list_nodes(edges_part_1)
  outer_layer <- find_outer_layer(edges_part_1)
  remaining_nodes <- setdiff(current_nodes, outer_layer)
  if (length(remaining_nodes) == 1) {
    central_node <- remaining_nodes
  }
  edges_part_1 <- remove_outer_layer(edges_part_1, outer_layer)
}

central_node # 1352
