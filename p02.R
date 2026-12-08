alphabet <- list(
  r=1,
  o=2,
  y=3,
  g=4,
  b=5,
  v=6
)

get_ith_character <- function(x, i) if (i == 0) "r" else substring(x, i, i)

compute_distance <- function(current, previous) {
  value_current <- alphabet[[current]]
  value_previous <- alphabet[[previous]]

  diff <- value_current - value_previous

  # handle overflow
  if (diff <= 0) 6 + diff else diff
}

compute_distance("r", "r") #6
compute_distance("r", "v") #1
compute_distance("v", "r") #5

compute_total_distance <- function(.str) {
  distance <- 0
  i <- 0
  for (i in seq_len(nchar(.str))) {
    current_dist <- compute_distance(
      current = get_ith_character(.str, i),
      previous = get_ith_character(.str, i-1)
    )
  
    distance <- distance + current_dist
  }

  distance
}

compute_total_distance("roygbv") # 11
compute_total_distance("vbgyor") # 30
compute_total_distance("vvvvvv") # 35

input <- readLines("p02.txt")

compute_total_distance(input) # 3714

rearrange_str <- function(.str) {
  v_str <- strsplit(.str, "")[[1]]
  # hard coding best ordering going backwards starting from r
  .labels <- c("r", "v", "b", "g", "y", "o") 
  labelled <- factor(v_str, levels = .labels)
  counts <- labelled |> table()

  reps <- list()

  for (i in seq_along(counts)) {
    reps[[.labels[i]]] <- strrep(.labels[i], counts[i])
  }

  paste0(reps, collapse = "")
}

rearrange_str("vbgyorvbgyor")

compute_total_distance(rearrange_str("vrvbvg")) # 33
compute_total_distance(rearrange_str("groovyyoyo")) # 55
compute_total_distance(rearrange_str("roygbvroygbvroygbv")) # 103

compute_total_distance(rearrange_str(input)) # 6097
