counts <- read.delim("p01.txt", header = FALSE) |> 
  table() |> 
  sort()

more_frequent <- counts |> 
  tail(3)

less_frequent <- counts |> 
  head(3)

multiply_ids <- function(x) {
  x |> 
    names() |> 
    as.integer() |> 
    Reduce(f = \(a, b) a*b, x = _, init = 1)
}

multiply_ids(more_frequent)
multiply_ids(less_frequent)
