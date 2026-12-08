lines <- readLines("p03.txt")

# convert to logical to simulate binary
convert_to_logical <- function(.l) {
  lines |> 
    strsplit("") |> 
    lapply(\(x) x == "#")
}

# this is the same as for i in v do: i & i+window, but vectorized
sliding_and <- function(lgl, window) {
  stopifnot(length(lgl) > window)
  slided <- dplyr::lead(lgl, n = window, default = FALSE)

  lgl & slided
}

sliding_and(c(TRUE, TRUE, TRUE, FALSE), window = 1) # 2
sliding_and(c(TRUE, TRUE, TRUE, FALSE), window = 2) # 1
sliding_and(c(TRUE, TRUE, TRUE, FALSE), window = 3) # 0


# idea here is that there is a rectangle if 2 TRUEs align vertically, and 2 align horizontally
count_alignments <- function(.lgl1, .lgl2, window) {
  
  vertically_aligned <- .lgl1 & .lgl2
  horizontally_aligned <- sliding_and(vertically_aligned, window = window)

  sum(horizontally_aligned)
}

count_alignments(
  .lgl1 = c(TRUE, TRUE, TRUE, TRUE),
  .lgl2 = c(TRUE, TRUE, TRUE, TRUE),
  window = 3
) # 1 as long as the borders are true

count_squares <- function(.l, size) {
  len <- length(.l)
  stopifnot(len>1)

  counts <- purrr::map2_int(
    .x = .l,
    .y = dplyr::lead(.l, default = list(FALSE), n = size - 1),
    ~count_alignments(.x, .y, size - 1)
  )

  sum(counts)
}

toy <- list(
  c(TRUE, TRUE, TRUE),
  c(TRUE, FALSE, TRUE),
  c(TRUE, TRUE, TRUE)
)

count_squares(toy, size = 3)


count_all_squares <- function(.l) {
  count <- 0
  for (i in 2:length(.l)) {
    count <- count + count_squares(.l, i)
  }

  count
}

count_all_squares(toy)

# test with online examples
list(
  c(TRUE, TRUE, TRUE, TRUE, TRUE),
  c(TRUE, TRUE, TRUE, TRUE, TRUE),
  c(TRUE, TRUE, TRUE, TRUE, TRUE),
  c(TRUE, TRUE, TRUE, TRUE, TRUE),
  c(TRUE, TRUE, TRUE, TRUE, TRUE)
) |> 
  count_all_squares() # 30

list(
  c(TRUE, FALSE, TRUE, FALSE, TRUE),
  c(FALSE, FALSE, FALSE, FALSE, FALSE),
  c(TRUE, FALSE, TRUE, FALSE, TRUE),
  c(FALSE, FALSE, FALSE, FALSE, FALSE),
  c(TRUE, FALSE, TRUE, FALSE, TRUE)
) |> 
  count_all_squares() # 5

answer_part_1 <- lines |> 
  convert_to_logical() |> 
  count_all_squares()
