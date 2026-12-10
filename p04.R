# for each string, which is the minimun size of "instructions" that can produce it.
# this is the same as finding the best "prefix" that matches the whole string, with a padding, but requires to update the prefix on the fly

alphabet <- c("r", "o", "y", "g", "b", "v")
wildcard <- "?"

txt <- readLines("p04.txt")

str_to_vector <- \(x) x |> strsplit("") |> purrr::pluck(1)

has_hard_difference <- function(x, y) {
  any(x != "?" & y != "?" & x != y)
}

update_pattern <- function(current, candidate) {
 ifelse(current == "?", candidate, current) 
}

# move along a "window" of your string, updating a sized prefix
verify_pattern_window <- function(x, i) {
  left <- 1
  right <- i
  pattern <- x[left:right]

  padding <- rep("?", i - (length(x) %% i)) # getting right this padding took me way longer than it should have
  x <- c(x, padding)
  
  # browser()
  while(right <= length(x)) {
    target <- x[left:right]
    # if you don't update the pattern you can get false positives
    pattern <- update_pattern(pattern, target)

    if (has_hard_difference(target, pattern)) {
      return(list(pattern = "", result = FALSE))
    }

    left <- left + i
    right <- right + i
  }
  return(list(pattern = pattern, result = TRUE))
}

find_pattern <- function(.str) {
  v <- str_to_vector(.str)
  for (i in seq_along(v)) {
    search <- verify_pattern_window(v, i)
    if (isTRUE(search$result)) return(search$pattern) 
  }
  ""
}

find_pattern("rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r")

find_pattern_length <- function(.str) {
  length(find_pattern(.str))
}


testthat::test_that("Part 1 passes all tests", {
  testthat::expect_equal(find_pattern_length("rgbrgbrgbr"), 3)
  testthat::expect_equal(find_pattern_length("?rv"), 2)
  testthat::expect_equal(find_pattern_length("o??v???y"), 5)
  testthat::expect_equal(find_pattern_length("??bg?v??"), 4)
  testthat::expect_equal(find_pattern_length("??b?????"), 1)
  testthat::expect_equal(find_pattern_length("???"), 1)
  # extra test cases
  testthat::expect_equal(find_pattern_length("r?g"), 3)
  testthat::expect_equal(find_pattern_length("r?y?r?y?g"), 5)
  testthat::expect_equal(find_pattern_length("b?????????r"), 3)
})

answer_part_1 <- txt |> 
  purrr::map_int(find_pattern_length) |> 
    sum() # 7874
  
testthat::test_that("Part 2 passes all tests", {
  testthat::expect_equal(find_pattern_length("rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r"), 16)
})

answer_part2 <- txt |> 
  purrr::map_chr(1) |> 
  paste0(collapse = "") |> 
  find_pattern() |> 
  length() # 1772
