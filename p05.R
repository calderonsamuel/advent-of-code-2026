
# my first idea was to use a R6 class
Microwave <- R6::R6Class(
  classname = "Microwave", 
  public = list(
    value = 0,
    append = function(number) {
      self$value <- self$value * 10 + number
      invisible(self)
    },
    multiply = function(number) {
      self$value <- self$value * number
      invisible(self)
    },
    divide = function(number) {
      self$value <- self$value %/% number
      invisible(self)
    },
    replace = function(target, replacement) {
      self$value <- gsub(
        pattern = target, 
        replacement = replacement, 
        x = self$value
      ) |> 
        as.integer()

      invisible(self)
    },
    to_octal = function() {
      self$value <- as.octmode(self$value) |> 
        as.character() |> 
        as.integer()

      invisible(self)
    },
    backspace = function() {
      self$value <- self$value %/% 10
      invisible(self)
    }
  ) 
)

# but this would be awkward for the combinatorial step
test1 <- Microwave$new()
test1$append(9)$to_octal()$backspace()$value

# poor man's box module. 
# since this is purely functional will make easier to compose operations
catalog <- list(
  append = function(x, number) {
    x * 10 + number
  },
  multiply = function(x, number) {
    x * number
  },
  divide = function(x, number) {
    x %/% number
  },
  replace = function(x, target, replacement) {
    gsub(
      pattern = target, 
      replacement = replacement, 
      x = x
    ) |> 
      as.integer()
  },
  to_octal = function(x) {
    as.octmode(x) |> 
      as.character() |> 
      as.integer()
  },
  backspace = function(x) {
    x %/% 10
  }
)

testthat::test_that("support all operations", {
  testthat::expect_equal(0 |> catalog$append(3) |> catalog$append(3), 33)
  testthat::expect_equal(0 |> catalog$multiply(11), 0)
  testthat::expect_equal(123 |> catalog$multiply(11), 1353)
  testthat::expect_equal(118 |> catalog$divide(7), 16)
  testthat::expect_equal(118 |> catalog$divide(7) |> catalog$divide(7), 2)
  testthat::expect_equal(catalog$replace(101, 1, 8), 808)
  testthat::expect_equal(catalog$replace(0, 0, 8), 8)
  testthat::expect_equal(catalog$to_octal(123), 173)
  testthat::expect_equal(catalog$to_octal(123) |> catalog$to_octal(), 255)
  testthat::expect_equal(catalog$backspace(1), 0)
  testthat::expect_equal(catalog$backspace(26), 2)
  testthat::expect_equal(catalog$backspace(26) |> catalog$backspace(), 0)
})


# here I hard code the operations from the input (aka buttons)
allowed_operations <- list(
  function(x) catalog$append(x, 9),
  function(x) catalog$replace(x, 0, 2),
  function(x) catalog$replace(x, 1, 9),
  function(x) catalog$multiply(x, 7),
  function(x) catalog$backspace(x),
  function(x) catalog$divide(x, 2),
  function(x) catalog$multiply(x, 8),
  function(x) catalog$append(x, 4),
  function(x) catalog$to_octal(x)
)

run_composed <- function(r, button_operations) {
  # getting all r-length combinations (aka button presses)
  all_permutations <- gtools::permutations(length(button_operations), r = r, repeats.allowed = TRUE)
  
  iterable <- list()
  
  for(i in seq_len(nrow(all_permutations))) {
    iterable[[i]] <- all_permutations[i,]
  }
  
  # this is the beauty of functional programming. is the same as piping putton presses
  iterable |> 
    purrr::map_dbl(\(x) purrr::compose(!!!button_operations[x])(0)) |> 
    unique()
}

distinct_results <- integer()

for (i in seq_len(3)) {
  distinct_results <- unique(c(distinct_results, run_composed(i, allowed_operations)))
}

answer_part_1 <- sum(distinct_results) # 21013


# for part 2, we need to slightly modify our operations

revert_safely <- function(x, old) {
  if (x > 9999) return(old) else return(x)
}

# this looks like a tiny CPU
cpu <- list(
  append_9 = function(x) catalog$append(x, 9) |> revert_safely(x),
  replace_0_2 = function(x) catalog$replace(x, 0, 2),
  replace_1_9 = function(x) catalog$replace(x, 1, 9),
  multiply_by_7 = function(x) catalog$multiply(x, 7) |> revert_safely(x),
  backspace = catalog$backspace,
  divide_by_2 = function(x) catalog$divide(x, 2),
  multiply_by_8 = function(x) catalog$multiply(x, 8) |> revert_safely(x),
  append_4 = function(x) catalog$append(x, 4) |> revert_safely(x),
  to_octal = function(x) catalog$to_octal(x) |> revert_safely(x)
)



# searching for a way to get the number 1
number_one <-function() cpu$append_9(0) |> cpu$to_octal() |> cpu$backspace()
number_two <- function()
number_one()

14 |> instructions$multiply_by_8() |> catalog$to_octal()

chain1 <- function(x) cpu$append_4(x) |> cpu$divide_by_2()
chain1(100)


chain1 <- function(x) x |> cpu$append_4() |> cpu$divide_by_2()
chain2 <- function(x) x |> cpu$append_4() |> cpu$divide_by_2() |> cpu$divide_by_2()
chain3 <- function(x) x |> cpu$append_4() |> cpu$divide_by_2() |> cpu$divide_by_2() |> cpu$divide_by_2()

first_thousand_chain_1 <- 1:10 |> purrr::map_dbl(chain1)
first_thousand_chain_2 <- 1:10 |> purrr::map_dbl(chain2)
first_thousand_chain_3 <- 1:10 |> purrr::map_dbl(chain3)


which((!1:10 %in% first_thousand_chain_1) &(!1:10 %in% first_thousand_chain_2) & (!1:10 %in% first_thousand_chain_3))
1:999 |> purrr::map_dbl(chain3)

c(first_thousand_chain_1, first_thousand_chain_2, first_thousand_chain_3) |> unique() |> sort()

chain4 <- function(x) x |> cpu$append_9() |> cpu$divide_by_2()
chain5 <- function(x) x |> cpu$to_octal() |> cpu$divide_by_2()
purrr::map_dbl(1:10, chain5)

# yep, clearly stuck here
