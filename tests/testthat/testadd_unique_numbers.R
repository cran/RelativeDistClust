mi_vector <- c(1, 2, 3, 4, 5)
num1 <- 3
num2 <- 10



test_that("add_unique_numbers", {
  expect_equal(add_unique_numbers(mi_vector, num1, num2), c(1,2,3,4,5,10),tolerance=1e-6)
})
