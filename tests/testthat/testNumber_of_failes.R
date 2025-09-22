grouping_exact=list(c(1,2,3,4,5),c(6,7),c(8,9))
grouping_obtained=list(c(1,3,7),c(2,4,6),c(8,9,5))



test_that("Number_of_failes", {
  expect_equal(Number_of_failes(grouping_exact, grouping_obtained),4)


})
