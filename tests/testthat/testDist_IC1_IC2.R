dist=rbind(c(1,2,3),c(6,19,2),c(2,4,1),c(2,3,9))
fin=rbind(c(1,2),c(3,1),c(3,1),c(1,2))

test_that("Dist_IC1_IC2", {
  expect_equal(Dist_IC1_IC2(dist), fin,tolerance=1e-6)
})
