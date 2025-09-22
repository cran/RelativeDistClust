vect=c(1,1,1,1,1,2,2,2,2,2,3,3,3,3,3)
fin=list(c(1,2,3,4,5), c(6,7,8,9,10), c(11,12,13,14,15))
names(fin)=c("1","2", "3")


test_that("vector_a_lista", {
  expect_equal(vector_a_lista(vect), fin,tolerance=1e-6)
})
