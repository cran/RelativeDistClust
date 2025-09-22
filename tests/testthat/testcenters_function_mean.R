set.seed(451)
data=rbind(matrix(runif(20,1,5), nrow = 2, ncol = 10),matrix(runif(20,20,30), nrow = 2, ncol = 10),matrix(runif(20,50,70), nrow = 2, ncol = 10))
data2=data[c(1:4),c(2,3)]

col1=c(mean(data2[c(1,2),1]), mean(data2[c(1,2),2]))
col2=c(mean(data2[c(3,4),1]), mean(data2[c(3,4),2]))

f=rbind(col1, col2)
rownames(f)<-NULL
grouping=list(c(1,2), c(3,4))
S=centers_function_mean(data2, grouping)
dimnames(S)=NULL
dimnames(f)=NULL


test_that("centers_function_mean", {
  expect_equal(S, f,tolerance=1e-6)
})


