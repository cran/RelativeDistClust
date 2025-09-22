set.seed(451)
data=rbind(matrix(runif(20,1,5), nrow = 2, ncol = 10),matrix(runif(20,20,30), nrow = 2, ncol = 10),matrix(runif(20,50,70), nrow = 2, ncol = 10))
k=3


distance<- function(vect1, vect2){
  sqrt(sum((vect1-vect2)^2))
}


centers_function<-function(data, grouping){
  center=matrix(0,length(grouping), dim(data)[2])
  for (i in 1:(length(grouping))){

    if(length(grouping[[i]])==1){
      center[i,]=data[grouping[[i]],]
    }else{
      center[i,]=apply(data[grouping[[i]],],2,mean)
    }
  }
  return(center)
}


centr=init_centers_random(data, distance,k,centers_function)


test_that("init_centers_random", {
  expect_equal(dim(centr)[1], k,tolerance=1e-6)
  expect_equal(dim(centr)[2], dim(data)[2],tolerance=1e-6)

})
