set.seed(231)
data1=gtools::rdirichlet(10,c(1,1,1,4,4))
data=t(data1)
grouping=list(c(1,2,3),c(4,5))


data_transfor=data
centro_1=rep(0,dim(data)[2])
centro_2=rep(0,dim(data)[2])
vect=matrix(0,dim(data)[2],3)
vect2=matrix(0,dim(data)[2],2)
for(col in 1:(dim(data)[2])){

  vect[col,]=c(RelativeDistance(data_transfor[1,col], data_transfor[2,col])+RelativeDistance(data_transfor[1,col], data_transfor[3,col]),
               RelativeDistance(data_transfor[2,col], data_transfor[1,col])+RelativeDistance(data_transfor[2,col], data_transfor[3,col]),
               RelativeDistance(data_transfor[3,col], data_transfor[1,col])+RelativeDistance(data_transfor[3,col], data_transfor[2,col]))

  centro_1[col]=data[which.min( vect[col,]), col]

  vect2[col, ]=c(   RelativeDistance(data_transfor[4,col], data_transfor[5,col]),   RelativeDistance(data_transfor[5,col], data_transfor[4,col]) )

  centro_2[col]=data[c(4,5)[which.min( vect2[col,])], col]

}

centro_ob=rbind(centro_1,centro_2)
rownames(centro_ob)<-NULL
dimnames(centro_ob)<-NULL

test_that("centers_function_RelativeDistance", {
  expect_equal(centers_function_RelativeDistance(data, grouping), centro_ob,tolerance=1e-6)
})
