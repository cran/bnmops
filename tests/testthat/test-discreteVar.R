

# test get methods
test_that("get methods", {
  expect_equal(discrVar1$getFactors(),c('a','b','c','d'))
  expect_equal(discrVar1$getNPieces(),8)
  expect_equal(length(discrVar2$getDiscreteDistrib()),6)
  expect_equal(discrVar2$getVarType(),'D')
  expect_equal(discrVar3$getParents(),c('V1','V5'))
  expect_equal(discrVar1$getNParents(),3)
  expect_equal(discrVar2$getParentsType(),c('D','D'))
  expect_equal(discrVar1$getChildren(),c('V9'))
})



# test validate method
test_that("validate method", {
  expect_no_error(discrVar0$validate())
  expect_no_error(discrVar1$validate())
  expect_no_error(discrVar2$validate())
  expect_no_error(discrVar3$validate())
  expect_error(discreteVar$new(discreteDistrib=discrDistribVar2,parents=c('V4','V5'),parentsType=c('D','A'),children=c('V7','V8')), "The type of variable")
  expect_error(discreteVar$new(discreteDistrib=discrDistribVar2,parents=c('V4'),parentsType=c('D','D'),children=c('V7','V8')), "must have the same length")
  expect_error(discreteVar$new(discreteDistrib=discrDistribVar2,parents=c('V4','V5'),parentsType=c('D','D'),children=c('V7',NA)), "must be non-missing")
  #expect_error(discrVar7$validate(), "number of states must match")
  #expect_error(discrVar8$validate(), "factors in each piece")
  #expect_error(discrVar9$validate(), "probabilities must add up to 1")
})



# test learn1DiscrParent method
test_that("learn1DiscrParent method", {
  load('fixtures/cleveland.RData')
  load('fixtures/australian.RData')

  discrVar1Cleveland <- discreteVar$new(data=dataCleveland$V3,dataParents=as.data.frame(dataCleveland$V2),parents=c('V2'),parentsType='D',children=NA)

  expect_equal(discrVar1Cleveland$getNPieces(),2)
  expect_equal(discrVar1Cleveland$getFactors(),c('1','2','3','4'))
  expect_equal(discrVar1Cleveland$getParents(),c('V2'))
  expect_equal(discrVar1Cleveland$getNParents(),1)
  expect_equal(discrVar1Cleveland$getParentsType(),c('D'))

  expect_equal(discDistCleveland32a$getProb(),discrVar1Cleveland$getDiscreteDistrib()[[1]]$getProb(),tolerance=0.001)
  expect_equal(discDistCleveland32b$getProb(),discrVar1Cleveland$getDiscreteDistrib()[[2]]$getProb(),tolerance=0.001)
  expect_equal(discDistCleveland32a$getFactors(),discrVar1Cleveland$getDiscreteDistrib()[[1]]$getFactors())
  expect_equal(discDistCleveland32b$getFactors(),discrVar1Cleveland$getDiscreteDistrib()[[2]]$getFactors())


  discrVar2Australian <- discreteVar$new(data=dataAustralian$V5,dataParents=as.data.frame(dataAustralian$V4),parents=c('V4'),parentsType='D',children=NA)

  expect_equal(discrVar2Australian$getNPieces(),3)
  expect_equal(discrVar2Australian$getFactors(),c('1','2','3','4','5','6','7','8','9','10','11','12','13','14'))
  expect_equal(discrVar2Australian$getParents(),c('V4'))
  expect_equal(discrVar2Australian$getNParents(),1)
  expect_equal(discrVar2Australian$getParentsType(),c('D'))

  expect_equal(dataAustralian54a$getProb(),discrVar2Australian$getDiscreteDistrib()[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian54b$getProb(),discrVar2Australian$getDiscreteDistrib()[[2]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian54c$getProb(),discrVar2Australian$getDiscreteDistrib()[[3]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian54a$getFactors(),discrVar2Australian$getDiscreteDistrib()[[1]]$getFactors())
  expect_equal(dataAustralian54b$getFactors(),discrVar2Australian$getDiscreteDistrib()[[2]]$getFactors())
  expect_equal(dataAustralian54c$getFactors(),discrVar2Australian$getDiscreteDistrib()[[3]]$getFactors())


  discrVar3Australian <- discrVar0$learn1DiscrParent(data=dataAustralian$V4,dataParent=as.data.frame(dataAustralian$V5),parent='V5',factorsParent=as.character(1:14))

  expect_equal(dataAustralian45a$getProb(),discrVar3Australian[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45b$getProb(),discrVar3Australian[[2]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45c$getProb(),discrVar3Australian[[3]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45d$getProb(),discrVar3Australian[[4]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45e$getProb(),discrVar3Australian[[5]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45f$getProb(),discrVar3Australian[[6]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45g$getProb(),discrVar3Australian[[7]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45h$getProb(),discrVar3Australian[[8]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45i$getProb(),discrVar3Australian[[9]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45j$getProb(),discrVar3Australian[[10]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45k$getProb(),discrVar3Australian[[11]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45l$getProb(),discrVar3Australian[[12]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45m$getProb(),discrVar3Australian[[13]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian45n$getProb(),discrVar3Australian[[14]]$getProb(),tolerance=0.001)
})




# test learnContinuousParents method
test_that("learnContinuousParents method", {
  v1 = c(1,3,3,3,2,2,3,3,3,1,2,rep(1,10),2,rep(1,8),3,3,2,rep(1,17),2,1,2,1,2,rep(1,5),
         rep(3,6),rep(2,11),1,3,1,3,1,3,1,3,1,3,rep(2,4),rep(3,9))
  set.seed(5)
  v2 = c(sample(0:19,10,replace=T),sample(20:24,30,replace=T),sample(25:29,20,replace=T),
         sample(30:40,40,replace=T))
  data = as.data.frame(cbind(v1,v2))
  set.seed(5)
  data = data[sample(nrow(data)),]

  # al hacerse directamente con learnContinuousParents la solución es una lista de discreteDistrib
  var1 <- discrVar0$learnContinuousParents(data=data$v1,factors=c('1','2','3'),dataParents=as.data.frame(data$v2),parents=c('v2'),dataParentsMin=0,dataParentsMax=40,maxBinarySplits=3,maxTotalSplits=8,quick=FALSE)

  expect_equal(discDistNew1a$getProb(),var1[[1]]$getProb(),tolerance=0.001)
  expect_equal(discDistNew1b$getProb(),var1[[2]]$getProb(),tolerance=0.001)
  expect_equal(discDistNew1c$getProb(),var1[[3]]$getProb(),tolerance=0.001)


  # dataAustralian
  load('fixtures/australian.RData')

  # al hacerse directamente con learnContinuousParents la solución es una lista de discreteDistrib
  var1 <- discrVar0$learnContinuousParents(data=dataAustralian$V1,factors=c('0','1'),dataParents=dataAustralian[,c(3,7)],parents=c('V3','V7'),dataParentsMin=c(0,0),dataParentsMax=c(28.0,28.5),maxBinarySplits=3,maxTotalSplits=64,quick=FALSE)

  expect_equal(dataAustralian137a$getProb(),var1[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian137b$getProb(),var1[[2]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian137c$getProb(),var1[[3]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian137d$getProb(),var1[[4]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian137e$getProb(),var1[[5]]$getProb(),tolerance=0.001)


  var2 <- discrVar0$learnContinuousParents(data=dataAustralian$V1,factors=c('0','1'),dataParents=dataAustralian[,c(3,7)],parents=c('V3','V7'),dataParentsMin=c(0,0),dataParentsMax=c(28.0,28.5),maxBinarySplits=3,maxTotalSplits=64,quick=TRUE)

  expect_equal(dataAustralian137f$getProb(),var2[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian137c$getProb(),var2[[2]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian137d$getProb(),var2[[3]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian137e$getProb(),var2[[4]]$getProb(),tolerance=0.001)
})





# test learn method
test_that("learn method with mixed parents", {
  load('fixtures/hungarian.RData')
  data25 = dataHungarian[,c(2,5)]
  discrVar3 = discreteVar$new(data=dataHungarian$V3,dataParents=data25,parents=c('V2','V5'),parentsType=c('D','C'),children='V8')

  expect_equal(discrVar3$getNPieces(),4)
  expect_equal(discrVar3$getFactors(),c('1','2','3','4'))
  expect_equal(discrVar3$getParents(),c('V2','V5'))
  expect_equal(discrVar3$getNParents(),2)
  expect_equal(discrVar3$getParentsType(),c('D','C'))

  expect_equal(dataHungarian325a$getProb(),discrVar3$getDiscreteDistrib()[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian325b$getProb(),discrVar3$getDiscreteDistrib()[[2]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian325c$getProb(),discrVar3$getDiscreteDistrib()[[3]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian325d$getProb(),discrVar3$getDiscreteDistrib()[[4]]$getProb(),tolerance=0.001)
})





# test learn method
test_that("learn method with one discrete and three continuous parents", {
  load('fixtures/hungarian.RData')
  data4568 = dataHungarian[,c(4,5,6,8)]
  discrVar2 = discreteVar$new(data=dataHungarian$V2,dataParents=data4568,parents=c('V4','V5','V6','V8'),parentsType=c('C','C','D','C'),children=c('V7','V9'))

  expect_equal(discrVar2$getNPieces(),17)
  expect_equal(discrVar2$getFactors(),c('0','1'))
  expect_equal(discrVar2$getParents(),c('V4','V5','V6','V8'))
  expect_equal(discrVar2$getNParents(),4)
  expect_equal(discrVar2$getParentsType(),c('C','C','D','C'))

  expect_equal(dataHungarian24568a$getProb(),discrVar2$getDiscreteDistrib()[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568b$getProb(),discrVar2$getDiscreteDistrib()[[2]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568c$getProb(),discrVar2$getDiscreteDistrib()[[3]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568d$getProb(),discrVar2$getDiscreteDistrib()[[4]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568e$getProb(),discrVar2$getDiscreteDistrib()[[5]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568f$getProb(),discrVar2$getDiscreteDistrib()[[6]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568g$getProb(),discrVar2$getDiscreteDistrib()[[7]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568h$getProb(),discrVar2$getDiscreteDistrib()[[8]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568i$getProb(),discrVar2$getDiscreteDistrib()[[9]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568j$getProb(),discrVar2$getDiscreteDistrib()[[10]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568k$getProb(),discrVar2$getDiscreteDistrib()[[11]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568l$getProb(),discrVar2$getDiscreteDistrib()[[12]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568m$getProb(),discrVar2$getDiscreteDistrib()[[13]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568n$getProb(),discrVar2$getDiscreteDistrib()[[14]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568o$getProb(),discrVar2$getDiscreteDistrib()[[15]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568p$getProb(),discrVar2$getDiscreteDistrib()[[16]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568q$getProb(),discrVar2$getDiscreteDistrib()[[17]]$getProb(),tolerance=0.001)
})




# test learn method
test_that("learn method with no parents", {
  expect_equal(contVar5$getDom(),c(0,20),tolerance=0.001)
  expect_equal(discrVar4$getFactors(),c('a','b','c','d','e','f'))
  expect_equal(discrVar4$getDiscreteDistrib()[[1]]$getProb(),c(0.15,0.3,0.05,0.05,0.1,0.35),tolerance=0.001)

  expect_equal(discrVar5$getFactors(),c('0','1','3','4'))
  expect_equal(discrVar5$getDiscreteDistrib()[[1]]$getProb(),c(0.7058824,0.1176471,0.1176471,0.05882353),tolerance=0.001)
})




# test learn method
test_that("learn methods without parentsType", {
  load('fixtures/hungarian.RData')
  data4568 = dataHungarian[,c(4,5,6,8)]
  discrVar2 = discreteVar$new(data=dataHungarian$V2,dataParents=data4568,parents=c('V4','V5','V6','V8'),children=c('V7','V9'))

  expect_equal(discrVar2$getNParents(),4)
  expect_equal(discrVar2$getParentsType(),c('C','C','D','C'))
  expect_equal(dataHungarian24568a$getProb(),discrVar2$getDiscreteDistrib()[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568b$getProb(),discrVar2$getDiscreteDistrib()[[2]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568c$getProb(),discrVar2$getDiscreteDistrib()[[3]]$getProb(),tolerance=0.001)
  expect_equal(dataHungarian24568d$getProb(),discrVar2$getDiscreteDistrib()[[4]]$getProb(),tolerance=0.001)



})



# test predict method
test_that("predict method", {
  d1 = data.frame(c(6,7,1,2,5,8),c('no','no','yes','no','yes','no'),c('0','1','1','1','0','0'))
  d2 = data.frame(c('no','no','yes','yes','no'),c('b','c','b','a','a'))

  expect_equal(discrVar1$predict(data=c('a','d','a','c','b','c'),dataParents=d1), c(0.1,0.1,0.1,0.4,0.2,0.6))
  expect_equal(discrVar2$predict(data=c('f1','f1','f2','f1','f2'),dataParents=d2), c(0.6,0.2,0.9,0.7,0.6))
  expect_equal(discrVar4$predict(data=c('b','c','f','e','e','f','a')), c(0.3,0.05,0.35,0.1,0.1,0.35,0.15))
  expect_error(discrVar2$predict(data=c('f3','f1','f2','f1','f2'),dataParents=d2), "belong to any of the factors")
})




# test simulate method
test_that("simulate method", {
  load('fixtures/australian.RData')
  discVar1Australian <- discreteVar$new(data=dataAustralian$V4,dataParents=dataAustralian[,8:9],parents=c('V8','V9'),parentsType=c('D','D'),children=NA)
  p1 <- data.frame(c(rep(0,5),1,1,rep(0,5),rep(1,4),0,0,1,1),c(1,1,0,0,rep(1,10),rep(0,5),1))
  p2 <- data.frame(c(rep(0,12),rep(1,4),0,0,1,1),c(1,1,0,0,rep(1,12),0,0,1,1))

  expect_equal(discVar1Australian$simulate(n=20,dataParents=p1,seed=20), c('1','2','1','1','2','1','2','2','1','1',rep('2',4),'1','1',rep('2',3),'1'))
  expect_equal(discVar1Australian$simulate(n=20,dataParents=p2,seed=20), c('1','2','1','1','2','2','1','1',rep('2',4),'1',rep('2',5),'1','1'))
})





# test bic method
test_that("bic method", {
  d1 = data.frame(c(6,7,1,2,5,8),c(4,8,8,8,5,6))
  expect_error(discrVar4$bic(), "variable must be specified")
  expect_error(discrVar2$bic(c('f1','f1','f1','f2')), "variable and parents must be specified")
  expect_equal(discrVar3$bic(c('blue','blue','yellow','blue','yellow','green'),d1),-5.69897,tolerance=0.001)
  expect_equal(discrVar4$bic(c('a','d','a','f','f','f','f','b','a','e')),-9.619363,tolerance=0.001)
})




# test selectDiscreteDistrib method
test_that("selectDiscreteDistrib method", {
  df = as.data.frame(cbind(c(3,7,7,1,2,6,8,4),c('yes','no','yes','yes','no','no','no','no'),c(1,1,0,1,0,1,0,1)))
  df2 = as.data.frame(cbind(c(3,7,7,1,2,6,8,4),c('yes','no','yes','yes','no','no','no','no'),c(2,1,0,1,0,1,0,1)))
  expect_equal(discrVar1$selectDiscreteDistrib(df),c(2,8,5,2,3,8,7,4))
  expect_error(discrVar1$selectDiscreteDistrib(df2), "do not cover all the options")
})




