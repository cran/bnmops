
# test get methods
test_that("get methods", {
  expect_equal(psContinuousVar2$getFactors(),c('1','2'))
  expect_equal(psContinuousVar2$getNPieces(),9)
  expect_equal(length(psContinuousVar3$getDiscreteDistrib()),4)
  expect_equal(psContinuousVar3$getVarType(),'P-C')
  expect_equal(psContinuousVar3$getParents(),c('V1','V2'))
  expect_equal(psContinuousVar1$getNParents(),1)
  expect_equal(psContinuousVar1$getParentsType(),c('C'))
  expect_equal(psContinuousVar1$getChildren(),c('V4'))
  expect_equal(psContinuousVar2$getDom(),c(1,5))
  expect_equal(psContinuousVar2$getSplitPoints(),c(1,4,5))
})



# test validate method
test_that("validate method", {
  expect_no_error(psContinuousVar0$validate())
  expect_no_error(psContinuousVar1$validate())
  expect_no_error(psContinuousVar2$validate())
  expect_no_error(psContinuousVar3$validate())
  expect_no_error(psContinuousVar5$validate())
  expect_error(psContinuousVar$new(dom=c(0,8),splitPoints=c(1,2,3,8),discreteDistrib=discrDistribVar1,parents='V3',parentsType='C',children='V4'), "must be the domain")
  expect_error(psContinuousVar$new(dom=c(0,NA),splitPoints=c(1,2,3,8),discreteDistrib=discrDistribVar1,parents='V3',parentsType='C',children='V4'), "domain must be non-missing")
  expect_error(psContinuousVar$new(dom=c(10,8),splitPoints=c(0,2,3,8),discreteDistrib=discrDistribVar1,parents='V3',parentsType='C',children='V4'), "domain must be a valid interval")
})



# test learn1DiscrParent method
test_that("learn1DiscrParent method", {
  expect_equal(psContinuousVar5$getNPieces(),2)
  expect_equal(psContinuousVar5$getFactors(),c('1','2','3'))
  expect_equal(psContinuousVar5$getParents(),c('V5'))
  expect_equal(psContinuousVar5$getNParents(),1)
  expect_equal(psContinuousVar5$getParentsType(),c('D'))
  expect_equal(psContinuousVar5$getDom(),c(0,10))
  expect_equal(psContinuousVar5$getSplitPoints(),c(0,3,5,10))

  expect_equal(discDistPsContVar51$getProb(),psContinuousVar5$getDiscreteDistrib()[[1]]$getProb(),tolerance=0.001)
  expect_equal(discDistPsContVar52$getProb(),psContinuousVar5$getDiscreteDistrib()[[2]]$getProb(),tolerance=0.001)
})





# test learnContinuousParents method
test_that("learnContinuousParents method", {
  # dataAustralian
  load('fixtures/australian.RData')

  var1 <- psContinuousVar$new(data=dataAustralian$V13,discretize=TRUE,nFactors=3,dataParents=as.data.frame(dataAustralian$V2),parents='V2',parentsType='C',children='V1')

  expect_equal(var1$getNPieces(),2)
  expect_equal(var1$getFactors(),c('1','2','3'))
  expect_equal(var1$getChildren(),c('V1'))
  expect_equal(var1$getParents(),c('V2'))
  expect_equal(var1$getNParents(),1)
  expect_equal(var1$getParentsType(),c('C'))
  expect_equal(var1$getDom(),c(0,2000))
  expect_equal(var1$getSplitPoints(),c(0,666.6667,1333.333,2000),tolerance=0.001)

  expect_equal(dataAustralian132a$getProb(),var1$getDiscreteDistrib()[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian132b$getProb(),var1$getDiscreteDistrib()[[2]]$getProb(),tolerance=0.001)

  var2 <- psContinuousVar$new(data=dataAustralian$V13,discretize=TRUE,nFactors=5,dataParents=as.data.frame(dataAustralian$V2),parents='V2',parentsType='C',children='V1')

  expect_equal(var2$getNPieces(),2)
  expect_equal(var2$getFactors(),c('1','2','3','4','5'))
  expect_equal(var2$getChildren(),c('V1'))
  expect_equal(var2$getParents(),c('V2'))
  expect_equal(var2$getNParents(),1)
  expect_equal(var2$getParentsType(),c('C'))
  expect_equal(var2$getDom(),c(0,2000))
  expect_equal(var2$getSplitPoints(),c(0,400,800,1200,1600,2000))

  expect_equal(dataAustralian132c$getProb(),var2$getDiscreteDistrib()[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian132d$getProb(),var2$getDiscreteDistrib()[[2]]$getProb(),tolerance=0.001)
})





# test learn method
test_that("learn method with mixed parents", {
  # dataAustralian
  load('fixtures/australian.RData')
  data78 = dataAustralian[,7:8]
  var1 <- psContinuousVar$new(data=dataAustralian$V14,discretize=TRUE,discretizeMethod='equal-frequency',dataParents=data78,parents=c('V7','V8'),parentsType=c('C','D'),children=c('V2','V3'))

  expect_equal(var1$getNPieces(),5)
  expect_equal(var1$getFactors(),c('1','2','3'))
  expect_equal(var1$getChildren(),c('V2','V3'))
  expect_equal(var1$getParents(),c('V7','V8'))
  expect_equal(var1$getNParents(),2)
  expect_equal(var1$getParentsType(),c('C','D'))
  expect_equal(var1$getDom(),c(1,100001))
  expect_equal(var1$getSplitPoints(),c(1,51,601,100001),tolerance=0.001)

  expect_equal(dataAustralian1478a$getProb(),var1$getDiscreteDistrib()[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian1478b$getProb(),var1$getDiscreteDistrib()[[2]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian1478c$getProb(),var1$getDiscreteDistrib()[[3]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian1478d$getProb(),var1$getDiscreteDistrib()[[4]]$getProb(),tolerance=0.001)
})



# test learn method
test_that("learn method with no parents", {
  expect_equal(psContinuousVar4$getDom(), c(5,20))
  expect_equal(psContinuousVar4$getFactors(), c('1','2','3'))
  expect_equal(psContinuousVar4$getSplitPoints(), c(5,7,10,20))
  expect_equal(psContinuousVar4$getDiscreteDistrib()[[1]]$getProb(), c(0.1,0.8,0.1),tolerance=0.001)

  expect_equal(psContinuousVar6$getDom(), c(0,16))
  expect_equal(psContinuousVar6$getFactors(), c('1','2','3','4'))
  expect_equal(psContinuousVar6$getSplitPoints(), c(0,4,8,12,16))
  expect_equal(psContinuousVar6$getDiscreteDistrib()[[1]]$getProb(), c(0.27586207,0.51724138,0.03448276,0.17241379),tolerance=0.001)
})




# test predict method
test_that("predict method", {
  d1 = data.frame(c(1,2,4.5,3,4.2))
  d3 = data.frame(c('f1','f2','f1','f1','f2','f2','f1','f2','f1','f1'),c('yes','yes','yes','no','yes','no','no','no','yes','no'))

  expect_equal(psContinuousVar1$predict(data=c(7,1,6,1,2.5),dataParents=d1,discretize=TRUE), c(0.5,0.2,0.2,0.2,0.1))
  expect_equal(psContinuousVar1$predict(data=c(1,1,3,3,2),dataParents=d1,discretize=FALSE), c(0.2,0.2,0.2,0.5,0.1))
  expect_equal(psContinuousVar3$predict(data=c(9,9,7,7,5,5,3,3,1,1),dataParents=d3,discretize=TRUE), c(0.2,0.1,0.2,0.2,0.3,0.1,0.5,0.1,0.4,0.1))
  expect_equal(psContinuousVar3$predict(data=c(4,4,3,3,2,2,2,2,1,1),dataParents=d3,discretize=FALSE), c(0.2,0.1,0.2,0.2,0.3,0.1,0.5,0.1,0.4,0.1))
  expect_equal(psContinuousVar4$predict(data=c(3,3,1,2,2,3),discretize=FALSE), c(0.1,0.1,0.1,0.8,0.8,0.1))
  expect_equal(psContinuousVar4$predict(data=c(15,17,6,7,8,9),discretize=TRUE), c(0.1,0.1,0.1,0.1,0.8,0.8))
  expect_error(psContinuousVar3$predict(data=c(1,2,5),dataParents=d3,discretize=FALSE), "belong to any of the factors")
  expect_error(psContinuousVar3$predict(data=c(6,1,-1),dataParents=d3,discretize=TRUE), "inside the domain")
})





