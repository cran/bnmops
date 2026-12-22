

# test get methods
test_that("get methods", {
  expect_equal(variable11$getVarType(),'P-C')
  expect_equal(variable11$getParents(),c('V1','V3'))
  expect_equal(variable15$getNParents(),4)
  expect_equal(variable13$getNParentsDisc(),1)
  expect_equal(variable13$getNParentsCont(),2)
  expect_equal(variable11$getNParentsCont(),0)
  expect_equal(variable14$getNParentsPsCont(),2)
  expect_equal(variable14$getParentsType(),c('P-C','P-C','D','C'))
  expect_equal(variable13$getChildren(),c('V6'))
})




# test computeVarType method
test_that("computeVarType methods", {
  load('fixtures/australian.RData')
  expect_equal(computeVarType(dataAustralian[,10]),'P-C')
  expect_equal(computeVarType(dataAustralian[,1]),'D')
  expect_equal(computeVarType(dataAustralian[,2]),'C')
})



# test validate method
test_that("validate method", {
  expect_error(variable$new(varType='D',parents=c('V1','V2','V3'),parentsType=c('A','C','C'),children='V8'), "type of variable")
  expect_error(variable$new(varType='B',parents=c('V1','V2','V3'),parentsType=c('D','C','C'),children='V8'), "type of variable")
  expect_error(variable$new(varType='D',parents=c('V1','V2','V3'),parentsType=c('P-C','C','C'),children=8), "children must be character")
  expect_error(variable$new(varType='C',parents=c('V1','V2'),parentsType=c('D','P-C','C'),children='V8'), "parameters related to parents")
  expect_error(variable$new(varType='D',parents=c('V1','V2','V3',NA),parentsType=c('C','C','C','D'),children='V8'), "must be non-missing")
  expect_error(variable$new(varType='D',parents=c('V1','V3'),parentsType=c('P-C'),children=c('V5',NA)), "must be non-missing")
  expect_no_error(variable10$validate())
  expect_no_error(variable11$validate())
  expect_no_error(variable12$validate())
  expect_no_error(variable15$validate())
})


# test discretize method
test_that("discretize method", {
  expect_error(discretizeVar(dataDiscretize,method='other'),"split points must be specified ")
  expect_equal(d1Discretize[[1]],splitPoints1Discretize,tolerance=0.001)
  expect_equal(unname(d2Discretize[[1]]),splitPoints2Discretize,tolerance=0.001)
  expect_equal(d3Discretize[[1]],splitPoints3Discretize,tolerance=0.001)
  expect_equal(d4Discretize[[1]],splitPoints4Discretize,tolerance=0.001)
  expect_equal(d1Discretize[[2]],x1Discretize)
  expect_equal(d2Discretize[[2]],x2Discretize)
  expect_equal(d3Discretize[[2]],x3Discretize)
  expect_equal(d4Discretize[[2]],x4Discretize)
})




# test learn method
test_that("learn methods", {
  load('fixtures/australian.RData')
  dataAustralian134 = dataAustralian[,c(1,3,4)]
  dataAustralian12 = dataAustralian[,c(1,2)]
  dataAustralian1112 = dataAustralian[,c(11,12)]

  variable1 = variable10$learn(data=dataAustralian[,2],dataParents=dataAustralian134,parents=c('V1','V3','V4'),children='V7')

  expect_equal(variable1$getVarType(),'C')
  expect_equal(variable1$getNPieces(),13)
  expect_equal(variable1$getDom(),c(13.75,80.25))
  expect_equal(variable1$getMaxDeg(),4)
  expect_equal(variable1$getParents(),c('V1','V3','V4'))
  expect_equal(variable1$getNParents(),3)
  expect_equal(variable1$getParentsType(),c('D','C','D'))
  expect_equal(tmopAustralian2134a$getDom(),variable1$getMop()[[7]]$getDom(),tolerance=0.001)
  expect_equal(tmopAustralian2134b$getDom(),variable1$getMop()[[8]]$getDom(),tolerance=0.001)
  expect_equal(tmopAustralian2134c$getDom(),variable1$getMop()[[9]]$getDom(),tolerance=0.001)
  expect_equal(tmopAustralian2134d$getDom(),variable1$getMop()[[5]]$getDom(),tolerance=0.001)
  expect_equal(tmopAustralian2134e$getDom(),variable1$getMop()[[6]]$getDom(),tolerance=0.001)
  expect_equal(tmopAustralian2134a$getMopPiece()[[1]]$getCoef(),unname(variable1$getMop()[[7]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134a$getMopPiece()[[2]]$getCoef(),unname(variable1$getMop()[[7]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134a$getMopPiece()[[3]]$getCoef(),unname(variable1$getMop()[[7]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134b$getMopPiece()[[1]]$getCoef(),unname(variable1$getMop()[[8]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134b$getMopPiece()[[2]]$getCoef(),unname(variable1$getMop()[[8]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134b$getMopPiece()[[3]]$getCoef(),unname(variable1$getMop()[[8]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134c$getMopPiece()[[1]]$getCoef(),unname(variable1$getMop()[[9]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134c$getMopPiece()[[2]]$getCoef(),unname(variable1$getMop()[[9]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134c$getMopPiece()[[3]]$getCoef(),unname(variable1$getMop()[[9]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134d$getMopPiece()[[1]]$getCoef(),unname(variable1$getMop()[[5]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134d$getMopPiece()[[2]]$getCoef(),unname(variable1$getMop()[[5]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134d$getMopPiece()[[3]]$getCoef(),unname(variable1$getMop()[[5]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134e$getMopPiece()[[1]]$getCoef(),unname(variable1$getMop()[[6]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134e$getMopPiece()[[2]]$getCoef(),unname(variable1$getMop()[[6]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian2134e$getMopPiece()[[3]]$getCoef(),unname(variable1$getMop()[[6]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)

  variable2 = variable10$learn(data=dataAustralian[,4],dataParents=dataAustralian12,parents=c('V1','V2'),children='V5')

  expect_equal(variable2$getVarType(),'D')
  expect_equal(variable2$getNPieces(),4)
  expect_equal(variable2$getFactors(),c('1','2','3'))
  expect_equal(variable2$getParents(),c('V1','V2'))
  expect_equal(variable2$getNParents(),2)
  expect_equal(variable2$getParentsType(),c('D','C'))
  expect_equal(dataAustralian412a$getProb(),variable2$getDiscreteDistrib()[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian412b$getProb(),variable2$getDiscreteDistrib()[[2]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian412c$getProb(),variable2$getDiscreteDistrib()[[3]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian412d$getProb(),variable2$getDiscreteDistrib()[[4]]$getProb(),tolerance=0.001)

  variable3 = variable10$learn(data=dataAustralian[,10],discretize=TRUE,dataParents=dataAustralian1112,parents=c('V11','V12'),children='V5',discretizeMethod='equal-width',nFactors=5)

  expect_equal(variable3$getNPieces(),6)
  expect_equal(variable3$getFactors(),c('1','2','3','4','5'))
  expect_equal(variable3$getChildren(),c('V5'))
  expect_equal(variable3$getParents(),c('V11','V12'))
  expect_equal(variable3$getNParents(),2)
  expect_equal(variable3$getParentsType(),c('D','D'))
  expect_equal(variable3$getDom(),c(0,67))
  expect_equal(variable3$getSplitPoints(),c(0,13.4,26.8,40.2,53.6,67),tolerance=0.001)
  expect_equal(dataAustralian101112a$getProb(),variable3$getDiscreteDistrib()[[1]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian101112b$getProb(),variable3$getDiscreteDistrib()[[2]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian101112c$getProb(),variable3$getDiscreteDistrib()[[3]]$getProb(),tolerance=0.001)
  expect_equal(dataAustralian101112d$getProb(),variable3$getDiscreteDistrib()[[4]]$getProb(),tolerance=0.001)
})









