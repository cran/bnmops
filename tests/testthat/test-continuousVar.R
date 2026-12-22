

# test get methods
test_that("get methods", {
  expect_equal(contVar1$getDom(),c(0,10))
  expect_equal(contVar1$getMaxDeg(),3)
  expect_equal(contVar1$getNPieces(),6)
  expect_equal(length(contVar2$getMop()),12)
  expect_equal(contVar2$getVarType(),'C')
  expect_equal(contVar3$getParents(),c('V1','V5'))
  expect_equal(contVar1$getNParents(),2)
  expect_equal(contVar2$getParentsType(),c('C','D','D'))
  expect_equal(contVar3$getChildren(),'V6')
})




# test validate method
test_that("validate method", {
  expect_no_error(contVar0$validate())
  expect_no_error(contVar1$validate())
  expect_no_error(contVar2$validate())
  expect_no_error(contVar3$validate())
  expect_error(continuousVar$new(mop=mopsVar1,parents=c('V3','V4'),parentsType=c('C','E'),children=c('V5')), "The type of variable")
  expect_error(continuousVar$new(mop=mopsVar1,parents=c('V3'),parentsType=c('C','C'),children=c('V5')), "must have the same length")
  expect_error(continuousVar$new(mop=mopsVar1,parents=c('V3','V4'),parentsType=c('C','D'),children=c('V2',NA)), "must be non-missing")
  #expect_error(contVar9$validate(), "domain in each mop must be the same")
  #expect_error(contVar12$validate(), "number of states must match")
})



# test learn1DiscrParent method
test_that("learn1DiscrParent method", {
  load('fixtures/australian.RData')
  mopContVar4A1 <- mop$new(list(mopPiece$new(dom=c(0,3),coef=c(1,2,1))),parents='V1',stateParents=list(c(5,10)))
  mopContVar4A2 <- mop$new(list(mopPiece$new(dom=c(0,3),coef=c(3,1))),parents='V1',stateParents=list(c(0,1)))

  contVar4Australian <- contVar0$learn1DiscrParent(data=dataAustralian$V2,dataMin=min(dataAustralian$V2),dataMax=max(dataAustralian$V2),maxDegree=7,parent='V1',dataParent=dataAustralian$V1,factorsParent=c(0,1),stateParents=list(list(c(0,5)),list(c(5,10))),fittedMops=list(mopContVar4A1,mopContVar4A2))

  # al hacerse directamente con learn1DiscrParent la solución es una lista de mops
  expect_equal(tmopAustralian21a$getMopPiece()[[1]]$getCoef(),unname(contVar4Australian[[1]][[1]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian21a$getMopPiece()[[2]]$getCoef(),unname(contVar4Australian[[1]][[1]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian21a$getMopPiece()[[3]]$getCoef(),unname(contVar4Australian[[1]][[1]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(mopContVar4A1$getMopPiece()[[1]]$getCoef(),unname(contVar4Australian[[1]][[2]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(contVar4Australian[[2]],1)
})


# test learnContinuousParents method
test_that("learnContinuousParents method", {
  load('fixtures/cleveland.RData')
  data48 = dataCleveland[,c(4,8)]

  # al hacerse directamente con learnContinuousParents la solución es una lista de mops
  contVar1Cleveland <- contVar0$learnContinuousParents(data=dataCleveland$V1,dataParents=data48,parents=c('V4','V8'),dataParentsMin=sapply(data48,min),dataParentsMax=sapply(data48,max),maxBinarySplits=3,maxTotalSplits=8,quick=FALSE,quickTmop=FALSE)

  expect_equal(tmopCleveland148a$getDom(),contVar1Cleveland[[1]]$getDom(),tolerance=0.001)

  expect_equal(tmopCleveland148a$getStateParents()[[1]],contVar1Cleveland[[1]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland148a$getStateParents()[[2]],contVar1Cleveland[[1]]$getStateParents()[[2]],tolerance=0.001)
  expect_equal(tmopCleveland148b$getStateParents()[[1]],contVar1Cleveland[[2]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland148b$getStateParents()[[2]],contVar1Cleveland[[2]]$getStateParents()[[2]],tolerance=0.001)
  expect_equal(tmopCleveland148c$getStateParents()[[1]],contVar1Cleveland[[3]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland148c$getStateParents()[[2]],contVar1Cleveland[[3]]$getStateParents()[[2]],tolerance=0.001)
  expect_equal(tmopCleveland148d$getStateParents()[[1]],contVar1Cleveland[[4]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland148d$getStateParents()[[2]],contVar1Cleveland[[4]]$getStateParents()[[2]],tolerance=0.001)
  expect_equal(tmopCleveland148e$getStateParents()[[1]],contVar1Cleveland[[5]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland148e$getStateParents()[[2]],contVar1Cleveland[[5]]$getStateParents()[[2]],tolerance=0.001)

  expect_equal(tmopCleveland148a$getMopPiece()[[1]]$getCoef(),contVar1Cleveland[[1]]$getMopPiece()[[1]]$getCoef(),tolerance=0.001)
  expect_equal(tmopCleveland148a$getMopPiece()[[2]]$getCoef(),unname(contVar1Cleveland[[1]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148a$getMopPiece()[[3]]$getCoef(),unname(contVar1Cleveland[[1]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148b$getMopPiece()[[1]]$getCoef(),unname(contVar1Cleveland[[2]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148b$getMopPiece()[[2]]$getCoef(),unname(contVar1Cleveland[[2]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148b$getMopPiece()[[3]]$getCoef(),unname(contVar1Cleveland[[2]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148c$getMopPiece()[[1]]$getCoef(),unname(contVar1Cleveland[[3]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148c$getMopPiece()[[2]]$getCoef(),unname(contVar1Cleveland[[3]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  #expect_equal(tmopCleveland148c$getMopPiece()[[3]]$getCoef(),unname(contVar1Cleveland[[3]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148d$getMopPiece()[[1]]$getCoef(),unname(contVar1Cleveland[[4]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148d$getMopPiece()[[2]]$getCoef(),unname(contVar1Cleveland[[4]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148e$getMopPiece()[[1]]$getCoef(),unname(contVar1Cleveland[[5]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148e$getMopPiece()[[2]]$getCoef(),unname(contVar1Cleveland[[5]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148e$getMopPiece()[[3]]$getCoef(),unname(contVar1Cleveland[[5]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)


  contVar2Cleveland <- contVar0$learnContinuousParents(data=dataCleveland$V1,dataParents=data48,parents=c('V4','V8'),dataParentsMin=sapply(data48,min),dataParentsMax=sapply(data48,max),quick=TRUE)

  expect_equal(tmopCleveland148a$getStateParents()[[1]],contVar2Cleveland[[1]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland148a$getStateParents()[[2]],contVar2Cleveland[[1]]$getStateParents()[[2]],tolerance=0.001)
  expect_equal(tmopCleveland148b$getStateParents()[[1]],contVar2Cleveland[[2]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland148b$getStateParents()[[2]],contVar2Cleveland[[2]]$getStateParents()[[2]],tolerance=0.001)
  expect_equal(tmopCleveland148f$getStateParents()[[1]],contVar2Cleveland[[3]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland148f$getStateParents()[[2]],contVar2Cleveland[[3]]$getStateParents()[[2]],tolerance=0.001)
  expect_equal(tmopCleveland148e$getStateParents()[[1]],contVar2Cleveland[[4]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland148e$getStateParents()[[2]],contVar2Cleveland[[4]]$getStateParents()[[2]],tolerance=0.001)

  expect_equal(tmopCleveland148a$getMopPiece()[[1]]$getCoef(),contVar2Cleveland[[1]]$getMopPiece()[[1]]$getCoef(),tolerance=0.001)
  expect_equal(tmopCleveland148a$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[1]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148a$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[1]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148b$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[2]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148b$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[2]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148b$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[2]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148f$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[3]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148f$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[3]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  #expect_equal(tmopCleveland148f$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[3]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148e$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[4]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148e$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[4]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland148e$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[4]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
})



# test learn method
test_that("learn method with one discrete parent", {
  load('fixtures/australian.RData')
  contVar1Australian <- continuousVar$new(data=dataAustralian$V2,dataParents=as.data.frame(dataAustralian$V1),parents=c('V1'),parentsType='D',children=NA)

  expect_equal(contVar1Australian$getNPieces(),2)
  expect_equal(contVar1Australian$getDom(),c(13.75,80.25))
  expect_equal(contVar1Australian$getMaxDeg(),5)
  expect_equal(contVar1Australian$getParents(),c('V1'))
  expect_equal(contVar1Australian$getNParents(),1)
  expect_equal(contVar1Australian$getParentsType(),c('D'))

  expect_equal(tmopAustralian21a$getDom(),contVar1Australian$getMop()[[1]]$getDom(),tolerance=0.001)
  expect_equal(tmopAustralian21b$getDom(),contVar1Australian$getMop()[[2]]$getDom(),tolerance=0.001)
  expect_equal(tmopAustralian21a$getMopPiece()[[1]]$getCoef(),unname(contVar1Australian$getMop()[[1]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian21a$getMopPiece()[[2]]$getCoef(),unname(contVar1Australian$getMop()[[1]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian21a$getMopPiece()[[3]]$getCoef(),unname(contVar1Australian$getMop()[[1]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian21b$getMopPiece()[[1]]$getCoef(),unname(contVar1Australian$getMop()[[2]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  #expect_equal(tmopAustralian21b$getMopPiece()[[2]]$getCoef(),unname(contVar1Australian$getMop()[[2]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian21a$getMopPiece()[[1]]$getDom(),unname(contVar1Australian$getMop()[[1]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian21a$getMopPiece()[[2]]$getDom(),unname(contVar1Australian$getMop()[[1]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian21a$getMopPiece()[[3]]$getDom(),unname(contVar1Australian$getMop()[[1]]$getMopPiece()[[3]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian21b$getMopPiece()[[1]]$getDom(),unname(contVar1Australian$getMop()[[2]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  #expect_equal(tmopAustralian21b$getMopPiece()[[2]]$getDom(),unname(contVar1Australian$getMop()[[2]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)


  contVar2Australian <- continuousVar$new(data=dataAustralian$V7,dataParents=as.data.frame(dataAustralian$V4),parents=c('V4'),parentsType='D',children=NA)

  expect_equal(contVar2Australian$getNPieces(),3)
  expect_equal(contVar2Australian$getDom(),c(0,28.5))
  expect_equal(contVar2Australian$getMaxDeg(),7)
  expect_equal(contVar2Australian$getParents(),c('V4'))
  expect_equal(contVar2Australian$getNParents(),1)
  expect_equal(contVar2Australian$getParentsType(),c('D'))

  expect_equal(tmopAustralian74a$getDom(),contVar2Australian$getMop()[[1]]$getDom(),tolerance=0.001)
  expect_equal(tmopAustralian74b$getDom(),contVar2Australian$getMop()[[2]]$getDom(),tolerance=0.001)
  expect_equal(tmopAustralian74c$getDom(),contVar2Australian$getMop()[[3]]$getDom(),tolerance=0.001)
  expect_equal(tmopAustralian74a$getMopPiece()[[1]]$getCoef(),unname(contVar2Australian$getMop()[[1]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian74a$getMopPiece()[[2]]$getCoef(),unname(contVar2Australian$getMop()[[1]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian74b$getMopPiece()[[1]]$getCoef(),unname(contVar2Australian$getMop()[[2]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian74b$getMopPiece()[[2]]$getCoef(),unname(contVar2Australian$getMop()[[2]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian74c$getMopPiece()[[1]]$getCoef(),unname(contVar2Australian$getMop()[[3]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian74c$getMopPiece()[[2]]$getCoef(),unname(contVar2Australian$getMop()[[3]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian74a$getMopPiece()[[1]]$getDom(),unname(contVar2Australian$getMop()[[1]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian74a$getMopPiece()[[2]]$getDom(),unname(contVar2Australian$getMop()[[1]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian74b$getMopPiece()[[1]]$getDom(),unname(contVar2Australian$getMop()[[2]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian74b$getMopPiece()[[2]]$getDom(),unname(contVar2Australian$getMop()[[2]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian74c$getMopPiece()[[1]]$getDom(),unname(contVar2Australian$getMop()[[3]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian74c$getMopPiece()[[2]]$getDom(),unname(contVar2Australian$getMop()[[3]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)


  contVar3Australian <- continuousVar$new(data=dataAustralian$V3,dataParents=as.data.frame(dataAustralian$V6),parents=c('V6'),parentsType='D',children=NA)

  expect_equal(tmopAustralian36a$getDom(),contVar3Australian$getMop()[[1]]$getDom(),tolerance=0.1)
  expect_equal(tmopAustralian36b$getDom(),contVar3Australian$getMop()[[2]]$getDom(),tolerance=0.1)
  expect_equal(tmopAustralian36c$getDom(),contVar3Australian$getMop()[[3]]$getDom(),tolerance=0.1)
  expect_equal(tmopAustralian36a$getMopPiece()[[1]]$getCoef(),unname(contVar3Australian$getMop()[[1]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36a$getMopPiece()[[2]]$getCoef(),unname(contVar3Australian$getMop()[[1]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36b$getMopPiece()[[1]]$getCoef(),unname(contVar3Australian$getMop()[[2]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36b$getMopPiece()[[2]]$getCoef(),unname(contVar3Australian$getMop()[[2]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36b$getMopPiece()[[3]]$getCoef(),unname(contVar3Australian$getMop()[[2]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36c$getMopPiece()[[1]]$getCoef(),unname(contVar3Australian$getMop()[[3]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36c$getMopPiece()[[2]]$getCoef(),unname(contVar3Australian$getMop()[[3]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36c$getMopPiece()[[3]]$getCoef(),unname(contVar3Australian$getMop()[[3]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36d$getMopPiece()[[1]]$getCoef(),unname(contVar3Australian$getMop()[[4]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36d$getMopPiece()[[2]]$getCoef(),unname(contVar3Australian$getMop()[[4]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36e$getMopPiece()[[1]]$getCoef(),unname(contVar3Australian$getMop()[[5]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36e$getMopPiece()[[2]]$getCoef(),unname(contVar3Australian$getMop()[[5]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36f$getMopPiece()[[1]]$getCoef(),unname(contVar3Australian$getMop()[[6]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36f$getMopPiece()[[2]]$getCoef(),unname(contVar3Australian$getMop()[[6]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36f$getMopPiece()[[3]]$getCoef(),unname(contVar3Australian$getMop()[[6]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36g$getMopPiece()[[1]]$getCoef(),unname(contVar3Australian$getMop()[[7]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36g$getMopPiece()[[2]]$getCoef(),unname(contVar3Australian$getMop()[[7]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36g$getMopPiece()[[3]]$getCoef(),unname(contVar3Australian$getMop()[[7]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36h$getMopPiece()[[1]]$getCoef(),unname(contVar3Australian$getMop()[[8]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36h$getMopPiece()[[2]]$getCoef(),unname(contVar3Australian$getMop()[[8]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopAustralian36h$getMopPiece()[[3]]$getCoef(),unname(contVar3Australian$getMop()[[8]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)

  expect_equal(tmopAustralian36a$getMopPiece()[[1]]$getDom(),unname(contVar3Australian$getMop()[[1]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36a$getMopPiece()[[2]]$getDom(),unname(contVar3Australian$getMop()[[1]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36b$getMopPiece()[[1]]$getDom(),unname(contVar3Australian$getMop()[[2]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36b$getMopPiece()[[2]]$getDom(),unname(contVar3Australian$getMop()[[2]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36b$getMopPiece()[[3]]$getDom(),unname(contVar3Australian$getMop()[[2]]$getMopPiece()[[3]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36c$getMopPiece()[[1]]$getDom(),unname(contVar3Australian$getMop()[[3]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36c$getMopPiece()[[2]]$getDom(),unname(contVar3Australian$getMop()[[3]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36c$getMopPiece()[[3]]$getDom(),unname(contVar3Australian$getMop()[[3]]$getMopPiece()[[3]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36d$getMopPiece()[[1]]$getDom(),unname(contVar3Australian$getMop()[[4]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36d$getMopPiece()[[2]]$getDom(),unname(contVar3Australian$getMop()[[4]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36e$getMopPiece()[[1]]$getDom(),unname(contVar3Australian$getMop()[[5]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36e$getMopPiece()[[2]]$getDom(),unname(contVar3Australian$getMop()[[5]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36f$getMopPiece()[[1]]$getDom(),unname(contVar3Australian$getMop()[[6]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36f$getMopPiece()[[2]]$getDom(),unname(contVar3Australian$getMop()[[6]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36f$getMopPiece()[[3]]$getDom(),unname(contVar3Australian$getMop()[[6]]$getMopPiece()[[3]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36g$getMopPiece()[[1]]$getDom(),unname(contVar3Australian$getMop()[[7]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36g$getMopPiece()[[2]]$getDom(),unname(contVar3Australian$getMop()[[7]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36g$getMopPiece()[[3]]$getDom(),unname(contVar3Australian$getMop()[[7]]$getMopPiece()[[3]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36h$getMopPiece()[[1]]$getDom(),unname(contVar3Australian$getMop()[[8]]$getMopPiece()[[1]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36h$getMopPiece()[[2]]$getDom(),unname(contVar3Australian$getMop()[[8]]$getMopPiece()[[2]]$getDom()),tolerance=0.001)
  expect_equal(tmopAustralian36h$getMopPiece()[[3]]$getDom(),unname(contVar3Australian$getMop()[[8]]$getMopPiece()[[3]]$getDom()),tolerance=0.001)
})





# test learn method
test_that("learn method with three discrete parents", {
  load('fixtures/cleveland.RData')
  data267 = dataCleveland[,c(2,6,7)]

  # al hacerse directamente con learn la solución es una lista de mops
  contVar2Cleveland = contVar0$learn(data=dataCleveland$V1,dataParents=data267,parents=c('V2','V6','V7'),parentsType=c('D','D','D'))

  expect_equal(tmopCleveland1267a$getDom(),contVar2Cleveland[[1]]$getDom(),tolerance=0.001)
  expect_equal(tmopCleveland1267a$getStateParents()[[1]],contVar2Cleveland[[1]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267b$getStateParents()[[1]],contVar2Cleveland[[2]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267c$getStateParents()[[1]],contVar2Cleveland[[3]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267d$getStateParents()[[1]],contVar2Cleveland[[4]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267e$getStateParents()[[1]],contVar2Cleveland[[5]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267f$getStateParents()[[1]],contVar2Cleveland[[6]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267g$getStateParents()[[1]],contVar2Cleveland[[7]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267h$getStateParents()[[1]],contVar2Cleveland[[8]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267i$getStateParents()[[1]],contVar2Cleveland[[9]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267j$getStateParents()[[1]],contVar2Cleveland[[10]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267k$getStateParents()[[1]],contVar2Cleveland[[11]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267l$getStateParents()[[1]],contVar2Cleveland[[12]]$getStateParents()[[1]],tolerance=0.001)

  expect_equal(tmopCleveland1267a$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[1]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267a$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[1]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267a$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[1]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267b$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[2]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267b$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[2]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267b$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[2]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267c$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[3]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267c$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[3]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267c$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[3]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267d$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[4]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267d$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[4]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267d$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[4]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267e$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[5]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267e$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[5]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267e$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[5]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267f$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[6]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267g$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[7]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267h$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[8]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267i$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[9]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267i$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[9]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267i$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[9]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267j$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[10]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  #expect_equal(tmopCleveland1267j$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[10]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267k$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[11]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267k$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[11]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267k$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[11]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267l$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[12]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267l$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[12]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267l$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[12]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
})




# test learn method
test_that("learn method with mixed parents", {
  load('fixtures/cleveland.RData')
  data56 = dataCleveland[,c(5,6)]

  # al hacerse directamente con learn la solución es una lista de mops
  contVar3Cleveland = contVar0$learn(data=dataCleveland$V4,dataParents=data56,parents=c('V5','V6'),parentsType=c('C','D'))

  expect_equal(tmopCleveland456a$getDom(),contVar3Cleveland[[1]]$getDom(),tolerance=0.001)
  expect_equal(tmopCleveland456a$getStateParents()[[1]],contVar3Cleveland[[1]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland456b$getStateParents()[[1]],contVar3Cleveland[[2]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland456c$getStateParents()[[1]],contVar3Cleveland[[3]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland456d$getStateParents()[[1]],contVar3Cleveland[[4]]$getStateParents()[[1]],tolerance=0.001)

  expect_equal(tmopCleveland456a$getMopPiece()[[1]]$getCoef(),unname(contVar3Cleveland[[1]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland456a$getMopPiece()[[2]]$getCoef(),unname(contVar3Cleveland[[1]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland456b$getMopPiece()[[1]]$getCoef(),unname(contVar3Cleveland[[2]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland456b$getMopPiece()[[2]]$getCoef(),unname(contVar3Cleveland[[2]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland456b$getMopPiece()[[3]]$getCoef(),unname(contVar3Cleveland[[2]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland456c$getMopPiece()[[1]]$getCoef(),unname(contVar3Cleveland[[3]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland456c$getMopPiece()[[2]]$getCoef(),unname(contVar3Cleveland[[3]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland456d$getMopPiece()[[1]]$getCoef(),unname(contVar3Cleveland[[4]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
})




# test learn method
test_that("learn method with no parents", {
  expect_equal(contVar4$getDom(),c(5,20),tolerance=0.001)
  expect_equal(unname(contVar4$getMop()[[1]]$getMopPiece()[[1]]$getCoef()), c(1,1),tolerance=0.001)
  expect_equal(unname(contVar4$getMop()[[1]]$getMopPiece()[[2]]$getCoef()), c(2,1),tolerance=0.001)
  expect_equal(unname(contVar4$getMop()[[1]]$getMopPiece()[[3]]$getCoef()), c(3,1,1),tolerance=0.001)

  expect_equal(contVar5$getDom(), c(0,20),tolerance=0.001)
  expect_equal(unname(contVar5$getMop()[[1]]$getMopPiece()[[1]]$getCoef()), c(0.000998004),tolerance=0.001)
  expect_equal(unname(contVar5$getMop()[[1]]$getMopPiece()[[2]]$getCoef()), c(8.032997e-02,-4.644387e-02,2.132198e-02,-3.534070e-03,2.388102e-04,-5.601492e-06),tolerance=0.001)
  expect_equal(unname(contVar5$getMop()[[1]]$getMopPiece()[[3]]$getCoef()), c(0.000332668),tolerance=0.001)
  expect_equal(contVar5$getMop()[[1]]$getMopPiece()[[1]]$getDom(), c(0,1))
  expect_equal(contVar5$getMop()[[1]]$getMopPiece()[[2]]$getDom(), c(1,17))
  expect_equal(contVar5$getMop()[[1]]$getMopPiece()[[3]]$getDom(), c(17,20))
})




# test learn method
test_that("learn methods without parentsType", {
  load('fixtures/cleveland.RData')
  load('fixtures/australian.RData')
  data267 = dataCleveland[,c(2,6,7)]

  # al hacerse directamente con learn la solución es una lista de mops
  contVar2Cleveland = contVar0$learn(data=dataCleveland$V1,dataParents=data267,parents=c('V2','V6','V7'))

  expect_equal(tmopCleveland1267a$getStateParents()[[1]],contVar2Cleveland[[1]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267b$getStateParents()[[1]],contVar2Cleveland[[2]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267c$getStateParents()[[1]],contVar2Cleveland[[3]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267d$getStateParents()[[1]],contVar2Cleveland[[4]]$getStateParents()[[1]],tolerance=0.001)
  expect_equal(tmopCleveland1267a$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[1]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267a$getMopPiece()[[2]]$getCoef(),unname(contVar2Cleveland[[1]]$getMopPiece()[[2]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267a$getMopPiece()[[3]]$getCoef(),unname(contVar2Cleveland[[1]]$getMopPiece()[[3]]$getCoef()),tolerance=0.001)
  expect_equal(tmopCleveland1267b$getMopPiece()[[1]]$getCoef(),unname(contVar2Cleveland[[2]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)

  contVar2Australian <- continuousVar$new(data=dataAustralian$V7,dataParents=as.data.frame(dataAustralian$V4),parents=c('V4'))

  expect_equal(contVar2Australian$getParents(),c('V4'))
  expect_equal(contVar2Australian$getParentsType(),c('D'))
  expect_equal(tmopAustralian74a$getDom(),contVar2Australian$getMop()[[1]]$getDom(),tolerance=0.001)
  expect_equal(tmopAustralian74a$getMopPiece()[[1]]$getCoef(),unname(contVar2Australian$getMop()[[1]]$getMopPiece()[[1]]$getCoef()),tolerance=0.001)
})











# test predict method
test_that("predict method", {
  d1 = data.frame(c(0.1,4.5,3.3,4.7,1,3.2,3,4.1),c('no','no','yes','no','yes','no','yes','yes'))
  d3 = data.frame(c(1,2.3,4.1,4.5,3.1,0.3,2.8,1.3,1.4),c(1.2,2.9,2.1,1.5,1.3,2.9,1.3,1.8,1.6))
  d4 = data.frame(c(1,2.3,4.1,4.5,3.1,0.3,2.8,1.3,1.4),c(3.2,2.9,2.1,1.5,1.3,2.9,1.3,1.8,1.6))

  expect_equal(contVar1$predict(data=c(7,1.5,2,9,1,1,5,8),dataParents=d1), c(50,4.5,4,12,8,1,40,650))
  expect_equal(contVar3$predict(data=c(3,1,1,5,9,2,2,4,7),dataParents=d3), c(20,6,1,40,104,4,2,13,2))
  expect_error(contVar3$predict(data=c(2,2,3,1,2,3,4,1,2),dataParents=d4), "do not cover all the options")
  expect_equal(contVar4$predict(data=c(c(6,11,12,13))), c(7,13,14,185))
})






# test simulate method
test_that("simulate method", {
  load('fixtures/australian.RData')
  contVar1Australian <- continuousVar$new(data=dataAustralian$V7,dataParents=as.data.frame(dataAustralian$V3),parents=c('V3'),parentsType='C',children=NA)
  p1 <- c(2,2,9,10,20,21,1,21,5,12)
  contVar2Australian <- continuousVar$new(data=dataAustralian$V7,dataParents=as.data.frame(dataAustralian$V4),parents=c('V4'),parentsType='D',children=NA)
  p2 <- c(rep(3,4),1,2,1,2,3,3)

  expect_equal(contVar1Australian$simulate(n=10,dataParents=as.data.frame(p1),seed=20), c(4.4261002,2.7481088,7.6895902,4.4364355,15.0519760,8.9467951,0.4044498,1.6656095,1.0437310,0.7846533),tolerance=0.001)
  expect_equal(contVar2Australian$simulate(n=10,dataParents=as.data.frame(p2),seed=20), c(9.148328,8.223838,2.251923,5.412340,6.713188,5.724335,2.932258,3.329374,9.762953,9.879060),tolerance=0.001)
  expect_error(contVar1Australian$simulate(dataParents=p1), "number of observations must be specified")
})





# test bic method
test_that("bic method", {
  d1 = data.frame(c(1,0,4,4,4,2,1),c('yes','yes','yes','no','no','yes','no'),c('a','c','a','b','a','a','c'))
  expect_error(contVar4$bic(), "variable must be specified")
  expect_error(contVar3$bic(c(7,3,1,1,1,10,8,8,8,5,5,5)), "variable and parents must be specified")
  expect_equal(contVar2$bic(c(3,7,1,6,5,9,9),d1),8.12152,tolerance=0.001)
  expect_equal(contVar5$bic(c(7,13,1,1,1,20,18,8,5,5,5)),-26.70091,tolerance=0.001)
})



# test selectMop method
test_that("selectMop method", {
  df = as.data.frame(cbind(c(1,1,4,1,4),c('yes','no','no','no','yes'),c('a','c','a','b','b')))
  df2 = as.data.frame(cbind(c(1,1,4,1,4),c('yes','no','no','no','yes'),c('d','c','a','b','b')))
  expect_equal(contVar2$selectMop(df),c(1,6,10,5,8))
  expect_error(contVar2$selectMop(df2), "do not cover all the options")
})



