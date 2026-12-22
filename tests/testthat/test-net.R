

# test get methods
test_that("get methods", {
  expect_equal(net1$getLinks(),list(c('V1','V2'),c('V2','V3'),c('V4','V2')))
  expect_equal(net2$getLinks(),list(c('V1','V4'),c('V2','V4'),c('V3','V4'),c('V3','V5'),c('V4','V6'),c('V5','V6')))
  expect_equal(names(net1$getVariables()),c('V1','V2','V3','V4'))
  expect_equal(unname(net2$getVarTypes()),c('C','C','D','D','D','C'))
})


# test computeVarType method
test_that("computeVarType method", {
  load('fixtures/australian.RData')
  d1 = data.frame(c(2,2,0,3,5,5,1,2,4),c('c','a','a','b','c','c','a','b','b'),c('f1','f2','f2','f2','f2','f1','f1','f1','f1'),c(9,8,1,4,4,3,3,1,8))

  expect_equal(net0$computeVarTypes(d1),c('D','D','D','D'))
  expect_equal(net0$computeVarTypes(dataAustralian,'no'),c('D','C','C','D','C','D','C','D','D','C','D','D','C','C','D'))
  expect_equal(net0$computeVarTypes(dataAustralian,'all'),c('D','P-C','P-C','D','P-C','D','P-C','D','D','P-C','D','D','P-C','P-C','D'))
  expect_equal(net0$computeVarTypes(dataAustralian,'P-C'),c('D','C','C','D','P-C','D','C','D','D','P-C','D','D','C','C','D'))
})



# test convertLinks methods
test_that("convertLinks method", {
  #l1a = list(c('V3','V2'),c('V2','V4'),c('V2','V1'),c('V2','V5'))
  #l1b = list(c('C','B'),c('B','D'),c('B','A'),c('B','E'))
  m11a = matrix(c(0,1,rep(0,5),1,rep(0,8),1,rep(0,4),1,rep(0,3)),nrow=5)
  m11b = m11a
  colnames(m11a) = c('V1','V2','V3','V4','V5')
  rownames(m11a) = c('V1','V2','V3','V4','V5')
  colnames(m11b) = c('A','B','C','D','E')
  rownames(m11b) = c('A','B','C','D','E')
  m12 = matrix(c(0,1,rep(0,7),1,rep(0,12),1,rep(0,6),1,rep(0,19)),nrow=7)
  colnames(m12) = c('V1','V2','V3','V4','V5','V6','V7')
  rownames(m12) = c('V1','V2','V3','V4','V5','V6','V7')
  m2 = matrix(c(0,1,rep(0,4),1,1,rep(0,4),1,0,1,0),nrow=4)
  m3 = m2
  colnames(m3) = c('A','B','C','D')
  rownames(m3) = c('A','B','C','D')

  expect_equal(net0$convertLinksToMatrix(list(c('V3','V2'),c('V2','V4'),c('V2','V1'),c('V2','V5'))),m11a)
  expect_equal(net0$convertLinksToMatrix(list(c('C','B'),c('B','D'),c('B','A'),c('B','E'))),m11b)
  expect_equal(net0$convertLinksToMatrix(list(c('V3','V2'),c('V2','V4'),c('V2','V1'),c('V2','V5')),c('V1','V2','V3','V4','V5','V6','V7')),m12)
  expect_equal(net0$convertLinksToList(m3),list(c('B','A'),c('C','B'),c('D','B'),c('A','D'),c('C','D')))
  expect_equal(net0$convertLinksToList(m2),list(c('V2','V1'),c('V3','V2'),c('V4','V2'),c('V1','V4'),c('V3','V4')))
})




# test validateLinks method
test_that("validateLinks method", {
  expect_no_error(net0$validateLinks(matrix(c(0,1,0,0,0,0,1,0,0,0,0,0,0,1,0,0),nrow=4)))
  #expect_no_error(net0$validateLinks(list(c(2,1),c(2,4),c(3,2))))
  expect_error(net0$validateLinks(matrix(c(0,1,0,0,0,0,1,0,0,0,0,0,0,1,0,2),nrow=4)), "must be 0 and 1")
  expect_error(net0$validateLinks(matrix(c(1,1,0,0,0,0,1,0,0,0,0,0,0,1,0,0),nrow=4)), "cannot be linket to itself")
  expect_error(net0$validateLinks(matrix(c(0,1,0,0,0,0,1,0,0,1,0,0,0,0,0,0),nrow=4)), "cannot contain loops")
})


# test validate method
test_that("validate method", {
  expect_no_error(net0$validate())
  expect_no_error(net1$validate())
  expect_error(net$new(variables=net1Variables,links=list(c('V1','V2'),c('V2','V3'),c('V2','V4'))), "match with the links of the variables")
  expect_error(net$new(variables=net1Variables,links=list(c('V1','V2'),c('V2','V3'))), "match with the links of the variables")
  expect_error(net$new(variables=net1Variables,links=list(c('V1','V2'),c('V2','V3'),c('V2','V4'))), "match with the links of the variables")
})


# test discretize method
test_that("discretize method", {
  load('fixtures/australian.RData')
  l1 = net0$discretize(data=dataAustralian[1:60,1:3],varTypes=c('D','P-C','P-C'))
  l2 = net0$discretize(dataAustralian[1:60,1:3],c('D','P-C','P-C'),nFactors=c(NA,2,3))
  l3 = net0$discretize(data=dataAustralian[1:30,c(1:3,7)],varTypes=c('D','P-C','P-C','P-C'),dom=list(c(0,1),c(13.75,80.25),c(0,28),c(0,28.5)),discretizeMethod='equal-frequency')
  l4 = net0$discretize(data=dataAustralian[1:30,c(1:3,7)],varTypes=c('D','P-C','P-C','P-C'),dom=list(c(0,1),c(13.75,80.25),c(0,28),c(0,28.5)))
  l5 = net0$discretize(data=dataAustralian[1:30,c(1:3,7)],varTypes=c('D','P-C','P-C','P-C'),dom=list(c(0,1),c(0,100),c(0,40),c(0,30)),nFactors=c(NA,4,4,3))

  expect_equal(l1[[1]][[2]],c(15.83,27.63,39.43,51.23,63.03,74.83),tolerance=0.001)
  expect_equal(l1[[1]][[3]],c(0,3.8,7.6,11.4,15.2,19),tolerance=0.001)
  expect_equal(l1[[2]][,2],c(1,1,2,1,1,1,1,4,2,4,2,3,1,2,4,3,2,1,1,1,2,1,3,3,1,2,1,2,2,1,1,1,4,1,3,5,1,3,3,3,1,1,1,5,1,1,1,1,2,4,2,1,2,1,1,2,3,2,3,4),tolerance=0.001)
  expect_equal(l1[[2]][,3],c(4,2,1,4,3,1,2,2,1,2,1,2,1,2,1,2,2,3,1,2,1,1,1,1,3,1,1,1,4,1,1,3,1,4,1,5,4,4,3,rep(1,6),3,1,1,1,4,1,2,1,1,1,1,2,1,2,4),tolerance=0.001)

  expect_equal(l2[[1]][[2]],c(15.83,45.33,74.83),tolerance=0.001)
  expect_equal(l2[[1]][[3]],c(0,6.333333,12.666667,19),tolerance=0.001)
  expect_equal(l2[[2]][,2],c(1,1,1,1,1,1,1,2,1,2,1,1,1,1,2,2,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,2,1,1,2,1,1,2,2,1,1,1,2,1,1,1,1,1,2,1,1,1,1,1,1,1,1,1,2),tolerance=0.001)
  expect_equal(l2[[2]][,3],c(2,2,1,2,2,1,2,1,1,2,1,1,1,1,1,1,1,2,1,1,1,1,1,1,2,1,1,1,2,1,1,2,1,2,1,3,2,3,2,1,1,1,1,1,1,2,1,1,1,3,1,1,1,1,1,1,2,1,1,2),tolerance=0.001)

  expect_equal(l3[[1]][[2]],c(13.75,20.136,22.602,30.016,41.22,80.25),tolerance=0.001)
  expect_equal(l3[[1]][[3]],c(0,1.25,2.2,5,7.298,28),tolerance=0.001)
  expect_equal(l3[[1]][[4]],c(0,0.157,0.967,1.976,3.332,28.5),tolerance=0.001)
  expect_equal(l3[[2]][,2],c(2,3,3,2,2,1,1,5,3,5,4,5,2,4,5,5,3,1,1,2,3,1,4,5,1,4,2,4,4,3),tolerance=0.001)
  expect_equal(l3[[2]][,3],c(5,4,2,5,5,1,4,3,1,4,2,3,1,3,3,4,3,5,1,4,1,1,2,2,5,2,1,3,5,3),tolerance=0.001)
  expect_equal(l3[[2]][,4],c(3,2,3,1,3,3,1,4,4,5,5,5,3,5,4,1,5,2,1,4,1,2,2,2,2,5,1,4,4,3),tolerance=0.001)

  expect_equal(l4[[1]][[2]],c(13.75,27.05,40.35,53.65,66.95,80.25),tolerance=0.001)
  expect_equal(l4[[1]][[3]],c(0,5.6,11.2,16.8,22.4,28),tolerance=0.001)
  expect_equal(l4[[1]][[4]],c(0,5.7,11.4,17.1,22.8,28.5),tolerance=0.001)
  expect_equal(l4[[2]][,2],c(1,1,2,1,1,1,1,4,2,4,2,3,1,2,4,3,2,1,1,1,2,1,3,3,1,2,1,2,2,1),tolerance=0.001)
  expect_equal(l4[[2]][,3],c(3,2,1,3,2,1,2,1,1,2,1,1,1,1,1,2,1,2,1,2,1,1,1,1,2,1,1,1,3,1),tolerance=0.001)
  expect_equal(l4[[2]][,4],c(rep(1,9),2,1,1,1,2,1,1,2,rep(1,13)),tolerance=0.001)

  expect_equal(l5[[1]][[2]],c(0,25,50,75,100),tolerance=0.001)
  expect_equal(l5[[1]][[3]],c(0,10,20,30,40),tolerance=0.001)
  expect_equal(l5[[1]][[4]],c(0,10,20,30),tolerance=0.001)
  expect_equal(l5[[2]][,2],c(1,1,2,1,1,1,1,3,2,3,2,2,1,2,3,2,2,1,1,1,2,1,2,2,1,2,1,2,2,1),tolerance=0.001)
  expect_equal(l5[[2]][,3],c(2,1,1,2,rep(1,24),2,1),tolerance=0.001)
  expect_equal(l5[[2]][,4],rep(1,30),tolerance=0.001)
})










# test validateLearnParameters methods
test_that("validateLearnParameters method", {
  load('fixtures/strikes.RData')
  expect_error(net0$validateLearnParameters(varNames=c('a','b'),), "dataset must be specified")
  expect_error(net0$validateLearnParameters(data=dataStrikes,test=0.8), " test must be less than 50%")
  expect_error(net0$validateLearnParameters(data=dataStrikes,toDiscretize='c'), "must be: no, P-C or all")
  expect_error(net0$validateLearnParameters(data=dataStrikes,varNames=c('v1','v2')), "specified for each variable")
  expect_error(net0$validateLearnParameters(data=dataStrikes,quick=3), "quick method of learning must be logical")
  expect_error(net0$validateLearnParameters(data=dataStrikes,nMaxParents=-3), "number of parents must be a positive integer")
  expect_no_error(net0$validateLearnParameters(data=dataStrikes,toDiscretize='no',test=0.4))
  expect_no_error(net0$validateLearnParameters(data=dataStrikes))
})




# test computeLearnParameters methods
test_that("computeLearnParameters method", {
  load('fixtures/strikes.RData')
  cp1 = net0$computeLearnParameters(data=dataStrikes,varNames=names(dataStrikes),varTypes=c('D','P-C','D','P-C','P-C','P-C','P-C'),maxDegree=3)
  cp2 = net0$computeLearnParameters(data=dataStrikes,varNames=names(dataStrikes),varTypes=c('D','C','D','C','C','C','C'))

  expect_equal(unname(cp1$dataMin),c(1,1951,0,0,-2.9,8.16,0),tolerance=0.001)
  expect_equal(unname(cp1$dataMax),c(18,1985,1,17,27.5,78.7,7000),tolerance=0.001)
  expect_equal(cp1$maxDegree,3)
  expect_equal(cp1$splitPoints[[1]],NA)
  expect_equal(cp1$splitPoints[[4]],c(0,3.4,6.8,10.2,13.6,17),tolerance=0.001)
  expect_equal(cp1$splitPoints[[6]],c(8.16,22.268,36.376,50.484,64.592,78.7),tolerance=0.001)
  expect_equal(cp1$factors[[1]],as.character(1:18),tolerance=0.001)
  expect_equal(unname(cp1$nFactors),c(18,5,8,5,5,5,5))
  expect_equal(cp2$maxDegree,7)
  expect_equal(cp2$splitPoints[[2]],NA)
  expect_equal(cp2$splitPoints[[3]],NA)
  expect_equal(cp2$splitPoints[[3]],NA)
  expect_equal(cp2$factors[[2]],as.character(1951:1985))
  expect_equal(unname(cp2$nFactors),c(18,35,8,116,171,149,358))
})




# test print and plot methods
test_that("print and plot methods", {
  expect_output(net0$print())
  expect_output(net1$print())

  expect_no_error(net0$plot())
  expect_no_error(net2$plot())
})



# test simulate method
test_that("simulate method", {
  d2 = data.frame(c(0.38022398,0.25684152,0.33392207,0.47412459,0.08129433,0.19805490,0.23424283),c(0.36125652,0.24295892,0.31630798,0.45484802,0.07876857,0.18791336,0.22173174),rep('f1',7),rep('b',7),c('p3','p1','p3','p4','p1','p1','p1'),c(4.056038,4.083992,4.033957,4.507478,4.050912,4.070734,4.114426))
  names(d2) = c('V1','V2','V3','V4','V5','V6')
  d3 = data.frame(c('f1','f1','f1','f1','f2','f2','f1','f1','f1','f1'),c('p2','p4','p1','p3','p3','p2','p2','p2','p1','p1'))
  names(d3) = c('V3','V5')

  expect_equal(net2$simulate(n=7,seed=10),d2,tolerance=0.001)
  expect_equal(net3$simulate(n=10,seed=20),d3)
})


# test score method
test_that("score method", {
  d1 = data.frame(c(2,2,0,3,5,5,1,2,4),c('c','a','a','b','c','c','a','b','b'),c('f1','f2','f2','f2','f2','f1','f1','f1','f1'),c(9,8,1,4,4,3,3,1,8))
  names(d1) = c('V1','V2','V3','V4')

  expect_equal(net1$score(data=d1),-0.38659,tolerance=0.001)
  expect_equal(net1$score(data=d1,type='ebic',sigma=0.25),-0.838135,tolerance=0.001)
  expect_equal(net1$score(data=d1,type='ebic',sigma=1),-2.19277,tolerance=0.001)
  expect_equal(net1$score(data=d1,type='ebic'),-1.28968,tolerance=0.001)
  expect_error(net1$score(data=d1,type='A'), "type of global score must be")
  expect_error(net1$score(data=d1,type='ebic',sigma=-3), "Sigma must be a number")
})





