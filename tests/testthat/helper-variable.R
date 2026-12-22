

# invalid variables
#variable1 <- variable$new(varType='D',parents=c('V1','V2','V3'),parentsType=c('A','C','C'),children='V8')   # wrong parentsType
#variable2 <- variable$new(varType='B',parents=c('V1','V2','V3'),parentsType=c('D','C','C'),children='V8')   # wrong varType
#variable3 <- variable$new(varType='D',parents=c('V1','V2','V3'),parentsType=c('P-C','C','C'),children=8)   # wrong children
#variable4 <- variable$new(varType='C',parents=c('V1','V2'),parentsType=c('D','P-C','C'),children='V8')   # wrong length of parents
#variable5 <- variable$new(varType='D',parents=c('V1','V2','V3',NA),parentsType=c('C','C','C','D'),children='V8')   # NA in parents
#variable6 <- variable$new(varType='D',parents=c('V1','V3'),parentsType=c('P-C'),children=c('V5',NA))   # NA in children


# valid variables
variable10 <- variable$new()
variable11 <- variable$new(varType='P-C',parents=c('V1','V3'),parentsType=c('P-C','D'),children=c('V4','V5','V6'))
variable12 <- variable$new(varType='C',parents=c('V5'),parentsType=c('C'),children=c('V4'))
variable13 <- variable$new(varType='P-C',parents=c('V1','V2','V3'),parentsType=c('C','C','D'),children=c('V6'))
variable14 <- variable$new(varType='D',parents=c('V1','V2','V3','V4'),parentsType=c('P-C','P-C','D','C'),children=c('V4','V5','V6'))
variable15 <- variable$new(varType='P-C',parents=c('V1','V3','V4','V5'),parentsType=c('P-C','D','D','D'),children=c('V2'))



# discretizations
set.seed(3)
dataDiscretize <- rnorm(50,3,1)
vDiscretize <- variable$new()
d1Discretize <- discretizeVar(dataDiscretize,nFactors=4)   # equal width in 4 intervals
d2Discretize <- discretizeVar(dataDiscretize,nFactors=5,method='equal-frequency')   # equal frequency in 5 intervals
d3Discretize <- discretizeVar(dataDiscretize)   # equal width calculating the number of intervals
d4Discretize <- discretizeVar(dataDiscretize,splitPoints=c(min(dataDiscretize),1,2,max(dataDiscretize)))   # specify the split points



splitPoints1Discretize <- c(0.7345989,1.7256704,2.7167419,3.7078134,4.6988848)
x1Discretize <- c(2,2,3,2,3,3,3,4,2,4,2,2,2,3,3,2,2,2,4,3,2,2,3,1,2,2,4,4,3,2,4,4,4,4,2,3,4,3,2,4,4,2,4,2,3,1,3,4,2,2)
splitPoints2Discretize <- c(0.7345989,2.0922068,2.6728703,3.1695406,3.8053631,4.6988848)
x2Discretize <- c(1,3,4,1,4,3,3,5,1,5,2,1,2,4,3,3,1,2,5,4,2,1,3,1,2,2,5,5,3,1,5,5,4,4,2,4,5,3,1,4,4,3,5,2,4,1,3,5,2,2)
splitPoints3Discretize <- c(0.7345989,1.5274561,2.3203133,3.1131705,3.9060277,4.6988848)
x3Discretize <- c(2,3,4,2,4,3,3,5,2,5,2,2,2,4,4,3,2,3,5,4,3,2,3,1,3,2,5,5,3,2,4,4,4,4,3,4,5,3,2,4,4,3,5,2,4,1,3,5,3,2)
splitPoints4Discretize <- c(0.7345989,1,2,4.6988848)
x4Discretize <- c(3,3,3,2,3,3,3,3,2,3,3,2,3,3,3,3,3,3,3,3,3,3,3,2,3,3,3,3,3,2,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,1,3,3,3,3)





# TMOPS TO TEST learn


# create mopPiece V2 / V1, V3, V4
mopPiece121341 <- mopPiece$new(dom=c(13.75,16),coef=c(0.0004440004 ))
mopPiece121342 <- mopPiece$new(dom=c(16,57.11874),coef=c(-0.05114061,7.533432e-03,-1.978283e-04,1.426269e-06))
mopPiece121343 <- mopPiece$new(dom=c(57.11874,80.25),coef=c(0.001012227))
mopPiece121344 <- mopPiece$new(dom=c(13.75,15.17),coef=c(0.0007028197))
mopPiece121345 <- mopPiece$new(dom=c(15.17,69.17),coef=c(-0.1094558,0.02151816,-1.001719e-03,1.773878e-05,-1.075833e-07))
mopPiece121346 <- mopPiece$new(dom=c(69.17,80.25),coef=c(0.001129413))
mopPiece121347 <- mopPiece$new(dom=c(13.75, 26.67),coef=c(7.724489e-05))
mopPiece121348 <- mopPiece$new(dom=c(26.67, 76.75),coef=c(0.05314929,-0.00064245))
mopPiece121349 <- mopPiece$new(dom=c(76.75, 80.25),coef=c(0.000285144))
mopPiece1213410 <- mopPiece$new(dom=c(13.75,15.75),coef=c(0.0004995005))
mopPiece1213411 <- mopPiece$new(dom=c(15.75,68.46639),coef=c(-0.05333867,0.01298948,-5.806480e-04,9.681945e-06,-5.557359e-08))
mopPiece1213412 <- mopPiece$new(dom=c(68.46639,80.25),coef=c(0.001020197))
mopPiece1213413 <- mopPiece$new(dom=c(13.75,42.22908),coef=c(0.004310698))
mopPiece1213414 <- mopPiece$new(dom=c(42.22908,68.67),coef=c(0.9493154,-0.06282636,1.328766e-03,-8.854943e-06))
mopPiece1213415 <- mopPiece$new(dom=c(68.67,80.25),coef=c(8.626952e-05))



# dataAustralian V2 / V1,V3,V4 defined in [13.75,80.25]  (continuous variable)
tmopAustralian2134a <- tmop$new(mopPiece=list(mopPiece121341,mopPiece121342,mopPiece121343),parents=c('V1','V3','V4'),stateParents=list('1',c(0,7),'2'))
tmopAustralian2134b <- tmop$new(mopPiece=list(mopPiece121344,mopPiece121345,mopPiece121346),parents=c('V1','V3','V4'),stateParents=list('1',c(7,14),'2'))
tmopAustralian2134c <- tmop$new(mopPiece=list(mopPiece121347,mopPiece121348,mopPiece121349),parents=c('V1','V3','V4'),stateParents=list('1',c(14,28),'2'))
tmopAustralian2134d <- tmop$new(mopPiece=list(mopPiece1213410,mopPiece1213411,mopPiece1213412),parents=c('V1','V3','V4'),stateParents=list('0',c(0,14),'2'))
tmopAustralian2134e <- tmop$new(mopPiece=list(mopPiece1213413,mopPiece1213414,mopPiece1213415),parents=c('V1','V3','V4'),stateParents=list('0',c(14,28),'2'))


# dataAustralian V4 / V1,V2 with factors 1,2,3 (discrete variable)
dataAustralian412a <- discreteDistrib$new(prob=c(0.2216495,0.7680412,0.01030928),factors=c('1','2','3'),parents=c('V1','V2'),stateParents=list('0',c(13.75,47)))
dataAustralian412b <- discreteDistrib$new(prob=c(0.08823529,0.8823529,0.02941176),factors=c('1','2','3'),parents=c('V1','V2'),stateParents=list('0',c(47,80.25)))
dataAustralian412c <- discreteDistrib$new(prob=c(0.2668269,0.7283654,0.004807692),factors=c('1','2','3'),parents=c('V1','V2'),stateParents=list('1',c(13.75,47)))
dataAustralian412d <- discreteDistrib$new(prob=c(0.1724138,0.8103448,0.01724138),factors=c('1','2','3'),parents=c('V1','V2'),stateParents=list('1',c(47,80.25)))


# dataAustralian V10 / V11,V12 with factors 1,2,3,4,5 (pseudo-continuous variable)
dataAustralian101112a <- discreteDistrib$new(prob=c(0.8823529,0.02941176,0.02941176,0.02941176,0.02941176),factors=c('1','2','3','4','5'),parents=c('V11','V12'),stateParents=list('0','1'))
dataAustralian101112b <- discreteDistrib$new(prob=c(0.8787879,0.03030303,0.03030303,0.03030303,0.03030303),factors=c('1','2','3','4','5'),parents=c('V11','V12'),stateParents=list('1','1'))
dataAustralian101112c <- discreteDistrib$new(prob=c(0.9387755,0.04956268,0.005830904,0.002915452,0.002915452),factors=c('1','2','3','4','5'),parents=c('V11','V12'),stateParents=list('0','2'))
dataAustralian101112d <- discreteDistrib$new(prob=c(0.9657534,0.02054795,0.003424658,0.003424658,0.006849315),factors=c('1','2','3','4','5'),parents=c('V11','V12'),stateParents=list('1','2'))





