
# variable1: parents 'V1', 'V2' and 'V3'. 1 continuous parent (1,8) and 2 discrete parents ('yes','no') and (0,1)
# variable2: parents 'V4' and 'V5'. 2 discrete parents ('yes','no') and ('a','b','c')
# variable3: parents 'V1' and 'V5'. 2 continuous parents (0,10) and (4,9)


# discreteDistrib for variable1
discrDistrib11 <- discreteDistrib$new(prob=c(0.2,0.2,0.2,0.4),factors=c('a','b','c','d'),parents=c('V1','V2','V3'),stateParents=list(c(1,5),'yes','0'))
discrDistrib12 <- discreteDistrib$new(prob=c(0.1,0.2,0.3,0.4),factors=c('a','b','c','d'),parents=c('V1','V2','V3'),stateParents=list(c(1,5),'yes','1'))
discrDistrib13 <- discreteDistrib$new(prob=c(0.7,0.1,0.1,0.1),factors=c('a','b','c','d'),parents=c('V1','V2','V3'),stateParents=list(c(1,5),'no','0'))
discrDistrib14 <- discreteDistrib$new(prob=c(0.3,0.1,0.4,0.2),factors=c('a','b','c','d'),parents=c('V1','V2','V3'),stateParents=list(c(1,5),'no','1'))
discrDistrib15 <- discreteDistrib$new(prob=c(0.1,0.5,0.1,0.3),factors=c('a','b','c','d'),parents=c('V1','V2','V3'),stateParents=list(c(5,8),'yes','0'))
discrDistrib16 <- discreteDistrib$new(prob=c(0.3,0.3,0.3,0.1),factors=c('a','b','c','d'),parents=c('V1','V2','V3'),stateParents=list(c(5,8),'yes','1'))
discrDistrib17 <- discreteDistrib$new(prob=c(0.1,0.1,0.6,0.2),factors=c('a','b','c','d'),parents=c('V1','V2','V3'),stateParents=list(c(5,8),'no','0'))
discrDistrib18 <- discreteDistrib$new(prob=c(0.5,0.1,0.3,0.1),factors=c('a','b','c','d'),parents=c('V1','V2','V3'),stateParents=list(c(5,8),'no','1'))


# discreteDistrib for variable2
discrDistrib21 <- discreteDistrib$new(prob=c(0.7,0.3),factors=c('f1','f2'),parents=c('V4','V5'),stateParents=list('yes','a'))
discrDistrib22 <- discreteDistrib$new(prob=c(0.1,0.9),factors=c('f1','f2'),parents=c('V4','V5'),stateParents=list('yes','b'))
discrDistrib23 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('f1','f2'),parents=c('V4','V5'),stateParents=list('yes','c'))
discrDistrib24 <- discreteDistrib$new(prob=c(0.4,0.6),factors=c('f1','f2'),parents=c('V4','V5'),stateParents=list('no','a'))
discrDistrib25 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('f1','f2'),parents=c('V4','V5'),stateParents=list('no','b'))
discrDistrib26 <- discreteDistrib$new(prob=c(0.2,0.8),factors=c('f1','f2'),parents=c('V4','V5'),stateParents=list('no','c'))


# discreteDistrib for variable3
discrDistrib31 <- discreteDistrib$new(prob=c(0.1,0.7,0.2),factors=c('blue','green','yellow'),parents=c('V1','V5'),stateParents=list(c(0,6),c(4,5)))
discrDistrib32 <- discreteDistrib$new(prob=c(0.5,0.3,0.2),factors=c('blue','green','yellow'),parents=c('V1','V5'),stateParents=list(c(6,7),c(4,5)))
discrDistrib33 <- discreteDistrib$new(prob=c(0.1,0.1,0.8),factors=c('blue','green','yellow'),parents=c('V1','V5'),stateParents=list(c(7,10),c(4,5)))
discrDistrib34 <- discreteDistrib$new(prob=c(0.4,0.4,0.2),factors=c('blue','green','yellow'),parents=c('V1','V5'),stateParents=list(c(0,3),c(5,9)))
discrDistrib35 <- discreteDistrib$new(prob=c(0.4,0.5,0.1),factors=c('blue','green','yellow'),parents=c('V1','V5'),stateParents=list(c(3,4),c(5,9)))
discrDistrib36 <- discreteDistrib$new(prob=c(0.1,0.1,0.8),factors=c('blue','green','yellow'),parents=c('V1','V5'),stateParents=list(c(4,10),c(5,9)))


# discreteDistrib for variable4
discrDistrib41 <- discreteDistrib$new(prob=c(0.15,0.3,0.05,0.05,0.1,0.35),factors=c('a','b','c','d','e','f'))


# list of discreteDistrib for each variable
discrDistribVar1 <- list(discrDistrib11,discrDistrib12,discrDistrib13,discrDistrib14,discrDistrib15,discrDistrib16,discrDistrib17,discrDistrib18)
discrDistribVar2 <- list(discrDistrib21,discrDistrib22,discrDistrib23,discrDistrib24,discrDistrib25,discrDistrib26)
discrDistribVar3 <- list(discrDistrib31,discrDistrib32,discrDistrib33,discrDistrib34,discrDistrib35,discrDistrib36)
discrDistribVar4 <- list(discrDistrib41)


# VALID VARIABLES
discrVar0 <- discreteVar$new()
discrVar1 <- discreteVar$new(discreteDistrib=discrDistribVar1,parents=c('V1','V2','V3'),parentsType=c('C','D','D'),children=c('V9'))
discrVar2 <- discreteVar$new(discreteDistrib=discrDistribVar2,parents=c('V4','V5'),parentsType=c('D','D'),children=c('V7','V8'))
discrVar3 <- discreteVar$new(discreteDistrib=discrDistribVar3,parents=c('V1','V5'),parentsType=c('C','C'),children=NA)
discrVar4 <- discreteVar$new(discreteDistrib=discrDistribVar4)
discrVar5 <- discreteVar$new(data=c(0,0,0,3,0,1,1,rep(0,4),4,0,0,3,rep(0,5),1,3,rep(0,8)),children='V8')







# DISCRETEDISTRIB TO TEST learn1DiscrParent
# dataCleveland V3 and V2 with factors 1,2,3,4
discDistCleveland32a <- discreteDistrib$new(prob=c(0.05,0.19,0.35,0.41),factors=c('1','2','3','4'),parents=c('V2'),stateParents=list(c('0')))
discDistCleveland32b <- discreteDistrib$new(prob=c(0.09756098,0.15609756,0.24390244,0.50243902),factors=c('1','2','3','4'),parents=c('V2'),stateParents=list(c('1')))

# dataAustralian V5 and V4 with factors 1,2,3
dataAustralian54a <- discreteDistrib$new(prob=c(0.1073446,0.03954802,0.03954802,0.01129944,0.05649718,0.05649718,0.04519774,0.07344633,0.1016949,0.03389831,0.08474576,0.05084746,0.2146893,0.08474576),factors=c('1','2','3','4','5','6','7','8','9','10','11','12','13','14'),parents=c('V4'),stateParents=list(c('1')))
dataAustralian54b <- discreteDistrib$new(prob=c(0.06493506,0.03710575,0.135436,0.005565863,0.0593692,0.05565863,0.0445269,0.0890538,0.06493506,0.01113173,0.07606679,0.05751391,0.2040816,0.09461967),factors=c('1','2','3','4','5','6','7','8','9','10','11','12','13','14'),parents=c('V4'),stateParents=list(c('2')))
dataAustralian54c <- discreteDistrib$new(prob=c(0.125,0.0625,0.0625,0.0625,0.125,0.0625,0.0625,0.0625,0.0625,0.0625,0.0625,0.0625,0.0625,0.0625),factors=c('1','2','3','4','5','6','7','8','9','10','11','12','13','14'),parents=c('V4'),stateParents=list(c('3')))

# dataAustralian V4 and V5 with factors 1:14
dataAustralian45a <- discreteDistrib$new(prob=c(0.3392857,0.625,0.03571429),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('1')))
dataAustralian45b <- discreteDistrib$new(prob=c(0.2424242,0.7272727,0.03030303),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('2')))
dataAustralian45c <- discreteDistrib$new(prob=c(0.2096774,0.7741935,0.01612903),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('3')))
dataAustralian45d <- discreteDistrib$new(prob=c(0.3333333,0.6481481,0.01851852),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('4')))
dataAustralian45e <- discreteDistrib$new(prob=c(0.4615385,0.4615385,0.07692308),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('5')))
dataAustralian45f <- discreteDistrib$new(prob=c(0.2631579,0.7192982,0.0175438),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('6')))
dataAustralian45g <- discreteDistrib$new(prob=c(0.2195122,0.7560976,0.02439024),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('7')))
dataAustralian45h <- discreteDistrib$new(prob=c(0.2550336,0.738255,0.006711409),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('8')))
dataAustralian45i <- discreteDistrib$new(prob=c(0.2238806,0.761194,0.01492537),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('9')))
dataAustralian45j <- discreteDistrib$new(prob=c(0.25,0.7142857,0.03571429),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('10')))
dataAustralian45k <- discreteDistrib$new(prob=c(0.08641975,0.9012346,0.01234568),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('11')))
dataAustralian45l <- discreteDistrib$new(prob=c(0.3333333,0.5,0.1666667),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('12')))
dataAustralian45m <- discreteDistrib$new(prob=c(0.2272727,0.7272727,0.04545455),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('13')))
dataAustralian45n <- discreteDistrib$new(prob=c(0.2439024,0.7317073,0.02439024),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('14')))





# DISCRETEDISTRIB TO TEST learnContinuousParents
# created dataset
discDistNew1a <- discreteDistrib$new(prob=c(0.2307692,0.2307692,0.5384615),factors=c('1','2','3'),parents=c('V2'),stateParents=list(c(0,20)))
discDistNew1b <- discreteDistrib$new(prob=c(0.8113208,0.1320755,0.05660377),factors=c('1','2','3'),parents=c('V2'),stateParents=list(c(20,30)))
discDistNew1c <- discreteDistrib$new(prob=c(0.1395349,0.372093,0.4883721),factors=c('1','2','3'),parents=c('V2'),stateParents=list(c(30,40)))

# dataAustralian V1, V3 and V7 with factors 0,1
dataAustralian137a <- discreteDistrib$new(prob=c(0.3017751,0.6982249),factors=c('0','1'),parents=c('V3','V7'),stateParents=list(c(0,7),c(0,14.25)))
dataAustralian137b <- discreteDistrib$new(prob=c(0.4275862,0.5724138),factors=c('0','1'),parents=c('V3','V7'),stateParents=list(c(7,14),c(0,14.25)))
dataAustralian137c <- discreteDistrib$new(prob=c(0.3030303,0.6969697),factors=c('0','1'),parents=c('V3','V7'),stateParents=list(c(14,28),c(0,14.25)))
dataAustralian137d <- discreteDistrib$new(prob=c(0.125,0.875),factors=c('0','1'),parents=c('V3','V7'),stateParents=list(c(0,14),c(14.25,28.5)))
dataAustralian137e <- discreteDistrib$new(prob=c(0.1428571,0.8571429),factors=c('0','1'),parents=c('V3','V7'),stateParents=list(c(14,28),c(14.25,28.5)))
dataAustralian137f <- discreteDistrib$new(prob=c(0.3292308,0.6707692),factors=c('0','1'),parents=c('V3','V7'),stateParents=list(c(0,14),c(0,14.25)))





# DISCRETEDISTRIB TO TEST learn
# dataHungarian V3, V2 and V5 with factors 1,2,3,4
dataHungarian325a <- discreteDistrib$new(prob=c(0.1041667,0.4375,0.2291667,0.2291667),factors=c('1','2','3','4'),parents=c('V2','V5'),stateParents=list('0',c(2,78)))
dataHungarian325b <- discreteDistrib$new(prob=c(0.06896552,0.4482759,0.1724138,0.3103448),factors=c('1','2','3','4'),parents=c('V2','V5'),stateParents=list('0',c(78,154)))
dataHungarian325c <- discreteDistrib$new(prob=c(0.03703704,0.3148148,0.2037037,0.4444444),factors=c('1','2','3','4'),parents=c('V2','V5'),stateParents=list('1',c(2,78)))
dataHungarian325d <- discreteDistrib$new(prob=c(0.0326087,0.3043478,0.1304348,0.5326087),factors=c('1','2','3','4'),parents=c('V2','V5'),stateParents=list('1',c(78,154)))



# DISCRETEDISTRIB TO TEST learn
# dataHungarian V2, V4,V5,V6,V8 with factors 0,1
dataHungarian24568a <- discreteDistrib$new(prob=c(0.2765957,0.7234043),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(2,17),c(2,78),'2',c(2,37)))
dataHungarian24568b <- discreteDistrib$new(prob=c(0.2121212,0.7878788 ),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(17,32),c(2,78),'2',c(2,37)))
dataHungarian24568c <- discreteDistrib$new(prob=c(0.3225806,0.6774194),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(2,17),c(78,154),'2',c(2,37)))
dataHungarian24568d <- discreteDistrib$new(prob=c(0.3333333,0.6666667 ),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(17,32),c(78,154),'2',c(2,37)))
dataHungarian24568e <- discreteDistrib$new(prob=c(0.3225806,0.6774194),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(2,17),c(2,78),'2',c(37,54.5)))
dataHungarian24568f <- discreteDistrib$new(prob=c(0.6111111,0.3888889),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(2,17),c(2,78),'2',c(54.5,72)))
dataHungarian24568g <- discreteDistrib$new(prob=c(0.2608696,0.7391304),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(17,32),c(2,78),'2',c(37,72)))
dataHungarian24568h <- discreteDistrib$new(prob=c(0.2666667,0.7333333),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(2,17),c(78,154),'2',c(37,72)))
dataHungarian24568i <- discreteDistrib$new(prob=c(0.08695652,0.9130435),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(17,32),c(78,154),'2',c(37,72)))
dataHungarian24568j <- discreteDistrib$new(prob=c(0.6666667,0.3333333 ),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(2,17),c(2,78),'3',c(2,37)))
dataHungarian24568k <- discreteDistrib$new(prob=c(0.25,0.75),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(17,32),c(2,78),'3',c(2,37)))
dataHungarian24568l <- discreteDistrib$new(prob=c(0.3333333,0.6666667),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(2,17),c(78,154),'3',c(2,37)))
dataHungarian24568m <- discreteDistrib$new(prob=c(0.1428571,0.8571429),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(17,32),c(78,154),'3',c(2,37)))
dataHungarian24568n <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(2,17),c(2,78),'3',c(37,72)))
dataHungarian24568o <- discreteDistrib$new(prob=c(0.4,0.6),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(17,32),c(2,78),'3',c(37,72)))
dataHungarian24568p <- discreteDistrib$new(prob=c(0.3333333,0.6666667),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(2,17),c(78,154),'3',c(37,72)))
dataHungarian24568q <- discreteDistrib$new(prob=c(0.2,0.8),factors=c('0','1'),parents=c('V4','V5','V6','V8'),stateParents=list(c(17,32),c(78,154),'3',c(37,72)))


