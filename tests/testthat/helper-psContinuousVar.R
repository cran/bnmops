
# variable1: parents 'V3'. 1 continuous parent (0,5)
# variable2: parents 'V1' and 'V4'. 1 continuous parent (3,10) and 1 discrete parent ('a','b','c')
# variable3: parents 'V1' and 'V2'. 2 discrete parents ('f1','f2') and ('yes','no')

# discreteDistrib for variable1
discrDistrib11 <- discreteDistrib$new(prob=c(0.2,0.3,0.5),factors=c('1','2','3'),parents=c('V3'),stateParents=list(c(0,4)))
discrDistrib12 <- discreteDistrib$new(prob=c(0.7,0.1,0.2),factors=c('1','2','3'),parents=c('V3'),stateParents=list(c(4,5)))

# discreteDistrib for variable2
discrDistrib21 <- discreteDistrib$new(prob=c(0.4,0.6),factors=c('1','2'),parents=c('V1','V4'),stateParents=list(c(3,5),'a'))
discrDistrib22 <- discreteDistrib$new(prob=c(0.9,0.1),factors=c('1','2'),parents=c('V1','V4'),stateParents=list(c(3,5),'b'))
discrDistrib23 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('1','2'),parents=c('V1','V4'),stateParents=list(c(3,5),'c'))
discrDistrib24 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('1','2'),parents=c('V1','V4'),stateParents=list(c(5,6),'a'))
discrDistrib25 <- discreteDistrib$new(prob=c(0.3,0.7),factors=c('1','2'),parents=c('V1','V4'),stateParents=list(c(5,6),'b'))
discrDistrib26 <- discreteDistrib$new(prob=c(0.2,0.8),factors=c('1','2'),parents=c('V1','V4'),stateParents=list(c(5,6),'c'))
discrDistrib27 <- discreteDistrib$new(prob=c(0.7,0.3),factors=c('1','2'),parents=c('V1','V4'),stateParents=list(c(6,10),'a'))
discrDistrib28 <- discreteDistrib$new(prob=c(0.4,0.6),factors=c('1','2'),parents=c('V1','V4'),stateParents=list(c(6,10),'b'))
discrDistrib29 <- discreteDistrib$new(prob=c(0.8,0.2),factors=c('1','2'),parents=c('V1','V4'),stateParents=list(c(6,10),'c'))


# discreteDistrib for variable3
discrDistrib31 <- discreteDistrib$new(prob=c(0.4,0.2,0.2,0.2),factors=c('1','2','3','4'),parents=c('V1','V2'),stateParents=list('f1','yes'))
discrDistrib32 <- discreteDistrib$new(prob=c(0.1,0.5,0.2,0.2),factors=c('1','2','3','4'),parents=c('V1','V2'),stateParents=list('f1','no'))
discrDistrib33 <- discreteDistrib$new(prob=c(0.3,0.3,0.3,0.1),factors=c('1','2','3','4'),parents=c('V1','V2'),stateParents=list('f2','yes'))
discrDistrib34 <- discreteDistrib$new(prob=c(0.7,0.1,0.1,0.1),factors=c('1','2','3','4'),parents=c('V1','V2'),stateParents=list('f2','no'))

# discreteDistrib for variable3
discrDistrib41 <- discreteDistrib$new(prob=c(0.1,0.8,0.1),factors=c('1','2','3'))


# list of discreteDistrib for each variable
discrDistribVar1 <- list(discrDistrib11,discrDistrib12)
discrDistribVar2 <- list(discrDistrib21,discrDistrib22,discrDistrib23,discrDistrib24,discrDistrib25,discrDistrib26,discrDistrib27,discrDistrib28,discrDistrib29)
discrDistribVar3 <- list(discrDistrib31,discrDistrib32,discrDistrib33,discrDistrib34)
discrDistribVar4 <- list(discrDistrib41)



#' discretized data to learn a pseudo-continuous variable
#c(1,1,3,1,1,1,2,3,1,1,1,2,1,1)     valor 'a'
#c(2,3,3,1,3,2,2,1,3,3,1,3,3,2)     valor 'b'
xPsContinuousVar1 <- c(1,1,3,2,3,1,1,3,1,1,2,3,3,2,1,1,1,2,1,3,3,1,3,2,1,3,2,1)
xPsContinuousVar2 <- c('a','a','a','b','b','a','a','b','a','b','a','b','a','b','a','a','a','b','b','b','b','b','b','a','a','b','b','a')




# VALID VARIABLES
psContinuousVar0 <- psContinuousVar$new()
psContinuousVar1 <- psContinuousVar$new(dom=c(0,8),splitPoints=c(0,2,3,8),discreteDistrib=discrDistribVar1,parents='V3',parentsType='C',children='V4')
psContinuousVar2 <- psContinuousVar$new(dom=c(1,5),splitPoints=c(1,4,5),discreteDistrib=discrDistribVar2,parents=c('V1','V4'),parentsType=c('C','D'),children='V2')
psContinuousVar3 <- psContinuousVar$new(dom=c(0,10),splitPoints=c(0,2,6,8,10),discreteDistrib=discrDistribVar3,parents=c('V1','V2'),parentsType=c('D','D'),children='V3')
psContinuousVar4 <- psContinuousVar$new(dom=c(5,20),splitPoints=c(5,7,10,20),discreteDistrib=discrDistribVar4)
psContinuousVar5 <- psContinuousVar$new(data=xPsContinuousVar1,discretize=FALSE,factors=c('1','2','3'),dom=c(0,10),splitPoints=c(0,3,5,10),dataParents=as.data.frame(xPsContinuousVar2),parents='V5',parentsType='D')
psContinuousVar6 <- psContinuousVar$new(data=c(rep(5,4),6,1,2,15,16,13,rep(7,7),rep(3,5),14,6,5),discretize=TRUE,dom=c(0,16),nFactors=4)
psContinuousVar7 <- psContinuousVar$new(data=c(rep(5,4),6,1,2,15,16,13,rep(7,7),rep(3,5),14,6,5),discretize=TRUE,dom=c(0,20),nFactors=4)


# DISCRETEDISTRIB TO TEST learn1DiscrParent
discDistPsContVar51 <- discreteDistrib$new(prob=c(0.6470588,0.1764706,0.1764706),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('a')))
discDistPsContVar52 <- discreteDistrib$new(prob=c(0.2352941,0.2941176,0.4705882),factors=c('1','2','3'),parents=c('V5'),stateParents=list(c('b')))




# DISCRETEDISTRIB TO TEST learnContinuousParents
# dataAustralian V13, V2
dataAustralian132a <- discreteDistrib$new(prob=c(0.9802306,0.01647446,0.003294893),factors=c('1','2','3'),parents=c('V2'),stateParents=list(c(13.75,47)))
dataAustralian132b <- discreteDistrib$new(prob=c(0.9775281,0.01123596,0.01123596),factors=c('1','2','3'),parents=c('V2'),stateParents=list(c(47,80.25)))

dataAustralian132c <- discreteDistrib$new(prob=c(0.908046,0.07881773,0.008210181,0.001642036,0.003284072),factors=c('1','2','3','4','5'),parents=c('V2'),stateParents=list(c(13.75,47)))
dataAustralian132d <- discreteDistrib$new(prob=c(0.9120879,0.05494505,0.01098901,0.01098901,0.01098901),factors=c('1','2','3','4','5'),parents=c('V2'),stateParents=list(c(13.75,47)))




# DISCRETEDISTRIB TO TEST learnContinuousParents
# dataAustralian V14, V7,V8
dataAustralian1478a <- discreteDistrib$new(prob=c(0.72590361,0.18072289,0.09337349),factors=c('1','2','3'),parents=c('V2','V3'),stateParents=list(c(0,14.25),'0'))
dataAustralian1478b <- discreteDistrib$new(prob=rep(0.3333333,3),factors=c('1','2','3'),parents=c('V2','V3'),stateParents=list(c(14.25,28.5),'0'))
dataAustralian1478c <- discreteDistrib$new(prob=c(0.4794953,0.2365931,0.2839117),factors=c('1','2','3'),parents=c('V2','V3'),stateParents=list(c(0,14.25),'1'))
dataAustralian1478d <- discreteDistrib$new(prob=c(0.56410256,0.07692308,0.35897436),factors=c('1','2','3'),parents=c('V2','V3'),stateParents=list(c(14.25,28.5),'1'))






