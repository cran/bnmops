
# net1: V1, V2, V3 and V4. V1-->V2-->V3 and V4-->V2. V1 and V4 continuous, V2 and V3 discrete
# net2: V1, V2, V3, V4, V5, V6.  V1-->V4, V2-->V4, V3-->V4, V3-->V5, V4-->V6, V5-->V6. V1, V2 and V6 continuous, V3, V4 and V5 discrete



# net1

# mopPieces
net1MopPiece11 <- mopPiece$new(dom=c(0,3),coef=c(1,1,3))
net1MopPiece12 <- mopPiece$new(dom=c(3,5),coef=c(1,0))
net1MopPiece41 <- mopPiece$new(dom=c(0,2),coef=c(2,1))
net1MopPiece42 <- mopPiece$new(dom=c(2,6),coef=c(1,0,1))
net1MopPiece43 <- mopPiece$new(dom=c(6,10),coef=c(3))


# mops for variable1 and variable4
net1Mop1 <- mop$new(list(net1MopPiece11,net1MopPiece12))
net1Mop4 <- mop$new(list(net1MopPiece41,net1MopPiece42,net1MopPiece43))

# discreteDistrib for variable2 and variable3
net1DiscrDistrib21 <- discreteDistrib$new(prob=c(0.1,0.3,0.6),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(0,4),c(0,3)))
net1DiscrDistrib22 <- discreteDistrib$new(prob=c(0.5,0.1,0.4),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(4,5),c(0,3)))
net1DiscrDistrib23 <- discreteDistrib$new(prob=c(0.4,0.4,0.2),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(0,2),c(3,5)))
net1DiscrDistrib24 <- discreteDistrib$new(prob=c(0.2,0.3,0.5),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(2,5),c(3,5)))
net1DiscrDistrib25 <- discreteDistrib$new(prob=c(0.8,0.1,0.1),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(0,3),c(5,10)))
net1DiscrDistrib26 <- discreteDistrib$new(prob=c(0.3,0.4,0.3),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(3,5),c(5,10)))
net1DiscrDistrib31 <- discreteDistrib$new(prob=c(0.3,0.7),factors=c('f1','f2'),parents=c('V2'),stateParents=list('a'))
net1DiscrDistrib32 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('f1','f2'),parents=c('V2'),stateParents=list('b'))
net1DiscrDistrib33 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('f1','f2'),parents=c('V2'),stateParents=list('c'))

# list of mop and discreteDistrib for each variable
net1MopsVar1 <- list(net1Mop1)
net1DiscrDistribVar2 <- list(net1DiscrDistrib21,net1DiscrDistrib22,net1DiscrDistrib23,net1DiscrDistrib24,net1DiscrDistrib25,net1DiscrDistrib26)
net1DiscrDistribVar3 <- list(net1DiscrDistrib31,net1DiscrDistrib32,net1DiscrDistrib33)
net1MopsVar4 <- list(net1Mop4)

# variables
net1ContVar1 <- continuousVar$new(mop=net1MopsVar1,children=c('V2'))
net1DiscrVar2 <- discreteVar$new(discreteDistrib=net1DiscrDistribVar2,parents=c('V1','V4'),parentsType=c('C','C'),children=c('V3'))
net1DiscrVar3 <- discreteVar$new(discreteDistrib=net1DiscrDistribVar3,parents=c('V2'),parentsType=c('D'))
net1ContVar4 <- continuousVar$new(mop=net1MopsVar4,children=c('V2'))
net1Variables <- list(net1ContVar1,net1DiscrVar2,net1DiscrVar3,net1ContVar4)
names(net1Variables) <- c('V1','V2','V3','V4')

# links
net1Links <- list(c('V1','V2'),c('V2','V3'),c('V4','V2'))






# net2

# mopPieces
net2MopPiece11 <- mopPiece$new(dom=c(0,3),coef=c(1,1,3))
net2MopPiece12 <- mopPiece$new(dom=c(3,5),coef=c(1,0))
net2MopPiece21 <- mopPiece$new(dom=c(0,20),coef=c(1,2,1))
net2MopPiece61 <- mopPiece$new(dom=c(4,8),coef=c(1,1))
net2MopPiece62 <- mopPiece$new(dom=c(8,15),coef=c(2,0))
net2MopPiece63 <- mopPiece$new(dom=c(4,15),coef=c(1,1,1))
net2MopPiece64 <- mopPiece$new(dom=c(4,9),coef=c(1,1,1))
net2MopPiece65 <- mopPiece$new(dom=c(9,11),coef=c(3,1))
net2MopPiece66 <- mopPiece$new(dom=c(11,15),coef=c(1,1,1,1))
net2MopPiece67 <- mopPiece$new(dom=c(4,15),coef=c(2,5))
net2MopPiece68 <- mopPiece$new(dom=c(4,15),coef=c(2,1))
net2MopPiece69 <- mopPiece$new(dom=c(4,10),coef=c(1,0,1))
net2MopPiece610 <- mopPiece$new(dom=c(10,15),coef=c(2))
net2MopPiece611 <- mopPiece$new(dom=c(4,15),coef=c(1,2))
net2MopPiece612 <- mopPiece$new(dom=c(4,6),coef=c(1))
net2MopPiece613 <- mopPiece$new(dom=c(6,15),coef=c(1,1,2))

# mops for variable1, variable2 and variable6
net2Mop11 <- mop$new(list(net2MopPiece11,net2MopPiece12))
net2Mop21 <- mop$new(list(net2MopPiece21))
net2Mop61 <- mop$new(list(net2MopPiece61,net2MopPiece62),parents=c('V4','V5'),stateParents=list('a','p1'))
net2Mop62 <- mop$new(list(net2MopPiece63),parents=c('V4','V5'),stateParents=list('a','p2'))
net2Mop63 <- mop$new(list(net2MopPiece64,net2MopPiece65,net2MopPiece66),parents=c('V4','V5'),stateParents=list('a','p3'))
net2Mop64 <- mop$new(list(net2MopPiece67),parents=c('V4','V5'),stateParents=list('a','p4'))
net2Mop65 <- mop$new(list(net2MopPiece68),parents=c('V4','V5'),stateParents=list('b','p1'))
net2Mop66 <- mop$new(list(net2MopPiece69,net2MopPiece610),parents=c('V4','V5'),stateParents=list('b','p2'))
net2Mop67 <- mop$new(list(net2MopPiece611),parents=c('V4','V5'),stateParents=list('b','p3'))
net2Mop68 <- mop$new(list(net2MopPiece612,net2MopPiece613),parents=c('V4','V5'),stateParents=list('b','p4'))

# discreteDistrib for variable3, variable4 and variable5
net2DiscrDistrib31 <- discreteDistrib$new(prob=c(0.9,0.1),factors=c('f1','f2'))
net2DiscrDistrib41 <- discreteDistrib$new(prob=c(0.3,0.7),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(0,3),c(0,10),'f1'))
net2DiscrDistrib42 <- discreteDistrib$new(prob=c(0.9,0.1),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(0,3),c(0,10),'f2'))
net2DiscrDistrib43 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(0,3),c(10,20),'f1'))
net2DiscrDistrib44 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(0,3),c(10,20),'f2'))
net2DiscrDistrib45 <- discreteDistrib$new(prob=c(0.8,0.2),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(3,5),c(0,10),'f1'))
net2DiscrDistrib46 <- discreteDistrib$new(prob=c(0.2,0.8),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(3,5),c(0,10),'f2'))
net2DiscrDistrib47 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(3,5),c(10,20),'f1'))
net2DiscrDistrib48 <- discreteDistrib$new(prob=c(0.1,0.9),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(3,5),c(10,20),'f2'))
net2DiscrDistrib51 <- discreteDistrib$new(prob=c(0.4,0.2,0.2,0.2),factors=c('p1','p2','p3','p4'),parents=c('V3'),stateParents=list('f1'))
net2DiscrDistrib52 <- discreteDistrib$new(prob=c(0.5,0.3,0.1,0.1),factors=c('p1','p2','p3','p4'),parents=c('V3'),stateParents=list('f2'))

# list of mop and discreteDistrib for each variable
net2MopsVar1 <- list(net2Mop11)
net2MopsVar2 <- list(net2Mop21)
net2DiscrDistribVar3 <- list(net2DiscrDistrib31)
net2DiscrDistribVar4 <- list(net2DiscrDistrib41,net2DiscrDistrib42,net2DiscrDistrib43,net2DiscrDistrib44,net2DiscrDistrib45,net2DiscrDistrib46,net2DiscrDistrib47,net2DiscrDistrib48)
net2DiscrDistribVar5 <- list(net2DiscrDistrib51,net2DiscrDistrib52)
net2MopsVar6 <- list(net2Mop61,net2Mop62,net2Mop63,net2Mop64,net2Mop65,net2Mop66,net2Mop67,net2Mop68)

# variables
net2ContVar1 <- continuousVar$new(mop=net2MopsVar1,children=c('V4'))
net2ContVar2 <- continuousVar$new(mop=net2MopsVar2,children=c('V4'))
net2DiscrVar3 <- discreteVar$new(discreteDistrib=net2DiscrDistribVar3,children=c('V4','V5'))
net2DiscrVar4 <- discreteVar$new(discreteDistrib=net2DiscrDistribVar4,parents=c('V1','V2','V3'),parentsType=c('C','C','D'),children=c('V6'))
net2DiscrVar5 <- discreteVar$new(discreteDistrib=net2DiscrDistribVar5,parents=c('V3'),parentsType=c('D'),children=c('V6'))
net2ContVar6 <- continuousVar$new(mop=net2MopsVar6,parents=c('V4','V5'),parentsType=c('D','D'))
net2Variables <- list(net2ContVar1,net2ContVar2,net2DiscrVar3,net2DiscrVar4,net2DiscrVar5,net2ContVar6)
names(net2Variables) <- c('V1','V2','V3','V4','V5','V6')

# links
net2Links <- list(c('V1','V4'),c('V2','V4'),c('V3','V4'),c('V3','V5'),c('V4','V6'),c('V5','V6'))


# net3

# variables
net3DiscrVar3 <- discreteVar$new(discreteDistrib=net2DiscrDistribVar3,children=c('V5'))
net3DiscrVar5 <- discreteVar$new(discreteDistrib=net2DiscrDistribVar5,parents=c('V3'),parentsType=c('D'))
net3Variables <- list(net3DiscrVar3,net3DiscrVar5)
names(net3Variables) <- c('V3','V5')

# links
net3Links <- list(c('V3','V5'))





# VALID NETS
net0 = net$new()
net1 = net$new(variables=net1Variables,links=net1Links)
net2 = net$new(variables=net2Variables,links=net2Links)
net3 = net$new(variables=net3Variables,links=net3Links)




