
#' @title Create a Hybrid Bayesian Network for examples in documentation
#'
#' @description
    #' Generates a simple, pre-configured \code{\link{net}} object containing a mix of discrete
    #' and continuous variables with defined links. Useful for fast testing and running
    #' reproducible examples. It contains 4 variables: V1, V2, V3 V4. Structure: V1 --> V2 --> V3
    #' and V4-->V2. V1 and V4 are continuous, V2 and V3 are discrete
#'
#' @returns A \code{\link{net}} object with 4 nodes and 3 directed links
#'
#' @export
#'
#' @examples
    #' # Easily instantiate a network without manually defining nodes
    #' net1 <- makeTestingNet1()
makeTestingNet1 <- function() {
  # mopPieces
  mopPiece11 <- mopPiece$new(dom=c(0,3),coef=c(1,1,3))
  mopPiece12 <- mopPiece$new(dom=c(3,5),coef=c(1,0))
  mopPiece41 <- mopPiece$new(dom=c(0,2),coef=c(2,1))
  mopPiece42 <- mopPiece$new(dom=c(2,6),coef=c(1,0,1))
  mopPiece43 <- mopPiece$new(dom=c(6,10),coef=c(3))

  # mops for V1 and V4
  mop1 <- mop$new(list(mopPiece11,mopPiece12))
  mop4 <- mop$new(list(mopPiece41,mopPiece42,mopPiece43))

  # discreteDistrib for V2 and V3
  dDistrib21 <- discreteDistrib$new(prob=c(0.1,0.3,0.6),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(0,4),c(0,3)))
  dDistrib22 <- discreteDistrib$new(prob=c(0.5,0.1,0.4),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(4,5),c(0,3)))
  dDistrib23 <- discreteDistrib$new(prob=c(0.4,0.4,0.2),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(0,2),c(3,5)))
  dDistrib24 <- discreteDistrib$new(prob=c(0.2,0.3,0.5),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(2,5),c(3,5)))
  dDistrib25 <- discreteDistrib$new(prob=c(0.8,0.1,0.1),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(0,3),c(5,10)))
  dDistrib26 <- discreteDistrib$new(prob=c(0.3,0.4,0.3),factors=c('a','b','c'),parents=c('V1','V4'),stateParents=list(c(3,5),c(5,10)))
  dDistrib31 <- discreteDistrib$new(prob=c(0.3,0.7),factors=c('f1','f2'),parents=c('V2'),stateParents=list('a'))
  dDistrib32 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('f1','f2'),parents=c('V2'),stateParents=list('b'))
  dDistrib33 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('f1','f2'),parents=c('V2'),stateParents=list('c'))

  # list of discreteDistrib for each variable
  dDistribVar2 <- list(dDistrib21,dDistrib22,dDistrib23,dDistrib24,dDistrib25,dDistrib26)
  dDistribVar3 <- list(dDistrib31,dDistrib32,dDistrib33)

  # variables
  contVar1 <- continuousVar$new(mop=list(mop1),children=c('V2'))
  discrVar2 <- discreteVar$new(discreteDistrib=dDistribVar2,parents=c('V1','V4'),parentsType=c('C','C'),children=c('V3'))
  discrVar3 <- discreteVar$new(discreteDistrib=dDistribVar3,parents=c('V2'),parentsType=c('D'))
  contVar4 <- continuousVar$new(mop=list(mop4),children=c('V2'))
  variables <- list(contVar1,discrVar2,discrVar3,contVar4)
  names(variables) <- c('V1','V2','V3','V4')

  # links
  links <- list(c('V1','V2'),c('V2','V3'),c('V4','V2'))

  # final net
  net$new(variables=variables,links=links)
}








#' @title Create a Hybrid Bayesian Network for examples in documentation
#'
#' @description
    #' Generates a simple, pre-configured \code{\link{net}} object containing a mix of discrete
    #' and continuous variables with defined links. Useful for fast testing and running
    #' reproducible examples. It contains 6 variables: V1, V2, V3, V4, V5, V6.
    #' Structure: V1 --> V4, V2 --> V4, V3 --> V4, V3 --> V5, V4 --> V6, V5 --> V6.
    #' V1, V2 and V6 are continuous, V3, V4 and V5 are discrete
#'
#' @returns A \code{\link{net}} object with 6 nodes and 6 directed links
#'
#' @export
#'
#' @examples
    #' # Easily instantiate a network without manually defining nodes
    #' net1 <- makeTestingNet2()
makeTestingNet2 <- function() {
  # mopPieces
  mopPiece11 <- mopPiece$new(dom=c(0,3),coef=c(1,1,3))
  mopPiece12 <- mopPiece$new(dom=c(3,5),coef=c(1,0))
  mopPiece21 <- mopPiece$new(dom=c(0,20),coef=c(1,2,1))
  mopPiece61 <- mopPiece$new(dom=c(4,8),coef=c(1,1))
  mopPiece62 <- mopPiece$new(dom=c(8,15),coef=c(2,0))
  mopPiece63 <- mopPiece$new(dom=c(4,15),coef=c(1,1,1))
  mopPiece64 <- mopPiece$new(dom=c(4,9),coef=c(1,1,1))
  mopPiece65 <- mopPiece$new(dom=c(9,11),coef=c(3,1))
  mopPiece66 <- mopPiece$new(dom=c(11,15),coef=c(1,1,1,1))
  mopPiece67 <- mopPiece$new(dom=c(4,15),coef=c(2,5))
  mopPiece68 <- mopPiece$new(dom=c(4,15),coef=c(2,1))
  mopPiece69 <- mopPiece$new(dom=c(4,10),coef=c(1,0,1))
  mopPiece610 <- mopPiece$new(dom=c(10,15),coef=c(2))
  mopPiece611 <- mopPiece$new(dom=c(4,15),coef=c(1,2))
  mopPiece612 <- mopPiece$new(dom=c(4,6),coef=c(1))
  mopPiece613 <- mopPiece$new(dom=c(6,15),coef=c(1,1,2))

  # mops for variable1, variable2 and variable6
  mop11 <- mop$new(list(mopPiece11,mopPiece12))
  mop21 <- mop$new(list(mopPiece21))
  mop61 <- mop$new(list(mopPiece61,mopPiece62),parents=c('V4','V5'),stateParents=list('a','p1'))
  mop62 <- mop$new(list(mopPiece63),parents=c('V4','V5'),stateParents=list('a','p2'))
  mop63 <- mop$new(list(mopPiece64,mopPiece65,mopPiece66),parents=c('V4','V5'),stateParents=list('a','p3'))
  mop64 <- mop$new(list(mopPiece67),parents=c('V4','V5'),stateParents=list('a','p4'))
  mop65 <- mop$new(list(mopPiece68),parents=c('V4','V5'),stateParents=list('b','p1'))
  mop66 <- mop$new(list(mopPiece69,mopPiece610),parents=c('V4','V5'),stateParents=list('b','p2'))
  mop67 <- mop$new(list(mopPiece611),parents=c('V4','V5'),stateParents=list('b','p3'))
  mop68 <- mop$new(list(mopPiece612,mopPiece613),parents=c('V4','V5'),stateParents=list('b','p4'))

  # discreteDistrib for variable3, variable4 and variable5
  dDistrib31 <- discreteDistrib$new(prob=c(0.9,0.1),factors=c('f1','f2'))
  dDistrib41 <- discreteDistrib$new(prob=c(0.3,0.7),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(0,3),c(0,10),'f1'))
  dDistrib42 <- discreteDistrib$new(prob=c(0.9,0.1),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(0,3),c(0,10),'f2'))
  dDistrib43 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(0,3),c(10,20),'f1'))
  dDistrib44 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(0,3),c(10,20),'f2'))
  dDistrib45 <- discreteDistrib$new(prob=c(0.8,0.2),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(3,5),c(0,10),'f1'))
  dDistrib46 <- discreteDistrib$new(prob=c(0.2,0.8),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(3,5),c(0,10),'f2'))
  dDistrib47 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(3,5),c(10,20),'f1'))
  dDistrib48 <- discreteDistrib$new(prob=c(0.1,0.9),factors=c('a','b'),parents=c('V1','V2','V3'),stateParents=list(c(3,5),c(10,20),'f2'))
  dDistrib51 <- discreteDistrib$new(prob=c(0.4,0.2,0.2,0.2),factors=c('p1','p2','p3','p4'),parents=c('V3'),stateParents=list('f1'))
  dDistrib52 <- discreteDistrib$new(prob=c(0.5,0.3,0.1,0.1),factors=c('p1','p2','p3','p4'),parents=c('V3'),stateParents=list('f2'))

  # list of mop and discreteDistrib for each variable
  dDistribVar4 <- list(dDistrib41,dDistrib42,dDistrib43,dDistrib44,dDistrib45,dDistrib46,dDistrib47,dDistrib48)
  dDistribVar5 <- list(dDistrib51,dDistrib52)
  mopsVar6 <- list(mop61,mop62,mop63,mop64,mop65,mop66,mop67,mop68)

  # variables
  contVar1 <- continuousVar$new(mop=list(mop11),children=c('V4'))
  contVar2 <- continuousVar$new(mop=list(mop21),children=c('V4'))
  discrVar3 <- discreteVar$new(discreteDistrib=list(dDistrib31),children=c('V4','V5'))
  discrVar4 <- discreteVar$new(discreteDistrib=dDistribVar4,parents=c('V1','V2','V3'),parentsType=c('C','C','D'),children=c('V6'))
  discrVar5 <- discreteVar$new(discreteDistrib=dDistribVar5,parents=c('V3'),parentsType=c('D'),children=c('V6'))
  contVar6 <- continuousVar$new(mop=mopsVar6,parents=c('V4','V5'),parentsType=c('D','D'))
  variables <- list(contVar1,contVar2,discrVar3,discrVar4,discrVar5,contVar6)
  names(variables) <- c('V1','V2','V3','V4','V5','V6')

  # links
  links <- list(c('V1','V4'),c('V2','V4'),c('V3','V4'),c('V3','V5'),c('V4','V6'),c('V5','V6'))

  # final net
  net$new(variables=variables,links=links)
}




