

# create mopPiece
mopPiece1 <- mopPiece$new(dom=c(2,5),coef=c(5,2,1))
mopPiece2 <- mopPiece$new(dom=c(-1,2),coef=c(4,2,2,2,1))
mopPiece3 <- mopPiece$new(dom=c(-4,-1),coef=c(0,-1,1,-1,1,-1))
mopPiece4 <- mopPiece$new(dom=c(7,10),coef=c(2))
mopPiece5 <- mopPiece$new(dom=c(5,7),coef=c(3,3))
mopPiece6 <- mopPiece$new(dom=c(0,5),coef=c(1))
mopPiece7 <- mopPiece$new(dom=c(-1,3),coef=c(4))
mopPiece8 <- mopPiece$new(dom=c(-6,-4),coef=c(5))

#mopPiece20 <- mopPiece$new(dom=c(2,5,8),coef=c(5,2,1))   # length of the domain
#mopPiece21 <- mopPiece$new(dom=c(2,5),coef=c(5,2,NA,1))   # NA coefficient
#mopPiece22 <- mopPiece$new(dom=c('a',7),coef=c(1,1,1,1,1))   # NA in domain


# INVALID MOPS
#mop1 <- mop$new(list(mopPiece1,mopPiece5,mopPiece3))   # domain is not correct
#mop2 <- mop$new(list(mopPiece2,mopPiece20,mopPiece5))   # length of the domain and NA in a tmop
#mop3 <- mop$new(list(mopPiece1,mopPiece4,mopPiece3))   # domain is not correct
#mop4 <- mop$new(list(mopPiece21,mopPiece5,mopPiece4))   # domain is correct, but NA in a tmop
#mop5 <- mop$new(list(mopPiece2,mopPiece22))   # domain is not numeric
#mop20 <- mop$new(list(mopPiece1,mopPiece2),parents=c('V1','V4'),stateParents=list('A',5,2))  # number of parents
#mop21 <- mop$new(list(mopPiece1),parents=list('V1','V4'),stateParents=list('A',5,2))  # parents is a list



# VALID MOPS
# empty mop
mop0 <- mop$new()
# defined in [-1,5]
mop6 <- mop$new(list(mopPiece1,mopPiece2),parents=c('V3','V4'),stateParents=list('A',5))
mop6bis1 <- mop$new(list(mopPiece1,mopPiece2),parents=c('V3','V4'),stateParents=list('A',5))
mop6bis2 <- mop$new(list(mopPiece1,mopPiece2),parents=c('V3','V5'),stateParents=list('A',5))
mop6bis3 <- mop$new(list(mopPiece1,mopPiece5),parents=c('V3','V4'),stateParents=list('A',5))
# defined in [-4,7]
mop7 <- mop$new(list(mopPiece1,mopPiece2,mopPiece3,mopPiece5),parents=c('V3','V4','V5'),stateParents=list(1,2,5))
# defined in [-4,10]
mop8 <- mop$new(list(mopPiece1,mopPiece2,mopPiece5,mopPiece3,mopPiece4))
mop9 <- mop$new(list(mopPiece4,mopPiece5))   # defined in [5,10]


# VALID TMOPS
# defined in [0,10]
mop10 <- mop$new(list(mopPiece4,mopPiece5,mopPiece6))
# defined in [-4,3]
mop11 <- mop$new(list(mopPiece3,mopPiece7))
# defined in [-6,-1]
mop12 <- mop$new(list(mopPiece8,mopPiece3))
# defined in [-6,3]
mop13 <- mop$new(list(mopPiece8,mopPiece7,mopPiece3))
# defined in [-1,2]
mop14 <- mop$new(list(mopPiece2))

# valid mops to normalize
mopPiece1c <- mopPiece1$clone();     mopPiece1d <- mopPiece1$clone();
mopPiece2c <- mopPiece2$clone();     mopPiece2d <- mopPiece2$clone();
mopPiece3c <- mopPiece3$clone();     mopPiece5c <- mopPiece5$clone();

mop66 <- mop$new(list(mopPiece1c,mopPiece2c))   # defined in [-1,5]
mop77 <- mop$new(list(mopPiece1d,mopPiece3c,mopPiece2d,mopPiece5c))   # defined in [-4,7]


