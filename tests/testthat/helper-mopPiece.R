

# create mopPiece to check

# VALID mopPiece
mopPiece0 <- mopPiece$new()
mopPiece1 <- mopPiece$new(dom=c(2,5),coef=c(5,2,1))
mopPiece2 <- mopPiece$new(dom=c(-1,2),coef=c(4,2,2,2,1))
mopPiece3 <- mopPiece$new(dom=c(-4,-1),coef=c(0,-1,1,-1,1,-1))
mopPiece4 <- mopPiece$new(dom=c(7,10),coef=c(2))
mopPiece5 <- mopPiece$new(dom=c(5,7),coef=c(3,3))
mopPiece55 <- mopPiece$new(dom=c(5,7),coef=c(3,3))


# INVALID mopPiece
#mopPiece6 <- mopPiece$new(dom=c(2,5,8),coef=c(5,2,1))   # length of the domain
#mopPiece7 <- mopPiece$new(dom=c(2,5),coef=c(5,2,NA,1))   # NA coefficient
#mopPiece8 <- mopPiece$new(dom=c(2,1),coef=c(5,2,1))   # order in domain
#mopPiece9 <- mopPiece$new(dom=c(2,NA),coef=c(5,2,1))   # NA in domain
#mopPiece10 <- mopPiece$new(dom=c('a',3),coef=c(5,2,1))   # domain no numeric
#mopPiece11 <- mopPiece$new(dom=c(2,3),coef=c(FALSE,3))   # logical coefficient
#mopPiece12 <- mopPiece$new(coef=c(1,1,3))   # empty domain
#mopPiece13 <- mopPiece$new(dom=c(2,8))   # empty coefficient



