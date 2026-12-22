
# INVALID discreteDistrib
#discreteDistrib1 = discreteDistrib$new(prob=c(0.2,0.8),factors=c('A','B','C'),parents='V1',stateParents=list('state1'))   # different length
#discreteDistrib2 = discreteDistrib$new(prob=c(0.2,NA,0.4),factors=c(0,1,2),parents='V1',stateParents=list('state1'))   # NA in prob
#discreteDistrib3 = discreteDistrib$new(prob=c('a',0.6,0.4),factors=c(0,1,2),parents='V1',stateParents=list('state1'))   # prob no numeric
#discreteDistrib4 = discreteDistrib$new(prob=c(0.3,0.5,0.3),factors=c(0,1,2),parents='V1',stateParents=list('state1'))   # sum in prob is not 1
#discreteDistrib11 = discreteDistrib$new(prob=c(0.1,0.9),factors=c(3,2),parents=3,stateParents=list('state1'))   # parent is not character
#discreteDistrib12 = discreteDistrib$new(prob=c(0.1,0.9),factors=c(3,2),parents='V2',stateParents=list('A','B'))   # number of parents and states


# VALID discreteDistrib
discreteDistrib5 = discreteDistrib$new()
discreteDistrib6 = discreteDistrib$new(prob=c(0.1,0.1,0.8),factors=c('A','B','C'),parents=c('V2','V5','V6'),stateParents=list('state1',c(1,5),'A'))     # 3 parents
discreteDistrib6bis1 = discreteDistrib$new(prob=c(0.1,0.1,0.8),factors=c('A','B','C'),parents=c('V2','V5','V6'),stateParents=list('state1',c(1,5),'A'))     # 3 parents
discreteDistrib6bis2 = discreteDistrib$new(prob=c(0.1,0.1,0.8),factors=c('A','B','C'),parents=c('V3','V5','V6'),stateParents=list('state1',c(1,5),'A'))     # 3 parents
discreteDistrib6bis3 = discreteDistrib$new(prob=c(0.3,0.1,0.6),factors=c('A','B','C'),parents=c('V2','V5','V6'),stateParents=list('state1',c(1,5),'A'))     # 3 parents
discreteDistrib7 = discreteDistrib$new(prob=c(0.1,0.3,0.1,0.2,0.1,0.2),factors=1:6,parents='V4',stateParents=list('p'))     # one parent
discreteDistrib8 = discreteDistrib$new(prob=c(0.6,0.4),factors=c('Factor1','Factor2'),parents=c('V2','V3'),stateParents=list(2.1,'A'))
discreteDistrib9 = discreteDistrib$new(prob=c(0.25,0.25,0.05,0.45),factors=c(3,8,12,20),parents=c('V2','V4','V8'),stateParents=list('A','B','C'))
discreteDistrib10 = discreteDistrib$new(prob=c(0.25,0.25,0.05,0.45),factors=c(3,8,12,20))   # no parents



# data to calculate the discreteDistrib
xdiscreteDistrib1 = c(3,rep(4,5),2,3,4,3,2,3,4,4,4,2,3,2)
xdiscreteDistrib2 = c('b','b','a','b','b','a','a','b','b','b','b','b','b','a','a','b','a','b','b','b')
xdiscreteDistrib3 = c(0,2,2,1,rep(0,8),1,1,1,2,2,1,2,1,0)
xdiscreteDistrib4 = c('one','two','one')
xdiscreteDistrib5 = c('one','two',NA)
xdiscreteDistrib6 = c(rep(5,100),rep(9,30),rep(5,50),rep(9,10),rep(5,50))





