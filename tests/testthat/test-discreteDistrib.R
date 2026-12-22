

# test get methods
test_that("get methods", {
  expect_equal(discreteDistrib6$getProb(),c(0.1,0.1,0.8))
  expect_equal(discreteDistrib7$getStateParents(),list('p'))
  expect_equal(discreteDistrib8$getStateParents(),list(2.1,'A'))
  expect_equal(discreteDistrib7$getFactors(),1:6)
  expect_equal(discreteDistrib8$getNFactors(),2)
})



# test validate method
test_that("validate method", {
  expect_error(discreteDistrib$new(prob=c(0.2,0.8),factors=c('A','B','C'),parents='V1',stateParents=list('state1')), "same number of probabilities and factors")
  expect_error(discreteDistrib$new(prob=c(0.2,NA,0.4),factors=c(0,1,2),parents='V1',stateParents=list('state1')), "must be non-missing")
  expect_error(discreteDistrib$new(prob=c('a',0.6,0.4),factors=c(0,1,2),parents='V1',stateParents=list('state1')), "must be numeric")
  expect_error(discreteDistrib$new(prob=c(0.3,0.5,0.3),factors=c(0,1,2),parents='V1',stateParents=list('state1')), "must add up to 1")
  expect_error(discreteDistrib$new(prob=c(0.1,0.9),factors=c(3,2),parents=3,stateParents=list('state1')), "parents must be characters")
  expect_error(discreteDistrib$new(prob=c(0.1,0.9),factors=c(3,2),parents='V2',stateParents=list('A','B')), "match the number of parents")
  expect_error(discreteDistrib$new(prob=c(0.1,0.9),factors=c(3,2),parents='V2',stateParents=c('A','B')), "must be included in a list")
  expect_no_error(discreteDistrib5$validate())
  expect_no_error(discreteDistrib6$validate())
  expect_no_error(discreteDistrib7$validate())
  expect_no_error(discreteDistrib8$validate())
  expect_no_error(discreteDistrib9$validate())
})



# test equals
test_that("equal method", {
  expect_equal(discreteDistrib6$equals(discreteDistrib6bis1),TRUE)
  expect_equal(discreteDistrib6$equals(discreteDistrib6bis2),FALSE)
  expect_equal(discreteDistrib6$equals(discreteDistrib6bis3),FALSE)
})



# test predict
test_that("predict method", {
  expect_error(discreteDistrib6$predict(c('B','B','A','C','D')), "belong to any of the factors")
  #expect_equal(discreteDistrib6$predict(c('B','B','A','C','D')),c(0.1,0.1,0.1,0.8,0))
  expect_equal(discreteDistrib7$predict(c(1,1,6,4,1,2,2,1,4)),c(0.1,0.1,0.2,0.2,0.1,0.3,0.3,0.1,0.2))
  expect_equal(discreteDistrib8$predict(c(rep('Factor1',4),'Factor2')),c(0.6,0.6,0.6,0.6,0.4))
  expect_equal(discreteDistrib9$predict(c(12,3,12,8,8,3)),c(0.05,0.25,0.05,0.25,0.25,0.25))
})



# test print
test_that("print method", {
  expect_output(discreteDistrib7$print())
  expect_output(discreteDistrib9$print())
})



# test marginalProb
test_that("marginalProb method", {
  discreteDistrib0 <- discreteDistrib$new()
  discreteDistrib1 <- discreteDistrib0$marginalProb(xdiscreteDistrib1,c(2,3,4))
  discreteDistrib11 <- discreteDistrib0$marginalProb(xdiscreteDistrib1,c(2,3,4,5,6))
  discreteDistrib2 <- discreteDistrib0$marginalProb(xdiscreteDistrib2,c('a','b'))
  discreteDistrib22 <- discreteDistrib0$marginalProb(xdiscreteDistrib2,c('a','b','c'))
  discreteDistrib3 <- discreteDistrib0$marginalProb(xdiscreteDistrib3,0:2)
  discreteDistrib33 <- discreteDistrib0$marginalProb(xdiscreteDistrib3,0:3)

  expect_equal(discreteDistrib1,c(0.23809,0.28571,0.4761),tolerance=0.1)
  expect_equal(discreteDistrib11,c(0.2173,0.2608,0.4347,0.0434,0.0434),tolerance=0.1)
  expect_equal(discreteDistrib2,c(0.3181,0.6818),tolerance=0.1)
  expect_equal(discreteDistrib22,c(0.3043,0.6521,0.0434),tolerance=0.1)
  expect_equal(discreteDistrib3,c(0.4583,0.2916,0.25),tolerance=0.1)
  expect_equal(discreteDistrib33,c(0.44,0.28,0.24,0.04),tolerance=0.1)
})


# test marginalProb
test_that("marginalProb method", {
  discreteDistrib0 <- discreteDistrib$new()
  discreteDistrib4 <- discreteDistrib0$marginalProb(xdiscreteDistrib4,c('one','two'))
  discreteDistrib6 <- discreteDistrib0$marginalProb(xdiscreteDistrib6,c(5,9))
  discreteDistrib66 <- discreteDistrib0$marginalProb(xdiscreteDistrib6,5:9)

  expect_equal(discreteDistrib4,c(0.6,0.4),tolerance=0.1)
  expect_equal(discreteDistrib6,c(0.8305,0.1694),tolerance=0.1)
  expect_equal(discreteDistrib66,c(0.8204,0.004,0.004,0.004,0.1673),tolerance=0.1)
  expect_error(discreteDistrib0$marginalProb(xdiscreteDistrib5,c('one','two')),"must be non-missing")
})



# test simulate
test_that("simulate method", {
  expect_error(discreteDistrib10$simulate(), "number of observations must be specified")
  expect_equal(discreteDistrib10$simulate(n=5,seed=4),c(3,20,20,20,8))
})









