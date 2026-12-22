
# test validate methods
test_that("validate method", {
  expect_error(mopPiece$new(dom=c(2,5,8),coef=c(5,2,1)), "valid interval")
  expect_error(mopPiece$new(dom=c(2,5),coef=c(5,2,NA,1)), "must be non-missing")
  expect_error(mopPiece$new(dom=c(2,1),coef=c(5,2,1)), "valid interval")
  expect_error(mopPiece$new(dom=c(2,NA),coef=c(5,2,1)), "must be non-missing")
  expect_error(mopPiece$new(dom=c('a',3),coef=c(5,2,1)), "must be numeric")
  expect_error(mopPiece$new(coef=c(1,1,3)), "must be numeric")
  expect_error(mopPiece$new(dom=c(2,8)), "must be numeric")
  expect_no_error(mopPiece0$validate())   # empty mopPiece
  expect_no_error(mopPiece2$validate())
  expect_no_error(mopPiece3$validate())
  expect_no_error(mopPiece5$validate())
})


# test equals
test_that("equals method", {
  expect_equal(mopPiece1$equals(mopPiece2),FALSE)
  expect_equal(mopPiece5$equals(mopPiece55),TRUE)
})


# test predict
test_that("predict method", {
  a <- numeric(1)
  a[1] <- NA
  expect_equal(mopPiece1$predict(c(-1,2,3,4)),c(NA,13,20,29),tolerance=0.1)
  expect_equal(mopPiece1$predict(-7:10),c(rep(NA,9),13,20,29,40,rep(NA,5)),tolerance=0.1)
  expect_equal(mopPiece2$predict(c(-1,2,3,4)),c(3,48,NA,NA),tolerance=0.1)
  expect_equal(mopPiece4$predict(7:13),c(2,2,2,2,NA,NA,NA),tolerance=0.1)
  expect_equal(mopPiece4$predict(c(7,8,12)),c(2,2,NA))
  expect_equal(mopPiece5$predict(c(3)),a)
  expect_error(mopPiece3$predict(c(3,2,NA,9)), "vector of observations is not correct")
  expect_error(mopPiece3$predict(c(1,2,3,'a')), "vector of observations is not correct")
})


# test print
test_that("print method", {
  expect_output(mopPiece1$print())
  expect_output(mopPiece5$print())
})


# test plot
test_that("plot method", {
  expect_no_error(mopPiece2$plot())
  expect_no_error(mopPiece1$plot(color='darkgreen'))
  expect_no_error(mopPiece3$plot(color='yellow',linewidth=3))
  #expect_no_error(mopPiece3$plot(c(-1,3),points=TRUE,col='red'))
  #expect_error(mopPiece5$plot(c(3,1,1)), "valid interval")
  #expect_error(mopPiece2$plot(c(3,0)), "valid interval")
  #expect_error(mopPiece5$plot(c(4,'a')), "must be numeric")
})


# test integral
test_that("integral method", {
  expect_equal(mopPiece1$integral(),75,tolerance=0.1)
  expect_equal(mopPiece1$integral(c(2,3)),49/3,tolerance=0.1)
  expect_equal(mopPiece4$integral(),6,tolerance=0.1)
  expect_error(mopPiece2$integral(c(2,1)), "valid interval")
  expect_error(mopPiece2$integral(c(1,'a')), "must be numeric")
  expect_error(mopPiece2$integral(c(1,4)), "limits of integration")
})


# test normalize
test_that("normalize method", {
  mopPiece1b <- mopPiece1$clone()
  mopPiece3b <- mopPiece3$clone()
  mopPiece1b$normalize()
  mopPiece3b$normalize(4)

  expect_equal(mopPiece1b$integral(),1,tolerance=0.1)
  expect_equal(mopPiece3b$integral(),4,tolerance=0.1)
  expect_error(mopPiece5$normalize(-2), "positive number")
  expect_error(mopPiece2$normalize('a'), "positive number")
})


# test maximum and minimum
test_that("max and min methods", {
  expect_equal(mopPiece1$max()$x,5,tolerance=0.1)
  expect_equal(mopPiece2$max()$y,48,tolerance=0.1)
  expect_equal(mopPiece2$min()$x,-1,tolerance=0.1)
  expect_equal(mopPiece4$min()$y,2,tolerance=0.1)
})


# test mean
test_that("mean method", {
  expect_equal(mopPiece1$mean(),25,tolerance=0.1)
  expect_equal(mopPiece3$mean(),326.45,tolerance=0.1)
  expect_equal(mopPiece4$mean(),2,tolerance=0.1)
  expect_equal(mopPiece5$mean(),21,tolerance=0.1)
})


# test mean square error
test_that("mse method", {
  expect_equal(mopPiece1$mse(c(2,3,4),c(10,21,32)),19/3,tolerance=0.1)
  expect_equal(mopPiece2$mse(-1:2,c(6,6,6,50)),21/2,tolerance=0.1)
  expect_equal(mopPiece4$mse(8:9,c(2,4)),2,tolerance=0.1)
  expect_error(mopPiece2$mse(c(0,1,2,3),c(4,4,6,1)), "in the domain")
})








