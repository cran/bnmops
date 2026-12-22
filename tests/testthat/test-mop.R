

# test get and set methods
test_that("get and set methods", {
  mop6b <- mop6$clone()
  mop7b <- mop7$clone()
  mop8b <- mop8$clone()
  mop9b <- mop9$clone()

  mop8b$setMopPiece(list(mopPiece1,mopPiece4,mopPiece5))
  mop8b$setMaxDeg()
  mop8b$setNPieces()
  mop6b$setDom(c(25,30))
  mop7b$setParents(c('V6','V7','V9'))
  mop9b$setParents(c('V2','V5'))
  mop9b$setStateParents(list('si',2))

  expect_equal(mop8b$getMaxDeg(),2)
  expect_equal(mop8b$getNPieces(),3)
  expect_equal(mop6b$getDom(),c(25,30))
  expect_equal(mop8$getNParam(),13)
  expect_equal(mop7b$getParents(),c('V6','V7','V9'))
  expect_equal(mop9b$getParents(),c('V2','V5'))
  expect_equal(mop9b$getStateParents(),list('si',2))

})


test_that("validateParents method", {
  expect_no_error(mop0$validateParents())   # empty mop
  expect_no_error(mop7$validateParents())   # parents ok
})


test_that("validate method", {
  expect_error(mop$new(list(mopPiece1,mopPiece5,mopPiece3)), "must cover the whole domain")
  expect_error(mop$new(list(mopPiece1,mopPiece4,mopPiece3)), "must cover the whole domain")
  expect_error(mop$new(list(mopPiece1,mopPiece2),parents=c('V1','V4'),stateParents=list('A',5,2)), "must match the number of parents")
  expect_error(mop$new(list(mopPiece1),parents=list('V1','V4'),stateParents=list('A',5,2)), "must be characters")
  expect_no_error(mop0$validate())   # empty mop
  expect_no_error(mop6$validate())
  expect_no_error(mop7$validate())
  expect_no_error(mop8$validate())
  expect_no_error(mop13$validate())
})




# test equals
test_that("equal method", {
  expect_equal(mop6$equals(mop6bis1),TRUE)
  expect_equal(mop6$equals(mop6bis2),FALSE)
  expect_equal(mop6$equals(mop6bis3),FALSE)
})



# test predict
test_that("predict method", {
  expect_equal(mop6$predict(c(-1,0,3,4)),c(3,4,20,29),tolerance=0.1)
  expect_equal(mop7$predict(-4:5),c(1364,363,62,5,4,11,48,20,29,40),tolerance=0.1)
  expect_equal(mop8$predict(c(-3,0,5,8,9)),c(363,4,40,2,2),tolerance=0.1)
  expect_equal(mop10$predict(c(3:8)),c(1,1,1,21,2,2),tolerance=0.1)   # tails in tmop
  expect_equal(mop12$predict(c(-6:-3)),c(5,5,5,363),tolerance=0.1)   # tails in tmop
  expect_equal(mop13$predict(c(0,2,-4)),c(4,4,5),tolerance=0.1)   # tails in tmop

  expect_error(mop6$predict(c(3,2,NA,9)), "must be non-missing")
  expect_error(mop7$predict(c(1,2,3,'a')), "must be numeric")
  expect_error(mop7$predict(c(0,-5,2,5,6)), "must be inside the domain")
  expect_error(mop9$predict(c(5,6,11)), "must be inside the domain")
})



# test print
test_that("print method", {
  expect_output(mop7$print())
  expect_output(mop8$print())
})




# test plot
#test_that("plot method", {
  #expect_no_error(mop6$plot())
  #expect_no_error(mop7$plot(ylim=c(0,200)))
  #expect_no_error(mop8$plot(xlim=c(-10,12),color='darkred'))
  #expect_no_error(mop8$plot(ylim=c(0,12),title='test'))
  #expect_error(mop6$plot(c(3,1,1)), "valid interval")
  #expect_error(mop7$plot(c(3,0)), "valid interval")
  #expect_error(mop8$plot(c(4,'a')), "must be numeric")
#})




# test integral
test_that("integral method", {
  expect_equal(mop6$integral(),110.1,tolerance=0.1)
  expect_equal(mop7$integral(c(0,6)),11361/90,tolerance=0.1)
  expect_equal(mop8$integral(c(-3,1)),19092/90,tolerance=0.1)
  expect_error(mop8$integral(c(2,1)), "valid interval")
  expect_error(mop8$integral(c(1,'a')), "must be numeric")
  expect_error(mop8$integral(c(1,40)), "limits of integration")
})



# test simulate
test_that("simulate method", {
  mop24$normalize()
  mop66$normalize()

  expect_equal(mop66$simulate(10,20),c(4.644271,4.290319,1.902301,3.320312,4.896298,4.945482,1.028699,0.7965255,2.073221,2.39639),tolerance=0.1)
  expect_equal(mop24$simulate(5,3),c(3.338205,6.24657,4.039265,3.865738,4.643184),tolerance=0.1)
})



# test normalize
test_that("normalize method", {
  mop66$normalize()
  mop77$normalize(3)

  expect_equal(mop66$integral(),1,tolerance=0.1)
  expect_equal(mop77$integral(),3,tolerance=0.1)
})



# test maximum and minimum
test_that("max and min methods", {
  expect_equal(mop6$max()$x,2,tolerance=0.1)
  expect_equal(mop7$max()$y,1364,tolerance=0.1)
  expect_equal(mop7$min()$x,-1,tolerance=0.1)
  expect_equal(mop8$min()$y,2,tolerance=0.1)
})



# test mean
test_that("mean method", {
  expect_equal(mop6$mean(),110.1/6,tolerance=0.1)
  expect_equal(mop7$mean(),1131.45/11,tolerance=0.1)
  expect_equal(mop8$mean(),1137.45/14,tolerance=0.1)
})


# test degree
test_that("degree method", {
  d1 <- c(5,4,2,1)
  d2 <- c(5,4,2,1,0)
  d3 <- c(1,0)
  d4 <- c(5,0)
  names(d1) <- c('piece_1','piece_2','piece_3','piece_4')
  names(d2) <- c('piece_1','piece_2','piece_3','piece_4','piece_5')
  names(d3) <- c('piece_1','piece_2')
  names(d4) <- c('piece_1','piece_2')
  expect_equal(mop7$degree(),d1,tolerance=0.1)
  expect_equal(mop8$degree(),d2,tolerance=0.1)
  expect_equal(mop9$degree(),d3,tolerance=0.1)
  expect_equal(mop11$degree(),d4,tolerance=0.1)
})


# test is.tmop
test_that("is.tmop method", {
  expect_equal(mop6$is.tmop(),FALSE)
  expect_equal(mop7$is.tmop(),FALSE)
  expect_equal(mop8$is.tmop(),FALSE)
  expect_equal(mop9$is.tmop(),TRUE)
  expect_equal(mop10$is.tmop(),TRUE)
  expect_equal(mop11$is.tmop(),TRUE)
})



# test as.tmop
test_that("as.tmop method", {
  tm9 <- mop9$as.tmop()
  tm13 <- mop13$as.tmop()
  tm14 <- mop14$as.tmop()

  expect_error(mop6$as.tmop(),"cannot be coerced")
  expect_equal(tm9$getNTails(),1)
  expect_equal(tm13$getNTails(),2)
  expect_equal(tm14$getNTails(),0)
})



# test mean square error
test_that("mse method", {
  expect_equal(mop6$mse(c(0,3,4),c(7,19,30)),11/3,tolerance=0.1)
  expect_equal(mop7$mse(c(-4,-2,1,6),c(1360,60,14,25)),45/4,tolerance=0.1)
  expect_equal(mop8$mse(c(-3,0,1,9,10),c(363,5,4,2,3)),51/5,tolerance=0.1)
  expect_equal(mop9$mse(7:9,c(3,2,2)),1/3,tolerance=0.1)
  expect_error(mop9$mse(7:12,7:12), "inside the domain")
})



# test bic
test_that("bic method", {
  expect_equal(mop7$bic(c(-4,-2,1,6)),3.6784,tolerance=0.1)
  expect_equal(mop8$bic(c(-3,0,1,9,10)),0.2621,tolerance=0.1)
  expect_equal(mop9$bic(7:9),0.4259687,tolerance=0.1)
})






