
# test fit
test_that("fit method", {
  expect_equal(tmop1a$getDom(),tmop1b$getDom(),tolerance=0.1)
  expect_equal(as.numeric(tmop1a$getMopPiece()[[1]]$getCoef()),as.numeric(tmop1b$getMopPiece()[[1]]$getCoef()),tolerance=0.1)
  expect_equal(tmop1a$getMopPiece()[[2]]$getCoef(),tmop1b$getMopPiece()[[2]]$getCoef(),tolerance=0.1)
  expect_equal(tmop1a$getMopPiece()[[1]]$getDom(),tmop1b$getMopPiece()[[1]]$getDom(),tolerance=0.1)
  expect_equal(tmop1a$getMopPiece()[[2]]$getDom(),tmop1b$getMopPiece()[[2]]$getDom(),tolerance=0.1)

  expect_equal(tmop2a$getDom(),tmop2b$getDom(),tolerance=0.1)
  expect_equal(as.numeric(tmop2a$getMopPiece()[[1]]$getCoef()),as.numeric(tmop2b$getMopPiece()[[1]]$getCoef()),tolerance=0.1)
  expect_equal(tmop2a$getMopPiece()[[2]]$getCoef(),tmop2b$getMopPiece()[[2]]$getCoef(),tolerance=0.1)
  expect_equal(tmop2a$getMopPiece()[[1]]$getDom(),tmop2b$getMopPiece()[[1]]$getDom(),tolerance=0.1)
  expect_equal(tmop2a$getMopPiece()[[2]]$getDom(),tmop2b$getMopPiece()[[2]]$getDom(),tolerance=0.1)

  expect_equal(tmop3a$getDom(),tmop3b$getDom(),tolerance=0.1)
  expect_equal(tmop3a$getMopPiece()[[1]]$getCoef(),tmop3b$getMopPiece()[[1]]$getCoef(),tolerance=0.1)
  expect_equal(as.numeric(tmop3a$getMopPiece()[[2]]$getCoef()),as.numeric(tmop3b$getMopPiece()[[2]]$getCoef()),tolerance=0.1)
  expect_equal(tmop3a$getMopPiece()[[3]]$getCoef(),tmop3b$getMopPiece()[[3]]$getCoef(),tolerance=0.1)
  expect_equal(tmop3a$getMopPiece()[[1]]$getDom(),tmop3b$getMopPiece()[[1]]$getDom(),tolerance=0.1)
  expect_equal(tmop3a$getMopPiece()[[2]]$getDom(),tmop3b$getMopPiece()[[2]]$getDom(),tolerance=0.1)
  expect_equal(tmop3a$getMopPiece()[[3]]$getDom(),tmop3b$getMopPiece()[[3]]$getDom(),tolerance=0.1)
})



# test get methods
test_that("get methods", {
  expect_equal(tmop4$getNTails(),1)
  expect_equal(tmop5$getNTails(),2)
})



# test equals
test_that("equal method", {
  expect_equal(tmop4$equals(tmop4bis1),TRUE)
  expect_equal(tmop4$equals(tmop4bis2),FALSE)
})


# test print
test_that("print method", {
  expect_output(tmop2a$print())
  expect_output(tmop3b$print())
})




