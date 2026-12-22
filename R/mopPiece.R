
#' @title Truncated polynomial Class as a piece of a MoP
#'
#' @description
    #' Provides methods and utilities to define a truncated polynomial that will be part of a MoP.
    #' Contains the coefficients, domain and degree of the polynomial
#'
#' @format An \code{\link[R6]{R6Class}} generator object
#'
#' @import R6
#' @importFrom ggplot2 geom_line aes
#' @importFrom polynom as.polynomial integral
#'
#' @export
#'
#' @examples
    #' # new objects
    #' mopPiece1 <- mopPiece$new(dom=c(-1,3),coef=c(4,0,1,-1))
    #' mopPiece2 <- mopPiece$new(dom=c(0,20),coef=c(2,3))
    #'
    #' # show on screen and plot
    #' mopPiece1$print()
    #' mopPiece1$plot()
    #' mopPiece2$plot(color='green',linewidth=4)
    #'
    #' # predict the probability of different x-values using the truncated polynomial
    #' mopPiece2$predict(c(7,11,11,19,3,9,10))
    #'
    #' # compute a x-value using the probability
    #' mopPiece2$simulate(2)
    #'
    #' # calculate integrals and normalize
    #' mopPiece1$integral()
    #' mopPiece1$integral(c(-1,1))
    #' mopPiece1$normalize()
    #'
    #' # characteristics of the truncated polynomial
    #' mopPiece2$min()
    #' mopPiece2$max()
    #' mopPiece2$mean()
    #' mopPiece2$mse(x=c(5,12,1,3,18,18,19),y=c(5,5,2,7,8,4,4))
mopPiece = R6::R6Class("mopPiece",
  public = list(

    #' @description
        #' Creates a truncated polynomial in a specific domain. \code{coef} are the coefficients
        #' of the polynomial and \code{dom} is the domain where it is defined. Input parameters
        #' are always validated
    #'
    #' @param dom Numeric vector with the coefficients of the polynomial
    #' @param coef Numeric vector of length 2 with the domain of the polynomial (min,max)
    #'
    #' @returns New object of the class mopPiece. It includes the coefficients \code{coef} of a
    #'  truncated polynomial defined in the domain \code{dom}. It also includes the degree of
    #'  the polynomial \code{deg}
    #'
    #' @examples
        #' # create an empty object
        #' mopPiece1 <- mopPiece$new()
        #'
        #' # create new objects
        #' mopPiece2 <- mopPiece$new(dom=c(0,100),coef=c(1,1,2))
        #'
        #' # error when it's not well defined
        #' # mopPiece3 <- mopPiece$new(dom=c(0,-100),coef=c(1,1,2))
        #' # mopPiece4 <- mopPiece$new(dom=c(0,10),coef=c('f',2))
    initialize = function(dom=NA,coef=NA) {
      private$dom <- dom
      private$coef <- coef
      private$deg <- length(private$coef)-1

      self$validate()
    },




    #' @description
        #' Access to the field \code{coef}. It contains the coefficients of the truncated
        #' polynomial that is one piece of a mop
    #'
    #' @returns Numeric vector with the coefficients of the polynomial
    getCoef = function() {   private$coef   },




    #' @description
        #' Access to the field \code{dom}. It contains the domain of the truncated polynomial
        #' that is one piece of a MoP
    #'
    #' @returns Numeric vector of length 2 with the domain of the polynomial (min,max)
    getDom = function() {   private$dom   },




    #' @description
        #' Access to the field \code{deg}. It contains the degree of the truncated polynomial
        #' that is one piece of a MoP
    #'
    #' @returns Natural number with the degree of the polynomial
    getDeg = function()  {   private$deg   },




    #' @description
        #' Modify the field \code{coef}. It contains the coefficients of the truncated polynomial
        #' that is one piece of a MoP
    #'
    #' @param coefNew Numeric vector with the new coefficients of the polynomial
    setCoef = function(coefNew) {   private$coef <- coefNew   },




    #' @description
        #' Modify the field \code{dom}. It contains the domain of the truncated polynomial that
        #' is one piece of a MoP
    #'
    #' @param domNew Numeric vector of length 2 with the new domain of the polynomial (min,max)
    setDom = function(domNew) {   private$dom <- domNew   },




    #' @description
        #' Modify the field \code{deg}. It contains the degree of of the truncated polynomial
        #' that is one piece of a MoP
    setDeg = function()  {   private$deg <- length(private$coef)-1   },




    #' @description
        #' Check if the domain of the truncated polynomial is well defined. It returns an error
        #' if not. The vector \code{dom} must be numeric with length 2
    #'
    #' @param dom Numeric vector of length 2 with the new domain of the polynomial (min,max) in
    #'   case it is necessary to be changed
    validateDom = function(dom=private$dom) {
      # an object must be made of numbers
      if (!is.numeric(dom))
        stop('All the values in the domain must be numeric \n', call.<-FALSE)

      # an object cannot contain NAs
      if (sum(is.na(dom))>0)
        stop('All the values in the domain must be non-missing \n', call.<-FALSE)

      # the domain must be [a,b] where a<=b
      if (length(dom)!=2 || diff(dom)<=0)
        stop('The domain must be a valid interval \n', call.<-FALSE)

      invisible(private)
    },




    #' @description
        #' Check if the all the fields of the class are well defined. Executed when an object is
        #' created. \code{dom} must be a numeric vector of length 2 with the new domain of the
        #' truncated polynomial (min,max), \code{coef} must be a numeric vector and \code{deg} must
        #' be a natural number. It returns an error if not. To be used when the object was modified
    #'
    #' @examples
        #' # define the object and modify
        #' mopPiece1 <- mopPiece$new(dom=c(2,5),coef=c(5,2,1))
        #' mopPiece1$setCoef(c('a','b'))
        #'
        #' # validate the new object and get and error
        #' # mopPiece1$validate()
    validate = function() {
      # check if the mopPiece is not completely empty
      if (!all(is.na(private$dom)) || !all(is.na(private$coef)))  {
        # coef must be made of numbers and cannot contain NAs
        if (!is.numeric(private$coef))
          stop('All the coefficients must be numeric \n', call.<-FALSE)
        if (sum(is.na(private$coef))>0)
          stop('All the coefficients must be non-missing \n', call.<-FALSE)

        self$validateDom()
      }

      invisible(private)
    },




    #' @description
        #' compare if two objects of the class are equal
    #'
    #' @param otherMopPiece Second object of \code{mopPiece} class to compare
    #'
    #' @returns TRUE/FALSE
    #'
    #' @examples
        #' # create the objects
        #' mopPiece1 <- mopPiece$new(dom=c(2,5),coef=c(5,2,1))
        #' mopPiece2 <- mopPiece$new(dom=c(2,5),coef=c(5,2,1))
        #' mopPiece3 <- mopPiece$new(dom=c(2,6),coef=c(5,2,1))
        #'
        #' # mopPiece1 and mopPiece2 are the same, but not mopPiece3
        #' mopPiece1$equals(mopPiece2)
        #' mopPiece1$equals(mopPiece3)
    equals = function(otherMopPiece)  {
      if (identical(private$dom,otherMopPiece$getDom()) &&
          identical(private$coef,otherMopPiece$getCoef()) &&
          identical(private$deg,otherMopPiece$getDeg()))    return(TRUE)
      else   return(FALSE)
    },




    #' @description
        #' Predict a set of x-values checking if they are inside the domain. Return an NA for the
        #' observations out of the domain. Error when observations are not well defined
    #'
    #' @param x Vector with values to predict
    #'
    #' @returns Vector with the same length of x for the predictions
    #'
    #' @examples
        #' # create an object
        #' mopPiece1 <- mopPiece$new(dom=c(0,10),coef=c(1,2))
        #'
        #' # predict
        #' mopPiece1$predict(c(3,1,4,4,4,1,9,7))
        #' mopPiece1$predict(c(3,3,5,12,7))
        #'
        #' # error when any observation is not well defined
        #' # mopPiece1$predict(c('a','b',2,2,2))
        #' # mopPiece1$predict(c(NA,2,2,2))
    predict = function(x)  {
      # validate x
      if (!is.numeric(x) | sum(is.na(x))>0)
        stop('The vector of observations is not correct \n', call.<-FALSE)
      else  {
        y <- predict(polynom::as.polynomial(private$coef),x)
        y[x<private$dom[1] | x>private$dom[2]] <- NA
      }

      return(y)
    },




    #' @description
        #' Show all the fields of the  \code{mopPiece} object on screen
    #'
    #' @param nPiece In a MoP, position in the list of \code{mopPiece} elements. Not shown when it's empty
    print = function(nPiece=NULL) {
      if (length(nPiece)>0)     cat('\n',nPiece,'\n')

      cat('  Polynomial: ')
      if (anyNA(private$coef))     cat(private$coef)
      else     print(polynom::as.polynomial(private$coef))
      if (anyNA(private$dom))     cat('\n  Defined in: ',private$dom)
      else     cat('  Defined in:  [',private$dom[1],', ',private$dom[2],'] \n',sep='')

      invisible(private)
    },




    #' @description
        #' Create a \code{ggplot2} layer to be part of a plot of an object \code{mop}. It is not
        #' shown on screen
    #'
    #' @param color Color of the line (in HEX)
    #' @param linewidth Positive number to define the width of the line
    #'
    #' @returns \code{ggplot2} layer object to plot
    plot = function(color="#0072B2",linewidth=1.5) {
      # validate the limits
      self$validateDom()

      # sequence for the x-points and y-points
      x <- seq(private$dom[1],private$dom[2],length.out=1000)
      y <- self$predict(x)

      ggplot2::geom_line(ggplot2::aes(x=x, y=y),color=color,linewidth=1.5)
    },




    #' @description
        #' Calculate the defined integral under the polynomial in a specific domain that must
        #' be inside \code{dom}
    #'
    #' @param dom Interval to calculate the integral. By default, \code{dom}
    #'
    #' @returns Real number with the result of the integral
    #'
    #' @examples
        #' # create an object
        #' mopPiece1 <- mopPiece$new(dom=c(0,5),coef=c(5,2,1))
        #'
        #' # integral in different regions
        #' mopPiece1$integral()
        #' mopPiece1$integral(c(1,2))
        #'
        #' # error when the domain is not included in \code{dom}
        #' # mopPiece1$integral(c(1,10))
    integral = function(dom=private$dom)  {
      # validate the domain
      self$validateDom(dom)

      # check if dom is inside the domain of the tpoly
      if (dom[1]<private$dom[1] || dom[2]>private$dom[2])
        stop('The limits of integration must be inside the domain \n', call. <- FALSE)

      polynom::integral(polynom::as.polynomial(private$coef),dom)
    },




    #' @description
        #' Compute the value of x that corresponds to a given probability. Solve the equation \code{F(x)-prob}
    #'
    #' @param prob Real number for the probability. In the interval[0,1]
    #'
    #' @returns Real number with the x-position
    simulate = function(prob=NA)  {
      if (all(is.na(prob)))   stop('The probability must be specified \n', call.<-FALSE)

      # probability function of the mopPiece (p - p(min))
      i <- polynom::integral(polynom::as.polynomial(private$coef))
      Fx <- i - predict(i,private$dom[1])

      # solve the equation (Fx - prob) and compute the real roots
      data <- unlist(lapply(prob,function(p)  {
        root <- solve(Fx - p)
        r <- Re(root[abs(Im(root))<1e-05])
        r[r>private$dom[1] & r<private$dom[2]]
      }))

      return(data)
    },



    #' @description
        #' Re-scale the truncated polynomial so it integrates 1 in its domain. Re-scaled to
        #' \code{totalInt} in case it is specified
    #'
    #' @param totalInt Positive number for the result of the integral in the domain. By default, 1
    #'
    #' @examples
        #' # create an object
        #' mopPiece1 <- mopPiece$new(dom=c(1,5),coef=c(1,2,1))
        #'
        #' # normalize
        #' mopPiece1$normalize()
        #' mopPiece1$normalize(totalInt=3)
        #'
        #' # error when \code{totalInt} is negative
        #' # mopPiece1$normalize(totalInt=-3)
    normalize = function(totalInt=1)  {
      # totalInt must be positive
      if (!is.numeric(totalInt) || totalInt<=0)
        stop('The amount to integer must be a positive number \n', call. <- FALSE)

      # integral in the whole domain to divide the coefficients
      i <- self$integral()
      private$coef <- private$coef / i * totalInt

      invisible(private)
    },



    #' @description
        #' Compute the maximum value of a \code{mopPiece} object inside the domain
    #'
    #' @returns Numeric vector of length 2 including (x,y) position of the maximum
    max = function() {
      op <- optimise(as.function(polynom::as.polynomial(private$coef)),private$dom,maximum=T)
      names(op) <- c('x','y')
      return(op)
    },




    #' @description
        #' Compute the minimum value of a \code{mopPiece} object inside the domain
    #'
    #' @returns Numeric vector of length 2 including (x,y) position of the minimum
    min = function() {
      op <- optimise(as.function(polynom::as.polynomial(private$coef)),private$dom,maximum=F)
      names(op) <- c('x','y')
      return(op)
    },




    #' @description
        #' Compute the average value of a \code{mopPiece} object in its domain
    #'
    #' @returns Real number with the average of the polynomial inside the domain
    mean = function()  {   self$integral() / diff(private$dom)   },




    #' @description
        #' Compute the the mean squared error of a \code{mopPiece} object
    #' @param x,y Numeric vectors with the points to evaluate the error
    #'
    #' @returns Real number with the mean squared error of the \code{(x,y)} observations
    #' @examples
        #' # create an object
        #' mopPiece1 <- mopPiece$new(dom=c(-3,4),coef=c(3,1,1,1))
        #'
        #' # compute the MSE
        #' mopPiece1$mse(x=c(0,-2,1,0,3),y=c(3,5,-1,1,2))
        #'
        #' # error when the points are out of the domain
        #' # mopPiece1$mse(x=c(0,-2,1,0,-8),y=c(3,5,-1,1,2))
    mse = function(x=NA,y=NA)  {
      # predict using the tpoly
      ytpoly <- self$predict(x)

      # check if there are points out of the domain
      if (anyNA(ytpoly))     stop('All the points must be in the domain \n',call.<-FALSE)

      sum((y - ytpoly) ^ 2) / length(y)
    }

  ),


  private = list(
    dom = NULL,
    coef = NULL,
    deg = NULL
  ),

)




