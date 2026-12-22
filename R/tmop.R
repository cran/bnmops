
#' @title Mixture of Polynomials with tails (tMoP) Class
#'
#' @description
    #' A specialized \code{\link{mop}} class to define a special type of MoP called Mixture
    #' of Polynomials with tails (tMoP). It is a MoPs with a maximum of pieces, one polynomial in
    #' the central area and, if necessary, a constant in one side or both sides of the polynomial
    #' Inherits all basic MoP parameters and structure from \code{\link{mop}}.
#'
#' @format An \code{\link[R6]{R6Class}} generator object.
#'
#' @inherit mop description details
#'
#' @include mop.R
#'
#' @import R6
#' @importFrom KernSmooth bkde
#' @importFrom polynom as.polynomial
#'
#' @export
#'
#' @examples
    #' \donttest{
    #' # necessary mopPiece objects
    #' mopPiece1 <- mopPiece$new(dom=c(1,3),coef=c(2))
    #' mopPiece2 <- mopPiece$new(dom=c(3,5),coef=c(-1,3,3))
    #' mopPiece3 <- mopPiece$new(dom=c(5,10),coef=c(1))

    #' # necessary data
    #' data = c(36.2,38.5,34.0,37.4,34.4,39.0,36.4,37.8,38.1,42.1,38.5,39.4,38.4,39.4,40.5,36.4,
    #'          38.9,42.1,38.0,40.0,39.1,41.3,33.9,35.5,34.5,35.7,36.2,38.8,36.4,36.7,38.7,37.3,
    #'          38.1,39.8,42.1,38.4,38.5,42.1,51.2,40.2,43.2,36.6,37.3,41.5,31.5,35.7,33.6,34.6,
    #'          32.8,34.0,34.9,34.3,36.5,35.1,37.8,39.9,39.1,40.5,40.5,38.4,41.4,35.6,38.0,37.4,
    #'          40.1,40.9,35.6,36.9,37.5,36.3,35.5,38.7,36.4,33.2,36.5,36.0,38.7,38.7,37.8,37.4,
    #'          38.4,38.1,39.3,38.7,38.5,36.5,37.7,36.5,38.0,36.7,37.2,39.2,37.5,38.0,37.3,41.1,
    #'          37.5,38.7,35.9,40.0,40.1,37.0,36.3,40.7,39.6,31.1,38.6,42.0,38.5,34.2,37.2,37.1,
    #'          40.2,35.3,38.0,36.3,36.8,41.0,38.3,38.0,40.8,39.5,36.9,36.9,37.7,36.6,38.9,37.5,
    #'          39.8,38.3,35.5,36.3,37.8,37.8,36.5,37.8,37.0,37.7)
    #'
    #' # new tmop using a list of mopPiece objects
    #' tmop1 <- tmop$new(mopPiece=list(mopPiece1,mopPiece2,mopPiece3),parents=c('V1'),
    #'                   stateParents=list('yes'))
    #'
    #' # new tmop fitted from data changing degree, method and interval
    #' tmop2 <-tmop$new(data=data,parents=c('V1','V4'),stateParents=list('yes',c(1,10)))
    #' tmop3 <-tmop$new(data=data,dataMin=20,dataMax=60,parents=c('V1','V4'),
    #'                  stateParents=list('yes',c(1,10)))
    #' tmop4 <-tmop$new(data=data,maxDegree=3,parents=c('V2'),stateParents=list('A'))
    #' tmop5 <-tmop$new(data=data,dataMin=0,dataMax=100,quick=TRUE)
    #' tmop6 <-tmop$new(data=data,maxDegree=4,quick=TRUE,parents=c('V1','V4'),
    #'                  stateParents=list('yes',c(1,10)))
    #'
    #' # show on screen and plot
    #' tmop4$print()
    #' tmop2$plot()
    #' tmop5$plot(linewidth=3)
    #'
    #' # use methods inherited from class \code{mop}
    #' tmop2$predict(x=c(34,39,32,41,51,45,35,33,35,48,37,32,36,41,47))
    #' tmop5$predict(x=c(25,36,31,55,1,86,42,92,9,77,15,22,95,55,43,21,8,80))
    #' tmop6$simulate(n=100,seed=8)
    #' tmop2$integral()
    #' tmop2$integral(dom=c(40,50))
    #' tmop1$normalize()
    #' tmop3$mse(x=30:40,y=c(0.3,0.4,0.02,0.1,0.2,0.25,0.08,0.15,0.11,0.05,0.02))
    #' tmop5$bic(data=c(35,45,32,43,41,40,50,39,48,49,33))
    #' }
tmop = R6::R6Class("tmop",
  inherit = mop,

  public = list(

    #' @description
        #' Compute a Mixture of Polynomials with tails (tMoP) if \code{data} is provided, or
        #' create an object directly from pre-calculated polynomials if a list of \code{mopPiece}
        #' is provided instead. Input parameters are always validated
    #'
    #' @param mopPiece List of objects of the class \code{mopPiece}
    #' @param data Numeric vector with observations to fit the polynomials
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided
    #' @param maxDegree Maximum degree for the polynomial fit. By default, 7
    #' @param parents Character vector with the names of the parents of the variable
    #' @param stateParents List with all the state of the parents of the variable. If the parent
    #'   is discrete, it's a character vector. If the parent is continuous, it's a numeric vector
    #'   of length 2 with the limits of the intervals of the partition
    #' @param quick Boolean to decide if a efficient process to learn is used. It reduces the
    #'   number of kernel points and simplify its computing and set the degree of the polynomials.
    #'   By default, \code{FALSE}
    #'
    #' @returns New object of the class \code{tmop}. It includes the domain of the tMoP, a list of
    #'   \code{mopPiece} objects with each piece of the tMoP, the maximum degree of all the
    #'   polynomials \code{maxDeg}, the number of pieces \code{nPieces}, number of tails \code{nTails}
    #'   and number of parameters \code{mParam}, the name of the parents \code{parents} and a
    #'   list with the corresponding states of the parents \code{stateParents}
    #'
    #' @examples
        #' \donttest{
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(0,2),coef=c(4))
        #' mopPiece2 <- mopPiece$new(dom=c(2,6),coef=c(0,-1,1,-1,1,-1))
        #'
        #' # necessary data
        #' d <- c(rep(0:2,10),rep(3,15),rep(4:6,20),rep(7,10),rep(8,5),rep(19:20,10))
        #'
        #' # new tmop using a list of mopPiece objects
        #' tmop1 <- tmop$new(mopPiece=list(mopPiece1,mopPiece2),parents=c('V1','V2','V3'),
        #'                   stateParents=list('a',c(2,3),'no'))
        #'
        #' # new tmop fitted from data changing the method
        #' tmop2 <-tmop$new(data=d,parents=c('V2','V5'),stateParents=list(c(3,9),5))
        #' tmop3 <-tmop$new(data=d,maxDegree=3,parents=c('V2','V5'),stateParents=list(c(3,9),5))
        #' tmop4 <-tmop$new(data=d,dataMax=30,parents=c('V1'),stateParents=list(2))
        #' tmop5 <-tmop$new(data=d,quick=TRUE)
        #' }
    initialize = function(mopPiece=NA,data=NA,dataMin=min(data),dataMax=max(data),maxDegree=7,
                          parents=NA,stateParents=NA,quick=FALSE) {
      if (!all(is.na(mopPiece)))  {
        # create an object from class mop
        super$initialize(mopPiece,parents=parents,stateParents=stateParents)

        # number of tails
        private$nTails <- length(mopPiece) - 1

        # check if the mop is a tmop
        if (!super$is.tmop())   stop('The object is not a tmop', call. <- FALSE)
      }

      # if the list of mopPiece is empty, but not data or the rest of parameters, fit the tmop
      else if (!all(is.na(data)) || (!is.na(dataMin) & !is.na(dataMax) & !all(is.na(parents))
                                     & !all(is.na(stateParents))))  {
        if (quick)   tmop1 <- self$fitQuick(data,dataMin,dataMax)
        else   tmop1 <- self$fit(data,dataMin,dataMax,maxDegree)

        private$dom <- tmop1$getDom()
        private$mopPiece <- tmop1$getMopPiece()
        private$maxDeg <- tmop1$getMaxDeg()
        private$nPieces <- tmop1$getNPieces()
        private$nParam <- tmop1$getNParam()
        private$nTails <- tmop1$getNTails()
        private$parents <- parents
        private$stateParents <- stateParents
      }

      else   super$initialize()

      super$validate()
    },




    #' @description
        #' Compare if two objects of the class are equal
    #'
    #' @param otherTmop Second object of \code{tmop} class to compare
    #'
    #' @returns \code{TRUE/FALSE}
    equals = function(otherTmop)  {
      if (identical(private$nTails,otherTmop$getNTails()) && super$equals(otherTmop))
        return(TRUE)
      else   return(FALSE)
    },




    #' @description
        #' Compute the roots of a polynomial in a specified interval
    #'
    #' @param poly Class \code{polynom} object containing the polynomial
    #' @param lower,upper Extremes of the interval where the roots are defined (lower,upper)
    #'
    #' @returns Numeric vector including the roots of the polynomial inside the interval of
    #'  definition and the extremes of such interval
    #'
    #' @keywords internal
    #'
    #' @examples
        #' # necessary tmop object
        #' tmop0 <- tmop$new()
        #'
        #' # compute the roots
        #' tmop0$realRoots(poly=polynom::as.polynomial(c(5,-6,1)),lower=-3,upper=6)
        #' tmop0$realRoots(poly=polynom::as.polynomial(c(5,-6,1)),lower=-3,upper=2)
    realRoots = function(poly=poly,lower=lower,upper=upper)  {
      # calculate the real roots of the polynomial
      roots <- solve(poly)
      realRoots <- Re(roots[Im(roots)==0])

      # select the roots in the domain and add the min and max
      if (length(realRoots)==0)     c(lower,upper)
      else     c(lower,realRoots[realRoots>lower & realRoots<upper],upper)
    },




    #' @description
        #' Identifies intervals of \code{poly} between consecutive roots in \code{roots} where
        #' the polynomial evaluates to a positive value, then selects one interval based on the
        #' specified selection of \code{weights}, which can be the one with highest density or
        #' the longest one
    #'
    #' @param poly Class \code{polynom} object containing the polynomial
    #' @param roots Numeric vector containing the real roots of the polynomial
    #' @param weights Numeric vector containing the densities or lengths of each interval between roots
    #'
    #' @returns Numeric vector of length 2 containing the selected roots
    #'
    #' @keywords internal
    selectRegion = function(poly=NA,roots=NA,weights=NA)  {
      # discard the negative regions evaluating the mid point
      midX <- roots[-length(roots)] + diff(roots)/2
      midY <- predict(poly,midX)
      weights[midY<0] <- -1

      # select the interval with highest density or length
      roots[c(which(weights==max(weights)),which(weights==max(weights))+1)]
    },




    #' @description
        #' Calculate the real roots of the polynomial and select the ones that make the longest
        #' interval
    #'
    #' @param poly Class \code{polynom} object containing the polynomial
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided
    #'
    #' @returns Numeric vector of length 2 containing the selected roots
    #'
    #' @keywords internal
    roots1 = function(poly=NA,dataMin=NA,dataMax=NA)  {
      # calculate the roots and the length of each interval
      roots <- self$realRoots(poly,dataMin,dataMax)
      length <- diff(roots)

      # select the region with highest length
      self$selectRegion(poly,roots,length)
    },




    #' @description
        #' Calculate the real roots of the polynomial and select the ones that make the highest
        #' density interval
    #'
    #' @param poly Class \code{polynom} object containing the polynomial
    #' @param x,y Numeric vectors containing the kernel points used to fit the polynomial \code{poly}
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided
    #'
    #' @returns Numeric vector of length 2 containing the selected roots
    #'
    #' @keywords internal
    roots2 = function(poly=NA,x=NA,y=NA,dataMin=NA,dataMax=NA)  {
      # calculate the roots
      roots <- self$realRoots(poly,dataMin,dataMax)

      # create a factor to split x using the roots
      factor <- cut(x,roots)

      # add the probabilities of Y in each interval (0 when there is no data)
      density <- as.vector(tapply(y,factor,sum))
      density[is.na(density)] <- 0

      # select the region with highest density
      self$selectRegion(poly,roots,density)
    },




    #' @description
        #' Compute one \code{mopPiece} class object for each tail, in case they are necessary
    #'
    #' @param roots Numeric vector of length 2 containing the selected roots of \code{poly}
    #' @param data Numeric vector with observations to fit the polynomials
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided
    #'
    #' @returns List of 2 elements for each tail of the \code{tmop} object. Each position contains
    #'   a \code{mopPiece} objects when the tail is needed and \code{FALSE} otherwise
    #'
    #' @keywords internal
    tails = function(roots=NA,data=NA,dataMin=NA,dataMax=NA)  {
      # check if a tail in the left is needed
      if (roots[1]>dataMin)  {
        # check if there are points in that area (0.1% if not)
        n <- length(which(data<roots[1]))
        if (n==0)     tailLeft <- 0.001
        else     tailLeft <- n / length(data)

        # divide by the length of the intervals
        tailLeft <- tailLeft / abs(roots[1] - dataMin)

        # create the mopPiece
        mopPieceLeft <- mopPiece$new(c(dataMin,roots[1]),tailLeft)
      }
      else     mopPieceLeft <- FALSE

      # check if a tail in the left is needed
      if (roots[2]<dataMax)  {
        # check if there are points in that area (0.1% if not)
        n <- length(which(data>roots[2]))
        if (n==0)     tailRight <- 0.001
        else     tailRight <- n / length(data)

        # divide by the length of the interval
        tailRight <- tailRight / abs(roots[2] - dataMax)

        # create the mopPiece
        mopPieceRight <- mopPiece$new(c(roots[2],dataMax),tailRight)
      }
      else     mopPieceRight <- FALSE

      list(mopPieceLeft,mopPieceRight)
    },




    #' @description
        #' Create a \code{tmop} object using the parameter provided. Normalize the polynomial and
        #' tails according to the density of observations to integrate 1
    #'
    #' @param data Numeric vector with observations to fit the polynomials
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided
    #' @param poly Class \code{polynom} object containing the polynomial
    #' @param roots Numeric vector of length 2 containing the selected roots of \code{poly}
    #'
    #' @returns Class \code{tmop} object
    #'
    #' @keywords internal
    newtmop = function(data=NA,dataMin=NA,dataMax=NA,poly=NA,roots=NA)  {
      # normalize the polynomial according to the proportion of observations
      n <- length(which(data>=roots[1] & data<=roots[2]))
      #poly <- poly / length(data) * n
      poly <- poly / polynom :: integral(polynom :: as.polynomial(poly),roots) *  n /
        length(data)

      #cat('\n probabilidad de zona central para normalizar = ',n/length(data))
      #cat('\n polinomio después de normalizar = ',poly)

      # calculate the tails and convert them to mopPiece
      tails <- self$tails(roots,data,dataMin,dataMax)

      # convert the polynomial to mopPiece
      mopPieceCentre <- mopPiece$new(roots,poly)

      # check if there are tails and create the new tmop
      if (isFALSE(tails[[1]]))  {
        if (isFALSE(tails[[2]]))     a <- tmop$new(list(mopPieceCentre))
        else     a <- tmop$new(list(mopPieceCentre,tails[[2]]))
      }
      else  {
        if (isFALSE(tails[[2]]))     a <- tmop$new(list(mopPieceCentre,tails[[1]]))
        else     a <- tmop$new(list(mopPieceCentre,tails[[1]],tails[[2]]))
      }

      return(a)
    },




    #' @description
        #' Compute a \code{tmop} object from data using a specified degree
    #'
    #' @param data Numeric vector with observations to fit the polynomials
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided
    #' @param x,y Numeric vectors containing the kernel points used to fit the polynomial \code{poly}
    #' @param degree Natural number containing the degree used to fit the central polynomial
    #'
    #' @returns Class \code{tmop} object with the specified degree
    #'
    #' @keywords internal
    tmopDegreeN = function(data=NA,dataMin=NA,dataMax=NA,x=NA,y=NA,degree=NA)  {
      # fit the polynomial using a linear model and get the coefficients
      poly <- lm(y~poly(x,degree,raw=TRUE))$coefficients
      poly <- poly[!is.na(poly)]
      #cat('\n polinomio antes de normalizar = ',poly)

      # calculate the roots using two different methods
      roots1 <- self$roots1(polynom :: as.polynomial(poly),min(data),max(data))
      roots2 <- self$roots2(polynom :: as.polynomial(poly),x,y,min(data),max(data))

      # check if both are the same
      if (identical(roots1,roots2))  {
        # create only one tmop
        tmop1 <- self$newtmop(data,dataMin,dataMax,poly,roots1)

        # normalize
        tmop1$normalize()
        return(tmop1)
      }
      else  {
        # create the two new tmops
        tmop1 <- self$newtmop(data,dataMin,dataMax,poly,roots1)
        tmop2 <- self$newtmop(data,dataMin,dataMax,poly,roots2)

        # calculate both mse
        mse1 <- tmop1$mse(x,y)
        mse2 <- tmop2$mse(x,y)

        #cat('\n error1 =',mse1,'   y error2 =',mse2)

        # select the best tmop and normalize
        if (mse1<mse2)  {
          tmop1$normalize()
          return(tmop1)
        }
        else  {
          tmop2$normalize()
          return(tmop2)
        }
      }
    },




    #' @description
        #' Compute a \code{tmop} object from data using the standard procedure
    #'
    #' @param data Numeric vector with observations to fit the polynomials
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided
    #' @param maxDegree Natural number containing the maximum degree that can be used to fit the
    #'   central polynomial. By default, 7
    #'
    #' @returns Class \code{tmop} object
    #'
    #' @examples
        #' \donttest{
        #' # necessary data
        #' data = c(1.6,0.7,0.8,1.4,2.4,0.8,0.3,0.3,1.3,3.3,0.6,1.2,0.4,0.7,1.1,0.8,0.1,0.2,0.4,
        #'          0.5,2.7,0.9,1.2,0.9,0.6,0.4,0.4,0.3,0.8,0.7,1.2,1,1.1,3.4,0.5,0.9,2.3,0.8,0.3,
        #'          0.8,2.1,1.7,1.2,0.7,0.4,0.1,1.7,0.3,1.7,0.9,0.4,0.3,0.9,1,0.5,0.04,1.8,2.2,2.5,
        #'          1.1,1.8,1.1,0.7,1.9,0.9,1.5,0.5,1.7,1.9,1.9,2.9,1.5,0.6,0.6,0.6,0.2,1.1)
        #'
        #' # compute tmop changing the interval and the degree
        #' tmop0 <- tmop$new()
        #' tmop1 <- tmop0$fit(data=data)
        #' tmop2 <- tmop0$fit(data=data,maxDegree=2)
        #' tmop3 <- tmop0$fit(data=data,dataMin=0,dataMax=10,maxDegree=2)
        #' }
    fit = function(data=NA,dataMin=min(data),dataMax=max(data),maxDegree=7) {
      # check if there are 0 or 1 point
      if (length(table(data))<2)  {
        # create a constant mopPiece
        poly <- 1/(dataMax-dataMin)
        dom <- c(dataMin,dataMax)

        # convert the uniform to mopPiece
        mopUniform <- mopPiece$new(dom,poly)
        tmop1 <- tmop$new(list(mopUniform))
        return(tmop1)
      }
      else  {

        # calculates the kernel points and divide the interval in 10 subintervals to dismiss points
        # according to the number of points in each of them
        kernelPoints = function(nKernel=500,nIntervals=10)  {
          # remove repeated data in the dataset to calculate the bandwidth
          #dataUnique <- sort(unique(data))
          dataUnique <- data

          #bandWidth <- KernSmooth :: dpik(dataUnique)
          bandWidth <- stats :: bw.nrd0(dataUnique)

          # duplicate and extend points
          dataToLeft <- min(data) + min(data) - data
          dataToRight <- max(data) + max(data) - data
          dataExtend <- c(data,dataToLeft,dataToRight)

          # get the kernel points in the extended dataset
          kernelExtend <- KernSmooth::bkde(dataExtend,gridsize=nKernel*4,bandwidth=bandWidth)

          # select the kernel points inside the original interval
          select <- which(kernelExtend$x>=min(data) & kernelExtend$x<=max(data))
          kernelX <- kernelExtend$x[select]
          kernelY <- kernelExtend$y[select]

          # normalize the points
          kernelY = kernelY / sum(kernelY) * sum(kernelExtend$y)

          # points to separate the intervals
          split <- seq(min(data),max(data),length.out=nIntervals+1)


          # reduce the number of kernel points using the proportion in each interval
          filterKernel <- function(lower,upper)  {
            # select the observations in the interval
            dataIn <- c(lower, data[data>=lower & data<upper], upper)

            # number of observations that correspond to the interval
            proportion <- length(dataIn) / (length(data) + 2*nIntervals)
            nPointsIn <- ceiling(proportion * nKernel)

            # select the kernel points in the interval
            select1 <- which(kernelX>=lower & kernelX<upper)
            kernelXin <- kernelX[select1]
            kernelYin <- kernelY[select1]

            # check if there should be more points than the number of points in the interval
            if (nPointsIn>(length(select1)-2))     cbind(kernelXin,kernelYin)
            else  {
              # select some points
              # add two more points to the sequence (it can be no points)
              select2 <- seq(1,length(kernelXin),length.out=nPointsIn+2)
              select2 <- floor(select2)[2:(length(select2)-1)]
              cbind(kernelXin[select2],kernelYin[select2])
            }
          }

          # reduce the number of points in each interval and convert to a matrix
          kernel <- mapply(filterKernel,head(split,-1),split[-1],SIMPLIFY=FALSE)
          do.call(rbind,kernel)
        }




        # calculate the kernel points (x,y)
        k <- kernelPoints()
        x <- k[,1]
        y <- k[,2]

        # find the maximum degree without NA in the coefficient
        fit <- lm(y~poly(x,maxDegree,raw=TRUE))
        degreeNA <- which(is.na(fit$coefficients)==TRUE)

        # check if there are NAs
        if (length(degreeNA)>0)     degree <- degreeNA[1] - 2
        else     degree <- maxDegree

        # select the best degree
        initialBic <- -Inf
        continue <- TRUE
        while (continue==TRUE)  {
          # create the tmop and calculate bic
          newTmop <- self$tmopDegreeN(data,dataMin,dataMax,x,y,degree)
          newBic <- newTmop$bic(data)


          #cat('\n nuevo tmop de grado ',degree)
          #tmopNew$print()
          #cat('\n y bic ',bicNew)

          if (newBic > initialBic)  {
            initialTmop <- newTmop
            initialBic <- newBic
            if (degree>1)     degree <- degree - 1
            else     continue <- FALSE
          }
          else     continue <- FALSE
        }
      }

      invisible(initialTmop)
    },








    #' @description
        #' Compute a \code{tmop} object from data using the efficient procedure
    #'
    #' @param data Numeric vector with observations to fit the polynomials
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided
    #' @param degree Natural number containing the degree used to fit the central polynomial. By default, 4
    #' @param nKernel Natural number containing the number of kernel points to compute. By default, 50
    #'
    #' @returns Class \code{tmop} object
    #'
    #' @examples
        #' \donttest{
        #' # necessary data
        #' data = c(1.6,0.7,0.8,1.4,2.4,0.8,0.3,0.3,1.3,3.3,0.6,1.2,0.4,0.7,1.1,0.8,0.1,0.2,0.4,
        #'          0.5,2.7,0.9,1.2,0.9,0.6,0.4,0.4,0.3,0.8,0.7,1.2,1,1.1,3.4,0.5,0.9,2.3,0.8,0.3,
        #'          0.8,2.1,1.7,1.2,0.7,0.4,0.1,1.7,0.3,1.7,0.9,0.4,0.3,0.9,1,0.5,0.04,1.8,2.2,2.5,
        #'          1.1,1.8,1.1,0.7,1.9,0.9,1.5,0.5,1.7,1.9,1.9,2.9,1.5,0.6,0.6,0.6,0.2,1.1)
        #'
        #' # compute tmop changing the interval, the degree and the number of kernel points
        #' tmop0 <- tmop$new()
        #' tmop1 <- tmop0$fitQuick(data=data)
        #' tmop2 <- tmop0$fitQuick(data=data,degree=2,nKernel=100)
        #' tmop3 <- tmop0$fitQuick(data=data,dataMin=0,dataMax=10,degree=2)
        #' }
    fitQuick = function(data=NA,dataMin=min(data),dataMax=max(data),degree=4,nKernel=50) {
      # check if there are less than 5 point
      if (length(table(data))<5)  {
        # create a constant mopPiece
        poly <- 1/(dataMax-dataMin)
        dom <- c(dataMin,dataMax)

        # convert the uniform to mopPiece
        mopUniform <- mopPiece$new(dom,poly)
        tmop1 <- tmop$new(list(mopUniform))
        return(tmop1)
      }
      else  {
        # remove repeated data in the dataset to calculate the bandwidth
        #dataUnique <- sort(unique(data))
        dataUnique <- data
        #bandWidth <- KernSmooth :: dpik(dataUnique)
        bandWidth <- stats :: bw.nrd0(dataUnique)

        # get the kernel points in the extended dataset
        kernel <- KernSmooth::bkde(data,gridsize=nKernel,bandwidth=bandWidth)

        # select the kernel points inside the original interval
        select <- which(kernel$x>=min(data) & kernel$x<=max(data))
        x <- kernel$x[select]
        y <- kernel$y[select]

        # normalize the points
        y <- y / sum(y) * sum(kernel$y)

        # find the maximum degree without NA in the coefficient
        poly <- lm(y~poly(x,degree=degree,raw=TRUE))$coefficients
        poly <- poly[!is.na(poly)]
        #fit <- lm(y~poly(x,degree,raw=TRUE))
        #degreeNA <- which(is.na(fit$coefficients)==TRUE)

        # compute the roots and create the tmop
        roots2 <- self$roots2(polynom :: as.polynomial(poly),x,y,min(data),max(data))
        tmop2 <- self$newtmop(data,dataMin,dataMax,poly,roots2)

        #cat('\n \n TMOP-500')
        #cat('\n data = ',data)
        #cat('\n dataMin = ',dataMin,' y dataMax = ',dataMax)
        #cat('\n poly = ',poly)
        #cat('\n roots1 = ',roots2)
        #cat('\n tmop2 = \n')
        #tmop2$print()





        # normalize
        tmop2$normalize()
        return(tmop2)
      }
    },




    #' @description
        #' Access to the field \code{nTails} that contains the number of tails of the tMoP
    #'
    #' @returns Natural number with the number of tails of the tMoP
    getNTails = function()  {   private$nTails   },



    #' @description
        #' Show all the fields of the \code{tmop} object on screen
    #'
    #' @param nPiece In a continuous variable, position in the list of \code{mopPiece} elements. Not shown when it's empty
    print = function(nPiece=NULL) {
      if (length(nPiece)>0)     cat('\n \n',nPiece,'\n',sep='')

      if (anyNA(private$dom))   super$print()
      else  {
        # check the number of parents
        if (anyNA(private$parents))   cat('tmop not associated with any state of the parents')
        else  {
          cat('tmop corresponding to the states:')
          mapply(function(x,y){
            cat('\n ',x,'= ')
            if (length(y)==2)   cat('interval [',y[1],',',y[2],']',sep='')
            else   cat(y)},
            private$parents,private$stateParents)
        }

        dom <- paste('[',private$dom[1],', ',private$dom[2],']',sep='')
        cat('\n \nit is defined in',dom,'and made of one polynomial and',
            private$nPieces-1,'tails \n')
        mapply(function(x,y)   x$print(y),private$mopPiece,names(private$mopPiece))
      }

      invisible(private)
    }
  ),



  private = list(
    nTails = NULL
  ),

)


