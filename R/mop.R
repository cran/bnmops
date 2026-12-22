
#' @title Mixture of Polynomials (MoP) Class
#'
#' @description
    #' Provides methods and utilities to define a Mixture of Polynomials (MoP) density or
    #' conditional density. Contains a list of \code{mopPiece} objects with each polynomial,
    #' the domain, the maximum degree, the number of polynomials and parameters, the name of the
    #' parents of the variable and the combination of their states that define the MoP
#'
#' @format An \code{\link[R6]{R6Class}} generator object.
#'
#' @include mopPiece.R
#'
#' @import R6
#' @importFrom ggplot2 ggplot xlim ylim labs
#' @importFrom polynom integral as.polynomial
#'
#' @export
#'
#' @examples
    #' \donttest{
    #' # necessary mopPiece objects
    #' mopPiece1 <- mopPiece$new(dom=c(-4,-1),coef=c(0,-1,1,-1,1,-1))
    #' mopPiece2 <- mopPiece$new(dom=c(-1,5),coef=c(2))
    #' mopPiece3 <- mopPiece$new(dom=c(5,7),coef=c(6,-1))
    #' mopPiece4 <- mopPiece$new(dom=c(0,5),coef=c(1))
    #' mopPiece5 <- mopPiece$new(dom=c(7,10),coef=c(4))
    #'
    #' # create new MoPs
    #' mop1 <- mop$new(list(mopPiece1,mopPiece2,mopPiece3),parents=c('V1','V2'),
    #'                 stateParents=list(c(0,5),'A'))
    #' mop2 <- mop$new(list(mopPiece4,mopPiece3,mopPiece5))
    #' mop3 <- mop$new(list(mopPiece3,mopPiece5),parents=c('V5'),stateParents=list('f1'))
    #' mop4 <- mop$new(list(mopPiece1,mopPiece2),parents=c('V5','V3','V9'),
    #'                 stateParents=list('f1',c(1,2),c(1,9)))
    #'
    #' # show on screen and plot
    #' mop1$print()
    #' mop1$plot()
    #' mop2$plot(color='green',linewidth=4)
    #'
    #' # predict
    #' mop1$predict(x=c(-3,-1,6,0,-2,0,-1,5))
    #' mop2$predict(x=c(3,3,3,4,5,5,5,5,5,8,7,6,6,6,7))
    #'
    #' # simulate new observations
    #' mop2$simulate(n=100,seed=8)
    #'
    #' # compute integrals and normalize
    #' mop1$integral()
    #' mop1$integral(dom=c(0,1))
    #' mop4$normalize()
    #'
    #' # characteristics of the MoP
    #' mop3$min()
    #' mop3$max()
    #' mop2$mean()
    #' mop4$degree()
    #'
    #' # check if the MoP is a MoP with tails (tMoP) and convert into it
    #' mop1$is.tmop()
    #' mop3$is.tmop()
    #' mop2$as.tmop()
    #'
    #' # compute the mse and BIC of a set of observations
    #' mop1$mse(x=c(7,0,0,5,-1,-3,2,2,-1,-2,-1),y=c(2,5,4,4,4,1,9,8,0,1,3))
    #' mop4$bic(data=c(5,5,-2,-3,-1,0,-2,0,-4,-4,-1,4))
    #' }
mop = R6::R6Class("mop",
  public = list(

    #' @description
        #' Creates a mixture of polynomials (MoP) given a list of \code{mopPiece} objects. Input
        #' parameters are always validated
    #'
    #' @param mopPiece List of objects of the class \code{mopPiece}
    #' @param parents Character vector with the names of the parents of the variable
    #' @param stateParents List with all the state of the parents of the variable. If the parent
    #'   is discrete, it's a character vector. If the parent is continuous, it's a numeric vector
    #'   of length 2 with the limits of the intervals of the partition
    #'
    #' @returns New object of the class \code{mop}. It includes the domain of the MoP, a list of
    #'   \code{mopPiece} objects with each piece of the MoP, the maximum degree of all the
    #'   polynomials \code{maxDeg}, the number of pieces \code{nPieces} and parameters
    #'   \code{mParam}, the name of the parents \code{parents} and a list with the corresponding
    #'   states of the parents \code{stateParents}
    #'
    #' @examples
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(2,5),coef=c(5,2,1))
        #' mopPiece2 <- mopPiece$new(dom=c(-1,2),coef=c(4,2,2,2,1))
        #' mopPiece3 <- mopPiece$new(dom=c(7,10),coef=c(2))
        #'
        #' # create an empty object
        #' mop1 <- mop$new()
        #'
        #' # create a new mop
        #' mop2 <- mop$new(list(mopPiece1,mopPiece2),parents=c('V3','V4'),
        #'                 stateParents=list('A',c(3,5)))
        #'
        #' # error when parameters are not well defined
        #' # mop3 <- mop$new(list(mopPiece1,mopPiece2,mopPiece3))
    initialize = function(mopPiece=NA,parents=NA,stateParents=NA) {
      if (anyNA(mopPiece))  {
        private$dom <- NA
        private$mopPiece <- NA
        private$maxDeg <- NA
        private$nPieces <- 0
        private$nParam <- 0
        private$parents <- parents
        private$stateParents <- stateParents
      }
      else  {
        # compute the domain
        upper <- unlist(lapply(mopPiece,function(x)  max(x$getDom())))
        lower <- unlist(lapply(mopPiece,function(x)  min(x$getDom())))

        # new domain and mopPiece (ordered by the domain)
        private$dom <- c(min(lower),max(upper))
        private$mopPiece <- mopPiece[order(lower)]

        # set a name for each mopPiece
        names <- paste('piece',1:length(private$mopPiece),sep='_')
        names(private$mopPiece) <- names

        # new maximum degree, number of pieces and number of parameters (reduced)
        deg <- unlist(lapply(mopPiece, function(x) x$getDeg()))
        private$maxDeg <- max(deg)
        private$nPieces <- length(private$mopPiece)

        # constants and break points have 1 parameter
        private$nParam <- sum(deg) + length(which(deg==0))# + (private$nPieces - 1)

        # new parents and state of the parents
        private$parents <- parents
        private$stateParents <- stateParents
      }

      self$validate()
    },




    #' @description
        #' Access to the field \code{mopPiece} that contains a list with all the truncated
        #' polynomials of the MoP
    #'
    #' @returns List of \code{mopPiece} objects, one for each truncated polynomial of the MoP
    getMopPiece = function()  {   private$mopPiece   },




    #' @description
        #' Access to the field \code{dom} that contains the domain of the MoP
    #'
    #' @returns Numeric vector of length 2 with the domain of the MoP (min,max)
    getDom = function()  {   private$dom   },




    #' @description
        #' Access to the field \code{maxDeg} that contains the maximum degree of all the truncated
        #' polynomials
    #'
    #' @returns Natural number with the maximum degree
    getMaxDeg = function()  {   private$maxDeg   },




    #' @description
        #' Access to the field \code{nPieces} that contains the number of truncated polynomials
        #' of the MoP
    #'
    #' @returns Natural number with the number of \code{mopPiece} objects
    getNPieces = function()  {   private$nPieces   },




    #' @description
        #' Access to the field \code{nParam} that contains the number of parameters of the MoP.
        #' One parameter per coefficient and per beak point between \code{mopPiece} objects
    #'
    #' @returns Natural number with the number of parameters
    getNParam = function()  {   private$nParam   },




    #' @description
        #' Access to the field \code{parents} that contains the name of the parents of the
        #' continuous variable
    #'
    #' @returns Character vector with the names of the parents of the variable
    getParents = function() {   private$parents   },




    #' @description
        #' Access to the field \code{stateParents} that contains the states of the parents of the
        #' continuous variable
    #'
    #' @returns List with all the state of the parents of the variable. If the parent is discrete,
    #'   it's a character vector. If the parent is continuous, it's a numeric vector of length 2
    #'   with the limits of the intervals of the partition
    getStateParents = function() {   private$stateParents   },





    #' @description
        #' Modify the field \code{mopPiece} that contains a list with all the truncated
        #' polynomials of the MoP
    #'
    #' @param mopPieceNew List of \code{mopPiece} objects with the new truncated polynomials of the MoP
    setMopPiece = function(mopPieceNew)  {
      private$mopPiece <- mopPieceNew
      # set a name for each mopPiece
      names <- paste('piece',1:length(private$mopPiece),sep='_')
      names(private$mopPiece) <- names
    },




    #' @description
        #' Modify the field \code{dom} that contains the domain of the MoP
    #'
    #' @param domNew Numeric vector of length 2 with the domain of the MoP (min,max)
    setDom = function(domNew)  {   private$dom <- domNew   },




    #' @description
        #' Modify the field \code{maxDeg} that contains the maximum degree of all the truncated
        #' polynomials. To be used when \code{mopPiece} was modified
    setMaxDeg = function()  {
      deg <- unlist(lapply(private$mopPiece, function(x) x$getDeg()))
      private$maxDeg <- max(deg)
    },




    #' @description
        #' Modify the field \code{nPieces} that contains the number of truncated polynomials of
        #' the MoP. To be used when \code{mopPiece} was modified
    setNPieces = function()  {   private$nPieces <- length(private$mopPiece)   },




    #' @description
        #' Modify the field \code{nParam} that contains the number of parameters of the MoP.
        #' One parameter per coefficient and per beak point between \code{mopPiece} objects.
        #' To be used when \code{mopPiece} was modified
    setNParam = function()  {
      deg <- unlist(lapply(private$mopPiece, function(x) x$getDeg()))
      private$nParam <- sum(deg) + length(which(deg==0))   #' constants have 1 parameter
    },




    #' @description
        #' Modify the field \code{parents} that contains the name of the parents of the
        #' continuous variable
    #'
    #' @param parents Character vector with the new names of the parents of the variable
    setParents = function(parents)  {   private$parents <- parents   },




    #' @description
        #' Modify the field \code{stateParents} that contains the states of the parents of the
        #' continuous variable
    #'
    #' @param stateParents List with the new states of the parents of the variable. If the parent
    #'   is discrete, it's a character vector. If the parent is continuous, it's a numeric vector
    #'   with the limits of the intervals of the partition
    setStateParents = function(stateParents)  {   private$stateParents <- stateParents   },





    #' @description
        #' Check if the domain of the MoP is well defined. It returns an error if not.
        #' The vector \code{dom} must be numeric with length 2
    #'
    #' @param dom Numeric vector of length 2 with the new domain of the polynomial (min,max) in
    #'   case it is necessary to be changed
    #'
    #' @keywords internal
    validateDom = function(dom=private$dom) {
      # check when the domain is not empty
      if (!all(is.na(dom)))  {
        # an object must be made of numbers
        if (!is.numeric(dom))
          stop('All the values in the domain must be numeric \n', call. <- FALSE)

        # an object cannot contain NAs
        if (sum(is.na(dom))>0)
          stop('All the values in the domain must be non-missing \n', call. <- FALSE)

        # the domain must be [a,b] where a<=b
        if (length(dom)!=2 || diff(dom)<=0)
          stop('The domain must be a valid interval \n', call. <- FALSE)
      }

      invisible(private)
    },




    #' @description
        #' Check if the fields \code{parents} and \code{stateParents} are well defined according
        #' to the conditions of the class. It returns an error if not. The vector \code{parents}
        #' must be character. The list \code{stateParents} must have the same length as
        #' \code{parents}
    #'
    #' @param parents Character vector with the names of the parents of the variable
    #' @param stateParents List of the states of the parents (same order)
    #'
    #' @keywords internal
    validateParents = function(parents=private$parents,stateParents=private$stateParents)  {
      # check if the information about parents is not empty
      if (!all(is.na(parents)) || !all(is.na(stateParents)))  {
        # the parents must be characters
        if (!is.character(parents))
          stop('All the names of the parents must be characters \n', call. <- FALSE)

        # stateParents must be a list
        if (!is.list(stateParents))
          stop('The states of the parents must be included in a list \n', call. <- FALSE)

        # check if the number of parents is equal to the number of their states
        if (length(parents)!=length(stateParents))  {
          stop('The number of states must match the number of parents \n', call. <- FALSE)   }
      }

      invisible(private)
    },




    #' @description
        #' Check if a vector is numeric and do not contain NAs
    #'
    #' @param x Numeric vector
    #'
    #' @keywords internal
    validateNumVector = function(x) {
      # it must be made of numbers
      if (!is.numeric(x))
        stop('All the components of the vector must be numeric \n', call. <- FALSE)

      # it cannot contain NAs
      if (sum(as.numeric(is.na(x)))>0)
        stop('All the components of the vector must be non-missing \n', call. <- FALSE)

      invisible(private)
    },




    #' @description
        #' Check if the all the fields of the class are well defined. Executed when an object is
        #' created. \code{mopPiece} must be a list and their domains must be a partition of
        #' \code{dom}, which must be a numeric vector of length 2. The vector \code{parents} must
        #' be character. The list \code{stateParents} must have the same length as \code{parents}.
        #' It returns an error if not. To be used when the object was modified
    #'
    #' @examples
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(0,1),coef=c(1))
        #' mopPiece2 <- mopPiece$new(dom=c(1,7),coef=c(1,2,-2))
        #' mopPiece3 <- mopPiece$new(dom=c(7,9),coef=c(4))
        #'
        #' # define the object and modify
        #' mop1 <- mop$new(list(mopPiece1,mopPiece2,mopPiece3),parents=c('V1'),
        #'                 stateParents=list('f1'))
        #' mop1$setDom(c(0,20))
        #'
        #' # validate the new object and get and error
        #' # mop1$validate()
    validate = function() {
      # check if the mop is not completely empty
      if (!all(is.na(private$mopPiece)) | !all(is.na(private$parents)) | !all(is.na(private$stateParents)))  {
        # validate dom
        self$validateDom()

        # the domain of each piece must cover the whole domain
        d <- diff(sort(c(private$dom, unlist(lapply(private$mopPiece,function(x) x$getDom())))))
        if (sum(d[seq(1, length(d), by=2)])>0)   {
          # each even position of the differences is 0
          stop('The domain of each piece must cover the whole domain \n',call. <- FALSE)
        }

        # validate each mopPiece
        lapply(private$mopPiece,function(x)  x$validate())

        # validate the parents
        self$validateParents()
      }

      invisible(private)
    },




    #' @description
        #' compare if two objects of the class are equal
    #'
    #' @param otherMop Second object of \code{mop} class to compare
    #'
    #' @returns \code{TRUE/FALSE}
    #'
    #' @examples
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(0,1),coef=c(1))
        #' mopPiece2 <- mopPiece$new(dom=c(1,7),coef=c(1,2,-2))
        #'
        #' # define the object
        #' mop1 <- mop$new(list(mopPiece1,mopPiece2),parents=c('V1'),stateParents=list('f1'))
        #' mop2 <- mop$new(list(mopPiece1,mopPiece2),parents=c('V1'),stateParents=list('f1'))
        #' mop3 <- mop$new(list(mopPiece1,mopPiece2),parents=c('V1'),stateParents=list('f2'))
        #'
        #' # mop1 and mop2 are the same, but not mop3
        #' mop1$equals(mop2)
        #' mop1$equals(mop3)
    equals = function(otherMop)  {
      if (identical(private$dom,otherMop$getDom()) &&
          identical(private$mopPiece,otherMop$getMopPiece()) &&
          identical(private$maxDeg,otherMop$getMaxDeg()) &&
          identical(private$nPieces,otherMop$getNPieces()) &&
          identical(private$nParam,otherMop$getNParam()) &&
          identical(private$parents,otherMop$getParents()) &&
          identical(private$stateParents,otherMop$getStateParents()))    return(TRUE)
      else   return(FALSE)
    },




    #' @description
        #' Predict a \code{mop} object using a set of x-values checking if they are inside the
        #' domain. Return an NA for the observations out of the domain. Error when observations
        #' are not well defined
    #'
    #' @param x Vector with values to predict
    #'
    #' @returns Vector with the same length of \code{x} for the predictions
    #'
    #' @examples
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(0,1),coef=c(1))
        #' mopPiece2 <- mopPiece$new(dom=c(1,7),coef=c(1,2,-2))
        #'
        #' # define the object
        #' mop1 <- mop$new(list(mopPiece1,mopPiece2),parents=c('V1'),stateParents=list('f1'))
        #'
        #' # predict
        #' mop1$predict(c(3,1,4,4,4,1,5,7))
        #'
        #' # error when any observation is not well defined
        #' # mop1$predict(c(3,1,4,4,4,1,5,NA))
        #' # mop1$predict(c(3,1,4,4,4,1,20))
    predict = function(x=NA)  {
      # validate x
      self$validateNumVector(x)

      # check if any element of x is outside the domain
      if (sum(x<private$dom[1])>0 || sum(x>private$dom[2])>0)
        stop('The observations to predict must be inside the domain \n',call. <- FALSE)
      else  {
        # predict y using the corresponding mopPiece
        y1 <- lapply(private$mopPiece, function(mopPiece){
          # predict all the x-values
          y1 <- mopPiece$predict(x)

          # convert to 0 when x is outside the domain of each mopPiece except the first interval
          if (mopPiece$getDom()[1]==private$dom[1])
            y1[x<mopPiece$getDom()[1] | x>mopPiece$getDom()[2]] <- 0
          else   y1[x<=mopPiece$getDom()[1] | x>mopPiece$getDom()[2]] <- 0

          return(y1)
          }
        )

        # sum the vectors
        y <- Reduce('+',y1)

        # x out of the domain will return NA
        y[x<private$dom[1] | x>private$dom[2]] <- NA

        # when the mop is a tmop with tails, select the tails in the splitPoints
        # the mop doesn't need to belong to tmop class
        if (self$is.tmop() && length(private$mopPiece)>1)  {
          # sort the mopPiece
          self$sort()

          # split points of the mopPiece
          doms <- unlist(lapply(private$mopPiece,function(x) x$getDom()))
          splitPoints <- doms[seq(2,length(doms)-1,by=2)]

          #cat('\n  splitPoints = ',splitPoints)
          #cat('\n igualdad = ',x %in% splitPoints)
          #cat('\n grados = ',self$degree())
          #cat('\n número de piezas = ',length(private$mopPiece))

          # check if the split points have to be predicted
          if (length(x[x %in% splitPoints])>0)  {
            # one tail
            if (length(private$mopPiece)==2)  {
              # select the tail
              tail <- private$mopPiece[[which(self$degree()==0)]]

              y[x %in% splitPoints] <- tail$predict(x[x %in% splitPoints])
            }
            # two tails
            else  {
              # predict splitPoints using the corresponding tail
              y[x%in%splitPoints[1]] <- private$mopPiece[[1]]$predict(x[x %in% splitPoints[1]])
              y[x%in%splitPoints[2]] <- private$mopPiece[[3]]$predict(x[x %in% splitPoints[2]])
            }
          }
        }
      }
      return(y)
    },



    #' @description
        #' Show all the fields of the  \code{mop} object on screen
    #'
    #' @param nPiece In a continuous variable, position in the list of MoP elements. Not shown when it's empty
    print = function(nPiece=NULL) {
      if (length(nPiece)>0)     cat('\n \n',nPiece,'\n',sep='')

      if (anyNA(private$dom))  {
        # check the number of parents
        if (anyNA(private$parents))
          cat('empty mop not associated with any state of the parents')
        else  {
          cat('empty mop corresponding to the states:')
          mapply(function(x,y){
            cat('\n ',x,'= ')
            if (length(y)==2)   cat('[',y[1],',',y[2],']',sep='')
            else   cat(y)},
            private$parents,private$stateParents)
        }
      }
      else  {
        # check the number of parents
        if (all(is.na(private$parents)))
          cat('mop not associated with any state of the parents')
        else  {
          cat('mop corresponding to the states:')
          mapply(function(x,y){
            cat('\n ',x,'= ')
            if (length(y)==2)   cat('[',y[1],',',y[2],']',sep='')
            else   cat(y)},
            private$parents,private$stateParents)
        }

        dom <- paste('[',private$dom[1],', ',private$dom[2],']',sep='')
        cat('\n \nit is defined in',dom,'and made of',private$nPieces,'pieces \n')
        mapply(function(x,y)   x$print(y),private$mopPiece,names(private$mopPiece))
      }

      invisible(private)
    },




    #' @description
        #' Create a \code{ggplot2} object to represent the \code{mop} object in its domain
    #'
    #' @param xlim Numeric vector with the limits of X-axis (min,max). By default, \code{dom}
    #' @param ylim Numeric vector with the limits of Y-axis (min,max). By default, the maximum
    #'  of the polynomial inside \code{dom}
    #' @param print Boolean to decide if the plot is shown on screen. By default, \code{TRUE}
    #' @param color Color of the line (in HEX)
    #' @param title Title of the plot
    #' @param linewidth Positive number to define the width of the line
    #' @param stateParents Boolean to decide if the states of the parents are included. \code{TRUE} by default
    #'
    #' @returns \code{ggplot2} object to plot
    #'
    #' @examples
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(0,1),coef=c(1))
        #' mopPiece2 <- mopPiece$new(dom=c(1,7),coef=c(1,2,2))
        #' mopPiece3 <- mopPiece$new(dom=c(7,10),coef=c(0,1))
        #'
        #' # define the object
        #' mop1 <- mop$new(list(mopPiece1,mopPiece2,mopPiece3),parents=c('V1','V3'),
        #'                 stateParents=list(c(2,8),'A'))
        #'
        #' # default plot
        #' mop1$plot()
        #'
        #' # change axis limits, color and line width
        #' mop1$plot(xlim=c(0,15),ylim=c(0,200),color='red',linewidth=3)
    plot = function(xlim=private$dom,ylim=NULL,print=TRUE,color="#0072B2",title=NULL,
                    linewidth=1.5,stateParents=TRUE) {
      # validate the limits
      self$validateDom(xlim)

      # calculate the maximum of the mop when there is no ylim
      if (all(is.na(ylim)))   ylim <- c(0,self$max()$y)

      # create the layer of each mopPiece
      layers <- lapply(private$mopPiece,function(x) x$plot(color=color,linewidth=linewidth))

      # caption with the states of the parents
      if (all(is.na(private$parents)))   caption <- NULL
      else  {
        caption <- paste(unname(unlist(mapply(function(x,y){
          if (length(y)==2)   paste(x,'=','[',y[1],',',y[2],']   ',sep='')
          else   paste(x,'=',y,'   ',sep='')},
          private$parents,private$stateParents))),collapse='')
      }

      # join the layers and include the graphical characteristics
      p <- ggplot2::ggplot() +
              layers +
              ggplot2::xlim(xlim) +
              ggplot2::ylim(ylim) +
              ggplot2::labs(y='prob',x=NULL,title=title,caption=caption)

      if (print)   print(p)
      return(p)
    },




    #' @description
        #' Calculate the defined integral under the \code{mop} object in a specific domain
        #' that must be inside \code{dom}
    #'
    #' @param dom Interval to calculate the integral. By default, \code{dom}
    #'
    #' @returns Real number with the result of the integral
    #'
    #' @examples
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(0,1),coef=c(1))
        #' mopPiece2 <- mopPiece$new(dom=c(1,8),coef=c(0,1))
        #'
        #' # define the object
        #' mop1 <- mop$new(list(mopPiece1,mopPiece2))
        #'
        #' # integral in different regions
        #' mop1$integral()
        #' mop1$integral(c(1,2))
        #'
        #' # error when the domain is not included in \code{dom}
        #' # mop1$integral(c(1,10))
    integral = function(dom=private$dom)  {
      # validate the domain
      self$validateDom(dom)

      # check if dom is inside the domain of the mop
      if (dom[1]<private$dom[1] || dom[2]>private$dom[2])
        stop('The limits of integration must be inside the domain \n', call. <- FALSE)

      # calculate the integral of each mopPiece where they are defined
      i <- lapply(private$mopPiece, function(mopPiece){
        min = max(mopPiece$getDom()[1],dom[1])
        max = min(mopPiece$getDom()[2],dom[2])
        if (min<max)
          return(polynom::integral(polynom::as.polynomial(mopPiece$getCoef()),c(min,max)))
        else   return(0)}
      )

      return(sum(unlist(i)))
    },




    #' @description
        #' Simulate observations of a \code{mop} object
    #'
    #' @param n Natural number with the number of observations to simulate
    #' @param seed Seed for random probabilities
    #'
    #' @returns Vector with \code{n} simulated observations
    #'
    #' @examples
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(0,1),coef=c(0,1))
        #' mopPiece2 <- mopPiece$new(dom=c(1,2),coef=c(2,-1))
        #'
        #' # define the object
        #' mop1 <- mop$new(list(mopPiece1,mopPiece2))
        #'
        #' # simulation of 20 elements
        #' mop1$simulate(n=20)
        #' mop1$simulate(n=20,seed=5)
    simulate = function(n=NA,seed=NA)  {
      if (all(is.na(n)))   stop('The number of observations must be specified \n', call.<-FALSE)

      # split points of the mop
      splitPoints <- unique(unlist(lapply(private$mopPiece,function(mopPiece) mopPiece$getDom())))

      # integral of each mopPiece
      integrals <- unlist(lapply(private$mopPiece,function(mopPiece) mopPiece$integral()))
      integralsLimits <- c(0,cumsum(integrals))

      # random probabilities and data
      if (!all(is.na(seed))){
        if (!is.numeric(seed))   stop('The seed must be numeric \n',call. <- FALSE)
        else    set.seed(seed)
      }
      prob <- runif(n)
      data <- rep(NA,n)

      # select the mopPiece
      for (i in 1:length(private$mopPiece))  {
        select <- prob > integralsLimits[i] & prob <= integralsLimits[i+1]
        if (sum(select)>0)
          data[select] <- private$mopPiece[[i]]$simulate(prob[select]-integralsLimits[i])

        #cat('\n \n select = ',select)
        #cat('\n prob[select] = ',prob[select])
        #cat('\n prediccion = ',private$mopPiece[[i]]$simulate(prob[select]-integralsLimits[i]))
        #cat('\n data = ',data)
      }

      return(data)
    },




    #' @description
        #' Re-scale the \code{mop} object so it integrates 1 in its domain. Re-scaled to
        #' \code{totalInt} in case it is specified
    #'
    #' @param totalInt Positive number for the result of the integral in the domain. By default, 1
    #'
    #' @examples
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(0,1),coef=c(1))
        #' mopPiece2 <- mopPiece$new(dom=c(1,3),coef=c(0,1))
        #' mopPiece3 <- mopPiece$new(dom=c(3,10),coef=c(1,1,2,3))
        #'
        #' # define the object
        #' mop1 <- mop$new(list(mopPiece1,mopPiece2,mopPiece3))
        #'
        #' # normalize
        #' mop1$normalize()
        #' mop1$normalize(totalInt=3)
        #'
        #' # error when \code{totalInt} is negative
        #' # mop1$normalize(totalInt=-3)
    normalize = function(totalInt=1)  {
      # totalInt must be positive
      if (!is.numeric(totalInt) || totalInt<=0)
        stop('The amount to integer must be a positive number \n', call. <- FALSE)

      # integral of each mopPiece
      i <- unlist(lapply(private$mopPiece, function(mopPiece)  mopPiece$integral()))

      # proportion of each mopPiece to multiply
      proportions <- i / sum(i) * totalInt

      # normalize the coefficients of each mopPiece
      mapply(function(mopPiece,p)   mopPiece$normalize(p),private$mopPiece,proportions)

      invisible(private)
    },




    #' @description
        #' Compute the maximum value of a \code{mop} object inside the domain
    #'
    #' @returns Numeric vector of length 2 including (x,y) position of the maximum
    max = function() {
      ymax <- which.max(lapply(private$mopPiece,function(mopPiece)  mopPiece$max()$y))
      private$mopPiece[[ymax]]$max()
    },




    #' @description
        #' Compute the minimum value of a \code{mop} object inside the domain
    #'
    #' @returns Numeric vector of length 2 including (x,y) position of the minimum
    min = function() {
      ymin <- which.min(lapply(private$mopPiece,function(mopPiece)  mopPiece$min()$y))
      private$mopPiece[[ymin]]$min()
    },




    #' @description
        #' Compute the average value of a \code{mop} object in its domain
    #'
    #' @returns Real number with the average of the polynomial inside the domain
    mean = function()  {   self$integral() / diff(private$dom)   },




    #' @description
        #' Compute the degree of each \code{mopPiece} element of the MoP
    #'
    #' @returns Numeric vector with the degree of each \code{mopPiece}
    degree = function()  {   unlist(lapply(private$mopPiece,function(x)   x$getDeg()))   },



    #' @description
        #' Rearrange the \code{mopPiece} elements in the list according to their domain. To
        #' be used when the object was modified
    sort = function()  {
      # vector with the starting point of each interval
      doms <- unlist(lapply(private$mopPiece,function(x) x$getDom()))
      startDoms <- doms[seq(1,length(doms),by=2)]

      # change the order of the mopPieces
      private$mopPiece <- private$mopPiece[sort(startDoms,index.return=TRUE)$ix]

      invisible(private)
    },




    #' @description
        #' Check if a \code{mop} object is a MoP with tails (tMoP). Class \code{tmop} is
        #' inherited from class \code{mop}. It contains MoPs with 1-3 pieces, one polynomial in
        #' the central area and constants in both sides
    #'
    #' @returns \code{TRUE/FALSE} depending on whether the \code{mop} object is a \code{tmop} object
    is.tmop = function()  {
      # validate the mop
      self$validate()

      # calculate the degrees of each mopPiece
      deg <- self$degree()

      if (length(private$mopPiece)==1)   TRUE
      else if (length(private$mopPiece)==2 & min(deg)==0)   TRUE
      else if (length(private$mopPiece)==3 & deg[1]==0 & deg[3]==0)   TRUE
      else   FALSE
    },




    #' @description
        #' Convert a \code{mop} object into a \code{tmop} object if it is suitable (only MoPs
        #' with 1-3 pieces, one polynomial in the central area and constants in both sides).
        #' Class \code{tmop} is inherited from class \code{mop}. It returns an error if it's not
        #' possible
    #'
    #' @returns Same object belonging to class \code{tmop}
    #'
    #' @examples
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(0,1),coef=c(1))
        #' mopPiece2 <- mopPiece$new(dom=c(1,3),coef=c(0,1))
        #' mopPiece3 <- mopPiece$new(dom=c(3,10),coef=c(1,1,2,3))
        #'
        #' # define the objects
        #' mop1 <- mop$new(list(mopPiece1,mopPiece2))
        #' mop2 <- mop$new(list(mopPiece1,mopPiece2,mopPiece3))
        #'
        #' # mop1 is a tmop, but not mop2
        #' mop1$as.tmop()
        #' # mop2$as.tmop()
    as.tmop = function()  {
      # check if the mop is a tmop
      if (self$is.tmop())   invisible(tmop$new(private$mopPiece,parents=private$parents,
                                               stateParents=private$stateParents))
      else   stop('The object is not a tmop. It cannot be coerced \n', call. <- FALSE)
    },




    #' @description
        #' Compute the the mean squared error of a \code{mop} object
    #' @param x,y Numeric vectors with the points to evaluate the error
    #'
    #' @returns Real number with the mean squared error of the \code{(x,y)} observations
    #'
    #' @examples
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(0,4),coef=c(1))
        #' mopPiece2 <- mopPiece$new(dom=c(4,20),coef=c(0,1))
        #'
        #' # define the objects
        #' mop1 <- mop$new(list(mopPiece1,mopPiece2))
        #'
        #' # compute the error
        #' mop1$mse(x=c(7,8,1,1,15,4,11,18,18,17),y=c(2,3,10,10,1,1,4,2,1,9))
    mse = function(x=NA,y=NA)  {
      # predict using the mop
      ymop <- self$predict(x)

      # check if there are points out of the domain
      if (anyNA(ymop))     stop('All the points must be in the domain \n',call.<-FALSE)

      sum((y - ymop) ^ 2) / length(y)
    },




    #' @description
        #' Calculate the BIC of a \code{mop} object in a dataset
    #'
    #' @param data Vector with the observations
    #'
    #' @returns BIC in the dataset
    #'
    #' @examples
        #' # necessary mopPiece objects
        #' mopPiece1 <- mopPiece$new(dom=c(0,4),coef=c(1))
        #' mopPiece2 <- mopPiece$new(dom=c(4,20),coef=c(0,1))
        #'
        #' # define the objects
        #' mop1 <- mop$new(list(mopPiece1,mopPiece2))
        #'
        #' # compute the BIC
        #' mop1$bic(data=c(7,8,1,2,2,1,14,19,20,1,18,18,17))
    bic = function(data=NA)  {
      # predict using the mop and calculate the logarithm
      logY <- log10(self$predict(data))
      logY[is.na(logY)] <- 0

      #cat('\n \n NÚMERO DE PARÁMETROS = ',private$nParam)
      #cat('\n logaritmos = ',logY)
      sum(logY) - private$nParam / 2 * log10(length(data))
    }

  ),



  private = list(
    mopPiece = NULL,
    dom = NULL,
    maxDeg = NULL,
    nPieces = NULL,
    nParam = NULL,
    parents = NULL,
    stateParents = NULL
  ),

)

