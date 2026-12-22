
#' @title Pseudo-continuous variable Class
#'
#' @description
    #' A specialized \code{\link{discreteVar}} class to define a pseudo-continuous variable.
    #' A pseudo-continuous variable is defined as a numeric variable containing more than 10
    #' different factors, but less than 5% of the number of observations of the dataset. Used with
    #' variables that contains one factor massively repeated. Provides methods and utilities to
    #' define a pseudo-continuous variable either marginal or conditional. Contains a list of
    #' \code{discreteDistrib} objects, one of each combination of states of the parents. The
    #' dataset can be discretized or not
#'
#' @format An \code{\link[R6]{R6Class}} generator object
#'
#' @inherit discreteVar description details
#'
#' @include variable.R discreteVar.R discreteDistrib.R
#'
#' @import R6
#'
#' @export
#'
#' @examples
    #' \donttest{
    #' # necessary discreteDistrib
    #' dDistrib1 <- discreteDistrib$new(prob=c(0.2,0.3,0.5),factors=c('1','2','3'),
    #'                                  parents=c('V3'),stateParents=list(c(0,4)))
    #' dDistrib2 <- discreteDistrib$new(prob=c(0.7,0.1,0.2),factors=c('1','2','3'),
    #'                                  parents=c('V3'),stateParents=list(c(4,5)))
    #'
    #' # datasets
    #' data1 <- c(rep(5,120),20,30,49,1,rep(5,100),37,91,12,rep(5,40),20:30,rep(5,30),44,91,39,23,
    #'            rep(5,50),30:22,1,30,20,12,rep(5,25))
    #' set.seed(10)
    #' data2 <- sample(c(1,2,3), size=400, replace=TRUE)
    #'
    #' # build the variable using \code{discreteDistrib} objects
    #' variable1 <- psContinuousVar$new(dom=c(0,8),splitPoints=c(0,2,3,8),
    #'                                  discreteDistrib=list(dDistrib1,dDistrib2),parents='V3',
    #'                                  parentsType='C',children='V4')
    #' variable2 <- psContinuousVar$new(dom=c(20,30),splitPoints=c(20,22,24,30),
    #'                                  discreteDistrib=list(dDistrib1,dDistrib2),parents='V3',
    #'                                  parentsType='C')
    #'
    #' # learn the variable from data with and without discretization
    #' variable3 <- psContinuousVar$new(data=data1,children=c('V3','V6'))
    #' variable4 <- psContinuousVar$new(data=data1,discretize=FALSE)
    #' variable5 <- psContinuousVar$new(data=data1,dataParents=as.data.frame(data2),
    #'                                  parents='V1',children='V5')
    #' variable6 <- psContinuousVar$new(data=data1,dataParents=as.data.frame(data2),
    #'                                  parents='V1',splitPoints=c(1,22,40,91))
    #'
    #' # show on screen
    #' variable1$print()
    #' variable5$summary()
    #' variable4$plot()
    #' variable6$plot(color='darkred',ncol=4)
    #'
    #' # predict a new dataset
    #' dP1 <- c(1.3,2.9,4.9,0.2,2,3,2.1,4.1,0.1,0.8,1.1,1.5,2.3,1,4.5,2.9,3.3,4,0.3,1)
    #' dP2 <- c(rep(2,8),1,1,3,1,1,3,2,1,3,2,2,3)
    #' variable1$predict(data=c(2,3,1,2,3,rep(3,5),2,rep(1,4),2,3,1,3,3),
    #'                   dataParents=as.data.frame(dP1))
    #' variable2$predict(data=c(23:28,23,25,21,rep(24,4),29,21,21,29,23,24,28),
    #'                   dataParents=as.data.frame(dP1),discretize=TRUE)
    #' variable4$predict(data=c(30,91,12,25,22,39),discretize=FALSE)
    #' variable6$predict(data=c(15,27,80,41:48,22,38,71,55,51,18,90,71,22),
    #'                   dataParents=as.data.frame(dP2))
    #'
    #' # simulate new observations
    #' variable1$simulate(n=20,dataParents=as.data.frame(dP1))
    #' variable3$simulate(n=100)
    #' variable5$simulate(n=20,dataParents=as.data.frame(dP2),seed=4)
    #'
    #' # compute bic
    #' variable1$bic(data=c(2,3,1,2,3,rep(3,5),2,rep(1,4),2,3,1,3,3),
    #'               dataParents=as.data.frame(dP1))
    #' variable3$bic(data=c(2,1,5,1,2,5,2,1))
    #' variable4$bic(data=c(24,24,39,49,5,20,91))
    #' }
psContinuousVar = R6::R6Class("psContinuousVar",
  inherit = discreteVar,

  public = list(

    #' @description
        #' Initializes a pseudo-continuous variable using empirical data or pre-calculated
        #' probabilistic models. Input parameters are always validated
    #'
    #' @details
        #' The initialization follows a different path depending on the provided input:
        #' \itemize{
        #'   \item If sample data is provided, a set of conditioned probabilities are computed
        #'         according to the input dataset
        #'   \item If pre-computed \code{\link{discreteDistrib}} objects are provided, the
        #'         instance is built directly using them
        #' }
    #'
    #' @param discreteDistrib List of \code{discreteDistrib} objects, one for each combination
    #'   of the states of the parents
    #' @param data Numeric or character vector with observations of the variable
    #' @param discretize Boolean to decide if \code{data} is discretized. By default, \code{TUE}
    #' @param factors Character vector with all the factors of the variable
    #' @param dom Numeric vector of length 2 with the domain of the variable (min,max)
    #' @param nFactors Natural number with the number of factors to use in the discretization. By
    #'   default, 5
    #' @param discretizeMethod Character with the type of discretization. Options:
    #'   \code{equal-width}, \code{equal-frequency} or \code{other} in case the split points are
    #'   specified. By defautl, \code{equal-width}. Used in pseudo-continuous variables
    #' @param splitPoints Numeric vector with the points to use in the discretization in case it
    #'   is specified by the user. Must be sorted and include the extremes of the domain
    #' @param dataParents Dataframe with the observations of all the parents
    #' @param parents Character vector with the names of the parents of the variable
    #' @param parentsType Character vector with the type of variable of each parent (C for
    #'   continuous, D for discrete and P-C for pseudo-continuous)
    #' @param dataParentsMin,dataParentsMax Numeric vectors with minimum and maximum value of
    #'   each parent. Vectors with the same length as the number of parents. Not used elements
    #'   corresponding to discrete parent. By default, the maximum and minimum of the observations
    #'   provided
    #' @param factorsParents List with all the factors of each discrete parent. List with the same
    #'   length as the number of parents. Not used elements corresponding to continuous or
    #'   pseudo-continuous parent. By default, the different factors of the observations provided
    #' @param maxBinarySplits Natural number with the maximum splits by half in the discretization
    #'   of a continuous parent. The maximum number of splits is \code{2^maxBinarySplits}. By
    #'   default, 3
    #' @param maxTotalSplits Natural number with the maximum number of pieces in the discretization
    #'   of a continuous parent. No effect when it's higher than \code{2^maxBinarySplits}. By
    #'   default, no maximum
    #' @param quick Boolean to decide if a efficient process to discretize the continuous parents
    #'   is used. It splits each parent into 2 halves and stop the process. By default, \code{FALSE}
    #' @param children Character vector with the names of the children of the variable
    #'
    #' @returns New object of class \code{psContinuousVar} containing:
    #' \describe{
    #'   \item{\code{varType}}{Character with the type of variable (C for continuous, D for
    #'   discrete and P-C for pseudo-continuous)}
    #'   \item{\code{dom}}{Numeric vector of length 2 with the domain of the variable. Must be
    #'   the same for every \code{mop} object}
    #'   \item{\code{splitPoints}}{Numeric vector with the points used in the discretization in
    #'   case it is specified by the user. They are sorted and include the extremes of the domain}
    #'   \item{\code{parents}}{Character vector with the names of the parents}
    #'   \item{\code{parentsType}}{Character vector with the type of variable of each parent
    #'   (C for continuous, D for discrete and P-C for pseudo-continuous)}
    #'   \item{\code{nParentsDisc},\code{nParentsCont},\code{nParentsPsCont}}{Natural number
    #'   with he number of parents of each type}
    #'   \item{\code{discreteDistrib}}{List of \code{discreteDistrib} objects, one for each
    #'   combination of the states of the parents}
    #'   \item{\code{factors}}{Character vector with all the factors of the variable. Must be
    #'   the same for every \code{discreteDistrib} object}
    #'   \item{\code{nPieces}}{Natural number with the number of \code{discreteDistrib} objects}
    #'   \item{\code{children}}{Character vector with the names of the children}
    #' }
    #'
    #' @examples
        #' \donttest{
        #' # datasets
        #' data1 <- c(rep(0,50),1:4,rep(0,40),1,1,2,10,18,rep(0,40),5:11,1,2,rep(0,50),7,rep(1,10),
        #'            rep(0,50),4:1,rep(0,37))
        #' set.seed(5)
        #' data2 <- sample(c(1,2), size=300, replace=TRUE)
        #'
        #' # learn the variable from data
        #' variable1 <- psContinuousVar$new(data=data1)
        #' variable2 <- psContinuousVar$new(data=data1,discretize=FALSE)
        #' variable3 <- psContinuousVar$new(data=data1,dataParents=as.data.frame(data2),
        #'                                  parents='V1')
        #' variable4 <- psContinuousVar$new(data=data1,dataParents=as.data.frame(data2),
        #'                                  parents='V1',splitPoints=c(0,4,18))
        #' }
    initialize = function(discreteDistrib=NA,data=NA,discretize=TRUE,factors=NA,dom=NA,
                          nFactors=NA,discretizeMethod=NA,splitPoints=NA,dataParents=NA,parents=NA,
                          parentsType=NA,dataParentsMin=NA,dataParentsMax=NA,factorsParents=NA,
                          maxBinarySplits=3,maxTotalSplits=NA,quick=NA,children=NA) {
      # if the list discreteDistrib is empty
      if (all(is.na(discreteDistrib)))   {
        if (all(is.na(data)))   {
          # if data is also empty, create an empty pseudo-continuous variable
          super$initialize(varType='P-C')
          private$dom <- NA
          private$splitPoints <- NA
        }
        else   {
          # learn the variable
          # make the discretization if it's needed
          if (discretize)   {
            if (all(is.na(dom)))   dom <- c(min(data),max(data))
            d <- discretizeVar(data=data,dom=dom,nFactors=nFactors,splitPoints=splitPoints,
                               method=discretizeMethod)
            splitPoints <- d[[1]]
            discreteData <- d[[2]]

            # factors in the discretization
            if (all(is.na(factors)))   factors <- as.character(1:(length(splitPoints)-1))
          }
          else   {
            discreteData <- data
            # factors in the discretization
            if (all(is.na(factors)))   factors <- as.character(unique(data))
          }

          # create a discrete variable
          super$initialize(data=discreteData,factors=factors,dataParents=dataParents,
                           parents=parents,parentsType=parentsType,dataParentsMin=dataParentsMin,
                           dataParentsMax=dataParentsMax,factorsParents=factorsParents,
                           maxBinarySplits=maxBinarySplits,maxTotalSplits=maxTotalSplits,
                           quick=quick,children=children,varType='P-C')
          private$dom <- dom
          private$splitPoints <- splitPoints
        }
      }
      else   {
        # create the pseudo-continuous variable
        # same factors in every discreteDistrib
        if (all(is.na(factors)))   factors <- discreteDistrib[[1]]$getFactors()

        # create an object from class discreteVar
        super$initialize(discreteDistrib=discreteDistrib,factors=factors,dataParents=dataParents,
                         parents=parents,parentsType=parentsType,dataParentsMin=dataParentsMin,
                         dataParentsMax=dataParentsMax,factorsParents=factorsParents,
                         maxBinarySplits=maxBinarySplits,maxTotalSplits=maxTotalSplits,
                         quick=quick,children=children,varType='P-C')
        private$dom <- dom
        private$splitPoints <- splitPoints
      }

      self$validate()
    },




    #' @description
        #' Access to the field \code{dom} that contains the domain of the variable
    #'
    #' @returns Numeric vector of length 2 with the domain of the variable (min,max)
    getDom = function()  {   private$dom   },




    #' @description
        #' Access to the field \code{splitPoints} that contains the split points of the
        #' discretization of the variable
    #'
    #' @returns Numeric vector with the points used in the discretization in case it is specified
    #'   by the user. They are sorted and include the extremes of the domain
    getSplitPoints = function()  {   private$splitPoints   },




    #' @description
        #' Check if the all the fields of the class are well defined. Executed when an object is
        #' created. \code{parents} and \code{children} must be a character vectors, \code{parentsType}
        #' mus be a character vector (D, C or P-C), \code{discreteDistrib} must be a list and the
        #' states of the parents must cover all the options and \code{factors} must be a character
        #' vector. To be used when the object was modified. \code{dom} must be a numeric vector
        #' of length 2 and \code{splitPoints} must be a sorted numeric vector including the extremes
    #'
    #' @examples
        #' \donttest{
        #' # necessary discreteDistrib
        #' dDistrib1 <- discreteDistrib$new(prob=c(0.4,0.6),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(3,5),'a'))
        #' dDistrib2 <- discreteDistrib$new(prob=c(0.9,0.1),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(3,5),'b'))
        #' dDistrib3 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(3,5),'c'))
        #' dDistrib4 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(5,6),'a'))
        #' dDistrib5 <- discreteDistrib$new(prob=c(0.3,0.7),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(5,6),'b'))
        #' dDistrib6 <- discreteDistrib$new(prob=c(0.2,0.8),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(5,6),'c'))
        #' dDistrib7 <- discreteDistrib$new(prob=c(0.7,0.3),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(6,10),'a'))
        #' dDistrib8 <- discreteDistrib$new(prob=c(0.4,0.6),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(6,10),'b'))
        #' dDistrib9 <- discreteDistrib$new(prob=c(0.8,0.2),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(6,10),'c'))
        #' dList <- list(dDistrib1,dDistrib2,dDistrib3,dDistrib4,dDistrib5,dDistrib6,dDistrib7,
        #'               dDistrib8,dDistrib9)
        #'
        #' # build the variable using \code{discreteDistrib} objects
        #' variable1 <- psContinuousVar$new(dom=c(1,5),splitPoints=c(1,4,5),discreteDistrib=dList,
        #'                                  parents=c('V1','V4'),parentsType=c('C','D'),
        #'                                  children='V2')
        #' variable2 <- psContinuousVar$new(dom=c(0,20),splitPoints=c(0,2,20),
        #'                                  discreteDistrib=dList,parents=c('V1','V4'),
        #'                                  parentsType=c('C','D'),children='V2')
        #'
        #' # validate
        #' variable1$validate()
        #' variable2$validate()
        #' }
    validate = function() {
      # check if the variable is not completely empty
      if (!all(is.na(private$varType)) | !all(is.na(private$parents)) |
          !all(is.na(private$parentsType)) | !all(is.na(private$children)) |
          !all(is.na(private$nPieces)) | !all(is.na(private$factors)) |
          !all(is.na(private$discreteDistrib)) | !all(is.na(private$dom)) |
          !all(is.na(private$splitPoints)))  {
        # validation of class discreteVar
        super$validate()

        # check when dom is not empty
        if (!all(is.na(private$dom)))  {
          # an object must be numeric
          if (!is.numeric(private$dom))
            stop('All the values in the domain must be numeric \n', call. <- FALSE)

          # an object cannot contain NAs
          if (sum(is.na(private$dom))>0)
            stop('All the values in the domain must be non-missing \n', call. <- FALSE)

          # the domain must be [a,b] where a<=b
          if (length(private$dom)!=2 || diff(private$dom)<=0)
            stop('The domain must be a valid interval \n', call. <- FALSE)
        }

        # check when splitPoints is not empty
        if (!all(is.na(private$splitPoints)))  {
          # an object must be numeric
          if (!is.numeric(private$splitPoints))
            stop('All the split points must be numeric \n', call. <- FALSE)

          # an object cannot contain NAs
          if (sum(is.na(private$splitPoints))>0)
            stop('All the values in the domain must be non-missing \n', call. <- FALSE)

          # the splitPoints must be different and a sorted vector
          if (min(diff(private$splitPoints))<=0)
            stop('The split points must be a valid sequence \n', call. <- FALSE)

          # the endpoints of splitPoints must be the minimum and maximum
          if (private$splitPoints[1]!=private$dom[1] ||
              private$splitPoints[length(private$splitPoints)]!=private$dom[2])
            stop('The endpoints of splitPoints must be the domain \n',call. <- FALSE)

          # number of splitPoints is one more than the number of factors
          if (length(private$splitPoints)!=(length(private$factors)+1))
            stop('The number of split points does not correspond to the number of factors \n',
                 call. <- FALSE)
        }
      }
      invisible(private)
    },




    #' @description
        #' Predict a \code{psContinuousVar} object using a dataset containing new observations of
        #' the variable and its parents. Error if the observations do not belong to any of the
        #' factors of the variable or they are out of the domain
    #'
    #' @param data Numeric or character vector with new observations of the variable
    #' @param dataParents Dataframe with new observations of all the parents
    #' @param discretize Boolean to decide if the new observations have to be discretized using
    #'   the split points. By default, \code{TRUE}
    #'
    #' @returns Vector with the same length of \code{data} for the predictions
    #'
    #' @examples
        #' \donttest{
        #' # necessary discreteDistrib
        #' dDistrib1 <- discreteDistrib$new(prob=c(0.4,0.6),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(3,5),'a'))
        #' dDistrib2 <- discreteDistrib$new(prob=c(0.9,0.1),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(3,5),'b'))
        #' dDistrib3 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(3,5),'c'))
        #' dDistrib4 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(5,6),'a'))
        #' dDistrib5 <- discreteDistrib$new(prob=c(0.3,0.7),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(5,6),'b'))
        #' dDistrib6 <- discreteDistrib$new(prob=c(0.2,0.8),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(5,6),'c'))
        #' dDistrib7 <- discreteDistrib$new(prob=c(0.7,0.3),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(6,10),'a'))
        #' dDistrib8 <- discreteDistrib$new(prob=c(0.4,0.6),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(6,10),'b'))
        #' dDistrib9 <- discreteDistrib$new(prob=c(0.8,0.2),factors=c('1','2'),
        #'                                  parents=c('V1','V4'),stateParents=list(c(6,10),'c'))
        #' dList <- list(dDistrib1,dDistrib2,dDistrib3,dDistrib4,dDistrib5,dDistrib6,dDistrib7,
        #'               dDistrib8,dDistrib9)
        #'
        #' # build the variable using \code{discreteDistrib} objects
        #' variable1 <- psContinuousVar$new(dom=c(1,5),splitPoints=c(1,4,5),discreteDistrib=dList,
        #'                                  parents=c('V1','V4'),parentsType=c('C','D'),
        #'                                  children='V2')
        #'
        #' # predict a new dataset
        #' dP1 <- c(5,5,4,9,5,7,8,6,6,9)
        #' dP2 <- c('b','b','c','a','b','a','c','c','a','a')
        #' variable1$predict(data=c(1,1,2,1,2,2,2,1,2,1),dataParents=as.data.frame(cbind(dP1,dP2)),
        #'                   discretize=FALSE)
        #' variable1$predict(data=c(2,4,4.3,1.5,3.9,3,4.2,4.8,2.1,4.1),
        #'                   dataParents=as.data.frame(cbind(dP1,dP2)))
        #' }
    predict = function(data=NA,dataParents=NA,discretize=TRUE) {
      # make the discretization if it's needed
      if (discretize)   {
        # check if any element of data is outside the domain
        if (min(data)<min(private$splitPoints) || max(data)>max(private$splitPoints))
          stop('The observations to predict must be inside the domain \n',call. <- FALSE)

        d <- discretizeVar(data=data,splitPoints=private$splitPoints)
        discreteData <- d[[2]]
      }
      else   discreteData <- data

      # predict as a discrete variable
      super$predict(data=discreteData,dataParents=dataParents)
    },




    #' @description
        #' Show all the fields of the \code{psContinuousVar} object on screen
    #'
    #' @param name Character with the name of the variable
    #'
    #' @examples
        #' \donttest{
        #' # necessary discreteDistrib
        #' dDistrib1 <- discreteDistrib$new(prob=c(0.2,0.3,0.5),factors=c('1','2','3'),
        #'                                  parents=c('V3'),stateParents=list(c(0,4)))
        #' dDistrib2 <- discreteDistrib$new(prob=c(0.7,0.1,0.2),factors=c('1','2','3'),
        #'                                  parents=c('V3'),stateParents=list(c(4,5)))
        #'
        #' # build the variable using \code{discreteDistrib} objects
        #' variable1 <- psContinuousVar$new(dom=c(0,8),splitPoints=c(0,2,3,8),
        #'                                  discreteDistrib=list(dDistrib1,dDistrib2),parents='V3',
        #'                                  parentsType='C',children='V4')
        #' variable2 <- psContinuousVar$new(dom=c(20,30),splitPoints=c(20,22,24,30),
        #'                                  discreteDistrib=list(dDistrib1,dDistrib2),parents='V3',
        #'                                  parentsType='C')
        #'
        #' # show on screen
        #' variable1$print(name='Test variable')
        #' variable1$print(name='Variable 2')
        #' }
    print = function(name=NA) {
      self$summary(name)
        mapply(function(x,y)   x$print(y),private$discreteDistrib,
               names(private$discreteDistrib))

      invisible(private)
    },



    #' @description
        #' Show a summary of the \code{psContinuousVar} object on screen. Not include the
        #' \code{discreteDistrib} objects
    #'
    #' @param name Character with the name of the variable
    summary = function(name=NA) {
      if (anyNA(private$dom))   cat('EMPTY PSEUDO-CONTINUOUS VARIABLE')
      else  {
        if (is.na(name))   cat('PSEUDO-CONTINUOUS VARIABLE')
        else   cat('VARIABLE ',name,'  (PSEUDO-CONTINUOUS VARIABLE)')
        cat('\n Parents:   ')
        if (all(is.na(private$parents)))   cat('-')
        else  {
          m <- mapply(function(x,y){
            p <- paste(x,' (',y,')',sep='')
            cat(p,'   ')
            invisible(x)}
            ,private$parents,private$parentsType)
        }

        if (all(is.na(private$children)))   cat('\n Children:  -')
        else   cat('\n Children: ',private$children)

        domain <- paste('[',private$dom[1],', ',private$dom[2],']',sep='')
        cat('\n The domain of the original variable is: ',domain,
            ' and the split points used in the discretization are: ',private$splitPoints)

        cat('\n The factors of the variable are: ',private$factors,'and is made of',
            private$nPieces,'discreteDistrib elements')
      }
      invisible(private)
    }



  ),


  private = list(
    dom = NULL,
    splitPoints = NULL
  ),

)


