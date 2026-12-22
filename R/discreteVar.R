
#' @title Discrete variable Class
#'
#' @description
    #' A specialized \code{\link{variable}} class to define a discrete variable. Provides
    #' methods and utilities to define a discrete variable either marginal or conditional.
    #' Contains a list of \code{discreteDistrib} objects, one of each combination of
    #' states of the parents
#'
#' @format An \code{\link[R6]{R6Class}} generator object
#'
#' @inherit variable description details
#'
#' @include variable.R discreteDistrib.R
#'
#' @import R6
#' @importFrom patchwork wrap_plots
#'
#' @export
#'
#' @examples
    #' \donttest{
    #' # necessary discreteDistrib
    #' dDistrib1 <- discreteDistrib$new(prob=c(0.1,0.7,0.2),factors=c('blue','green','yellow'),
    #'                                  parents=c('V1','V5'),stateParents=list(c(0,6),c(4,5)))
    #' dDistrib2 <- discreteDistrib$new(prob=c(0.5,0.3,0.2),factors=c('blue','green','yellow'),
    #'                                  parents=c('V1','V5'),stateParents=list(c(6,7),c(4,5)))
    #' dDistrib3 <- discreteDistrib$new(prob=c(0.1,0.1,0.8),factors=c('blue','green','yellow'),
    #'                                  parents=c('V1','V5'),stateParents=list(c(7,10),c(4,5)))
    #' dDistrib4 <- discreteDistrib$new(prob=c(0.4,0.4,0.2),factors=c('blue','green','yellow'),
    #'                                  parents=c('V1','V5'),stateParents=list(c(0,3),c(5,9)))
    #' dDistrib5 <- discreteDistrib$new(prob=c(0.4,0.5,0.1),factors=c('blue','green','yellow'),
    #'                                  parents=c('V1','V5'),stateParents=list(c(3,4),c(5,9)))
    #' dDistrib6 <- discreteDistrib$new(prob=c(0.1,0.1,0.8),factors=c('blue','green','yellow'),
    #'                                  parents=c('V1','V5'),stateParents=list(c(4,10),c(5,9)))
    #'
    #' # datasets
    #' data1 <- c('y','y','n','y','y','y','n','n','y','y','y','y','n','n','y','n','y','n','y','y',
    #'            'n','n','y','y','y','y','n','n','y','n')
    #' data2 <- c(15,22,1,37,35,30,10,6,5,2,45,21,9,1,21,12,25,33,47,50,29,11,3,21,17,19,4,31,20,7)
    #' data3 <- c(4,8,4,5,6,20,3,11,2,4,1,11,8,14,8,4,9,6,4,11,6,6,2,4,6,13,4,17,10,19)
    #'
    #' # build the variable using \code{discreteDistrib} objects
    #' variable1 <- discreteVar$new(discreteDistrib=list(dDistrib1,dDistrib2,dDistrib3,dDistrib4,
    #'                            dDistrib5,dDistrib6),parents=c('V5','V3'),parentsType=c('C','C'))
    #'
    #' # learn the variable from data
    #' variable2 <- discreteVar$new(data=data1,dataParents=as.data.frame(data2),parents=c('V1'))
    #' variable3 <- discreteVar$new(data=data1,dataParents=as.data.frame(cbind(data2,data3)),
    #'                              parents=c('V1','V2'),parentsType=c('C','C'),quick=TRUE)
    #'
    #' # show on screen
    #' variable3$print()
    #' variable1$plot(title='Variable 1')
    #' variable2$plot(color='darkgreen',ncol=2)
    #'
    #' # predict a new dataset
    #' dP1 <- c(19,5,2,30,11,10,28,7,30,6)
    #' dP2 <- c(7,4,17,10,3,9,7,3,14,18)
    #' dP3 <- c(3,1,4,0.3,9,6.4,8,4.1,9.6,0.8)
    #' dP4 <- c(5.1,8,8.2,6,4,5.3,4.9,8.5,5,7.7)
    #' variable3$predict(data=c('n','n','y','y','y','n','y','y','n','y'),
    #'                   dataParents=as.data.frame(cbind(dP1,dP2)))
    #' variable1$predict(data=c('blue','green','yellow','blue',rep('green',4),'blue','yellow'),
    #'                   dataParents=as.data.frame(cbind(dP3,dP4)))
    #'
    #' # simulate new observations
    #' variable1$simulate(n=5,dataParents=as.data.frame(cbind(dP3,dP4)))
    #' variable2$simulate(n=10,dataParents=as.data.frame(dP1))
    #' variable3$simulate(n=10,dataParents=as.data.frame(cbind(dP1,dP2)))
    #'
    #' # compute bic
    #' variable1$bic(data=c(rep('blue',3),'green','blue','green',rep('yellow',4)),
    #'               dataParents=as.data.frame(cbind(c(3,3,9,1,8,8,5,6,10,9),c(rep(5,4),8,7,7,6,4,
    #'               8))))
    #' variable2$bic(data=c('n','y','y','n','n'),dataParents=as.data.frame(c(6,43,20,33,5)))
    #' }
discreteVar = R6::R6Class("discreteVar",
  inherit = variable,

  public = list(

    #' @description
        #' Initializes a discrete variable using empirical data or pre-calculated probabilistic models.
        #' Input parameters are always validated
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
    #' @param factors Character vector with all the factors of the variable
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
    #' @param varType Character vector with the type of variable (D for discrete and P-C for
    #'   pseudo-continuous). By default, D
    #'
    #' @returns New object of class \code{discreteVar} containing:
    #' \describe{
    #'   \item{\code{varType}}{Character with the type of variable (C for continuous, D for
    #'   discrete and P-C for pseudo-continuous)}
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
        #' # necessary discreteDistrib
        #' dDistrib1 <- discreteDistrib$new(prob=c(0.2,0.2,0.2,0.4),factors=c('a','b','c','d'),
        #'                                  parents=c('V1','V2','V3'),
        #'                                  stateParents=list(c(1,5),'yes','0'))
        #' dDistrib2 <- discreteDistrib$new(prob=c(0.1,0.2,0.3,0.4),factors=c('a','b','c','d'),
        #'                                  parents=c('V1','V2','V3'),
        #'                                  stateParents=list(c(1,5),'yes','1'))
        #' dDistrib3 <- discreteDistrib$new(prob=c(0.7,0.1,0.1,0.1),factors=c('a','b','c','d'),
        #'                          parents=c('V1','V2','V3'),stateParents=list(c(1,5),'no','0'))
        #' dDistrib4 <- discreteDistrib$new(prob=c(0.3,0.1,0.4,0.2),factors=c('a','b','c','d'),
        #'                          parents=c('V1','V2','V3'),stateParents=list(c(1,5),'no','1'))
        #' dDistrib5 <- discreteDistrib$new(prob=c(0.1,0.5,0.1,0.3),factors=c('a','b','c','d'),
        #'                          parents=c('V1','V2','V3'),stateParents=list(c(5,8),'yes','0'))
        #' dDistrib6 <- discreteDistrib$new(prob=c(0.3,0.3,0.3,0.1),factors=c('a','b','c','d'),
        #'                          parents=c('V1','V2','V3'),stateParents=list(c(5,8),'yes','1'))
        #' dDistrib7 <- discreteDistrib$new(prob=c(0.1,0.1,0.6,0.2),factors=c('a','b','c','d'),
        #'                          parents=c('V1','V2','V3'),stateParents=list(c(5,8),'no','0'))
        #' dDistrib8 <- discreteDistrib$new(prob=c(0.5,0.1,0.3,0.1),factors=c('a','b','c','d'),
        #'                          parents=c('V1','V2','V3'),stateParents=list(c(5,8),'no','1'))
        #'
        #' # datasets
        #' data1 <- c(1,0,0,0,1,0,1,0,1,0,rep(1,7),0,1,0,0,0,rep(1,6),0,1,1,0,rep(1,6),0,0,1,1,1,
        #'            1,1,0,0,1,0,0,rep(1,7),0,1,1,1,0,1,0,0,1,0,1,1,1,1,0,rep(1,7),0,1,0,0,1,1,1,
        #'            0,0,rep(1,6),0,1,0,1,0,0)
        #' data2 <- c(rep('a',10),rep('b',5),rep('a',20),rep('c',40),rep('a',10),rep('b',15))
        #' data3 <- c(4,8,4,5,6,8,3,11,2,4,14,11,8,14,8,4,9,6,4,11,6,6,2,4,6,13,4,8,8,8,8,14,8,9,
        #'            7,1,6,9,8,14,13,6,14,8,8,11,8,8,10,8,4,3,4,8,11,9,6,3,9,7,3,9,3,3,11,14,11,
        #'            3,1,13,1,9,9,8,10,11,4,8,4,9,13,1,2,3,8,8,11,3,9,1,4,6,2,8,11,9,6,7,6,11)
        #'
        #' # learn the variable from data
        #' variable1 <- discreteVar$new(data=data1,dataParents=as.data.frame(cbind(data2,data3)),
        #'                              parents=c('V2','V3'),parentsType=c('D','C'))
        #' variable2 <- discreteVar$new(data=data2,dataParents=as.data.frame(data1))
        #'
        #' # build the variable using \code{discreteDistrib} objects
        #' variable3 <- discreteVar$new(discreteDistrib=list(dDistrib1,dDistrib2,dDistrib3,
        #'                    dDistrib4,dDistrib5,dDistrib6,dDistrib7,dDistrib8),
        #'                    parents=c('V1','V2','V3'),parentsType=c('C','D','D'))
        #' }
    initialize = function(discreteDistrib=NA,data=NA,factors=NA,dataParents=NA,parents=NA,
                          parentsType=NA,dataParentsMin=NA,dataParentsMax=NA,factorsParents=NA,
                          maxBinarySplits=3,maxTotalSplits=NA,quick=NA,children=NA,varType='D') {
      # if the list discreteDistrib is empty
      if (all(is.na(discreteDistrib)))   {
        if (all(is.na(data)))   {
          # if data is also empty, create an empty variable
          super$initialize(varType=varType,parents=NA,parentsType=NA,children=NA,nPieces=NA)
          private$factors <- NA
          private$discreteDistrib <- NA
        }
        else   {
          # compute the type of parents
          if (!all(is.na(parents)) && all(is.na(parentsType)))
            parentsType <- sapply(1:length(parents),function(i)  computeVarType(dataParents[,i]))

          # create an object from class variable
          super$initialize(varType=varType,parents=parents,parentsType=parentsType,
                           children=children,nPieces=NA)

          # learn the discreteDistrib elements
          private$discreteDistrib <- self$learn(data=data,factors=factors,
                              dataParents=dataParents,parents=parents,parentsType=parentsType,
                              dataParentsMin=dataParentsMin,dataParentsMax=dataParentsMax,
                              factorsParents=factorsParents,maxBinarySplits=maxBinarySplits,
                              maxTotalSplits=maxTotalSplits,quick=quick)
          nPieces <- length(private$discreteDistrib)
          names(private$discreteDistrib) <- paste0('discreteDistrib_',1:nPieces)

          # factors and number of pieces
          private$factors <- private$discreteDistrib[[1]]$getFactors()
          private$nPieces <- length(private$discreteDistrib)
        }
      }
      else   {
        # create an object from class variable
        super$initialize(varType=varType,parents=parents,parentsType=parentsType,
                         children=children,nPieces=NA)

        # complete the discrete variable
        private$discreteDistrib <- discreteDistrib
        names(private$discreteDistrib) <- paste0('discreteDistrib_',1:length(discreteDistrib))

        # factors and number of pieces
        private$factors <- private$discreteDistrib[[1]]$getFactors()
        private$nPieces <- length(private$discreteDistrib)
      }

      self$validate()
    },




    #' @description
        #' Access to the field \code{factors} that contains all the factors of the discrete
        #' variable
    #'
    #' @returns Character vector with all the factors
    getFactors = function()  {   private$factors   },




    #' @description
        #' Access to the field \code{DiscreteDistrib} that contains a list with all the conditional
        #' probability distributions of the variable
    #'
    #' @returns List of \code{DiscreteDistrib} objects, one for each combination of the states of the parents
    getDiscreteDistrib = function()  {   private$discreteDistrib   },




    #' @description
        #' Check if the all the fields of the class are well defined. Executed when an object is
        #' created. \code{parents} and \code{children} must be a character vectors, \code{parentsType}
        #' mus be a character vector (D, C or P-C), \code{discreteDistrib} must be a list and the
        #' states of the parents must cover all the options and \code{factors} must be a character
        #' vector. To be used when the object was modified
    #'
    #' @examples
        #' \donttest{
        #' # datasets
        #' data1 <- c(rep(0,40),5,4,1,rep(0,20),9,2,15,rep(0,10),10,20,9,rep(0,15),12,8,6,9,1,1)
        #' data2 <- c(rep('a',10),rep('b',40),rep('a',25),rep('b',25))
        #'
        #' # new continuous variable
        #' variable1 <- discreteVar$new(data=data2,dataParents=as.data.frame(data1),
        #'                              parents=c('V2'))
        #'
        #' # validate
        #' variable1$validate()
        #' }
    validate = function() {
      # check if the variable is not completely empty
      if (!all(is.na(private$parents)) | !all(is.na(private$parentsType)) |
          !all(is.na(private$children)) | !all(is.na(private$nPieces)) |
          !all(is.na(private$factors)) | !all(is.na(private$discreteDistrib)))  {
        # validation of class variable
        super$validate()

        # check when factors are not empty
        if (!all(is.na(private$factors)))  {
          # an object must be character
          if (!is.character(private$factors))
            stop('All the factors must be characters \n', call. <- FALSE)

          # an object cannot contain NAs
          if (sum(is.na(private$factors))>0)
            stop('All the factors must be non-missing \n', call. <- FALSE)
        }

        # check if the factors in each discreteDistrib is the same
        factorsPieces <- lapply(private$discreteDistrib,function(x)  x$getFactors())
        if (length(unique(factorsPieces))>1)
          stop('The factors in each piece must be the same', call. <- FALSE)

        # validate each discreteDistrib
        lapply(private$discreteDistrib,function(x)  x$validate())

      }
      invisible(private)
    },




    #' @description
        #' Collects all the states of the parents of the variable. In discrete and pseudo-continuous
        #' parents it includes all the factors. In continuous parents it includes a numeric vector
        #' with the split points used in the discretization
    #'
    #' @returns List with one element for each parent including their states
    stateParents = function() {
      # get all the combinations of the states included in the pieces
      stateParentsPieces <- lapply(private$discreteDistrib,function(x)  x$getStateParents())

      # select the states of each parent from every mop and combine
      states <- lapply(1:private$nParents, function(i) unique(unlist(lapply(stateParentsPieces,
                                                                            `[[`, i))))
      names(states) <- private$parents
      return(states)
    },




    #' @description
        #' Learn a discrete variable with one discrete parent from a dataset
    #'
    #' @param data Numeric or character vector with observations of the variable
    #' @param factors Character vector with all the factors of the variable
    #' @param dataParent Vector with the observations of a discrete parent
    #' @param parent Character with the name of the dsicrete parent
    #' @param factorsParent Vector with all the factors of the discrete parent
    #' @param stateParents List with the split points of each piece in the discretization of the
    #'   continuous parents. Each element in the list is a list with the split points of each parent.
    #'   Used when the discrete parent comes from a discretization of one or several
    #'   continuous parents
    #'
    #' @returns List of \code{discreteDistrib} objects, one for each factor of the parent
    #'
    #' @keywords internal
    learn1DiscrParent = function(data=NA,factors=NA,dataParent=NA,parent=NA,
                                 factorsParent=NA,stateParents=NA) {
      # calculate the factors of the variable
      if (all(is.na(factors)))   factors <- as.character(sort(unique(data)))

      # calculate the factors of the parent
      if (all(is.na(factorsParent)))   factorsParent <- sort(unique(dataParent))

      # list of discreteDistrib for each factor of the parent
      #t <- vector(mode='list',length=length(factorsParent))

      #cat('\n factorsParent en learn1DiscrParent = ',length(factorsParent))
      #print(factorsParent)

      #cat('\n stateParents = \n')
      #print(stateParents)



      t <- lapply(1:length(factorsParent), function(i) {
        # select the observations
        x <- data[dataParent==factorsParent[i]]

        #cat('\n stateParents[[',i,']] = \n')
        #print(stateParents)

        # fit a discreteDistrib checking if it has continuous parents
        if (all(is.na(stateParents)))
          return(discreteDistrib$new(data=x,factors=factors,parents=parent,
                                     stateParents=list(factorsParent[i])))
        else   return(discreteDistrib$new(data=x,factors=factors,parents=parent,
                                          stateParents=stateParents[[i]]))
      })

      #cat('\n estados de los padres de 1 \n')
      #print(t[[1]]$getStateParents())
      #print(t[[2]]$getStateParents())

      return(t)
    },




    #' @description
        #' Learn a discrete variable with one or several continuous parents from a dataset
    #'
    #' @param data Numeric or character vector with observations of the variable
    #' @param factors Character vector with all the factors of the variable
    #' @param dataParents Dataframe with the observations of all the parents
    #' @param parents Character vector with the names of the parents of the variable
    #' @param dataParentsMin,dataParentsMax Numeric vectors with minimum and maximum value of
    #'   each parent. Vectors with the same length as the number of parents. Not used elements
    #'   corresponding to discrete parent. By default, the maximum and minimum of the observations
    #'   provided
    #' @param maxBinarySplits Natural number with the maximum splits by half in the discretization
    #'   of a continuous parent. The maximum number of splits is \code{2^maxBinarySplits}. By
    #'   default, 3
    #' @param maxTotalSplits Natural number with the maximum number of pieces in the discretization
    #'   of a continuous parent. No effect when it's higher than \code{2^maxBinarySplits}. By
    #'   default, no maximum
    #' @param nData Natural number with the number of total observations of the variable. To be used
    #'   when the variable has discrete parents and this method is used with the observations that
    #'   correspond to one of the factors
    #' @param quick Boolean to decide if a efficient process to discretize the continuous parents
    #'   is used. It splits each parent into 2 halves and stop the process. By default, \code{FALSE}
    #'
    #' @returns List of \code{discreteDistrib} objects, one for each piece in the discretization
    #'   of the parents
    #'
    #' @keywords internal
    learnContinuousParents = function(data=NA,factors=NA,dataParents=NA,parents=NA,
                                      dataParentsMin=NA,dataParentsMax=NA,maxBinarySplits=3,
                                      maxTotalSplits=NA,nData=NA,quick=NA) {

      # check if all the parameters are well defined
      validateParameters = function() {
        # calculate the number of observations and check they are correct
        if (is.na(nData))   nData <<- length(data)
        else if (!is.numeric(nData) || nData<length(data))
          stop('The number of observations must be higher than the length of data \n',call.<-FALSE)
      }



      # create the initial discretization (bisection of each parent)
      initialDiscretization = function(lower,upper) {
        # mid point in each parent
        mid <- (lower + upper) / 2

        # ordered pairs
        pairs <- list(Map(c,lower,mid),Map(c,mid,upper))

        # generate all the pairwise combinations (2^n)
        comb <- expand.grid(rep(list(1:2), length(lower)))

        # list containing the discretization
        apply(comb, 1, function(row)   Map(function(p,i)  p[[i]], pairs[row], seq_along(row)))
      }



      # discretize a variable according to the split points of the continuous parents
      discretizeContinuousParents = function(splitPoints=NA) {
        # check if the number of parents is the same in dataParents and splitPoints
        s <- unique(lengths(splitPoints))
        if (length(s)>1 || s!=ncol(dataParents))
          stop('The number of parents must match in all the parameters \n', call.<-FALSE)

        # initialize the discretization
        discreteData <- vector('numeric',length=nrow(dataParents))

        # for each piece of the discretization
        discrete = lapply(1:length(splitPoints), function(i) {
          # select limits of the piece in each parent
          lowerLimits <- sapply(splitPoints[[i]], `[`, 1)
          upperLimits <- sapply(splitPoints[[i]], `[`, 2)

          # select the indices of the observations in this piece
          index <- apply(dataParents,1,function(row)
            all(as.numeric(row)>=lowerLimits & as.numeric(row)<=upperLimits))

          # apply the discretization
          discreteData[index] <- i
          #cat('\n lowerLimits = ',lowerLimits)
          #cat('\n upperLimits = ',upperLimits)
          #cat('\n discreteData dentro de la discretización = ',discreteData)
          return(discreteData)
        })

        Reduce(pmax,discrete)
      }




      # check all the parameters
      validateParameters()

      # number of parents
      nParents <- length(parents)

      # percentage of the domain using the maximum number of binary splits
      minDomSplit <- 1 / 2 ^ maxBinarySplits

      # number of initial total splits
      totalSplits <- 2 ^ nParents

      #cat('\n minDomSplit = ',minDomSplit)
      #cat('\n totalSplits = ',totalSplits)



      # split points for the initial discretization
      initialSplitPoints <- initialDiscretization(dataParentsMin,dataParentsMax)

      #cat('\n initialSplitPoints 1 = \n')
      #print(initialSplitPoints[[1]][[1]])

      #cat('\n initialSplitPoints 2 = \n')
      #print(initialSplitPoints[[2]][[1]])
      #cat('\n longitudes = ',lengths(initialSplitPoints))
      #cat('\n dataParents = \n')
      #print(dataParents)

      # discretize all the parents
      discreteParents <- discretizeContinuousParents(initialSplitPoints)
      nFactorsParent <- length(initialSplitPoints)
      #cat('\n discreteParents = ',discreteParents)
      #cat('\n initialSplitPoints = ',length(initialSplitPoints))

      # learn a variable with one discrete parent
      discreteDistrib <- self$learn1DiscrParent(data=data,factors=factors,
                              dataParent=discreteParents,parent=parents,
                              factorsParent=1:nFactorsParent,stateParents=initialSplitPoints)
      initialVariable <- discreteVar$new(discreteDistrib=discreteDistrib,parents=parents,
                                         parentsType=rep('C',nParents))
      initialDiscDistrib <- initialVariable$getDiscreteDistrib()

      # check if the quick learn is selected
      if (quick)   return(initialDiscDistrib)


      # calculate the BIC of the fit if there are observations
      if (length(data)==0)   return(initialDiscDistrib)
      else   initialBic <- initialVariable$bic(data,dataParents)

      #cat('\n initialDiscDistrib \n')
      #print(initialDiscDistrib)
      #cat('\n initialBic = ',initialBic)

      # continue splitting
      continue <- TRUE
      while (continue==TRUE)  {
        # list for the combinations of discreteDistrib, splitPoints and vector for BIC
        newDiscDistrib <- vector('list',length=totalSplits * nParents)
        newSplitPoints <- vector('list',length=totalSplits * nParents)
        newBic = vector('numeric',length=totalSplits * nParents)

        # all possible combinations
        pairs <- expand.grid(1:totalSplits,1:nParents)

        # each combination of splits and parents
        for (k in 1:nrow(pairs))  {
          # use index for splits and parents
          i <- pairs[k,1]
          j <- pairs[k,2]

          # select the split points of the parent and extend the list
          splitPoints <- initialSplitPoints
          s <- splitPoints[[i]][[j]]
          splitPoints <- append(splitPoints,list(splitPoints[[i]]),after=i)

          # split the discretization of the current parent
          splitPoints[[i]][[j]] <- c(s[1],mean(s))
          splitPoints[[i+1]][[j]] <- c(mean(s),s[2])

          # percentage of the domain in this discretization
          domSplit <- (mean(s) - s[1]) / (dataParentsMax[j] - dataParentsMin[j])

          # discretize all the parents
          discreteParents <- discretizeContinuousParents(splitPoints)
          nFactorsParent <- length(splitPoints)

          #cat('\n splitPoints = ',length(splitPoints))
          #print(splitPoints)
          #cat('\n discreteParents = ',discreteParents)

          # percentage of data in each piece
          percent <- as.numeric(table(discreteParents)) / nData
          percentInterval <- percent[i:(i+1)]

          # index in the list of variables and bic
          index <- (i-1) * nParents + j


          #cat('\n \n \n  i = ',i,'   j = ',j)
          #cat('\n domSplit = ',domSplit,' y percent =',percent)
          #cat('\n totalSplits = ',totalSplits,' y maxTotalSplits = ',maxTotalSplits)
          #cat('\n domSplit = ',domSplit,' y minDomSplit = ',minDomSplit)
          #cat('\n index = ',index)





          if (length(percent)==totalSplits+1 && min(percentInterval)>=0.05 &&
              totalSplits<maxTotalSplits && domSplit>=minDomSplit)  {
            # learn data with one continuous parent
            discreteDistrib <- self$learn1DiscrParent(data=data,factors=factors,
                                    dataParent=discreteParents,parent=parents,
                                    factorsParent=1:nFactorsParent,stateParents=splitPoints)
            newVariable <- discreteVar$new(discreteDistrib=discreteDistrib,
                                    parents=parents,parentsType=rep('C',nParents))
            newDiscDistrib[[index]] <- newVariable$getDiscreteDistrib()

            # calculate the BIC of the fit
            newBic[index] <- newVariable$bic(data,dataParents)


            #cat('\n newDiscDistrib[[',index,']] = \n')
            #print(newDiscDistrib[[index]])
            #cat('\n newBic = ',newBic)

            # update the list newSplitPoints
            newSplitPoints[[index]] <- splitPoints
          }
          else   newBic[index] <- -Inf
        }

        #cat('\n \n newBic = ',newBic)
        #cat('\n initialBic = ',initialBic)


        # choose the best split
        if (max(newBic)>initialBic)  {
          # update the variable, bic, splitPoints and number of splits
          initialDiscDistrib <- newDiscDistrib[[which.max(newBic)]]
          initialBic <- newBic[which.max(newBic)]
          initialSplitPoints <- newSplitPoints[[which.max(newBic)]]
          totalSplits <- totalSplits + 1
        }
        else   continue <- FALSE
      }

      return(initialDiscDistrib)
    },




    #' @description
        #' Learn a discrete variable with one or several discrete, continuous or pseudo-continuous
        #' parents from a dataset
    #'
    #' @param data Numeric or character vector with observations of the variable
    #' @param factors Character vector with all the factors of the variable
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
    #'
    #' @returns List of \code{discreteDistrib} objects, one for each piece in the discretization
    #'   of the parents: a factor in continuous or pseudo-continuous parents and an interval in
    #'   continuous parents
    learn = function(data=NA,factors=NA,dataParents=NA,parents=NA,parentsType=NA,
                     dataParentsMin=NA,dataParentsMax=NA,factorsParents=NA,
                     maxBinarySplits=3,maxTotalSplits=NA,quick=NA) {

      # check if all the parameters are well defined
      validateParameters = function() {
        nParents <<- length(parents)
        # data, dataParents, parents and parentsType must be specified
        if (all(is.na(data)))
          stop('The observations of the variable to learn must be included \n', call.<-FALSE)
        if (!all(is.na(parents)) & all(is.na(dataParents)))
          stop('The observations of the parents must be included \n', call.<-FALSE)
        #if ((all(is.na(parents)) & !all(is.na(parentsType))) ||
        #    (!all(is.na(parents)) & all(is.na(parentsType))))
        # stop('The name and type of parents must be included at the same time \n', call.<-FALSE)
        #if (all(is.na(parentsType)))
        #  stop('The type of parents must be included \n', call.<-FALSE)

        if (!all(is.na(parents)) && all(is.na(parentsType)))
          parentsType <<- sapply(1:nParents,  function(i)  super$computeVarType(dataParents[,i]))

        # position of each discrete and continuous parent
        posDiscrParents <<- which(parentsType!='C')
        posContParents <<- which(parentsType=='C')

        # calculate the maximum and minimum of the continuous parents
        if (all(is.na(dataParentsMin)))  {
          if (length(posContParents)==1)
            dataParentsMin <<- min(as.numeric(dataParents[,posContParents]))
          else if (length(posContParents)>1)
            dataParentsMin <<- unlist(lapply(dataParents[,posContParents],function(col)
              min(as.numeric(col))))
        }

        if (all(is.na(dataParentsMax)))  {
          if (length(posContParents)==1)
            dataParentsMax <<- max(as.numeric(dataParents[,posContParents]))
          else if (length(posContParents)>1)
            dataParentsMax <<- unlist(lapply(dataParents[,posContParents],function(col)
              max(as.numeric(col))))
        }

        # calculate the factors of the variable
        if (all(is.na(factors)))   factors <<- as.character(sort(unique(data)))

        # calculate the factors of the discrete parents
        if (!all(is.na(parents)) && all(is.na(factorsParents)))  {
          if (length(posDiscrParents)==1)
            factorsParents <<- list(sort(unique(dataParents[,posDiscrParents])))
          else
            factorsParents <<- lapply(dataParents[,posDiscrParents],unique)
        }

        # calculate the maximum total splits and check they are correct
        if (is.na(maxTotalSplits))   maxTotalSplits <<- (2 ^ maxBinarySplits) ^ nParents
        else if (!is.numeric(maxTotalSplits) || maxTotalSplits<2^nParents)
          stop('The maximum number of splits must be higher than 2 ^ nParents \n', call.<-FALSE)

        if (!is.numeric(maxBinarySplits) || maxBinarySplits<2)
          stop('The maximum number of splits in each variable must be at least 2\n',call.<-FALSE)

        # calculate quick and check it is correct
        if (is.na(quick))  quick <<- FALSE
        else if (!is.logical(quick))
          stop('The quick method of learning is a logical parameter \n', call. <- FALSE)
      }



      # add the states of the discrete parents to the learnt continuous parents discreteDistrib
      addStateParents = function(contParentsVar=NA,stateDiscParents=NA) {
        # list with the states of the parents of each discreteDistrib
        stateContParents <- lapply(contParentsVar, function(distrib)  distrib$getStateParents())

        #cat('\n estados de los padres continuos \n ')
        #print(stateContParents)

        # create a list joining the states of the discrete and continuous parents
        newStateParents = unname(lapply(stateContParents, function(s) {
          l <- vector('list',length=length(parents))
          l[posContParents] <- s
          l[posDiscrParents] <- stateDiscParents
          return(l)
        }))

        # change the states of the parents
        lapply(seq_along(contParentsVar), function(i) {
          contParentsVar[[i]]$setStateParents(newStateParents[[i]])
          contParentsVar[[i]]$setParents(parents)})

        return(contParentsVar)
      }




      # check all the parameters
      validateParameters()

      #cat('\n factorsParents aprendidos = \n')
      #print(factorsParents)


      # check if the variable has parents
      if (all(is.na(parents)))  {
        # learn as a variable with one parent
        variable <- self$learn1DiscrParent(data=data,factors=factors,
                                  dataParent=rep(1,length(data)),parent='p',factorsParent=1)
        variable[[1]]$setParents(NA)
        variable[[1]]$setStateParents(NA)
      }
      else  {
        # depending on the type and number of parents
        if (length(posDiscrParents)==0)  {
          # only continuous parents
          variable <- self$learnContinuousParents(data=data,factors=factors,dataParents=dataParents,
                                  parents=parents,dataParentsMin=dataParentsMin,dataParentsMax=dataParentsMax,
                                  maxBinarySplits=maxBinarySplits,maxTotalSplits=maxTotalSplits,quick=quick)
        }
        else  {
          if (length(posContParents)==0)  {
            # only discrete parents
            if (length(posDiscrParents)==1)  {
              # only one discrete parent
              variable <- self$learn1DiscrParent(data=data,factors=factors,
                                 dataParent=dataParents[,1],parent=parents,
                                 factorsParent=factorsParents[[1]])
            }
            else  {
              # several discrete parents
              # discretize all the discrete parents to reduce to one
              d <- super$combineDiscreteVar(dataParents,factorsParents)

              # discretized parents, their states and factors of the discretization
              discreteParents <- d[[1]]
              stateParents <- d[[2]]

              if (length(parents)>2)   t2 = Sys.time()


              variable <- self$learn1DiscrParent(data=data,factors=factors,
                                 dataParent=discreteParents,parent=parents,
                                 factorsParent=1:length(stateParents),stateParents=stateParents)


              # TIEMPO DE APRENDIZAJE CUANDO HAY MÁS DE 2 PADRES
              #if (length(parents)>2)   cat('\n   Tiempo en aprender sin combinar= ',Sys.time()-t2)
            }
          }
          else  {
            # discrete and continuous parents
            if (length(posDiscrParents)>1)  {
              # several discrete parents
              d <- super$combineDiscreteVar(dataParents[,posDiscrParents],factorsParents)

              # discretized parents, their states and factors of the discretization
              discreteParents <- d[[1]]
              stateDiscParents <- d[[2]]
              #cat('\n padre discreto = ',discreteParents)
              #cat('\n estados de los padres discretizados = \n ')
              #print(stateDiscParents)

              # initialize the list of discreteDistrib
              variable <- vector('list',length=0)

              # for each combination of factors of the discrete parents
              for (i in 1:length(stateDiscParents))  {
                # select the observations of the current factor
                s <- discreteParents==i
                dataFactor <- data[s]
                dataParentFactor <- as.data.frame(dataParents[s,posContParents])
                #cat('\n datos del factor',i,'= ',dataFactor)

                # learn the continuous parents of each factor
                contParentsVar <- self$learnContinuousParents(data=dataFactor,
                    factors=factors,dataParents=dataParentFactor,parents=parents[posContParents],
                    dataParentsMin=dataParentsMin,dataParentsMax=dataParentsMax,
                    maxBinarySplits=maxBinarySplits,maxTotalSplits=maxTotalSplits,
                    nData=length(data),quick=quick)
                #cat('\n variable de padres continuos para el factor',i,'= \n ')
                #print(contParentsVar)

                # add the new parent and state of the parent of the discrete variable
                newDiscreteDistrib <- addStateParents(contParentsVar,stateDiscParents[[i]])

                # add the new discreteDistrib to the general list
                variable <- append(variable,newDiscreteDistrib)
              }
            }
            else  {
              # only one discrete parent
              discreteParents <- dataParents[,posDiscrParents]

              #cat('\n padre discreto = ',discreteParents)
              #cat('\n estados de los padres discretizados = \n ')
              #print(stateParents)
              #cat('\n estados de los padres antes de discretizar = \n')
              #print(factorsParents)

              # initialize the list of mops
              variable <- vector('list',length=0)

              # for each factor of the discrete parent
              for (i in 1:length(factorsParents[[1]]))  {
                # select the observations of the current factor
                s <- discreteParents==factorsParents[[1]][i]
                dataFactor <- data[s]
                dataParentFactor <- as.data.frame(dataParents[s,posContParents])
                #cat('\n datos del factor',i,'= ',dataFactor)

                # learn the continuous parents of each factor
                contParentsVar <- self$learnContinuousParents(data=dataFactor,
                    factors=factors,dataParents=dataParentFactor,parents=parents[posContParents],
                    dataParentsMin=dataParentsMin,dataParentsMax=dataParentsMax,
                    maxBinarySplits=maxBinarySplits,maxTotalSplits=maxTotalSplits,
                    nData=length(data),quick=quick)
                #cat('\n variable de padres continuos para el factor',i,'= \n ')
                #print(contParentsVar)

                # add the new parent and state of the parent of the discrete variable
                newDiscreteDistrib <- addStateParents(contParentsVar,
                                                      list(factorsParents[[1]][i]))

                # add the new discreteDistrib to the general list
                variable <- append(variable,newDiscreteDistrib)
              }
            }
          }
        }
      }


      return(variable)
    },






    #' @description
        #' Predict a \code{discreteVar} object using a dataset containing new observations of
        #' the variable and its parents. Error if the observations do not belong to any of the
        #' factors of the variable or dataset is not well defined
    #'
    #' @param data Numeric or character vector with new observations of the variable
    #' @param dataParents Dataframe with new observations of all the parents
    #'
    #' @returns Vector with the same length of \code{data} for the predictions
    #'
    #' @examples
        #' \donttest{
        #' # necessary discreteDistrib
        #' dDistrib1 <- discreteDistrib$new(prob=c(0.7,0.3),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('yes','a'))
        #' dDistrib2 <- discreteDistrib$new(prob=c(0.1,0.9),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('yes','b'))
        #' dDistrib3 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('yes','c'))
        #' dDistrib4 <- discreteDistrib$new(prob=c(0.4,0.6),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('no','a'))
        #' dDistrib5 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('no','b'))
        #' dDistrib6 <- discreteDistrib$new(prob=c(0.2,0.8),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('no','c'))
        #'
        #' # build the variable using discreteDistrib objects
        #' variable1 <- discreteVar$new(discreteDistrib=list(dDistrib1,dDistrib2,dDistrib3,
        #'                              dDistrib4,dDistrib5,dDistrib6),parents=c('V4','V5'),
        #'                              parentsType=c('D','D'),children=c('V7','V8'))
        #'
        #' # predict a new dataset
        #' dP1 <- c(rep('yes',5),'no','no','yes','yes',rep('no',3),rep('yes',5),rep('yes',3))
        #' dP2 <- c(rep('a',10),'b','a','b',rep('a',4),rep('b',3))
        #' variable1$predict(data=c('f1','f2','f1',rep('f2',8),rep('f1',5),'f2','f2','f1','f2'),
        #'                   dataParents=as.data.frame(cbind(dP1,dP2)))
        #' }
    predict = function(data=NA,dataParents=NA) {
      # check if the variable has parents
      if (all(is.na(private$parents)))   private$discreteDistrib[[1]]$predict(data)
      else  {
        if (all(is.na(dataParents)) || all(is.na(data)))
          stop('The observations of the variable and parents must be specified \n',call.<-FALSE)

        # select the discreteDistrib that corresponds to each observation
        position <- self$selectDiscreteDistrib(dataParents=dataParents)
        #total <- unique(position)

        #cat('\n position = ',position)
        #cat('\n total = ',total)

        # prediction in the used discreteDistrib
        mapply(function(pos,d)  private$discreteDistrib[[pos]]$predict(d),position,data)
      }
    },




    #' @description
        #' Show all the fields of the \code{discreteVar} object on screen
    #'
    #' @param name Character with the name of the variable
    #'
    #' @examples
        #' \donttest{
        #' # necessary discreteDistrib
        #' dDistrib1 <- discreteDistrib$new(prob=c(0.7,0.3),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('yes','a'))
        #' dDistrib2 <- discreteDistrib$new(prob=c(0.1,0.9),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('yes','b'))
        #' dDistrib3 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('yes','c'))
        #' dDistrib4 <- discreteDistrib$new(prob=c(0.4,0.6),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('no','a'))
        #' dDistrib5 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('no','b'))
        #' dDistrib6 <- discreteDistrib$new(prob=c(0.2,0.8),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('no','c'))
        #'
        #' # build the variable using discreteDistrib objects
        #' variable1 <- discreteVar$new(discreteDistrib=list(dDistrib1,dDistrib2,dDistrib3,
        #'                              dDistrib4,dDistrib5,dDistrib6),parents=c('V4','V5'),
        #'                              parentsType=c('D','D'),children=c('V7','V8'))
        #'
        #' # show on screen
        #' variable1$print(name='Test variable')
        #' }
    print = function(name=NA) {
      self$summary(name)
      mapply(function(x,y)   x$print(y),private$discreteDistrib,
             names(private$discreteDistrib))

      invisible(private)
    },





    #' @description
        #' Show a summary of the \code{discreteVar} object on screen. Not include the
        #' \code{discreteDistrib} objects
    #'
    #' @param name Character with the name of the variable
    summary = function(name=NA) {
      if (anyNA(private$dom))   cat('EMPTY DISCRETE VARIABLE')
      else  {
        if (is.na(name))   cat('DISCRETE VARIABLE')
        else   cat('VARIABLE ',name,'  (DISCRETE VARIABLE)')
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

        cat('\n The factors of the variable are: ',private$factors,'and is made of',
            private$nPieces,'discreteDistrib elements')
      }
      invisible(private)
    },




    #' @description
        #' Create a \code{ggplot2} object to represent all the \code{discreteDistrib} objects
    #'
    #' @param print Boolean to decide if the plot is shown on screen. By default, \code{TRUE}
    #' @param ncol Natural number to specify the number of columns to plot
    #' @param color Color of the lines (in HEX). By default, a combination of warm colors
    #' @param title Title of the plot
    #'
    #' @returns \code{patchwork} package object to plot
    #'
    #' @examples
        #' \donttest{
        #' # necessary discreteDistrib
        #' dDistrib1 <- discreteDistrib$new(prob=c(0.7,0.3),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('yes','a'))
        #' dDistrib2 <- discreteDistrib$new(prob=c(0.1,0.9),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('yes','b'))
        #' dDistrib3 <- discreteDistrib$new(prob=c(0.5,0.5),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('yes','c'))
        #' dDistrib4 <- discreteDistrib$new(prob=c(0.4,0.6),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('no','a'))
        #' dDistrib5 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('no','b'))
        #' dDistrib6 <- discreteDistrib$new(prob=c(0.2,0.8),factors=c('f1','f2'),
        #'                                  parents=c('V4','V5'),stateParents=list('no','c'))
        #'
        #' # build the variable using discreteDistrib objects
        #' variable1 <- discreteVar$new(discreteDistrib=list(dDistrib1,dDistrib2,dDistrib3,
        #'                              dDistrib4,dDistrib5,dDistrib6),parents=c('V4','V5'),
        #'                              parentsType=c('D','D'),children=c('V7','V8'))
        #'
        #' # show on screen
        #' variable1$plot(title='Test variable')
        #' variable1$plot(ncol=2,color='darkblue',title='Test variable')
        #' }
    plot = function(print=TRUE,ncol=3,color=NA,title=NULL) {
      # select colors
      if (all(is.na(color)))   color <- heat.colors(length(private$discreteDistrib))

      # create the plot of each discreteDistrib
      if (length(private$discreteDistrib)==1)
        multiPlot <- private$discreteDistrib[[1]]$plot(print=print,color=color,
                                      title=names(private$discreteDistrib))
      else if (length(private$discreteDistrib)>1)  {
        p <- mapply(function(x,y,z)   x$plot(print=FALSE,color=z,title=y),
                  private$discreteDistrib,names(private$discreteDistrib),color,SIMPLIFY=FALSE)

        # organize all the plots in a matrix
        multiPlot <- patchwork::wrap_plots(p,ncol=ncol)

        if (print)   print(multiPlot)
      }

      return(multiPlot)
    },




    #' @description
        #' Simulate observations of a \code{discreteVar} object
    #'
    #' @param n Natural number with the number of observations to simulate
    #' @param dataParents Dataframe with the observations of all the parents
    #' @param seed Seed for random probabilities
    #'
    #' @returns Vector with \code{n} simulated observations
    #'
    #' @examples
        #' \donttest{
        #' # datasets
        #' data1 <- c('y','y','n','y','y','y','n','n','y','y','y','y','n','n','y','n','y','n','y',
        #'            'y','n','n','y','y','y','y','n','n','y','n')
        #' data2 <- c(15,22,1,37,35,30,10,6,5,2,45,21,9,1,21,12,25,33,47,50,29,11,3,21,17,19,4,31,
        #'            20,7)
        #' data3 <- c(4,8,4,5,6,20,3,11,2,4,1,11,8,14,8,4,9,6,4,11,6,6,2,4,6,13,4,17,10,19)
        #'
        #' # learn the variable from data
        #' variable1 <- discreteVar$new(data=data1,dataParents=as.data.frame(data2),
        #'                              parents=c('V1'))
        #' variable2 <- discreteVar$new(data=data1,dataParents=as.data.frame(cbind(data2,data3)),
        #'                              parents=c('V1','V2'),parentsType=c('C','C'),quick=TRUE)
        #'
        #' # simulate new observations
        #' variable1$simulate(n=10,dataParents=as.data.frame(c(25,31,29,2,9,11,6,12,48,30)))
        #' variable2$simulate(n=10,dataParents=as.data.frame(cbind(c(41,32,8,29,5,49,17,38,9,21),
        #'                    c(5,4,18,11,2,9,18,12,8,10))))
        #' }
    simulate = function(n=NA,dataParents=NA,seed=NA)  {
      if (all(is.na(n)))   stop('The number of observations must be specified \n', call.<-FALSE)

      # check if the variable has parents
      if (all(is.na(private$parents)))   private$discreteDistrib[[1]]$simulate(n=n,seed=seed)
      else  {
        if (all(is.na(dataParents)))
          stop('The observations of the parents must be specified \n', call. <- FALSE)

        # select the discreteDistrib that corresponds to each observation
        position <- self$selectDiscreteDistrib(dataParents=dataParents)

        #cat('\n position = ',position)
        # number of observations in each discreteDistrib
        extendedPos <- c(position,1:length(private$discreteDistrib))
        nDiscreteDistrib <- as.data.frame(table(extendedPos))[,2] - 1

        #cat('\n nDiscreteDistrib = ',nDiscreteDistrib,'\n \n ')


        # simulate each mop
        simDiscreteDistrib <- mapply(function(discreteDistrib,n)
          discreteDistrib$simulate(n=n,seed=seed), private$discreteDistrib,nDiscreteDistrib)

        #cat('\n simDiscreteDistrib = \n')
        #print(simDiscreteDistrib)



        simulate <- rep(NA,n)
        for (i in 1:length(private$discreteDistrib))
          simulate[position==i] <- simDiscreteDistrib[[i]]

        return(simulate)
      }
    },




    #' @description
        #' Calculate the BIC of a \code{discreteVar} object in a dataset
    #'
    #' @param data Vector with the observations of the discrete variable
    #' @param dataParents Dataframe with the observations of all the parents
    #'
    #' @returns BIC in the dataset
    #'
    #' @examples
        #' \donttest{
        #' # datasets
        #' data1 <- c('y','y','n','y','y','y','n','n','y','y','y','y','n','n','y','n','y','n','y',
        #'            'y','n','n','y','y','y','y','n','n','y','n')
        #' data2 <- c(15,22,1,37,35,30,10,6,5,2,45,21,9,1,21,12,25,33,47,50,29,11,3,21,17,19,4,31,
        #'            20,7)
        #' data3 <- c(4,8,4,5,6,20,3,11,2,4,1,11,8,14,8,4,9,6,4,11,6,6,2,4,6,13,4,17,10,19)
        #'
        #' # learn the variable from data
        #' variable1 <- discreteVar$new(data=data1,dataParents=as.data.frame(data2),
        #'                              parents=c('V1'))
        #' variable2 <- discreteVar$new(data=data1,dataParents=as.data.frame(cbind(data2,data3)),
        #'                              parents=c('V1','V2'),parentsType=c('C','C'),quick=TRUE)
        #'
        #' # simulate new observations
        #' variable1$bic(data=c('y',rep('n',4),'y','y','n','y','n'),
        #'               dataParents=as.data.frame(c(25,31,29,2,9,11,6,12,48,30)))
        #' variable2$bic(data=c(rep('y',3),rep('n',4),rep('y',3)),
        #'               dataParents=as.data.frame(cbind(c(41,32,8,29,5,49,17,38,9,21),
        #'               c(5,4,18,11,2,9,18,12,8,10))))
        #' }
    bic = function(data=NA,dataParents=NA) {
      # check if the variable has parents
      if (all(is.na(private$parents))) {
        if (all(is.na(data)))
          stop('The observations of the variable must be specified \n', call. <- FALSE)

        private$discreteDistrib[[1]]$bic(data)
      }
      else  {
        if (all(is.na(dataParents)) || all(is.na(data)))
          stop('The observations of the variable and parents must be specified\n',call.<-FALSE)

        # select the mop that corresponds to each observation and all the mops
        position <- self$selectDiscreteDistrib(dataParents=dataParents)
        total <- unique(position)

        # bic in each of the used discreteDistrib
        sum(sapply(total,function(i) private$discreteDistrib[[i]]$bic(data[which(position==i)])))
      }
    },




    #' @description
        #' Select the probability distribution from the \code{discreteDistrib} list that corresponds
        #' to a given combination of states of the parents of the variable. One position for each
        #' observation of the parents
    #'
    #' @param dataParents Dataframe with the observations of all the parents
    #'
    #' @returns Numeric vector with the positions of the  probability distribution from the
    #'   \code{discreteDistrib} objects
    #'
    #' @keywords internal
    selectDiscreteDistrib = function(dataParents=NA) {
      # list with the state of the parents of each mop
      stateParents <- lapply(private$discreteDistrib, function(d)  d$getStateParents())
      #cat('\n \n \n stateParents \n ')
      #print(private$discreteDistrib[[1]]$getStateParents())
      #print(stateParents)


      # for each observation of the dataframe
      positions <- lapply(1:nrow(dataParents), function(i) {
        obs <- as.list(dataParents[i,])

        # discrete and continuous parents
        discrete <- which(private$parentsType!='C')
        continuous <- which(private$parentsType=='C')

        # number of parents that correspond to the observation
        if (length(discrete)==1)   {
          nDiscrete <- vapply(stateParents, function(st)
            sum(obs[[discrete]]==st[[discrete]]),integer(1))



          #cat('\n st = \n ')
          #print(stateParents[[1]])
          #cat('\n obs = \n')
          #print(obs)
          #cat('\n primera componente = ',obs[[1]]==stateParents[[1]][[1]])
          #cat('\n primera componente = ',identical(obs[[1]],stateParents[[1]][[1]]))
        }
        else if (length(discrete)>1)
          nDiscrete <- vapply(stateParents, function(st)
            sum(mapply(function(a,b)  a==b,obs[discrete],st[discrete])),integer(1))
          #nDiscrete <- vapply(stateParents, function(st)
          #  sum(mapply(identical,obs[discrete],st[discrete])),integer(1))
        else   nDiscrete <- 0

        if (length(continuous)>0)
          nContinuous <- sapply(stateParents, function(st) sum(sapply(continuous,function(j)
            as.numeric(obs[[j]]) >= st[[j]][1] && as.numeric(obs[[j]]) <= st[[j]][2])))
        else   nContinuous <- 0


        #cat('\n private$parentsType = ',private$parentsType)
        #cat('\n obs = ',obs)
        #cat('\n nDiscrete = ',nDiscrete,' y nContinuous = ',nContinuous)

        # total number of parents in each discreteDistrib
        nParentsIn <- nDiscrete + nContinuous

        # one of the discreteDistrib contains all the parents
        discDistribPosition <- which(nParentsIn==private$nParents)

        #cat('\n discDistribPosition = ',discDistribPosition)

        if (length(discDistribPosition)>=1)   return(discDistribPosition[1])
        else    stop('The states of the parents do not cover all the options \n',call.<-FALSE)
      })

      return(unname(unlist(positions)))
    }



  ),


  private = list(
    factors = NULL,
    discreteDistrib = NULL
  ),

)





