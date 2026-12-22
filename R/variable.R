
#' @title Variable Class
#'
#' @description
    #' Base class to model the fit of a variable. It provides methods and utilities shared
    #' by continuous, pseudo-continuous and discrete variables, which are inherited
#'
#' @format An \code{\link[R6]{R6Class}} generator object
#'
#' @import R6
#'
#' @export
#'
#' @name variable
variable = R6::R6Class("variable",
  public = list(

    #' @description
        #' Initializes a new instance of the \code{variable} base class using the
        #' information about parents and children. Input parameters are always validated
    #'
    #' @param varType Character vector with the type of variable (C for continuous, D for
    #'   discrete and P-C for pseudo-continuous)
    #' @param dataParents Dataframe with the observations of the parents of the variable, if they exist
    #' @param parents Character vector with the names of the parents of the variable
    #' @param parentsType Character vector with the type of variable of each parent (C for
    #'   continuous, D for discrete and P-C for pseudo-continuous)
    #' @param children Character vector with the names of the children of the variable
    #' @param nPieces Natural number with the number of combinations of the states of the parents
    #'
    #' @returns New object of class \code{continuousVar} containing:
    #' \describe{
    #'   \item{\code{varType}}{Character with the type of variable (C for continuous, D for
    #'   discrete and P-C for pseudo-continuous)}
    #'   \item{\code{parents}}{Character vector with the names of the parents}
    #'   \item{\code{parentsType}}{Character vector with the type of variable of each parent
    #'   (C for continuous, D for discrete and P-C for pseudo-continuous)}
    #'   \item{\code{nParentsDisc},\code{nParentsCont},\code{nParentsPsCont}}{Natural number
    #'   with he number of parents of each type}
    #'   \item{\code{nPieces}}{Natural number with the number of \code{mop} or \code{discreteDistrib}
    #'   objects}
    #'   \item{\code{children}}{Character vector with the names of the children}
    #' }
    #' @examples
        #' # new variables
        #' variable1 <- variable$new(varType='P-C',parents=c('V1','V3'),parentsType=c('P-C','D'),
        #'                           children=c('V4','V5','V6'))
        #' variable2 <- variable$new(varType='C',parents=c('V5'),parentsType=c('C'),
        #'                           children=c('V4'))
    initialize = function(varType=NA,dataParents=NA,parents=NA,parentsType=NA,children=NA,
                          nPieces=NA){
      private$varType <- varType
      private$parents <- parents
      private$parentsType <- parentsType
      private$children <- children
      private$nPieces <- nPieces

      # number of discrete and continuous parents
      if (!all(is.na(parentsType)))   {
        private$nParentsDisc <- sum(parentsType=='D')
        private$nParentsCont <- sum(parentsType=='C')
        private$nParentsPsCont <- sum(parentsType=='P-C')
        private$nParents <- length(parentsType)
      }
      else   {
        private$nParentsDisc <- NA
        private$nParentsCont <- NA
        private$nParentsPsCont <- NA
        private$nParents <- NA
      }

      self$validate()
    },




    #' @description
        #' Access to the field \code{varType} that contains the type of variable
    #'
    #' @returns Character with the type of variable (C for continuous, D for
    #'   discrete and P-C for pseudo-continuous)
    getVarType = function()  {   private$varType   },




    #' @description
        #' Access to the field \code{parents} that contains the names of the parents
    #'
    #' @returns Character vector with the names of the parents
    getParents = function()  {   private$parents   },




    #' @description
        #' Access to the field \code{nParents} that contains the number of parents
    #'
    #' @returns Natural number with the number of parents
    getNParents = function()  {   private$nParents   },




    #' @description
        #' Access to the field \code{nParentsDisc} that contains the number of discrete parents
    #'
    #' @returns Natural number with the number of discrete parents
    getNParentsDisc = function()  {   private$nParentsDisc   },




    #' @description
        #' Access to the field \code{nParentsCont} that contains the number of continuous parents
    #'
    #' @returns Natural number with the number of continuous parents
    getNParentsCont = function()  {   private$nParentsCont   },




    #' @description
        #' Access to the field \code{nParentsPsCont} that contains the number of pseudo-continuous parents
    #'
    #' @returns Natural number with the number of pseudo-continuous parents
    getNParentsPsCont = function()  {   private$nParentsPsCont   },




    #' @description
        #' Access to the field \code{parentsType} that contains the type of parents
    #'
    #' @returns Character vector with the type of parents (C for continuous, D for
    #'   discrete and P-C for pseudo-continuous)
    getParentsType = function()  {   private$parentsType   },




    #' @description
        #' Access to the field \code{children} that contains the names of the children
    #'
    #' @returns Character vector with the names of the children
    getChildren = function()  {   private$children   },




    #' @description
        #' Access to the field \code{nPieces} that contains the number of \code{mop} or
        #' \code{discreteDistrib} objects
    #'
    #' @returns Natural number with the number of \code{mop} or \code{discreteDistrib} objects
    getNPieces = function()  {   private$nPieces   },




    #' @description
        #' Check if the all the fields of the class are well defined. Executed when an object is
        #' created. \code{varType} must be a character (D, C or P-C),\code{parents} must be a
        #' character vector, \code{parentsType} must be a character vector with the same length
        #' as \code{parents} (D, C or P-C) and \code{children} must be a character vector
    validate = function() {
      if (!all(is.na(private$varType)) | !all(is.na(private$parents)) | !all(is.na(private$parentsType)) |
          !all(is.na(private$children)) | !all(is.na(private$nPieces)))  {
        # check when parents are not empty
        if (!all(is.na(private$parents)))  {
          # an object must be character
          if (!is.character(private$parents))
            stop('All the parents must be characters \n', call. <- FALSE)

          # an object cannot contain NAs
          if (sum(is.na(private$parents))>0)
            stop('All the parents must be non-missing \n', call. <- FALSE)
        }

        # check when children are not empty
        if (!all(is.na(private$children)))  {
          # an object must be character
          if (!is.character(private$children))
            stop('All the children must be characters \n', call. <- FALSE)

          # an object cannot contain NAs
          if (sum(is.na(private$children))>0)
            stop('All the children must be non-missing \n', call. <- FALSE)
        }

        # the number of parents is the same in all the parameters
        if (!all(is.na(private$parents)) & !all(is.na(private$parentsType)))  {
          nP <- c(length(private$parents),length(private$parentsType),private$nParents)
          if (max(diff(nP))>0)
            stop('All the parameters related to parents must have the same length \n',
                 call.<-FALSE)
        }


        # check the type of variables in varType
        options <- c('C','D','P-C')
        if (!is.na(private$varType) && !all(private$varType %in% options))
          stop('The type of variable must be: C (continuous), D (discrete) or P-C (pseudo-continuous) \n',
               call.<-FALSE)

        # check the type of variables in parents
        if (!all(is.na(private$parentsType)) && !all(private$parentsType %in% options))
          stop('The type of variable must be: C (continuous), D (discrete) or P-C (pseudo-continuous) \n',call.<-FALSE)
      }

      invisible(private)
    },




    #' @description
        #' Combine several discrete parents to reduce to a parent. Each combination of factors
        #' of the parents is converted in one factor of the final variable
    #'
    #' @param dataDiscreteVar Dataframe with the observations of all the discrete variables
    #' @param factorsParents List with all the factors of each discrete variable
    #'
    #' @returns List containing:
    #' \describe{
    #'   \item{\code{discreteData}}{Numeric vector with the new variable. One factor per combination
    #'   of factors of the initial variables}
    #'   \item{\code{stateParents}}{List with all the combination of factors of the initial variables}
    #' }
    #'
    #' @keywords internal
    combineDiscreteVar2 = function(dataDiscreteVar=NA,factorsParents=NA) {
     # initialize the discretization
     discreteData <- vector('numeric',length=nrow(dataDiscreteVar))

     # list with the factors of each discrete parent
     if (all(is.na(factorsParents)))
       comb <- expand.grid(lapply(dataDiscreteVar,function(col)  sort(unique(col))))
     else   comb <- expand.grid(factorsParents)

     # for each piece of the discretization
     discrete <- lapply(1:nrow(comb), function(i) {
       # select the indices of the observations in this piece
       index <- apply(dataDiscreteVar,1,function(row)  all(row==comb[i,]))

       # apply the discretization
       discreteData[index] <- i

       return(discreteData)
     })

     # add the vectors
     discreteData <- Reduce(pmax,discrete)

     # create a list with the combinations of states of the parents
     stateParents <- apply(comb,1,as.list)

     return(list(discreteData,stateParents))
    },




    #' @description
        #' Combine several discrete parents to reduce to a parent. Each combination of factors
        #' of the parents is converted in one factor of the final variable
        #'
    #' @param dataDiscreteVar Dataframe with the observations of all the discrete variables
    #' @param factorsParents List with all the factors of each discrete variable
    #'
    #' @returns List containing:
    #' \describe{
    #'   \item{\code{discreteData}}{Numeric vector with the new variable. One factor per combination
    #'   of factors of the initial variables}
    #'   \item{\code{stateParents}}{List with all the combination of factors of the initial variables}
    #' }
    #'
    #' @keywords internal
    combineDiscreteVar = function(dataDiscreteVar=NA,factorsParents=NA) {
      # initialize the discretization
      discreteData <- vector('numeric',length=nrow(dataDiscreteVar))

      # list with the factors of each discrete parent
      if (all(is.na(factorsParents)))
        comb <- expand.grid(lapply(dataDiscreteVar,function(col)  sort(unique(col))))
      else   {
        factorsParents <- lapply(factorsParents,sort)
        comb <- expand.grid(factorsParents)
      }

      # add all the combinations to data
      dataExt <- rbind(dataDiscreteVar,comb)

      # combine the variables and select the original rows
      inter <- as.integer(interaction(dataExt,drop=TRUE))
      discreteData <- inter[1:nrow(dataDiscreteVar)]

      # create a list with the combinations of states of the parents
      stateParents <- apply(comb,1,as.list)

      return(list(discreteData,stateParents))
    },




    #' @description
        #' Learn a variable from a dataset. The type of variable can be specified or it will be
        #' computed. It can be marginal or conditioned distribution. If the dataset of the parents
        #' is provided, a conditional distribution to any type of variables is computed
    #'
    #' @param varType Character vector with the type of variable (C for continuous, D for
    #'   discrete and P-C for pseudo-continuous)
    #' @param data Numeric vector with observations to fit the tMoP
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided. Used in continuous variables
    #' @param factors Character vector with all the factors of the variable. Used in discrete variables
    #' @param maxDegree Maximum degree for the polynomial fit. By default, 7. Used in continuous
    #'   variables
    #' @param discretize Boolean to decide if the discretization has to be done in pseudo-continuous
    #'   variables. By default, \code{TRUE}. Used in pseudo-continuous variables
    #' @param dom Numeric vector of length 2 with the domain of the variable (min,max). Used in
    #'   continuous variables
    #' @param nFactors Natural number with the number of factors to use in the discretization. By
    #'   default, 5. Used in pseudo-continuous variables
    #' @param discretizeMethod Character with the type of discretization. Options:
    #'   \code{equal-width}, \code{equal-frequency} or \code{other} in case the split points are
    #'   specified. By defautl, \code{equal-width}. Used in pseudo-continuous variables
    #' @param splitPoints Numeric vector with the points to use in the discretization in case it
    #'   is specified by the user. Must be sorted and include the extremes of the domain. Used in
    #'   pseudo-continuous variables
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
    #' @param quickTmop Boolean to decide if a efficient process to learn each tMoP is used. It
    #'   reduces the number of kernel points and simplify its computing and set the degree of
    #'   the polynomials. By default, \code{FALSE}
    #' @param children Character vector with the names of the children of the variable
    #'
    #' @returns Class \code{variable} object and an object of the class that correspond to the
    #'   type of variable: \code{discreteVar}, \code{continuousVar}, \code{psContinuousVar}
    #'
    #' @examples
        #' \donttest{
        #' # necessary variable
        #' variable1 <- variable$new()
        #'
        #' # datasets
        #' data1 <- c(1,0,0,0,1,0,1,0,1,0,rep(1,7),0,1,0,0,0,rep(1,6),0,1,1,0,rep(1,6),0,0,1,1,1,
        #'            1,1,0,0,1,0,0,rep(1,7),0,1,1,1,0,1,0,0,1,0,1,1,1,1,0,rep(1,7),0,1,0,0,1,1,1,
        #'            0,0,rep(1,6),0,1,0,1,0,0)
        #' data2 <- c(22.08,22.67,29.58,21.67,20.17,15.83,17.42,58.67,27.83,55.75,33.50,41.42,
        #'            20.67,34.92,58.58,48.08,29.58,18.92,20.00,22.42,28.17,19.17,41.17,41.58,
        #'            19.50,32.75,22.50,33.17,30.67,23.08,27.00,20.42,52.33,23.08,42.83,74.83,
        #'            25.00,39.58,47.75,47.42,23.17,22.58,26.75,63.33,23.75,20.75,24.50,16.17,
        #'            29.50,52.83,32.33,21.08,28.17,19.00,27.58,27.83,40.00,37.33,42.50,56.75,
        #'            43.17,23.75,18.50,40.83,24.50,42.00,19.50,21.50,31.25,27.25,48.75,30.42,
        #'            29.42,28.25,40.25,36.50,25.58,29.83,23.08,32.17,25.17,35.17,18.58,39.92,
        #'            23.42,37.58,24.75,47.00,34.17,22.17,27.75,42.75,28.67,36.25,18.17,21.25,
        #'            38.92,31.83,17.33,20.42)
        #' data3 <- c(4,8,4,5,6,8,3,11,2,4,14,11,8,14,8,4,9,6,4,11,6,6,2,4,6,13,4,8,8,8,8,14,8,9,
        #'            7,1,6,9,8,14,13,6,14,8,8,11,8,8,10,8,4,3,4,8,11,9,6,3,9,7,3,9,3,3,11,14,11,
        #'            3,1,13,1,9,9,8,10,11,4,8,4,9,13,1,2,3,8,8,11,3,9,1,4,6,2,8,11,9,6,7,6,11)
        #' data4 <- c(rep(0,40),5,4,1,rep(0,20),9,2,15,rep(0,10),10,20,9,rep(0,15),12,8,6,9,1,1)
        #'
        #' # learn a discrete variable
        #' variable2 <- variable1$learn(data=data1,dataParents=as.data.frame(data3),parents='V3',
        #'                              parentsType='C',children='V6')
        #' variable3 <- variable1$learn(data=data1)
        #'
        #' # learn a continuous variable
        #' variable4 <- variable1$learn(data=data4,dataParents=cbind(data1,data2),
        #'                              parents=c('V2','V3'))
        #' variable5 <- variable1$learn(data=data2,maxDegree=3,dataParents=
        #'                              as.data.frame(cbind(data3,data4)),parents=c('V1','V2'),
        #'                              maxTotalSplits=5,quick=TRUE,quickTmop=TRUE)
        #' }
    learn = function(varType=NA,data=NA,dataMin=NA,dataMax=NA,factors=NA,maxDegree=7,
                     discretize=NA,dom=NA,nFactors=NA,discretizeMethod=NA,splitPoints=NA,
                     dataParents=NA,parents=NA,parentsType=NA,dataParentsMin=NA,
                     dataParentsMax=NA,factorsParents=NA,maxBinarySplits=3,maxTotalSplits=NA,
                     quick=NA,quickTmop=NA,children=NA) {
      # calculate the varType
      if (all(is.na(varType)))   varType <- computeVarType(data)
      if (varType=='C')
        continuousVar$new(data=data,dataMin=dataMin,dataMax=dataMax,maxDegree=7,
                    dataParents=dataParents,parents=parents,parentsType=parentsType,
                    dataParentsMin=dataParentsMin,dataParentsMax=dataParentsMax,
                    factorsParents=factorsParents,maxBinarySplits=3,maxTotalSplits=maxTotalSplits,
                    quick=quick,quickTmop=quickTmop,children=children)
      else if (varType=='D')
        discreteVar$new(data=data,factors=factors,dataParents=dataParents,parents=parents,
                        parentsType=parentsType,dataParentsMin=dataParentsMin,
                        dataParentsMax=dataParentsMax,factorsParents=factorsParents,
                        maxBinarySplits=3,maxTotalSplits=maxTotalSplits,quick=quick,
                        children=children)
      else if (varType=='P-C')
        psContinuousVar$new(data=data,discretize=discretize,factors=factors,dom=dom,
                    nFactors=nFactors,discretizeMethod=discretizeMethod,splitPoints=splitPoints,
                    dataParents=dataParents,parents=parents,parentsType=parentsType,
                    dataParentsMin=dataParentsMin,dataParentsMax=dataParentsMax,
                    factorsParents=factorsParents,maxBinarySplits=3,maxTotalSplits=maxTotalSplits,
                    quick=quick,children=children)
      else
        stop('varType must be C, D or P-C \n', call. <- FALSE)
    }

  ),




  private = list(
    varType = NULL,
    parents = NULL,
    nParentsDisc = NULL,
    nParentsCont = NULL,
    nParentsPsCont = NULL,
    nParents = NULL,
    parentsType = NULL,
    children = NULL,
    nPieces = NULL
  ),

)





