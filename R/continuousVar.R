
#' @title Continuous variable Class
#'
#' @description
    #' A specialized \code{\link{variable}} class to define a continuous variable. Provides
    #' methods and utilities to define a continuous variable fitted using Mixture of
    #' Polynomials (MoP). Contains a list of \code{mop} objects, one of each combination of
    #' states of the parents
#'
#' @format An \code{\link[R6]{R6Class}} generator object
#'
#' @inherit variable description details
#'
#' @include mopPiece.R mop.R variable.R
#'
#' @import R6
#' @importFrom patchwork wrap_plots
#'
#' @export
#'
#' @examples
    #' \donttest{
    #' # necessary mopPieces
    #' mopPiece1 <- mopPiece$new(dom=c(0,10),coef=c(1,3,1))
    #' mopPiece2 <- mopPiece$new(dom=c(0,3),coef=c(2))
    #' mopPiece3 <- mopPiece$new(dom=c(3,10),coef=c(1,1))
    #' mopPiece4 <- mopPiece$new(dom=c(0,10),coef=c(0,1))
    #' mopPiece5 <- mopPiece$new(dom=c(0,4),coef=c(1))
    #' mopPiece6 <- mopPiece$new(dom=c(4,10),coef=c(1,2,1))
    #' mopPiece7 <- mopPiece$new(dom=c(0,10),coef=c(0,0,1))
    #' mopPiece8 <- mopPiece$new(dom=c(0,1),coef=c(5))
    #' mopPiece9 <- mopPiece$new(dom=c(1,7),coef=c(0,1))
    #' mopPiece10 <- mopPiece$new(dom=c(7,10),coef=c(3))
    #'
    #' # necessary MoPs
    #' mop1 <- mop$new(list(mopPiece1),parents=c('V1','V5'),stateParents=list(c(0,1),c(1,2)))
    #' mop2 <- mop$new(list(mopPiece2,mopPiece3),parents=c('V1','V5'),stateParents=list(c(0,1),
    #'                 c(2,3)))
    #' mop3 <- mop$new(list(mopPiece4),parents=c('V1','V5'),stateParents=list(c(1,2),c(1,2)))
    #' mop4 <- mop$new(list(mopPiece5,mopPiece6),parents=c('V1','V5'),stateParents=list(c(1,2),
    #'                 c(2,3)))
    #' mop5 <- mop$new(list(mopPiece7),parents=c('V1','V5'),stateParents=list(c(2,5),c(1,2)))
    #' mop6 <- mop$new(list(mopPiece8,mopPiece9,mopPiece10),parents=c('V1','V5'),
    #'                 stateParents=list(c(2,5),c(2,3)))
    #'
    #' # necessary datasets
    #' data1 <- c('y','y','n','y','y','y','n','n','y','y','y','y','n','n','y','n','y','n','y','y',
    #'            'n','n','y','y','y','y','n','n','y','n')
    #' data2 <- c(15,22,1,37,35,30,10,6,5,2,45,21,9,1,21,12,25,33,47,50,29,11,3,21,17,19,4,31,20,7)
    #' data3 <- c(4,8,4,5,6,20,3,11,2,4,1,11,8,14,8,4,9,6,4,11,6,6,2,4,6,13,4,17,10,19)
    #'
    #' # build the variable using mop objects
    #' variable1 <- continuousVar$new(mop=list(mop1,mop2,mop3,mop4,mop5,mop6),parents=c('V1','V5'),
    #'                                parentsType=c('C','C'),children=c('V6'))
    #'
    #' # learn the variable from data
    #' variable2 <- continuousVar$new(data=data2,dataParents=as.data.frame(data1),parents=c('V1'))
    #' variable3 <- continuousVar$new(data=data3,maxDegree=3,
    #'                               dataParents=as.data.frame(cbind(data1,data2)),
    #'                               parents=c('V1','V2'),parentsType=c('D','C'),quick=TRUE,
    #'                               quickTmop=TRUE)
    #'
    #' # show on screen
    #' variable3$print()
    #' variable1$plot(title='Variable 1')
    #' variable2$plot(color='green',linewidth=3)
    #'
    #' # predict a new dataset
    #' dP1 <- c('n','n','y','y','y','n','y','y','n','y')
    #' dP2 <- c(19,5,22,30,11,10,28,7,30,6)
    #' variable3$predict(data=c(7,4,17,10,3,9,7,3,14,18),dataParents=as.data.frame(cbind(dP1,dP2)))
    #' variable1$predict(data=c(1.8,9.2,7.7,4.8,8.3),dataParents=as.data.frame(cbind(c(3.5,4.4,1.9,
    #'                   0.4,0.9),c(1.3,1.5,2.8,2.9,2.8))))
    #'
    #' # simulate new observations
    #' variable3$simulate(n=10,dataParents=as.data.frame(cbind(dP1,dP2)))
    #' variable1$simulate(n=5,dataParents=as.data.frame(cbind(c(3.5,4.4,1.9,0.4,0.9),c(1.3,1.5,1.8,
    #'                    2.9,2.8))))
    #'
    #' # compute bic
    #' variable2$bic(data=c(12,7,20,34,30,3,5,10,28,10),
    #'               dataParents=as.data.frame(c('y','y','n','n','n','y','n','y','y','y')))
    #' variable3$bic(data=c(rep(5,3),17,rep(8,4),11,14),
    #'               dataParents=as.data.frame(cbind(c('y','y','n','y','n','y','n','y','n','y'),
    #'               c(5,4,18,11,2,9,18,12,8,10))))
    #' }
continuousVar = R6::R6Class("continuousVar",
  inherit = variable,

  public = list(

    #' @description
        #' Initializes a continuous variable using empirical data or pre-calculated MoP models.
        #' Input parameters are always validated
    #'
    #' @details
        #' The initialization follows a different path depending on the provided input:
        #' \itemize{
        #'   \item If sample data is provided, a Mixture of Polynomials with tails (tMoP) model
        #'         is fitted to the input dataset
        #'   \item If pre-computed \code{\link{mop}} objects are provided, the instance is built
        #'         directly using them
        #' }
    #'
    #' @param mop List of \code{mop} objects, one for each combination of the states of the parents
    #' @param data Numeric vector with observations of the variable
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided
    #' @param maxDegree Maximum degree for the polynomial fit. By default, 7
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
    #' @returns New object of class \code{continuousVar} containing:
    #' \describe{
    #'   \item{\code{varType}}{Character with the type of variable (C for continuous, D for
    #'   discrete and P-C for pseudo-continuous)}
    #'   \item{\code{parents}}{Character vector with the names of the parents}
    #'   \item{\code{parentsType}}{Character vector with the type of variable of each parent
    #'   (C for continuous, D for discrete and P-C for pseudo-continuous)}
    #'   \item{\code{nParentsDisc},\code{nParentsCont},\code{nParentsPsCont}}{Natural number
    #'   with he number of parents of each type}
    #'   \item{\code{mop}}{List of \code{mop} objects, one for each combination of the states
    #'   of the parents}
    #'   \item{\code{dom}}{Numeric vector of length 2 with the domain of the variable. Must be
    #'   the same for every \code{mop} object}
    #'   \item{\code{maxDeg}}{Maximum degree for the polynomial fits}
    #'   \item{\code{nPieces}}{Natural number with the number of \code{mop} objects}
    #'   \item{\code{children}}{Character vector with the names of the children}
    #' }
    #'
    #' @examples
        #' \donttest{
        #' # necessary mopPieces
        #' mopPiece1 <- mopPiece$new(dom=c(0,10),coef=c(5,2,1))
        #' mopPiece2 <- mopPiece$new(dom=c(0,1),coef=c(2,0))
        #' mopPiece3 <- mopPiece$new(dom=c(1,10),coef=c(1,0,1))
        #' mopPiece4 <- mopPiece$new(dom=c(0,10),coef=c(4))
        #' mopPiece5 <- mopPiece$new(dom=c(0,3),coef=c(1))
        #' mopPiece6 <- mopPiece$new(dom=c(3,5),coef=c(1,3))
        #' mopPiece7 <- mopPiece$new(dom=c(5,10),coef=c(2))
        #'
        #' # necessary MoPs
        #' mop1 <- mop$new(list(mopPiece1),parents=c('V3','V4'),stateParents=list(c(0,3),'yes'))
        #' mop2 <- mop$new(list(mopPiece2,mopPiece3),parents=c('V3','V4'),
        #'                 stateParents=list(c(0,3),'no'))
        #' mop3 <- mop$new(list(mopPiece4),parents=c('V3','V4'),stateParents=list(c(3,5),'yes'))
        #' mop4 <- mop$new(list(mopPiece5,mopPiece6,mopPiece7),parents=c('V3','V4'),
        #'                 stateParents=list(c(3,5),'no'))
        #'
        #' # datasets
        #' data1 <- c(1,0,0,0,1,0,1,0,1,0,rep(1,7),0,1,0,0,0,rep(1,6),0,1,1,0,rep(1,6),0,0,1,
        #'            1,1,1,1,0,0,1,0,0,rep(1,7),0,1,1,1,0,1,0,0,1,0,1,1,1,1,0,rep(1,7),0,1,
        #'            0,0,1,1,1,0,0,rep(1,6),0,1,0,1,0,0)
        #' data2 <- c(22.08,22.67,29.58,21.67,20.17,15.83,17.42,58.67,27.83,55.75,33.50,41.42,
        #'            20.67,34.92,58.58,48.08,29.58,18.92,20.00,22.42,28.17,19.17,41.17,41.58,
        #'            19.50,32.75,22.50,33.17,30.67,23.08,27.00,20.42,52.33,23.08,42.83,74.83,
        #'            25.00,39.58,47.75,47.42,23.17,22.58,26.75,63.33,23.75,20.75,24.50,16.17,
        #'            29.50,52.83,32.33,21.08,28.17,19.00,27.58,27.83,40.00,37.33,42.50,56.75,
        #'            43.17,23.75,18.50,40.83,24.50,42.00,19.50,21.50,31.25,27.25,48.75,30.42,
        #'            29.42,28.25,40.25,36.50,25.58,29.83,23.08,32.17,25.17,35.17,18.58,39.92,
        #'            23.42,37.58,24.75,47.00,34.17,22.17,27.75,42.75,28.67,36.25,18.17,21.25,
        #'            38.92,31.83,17.33,20.42)
        #' data3 <- c(4,8,4,5,6,8,3,11,2,4,14,11,8,14,8,4,9,6,4,11,6,6,2,4,6,13,4,8,8,8,8,14,
        #'            8,9,7,1,6,9,8,14,13,6,14,8,8,11,8,8,10,8,4,3,4,8,11,9,6,3,9,7,3,9,3,3,11,
        #'            14,11,3,1,13,1,9,9,8,10,11,4,8,4,9,13,1,2,3,8,8,11,3,9,1,4,6,2,8,11,9,6,
        #'            7,6,11)
        #' data4 <- c(rep(0,40),5,4,1,rep(0,20),9,2,15,rep(0,10),10,20,9,rep(0,15),12,8,6,9,1,1)
        #'
        #' # learn the variable from data
        #' variable1 <- continuousVar$new(data=data4,dataParents=as.data.frame(cbind(data1,data2)),
        #'                                parents=c('V2','V3'))
        #' variable2 <- continuousVar$new(data=data2,maxDegree=3,
        #'                                dataParents=as.data.frame(cbind(data3,data4)),
        #'                                parents=c('V1','V2'),maxTotalSplits=5,quick=TRUE,
        #'                                quickTmop=TRUE)
        #'
        #' # build the variable using \code{mop} objects
        #' variable3 <- continuousVar$new(mop=list(mop1,mop2,mop3,mop4),parents=c('V3','V4'),
        #'                                parentsType=c('C','D'),children=c('V5'))
        #' }
    initialize = function(mop=NA,data=NA,dataMin=min(data),dataMax=max(data),maxDegree=7,
                          dataParents=NA,parents=NA,parentsType=NA,dataParentsMin=NA,
                          dataParentsMax=NA,factorsParents=NA,maxBinarySplits=3,
                          maxTotalSplits=NA,quick=NA,quickTmop=NA,children=NA) {
      # if the list mop is empty
      if (all(is.na(mop)))   {
        if (all(is.na(data)))   {
          # if data is also empty, create an empty variable
          super$initialize(varType='C',parents=NA,parentsType=NA,children=NA,nPieces=NA)
          private$mop <- NA
          private$dom <- NA
          private$maxDeg <- NA
        }
        else   {
          # compute the type of parents
          if (!all(is.na(parents)) && all(is.na(parentsType)))
            parentsType <- sapply(1:length(parents), function(i)  computeVarType(dataParents[,i]))

          # create an object from class variable
          super$initialize(varType='C',parents=parents,parentsType=parentsType,children=children,
                           nPieces=NA)

          # learn the tmops
          private$mop <- self$learn(data=data,dataMin=dataMin,dataMax=dataMax,
                              maxDegree=maxDegree,dataParents=dataParents,parents=parents,
                              parentsType=parentsType,dataParentsMin=dataParentsMin,
                              dataParentsMax=dataParentsMax,factorsParents=factorsParents,
                              maxBinarySplits=maxBinarySplits,maxTotalSplits=maxTotalSplits,
                              quick=quick,quickTmop=quickTmop)
          private$dom <- private$mop[[1]]$getDom()   #' same domain in every mop
          deg <- unlist(lapply(private$mop, function(x) x$getMaxDeg()))
          private$maxDeg <- max(deg)
          private$nPieces <- length(private$mop)
          names(private$mop) <- paste0('mop_',1:length(private$mop))
        }
      }
      else   {
        # create an object from class variable
        super$initialize(varType='C',parents=parents,parentsType=parentsType,children=children,
                         nPieces=NA)

        # complete the continuous variable
        private$mop <- mop
        names(private$mop) <- paste0('mop_',1:length(mop))
        private$dom <- mop[[1]]$getDom()   #' same domain in every mop
        deg <- unlist(lapply(mop, function(x) x$getMaxDeg()))
        private$maxDeg <- max(deg)
        private$nPieces <- length(private$mop)
      }

      self$validate()
    },




    #' @description
        #' Access to the field \code{dom} that contains the domain of the variable
    #'
    #' @returns Numeric vector of length 2 with the domain of the variable (min,max)
    getDom = function()  {   private$dom   },




    #' @description
        #' Access to the field \code{mop} that contains a list with all the MoPs of the variable
    #'
    #' @returns List of \code{mop} objects, one for each combination of the states of the parents
    getMop = function()  {   private$mop   },





    #' @description
        #' Access to the field \code{maxDeg} that contains the maximum degree of all the MoPs
    #'
    #' @returns Natural number with the maximum degree
    getMaxDeg = function()  {   private$maxDeg   },



    #' @description
        #' Check if the all the fields of the class are well defined. Executed when an object is
        #' created. \code{parents} and \code{children} must be a character vectors, \code{parentsType}
        #' mus be a character vector (D, C or P-C), \code{mop} must be a list and the states of
        #' the parents must cover all the options and \code{dom} must be a numeric vector of
        #' length 2. To be used when the object was modified
    #'
    #' @examples
        #' \donttest{
        #' # datasets
        #' data1 <- c(rep(0,40),5,4,1,rep(0,20),9,2,15,rep(0,10),10,20,9,rep(0,15),12,8,6,9,1,1)
        #' data2 <- c(rep('a',10),rep('b',40),rep('a',25),rep('b',25))
        #'
        #' # new continuous variable
        #' variable1 <- continuousVar$new(data=data1,dataParents=as.data.frame(data2),
        #'                                parents=c('V2'))
        #'
        #' # validate
        #' variable1$validate()
        #' }
    validate = function() {
      # check if the variable is not completely empty
      if (!all(is.na(private$parents)) | !all(is.na(private$parentsType)) |
          !all(is.na(private$children)) | !all(is.na(private$nPieces)) |
          !all(is.na(private$dom)) | !all(is.na(private$mop)) | !all(is.na(private$maxDeg)))  {
        # validation of class variable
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

        # check if the domain in each mop is the same
        mopDom <- lapply(private$mop,function(x)  x$getDom())




        #cat('\n mopDom = \n')
        #print(mopDom)
        #cat('\n unique(mopDom) = ')
        #print(unique(mopDom))

        #cat('\n comparacion = ',all(vapply(mopDom[-1],function(z)
        #  isTRUE(all.equal(z, mopDom[[1]], tolerance = 0.0001)),logical(1))))

        #if (length(unique(mopDom))>1)
        if (!all(vapply(mopDom[-1],function(z) isTRUE(all.equal(z,mopDom[[1]],tolerance=0.0001)),
                         logical(1))))
          stop('The domain in each mop must be the same \n', call. <- FALSE)

        # validate each mop
        lapply(private$mop,function(x)  x$validate())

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
      # get all the combinations of the states included in the mops
      stateParentsMops <- lapply(private$mop,function(x)  x$getStateParents())

      # select the states of each parent from every mop and combine
      states <- lapply(1:private$nParents, function(i) unique(unlist(lapply(stateParentsMops,
                                                                            `[[`, i))))
      names(states) <- private$parents
      return(states)
    },




    #' @description
        #' Learn a continuous variable with one discrete parent from a dataset
    #'
    #' @param data Numeric vector with observations of the variable
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'   and minimum of the observations provided
    #' @param maxDegree Maximum degree for the polynomial fit. By default, 7
    #' @param dataParent Vector with the observations of a discrete parent
    #' @param parent Character with the name of the dsicrete parent
    #' @param factorsParent Vector with all the factors of the discrete parent
    #' @param stateParents List with the split points of each piece in the discretization of the
    #'   continuous parents. Each element in the list is a list with the split points of each parent.
    #'   Used when the discrete parent comes from a discretization of one or several
    #'   continuous parents
    #' @param fittedMops List with the previously fitted \code{mop} objects. The algorithm checks
    #'   if a MoP is previously computed before fit it
    #' @param quickTmop Boolean to decide if a efficient process to learn each tMoP is used. It
    #'   reduces the number of kernel points and simplify its computing and set the degree of
    #'   the polynomials. By default, \code{FALSE}
    #'
    #' @returns List containing:
    #' \describe{
    #'   \item{\code{continuousVar}}{List of \code{tmop} objects, one for each factor of the parent}
    #'   \item{\code{positionToFit}}{Numeric vector with the positions of \code{continuousVar} list
    #'   that were computed because they were not fitted previously}
    #' }
    #'
    #' @keywords internal
    learn1DiscrParent = function(data=NA,dataMin=min(data),dataMax=max(data),maxDegree=7,
                                 dataParent=NA,parent=NA,factorsParent=NA,stateParents=NA,
                                 fittedMops=NA,quickTmop=FALSE) {
      # calculate the factors of the parent
      if (all(is.na(factorsParent)))   factorsParent <- sort(unique(dataParent))

      # list of tmops for each factor of the parent
      t <- vector(mode='list',length=length(factorsParent))

      # when there are previous fitted mops
      if (!all(is.na(fittedMops))) {
        # calculate the stateParents of the fitted mops
        fittedStateParentsMop <- lapply(fittedMops, function(mop)  mop$getStateParents())

        # fitted and non fitted mops from stateParents
        f <- lapply(stateParents , function(s)
                            which(vapply(fittedStateParentsMop, identical, logical(1), s)))
        yesFittedMops <- which(lapply(f,length)>0)
        nonFittedMops <- which(lapply(f,length)==0)

        # position of the fitted mops
        positionFittedMops <- unlist(f[yesFittedMops])

        #cat('\n si = ',yesFittedMops,'y no = ',nonFittedMops)
        #cat('\n posiciones = ',positionFittedMops)

        # add the previously fitted mops
        t[yesFittedMops] <- fittedMops[positionFittedMops]

        # positions to be fitted
        positionToFit <- setdiff(1:length(factorsParent),yesFittedMops)
      }
      else   positionToFit <- 1:length(factorsParent)

      #cat('\n factorsParent = ',factorsParent)
      #cat('\n posiciones de mops para calcular = ',positionToFit)

      #cat('\n stateParents = \n')
      #print(stateParents)



      l <- lapply(positionToFit, function(i) {
        # select the observations
        x <- data[dataParent==factorsParent[i]]

        #cat('\n stateParents[[',i,']] = \n')
        #print(stateParents[[i]])
        #cat('\n factorsParent[i] =',factorsParent[i])
        #cat('\n stateParents =',stateParents)

        #if (quickTmop)    cat('\n hace metodo quickTmop')
        #cat('\n hace metodo quickTmop')
        #cat('\n data = ',x)
        #cat('\n dataMin = ',dataMin, ' y dataMax = ',dataMin)
        #cat('\n maxDegree = ',maxDegree)





        # fit a tmop checking if it has continuous parents
        if (all(is.na(stateParents)))
          return(tmop$new(data=x,dataMin=dataMin,dataMax=dataMax,maxDegree=maxDegree,
                          parents=parent,stateParents=list(factorsParent[i]),quick=quickTmop))
        else   return(tmop$new(data=x,dataMin=dataMin,dataMax=dataMax,maxDegree=maxDegree,
                      parents=parent,stateParents=stateParents[[i]],quick=quickTmop))
      })
      t[positionToFit] <- l

      #cat('\n estados de los padres del tmop 1 \n')
      #print(t[[1]]$getStateParents())
      #print(t[[2]]$getStateParents())


      return(list(t,positionToFit))
    },




    #' @description
        #' Learn a continuous variable with one or several continuous parents from a dataset
    #'
    #' @param data Numeric vector with observations of the variable
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided
    #' @param maxDegree Maximum degree for the polynomial fit. By default, 7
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
    #' @param quickTmop Boolean to decide if a efficient process to learn each tMoP is used. It
    #'   reduces the number of kernel points and simplify its computing and set the degree of
    #'   the polynomials. By default, \code{FALSE}
    #'
    #' @returns List of \code{tmop} objects, one for each piece in the discretization of the
    #'   parents
    #'
    #' @keywords internal
    learnContinuousParents = function(data=NA,dataMin=min(data),dataMax=max(data),maxDegree=7,
                                 dataParents=NA,parents=NA,dataParentsMin=NA,dataParentsMax=NA,
                                 maxBinarySplits=3,maxTotalSplits=NA,nData=NA,quick=NA,
                                 quickTmop=FALSE) {

      # check if all the parameters are well defined
      validateParameters = function() {
        # calculate the number of observations and check they are correct
        if (is.na(nData))   nData <<- length(data)
        else if (!is.numeric(nData) || nData<length(data))
          stop('The number of observations must be higher than the length of data \n',
               call. <- FALSE)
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

      # split points for the initial discretization
      initialSplitPoints <- initialDiscretization(dataParentsMin,dataParentsMax)

      # discretize all the parents
      discreteParents <- discretizeContinuousParents(initialSplitPoints)
      nFactorsParent <- length(initialSplitPoints)
      #cat('\n discreteParents = ',discreteParents)
      #cat('\n initialSplitPoints = ',length(initialSplitPoints))


      # learn a variable with one discrete parent
      tmops <- self$learn1DiscrParent(data=data,dataMin=dataMin,dataMax=dataMax,
                    maxDegree=maxDegree,dataParent=discreteParents,parent=parents,
                    factorsParent=1:nFactorsParent,stateParents=initialSplitPoints,
                    quickTmop=quickTmop)[[1]]
      initialVariable <- continuousVar$new(mop=tmops,parents=parents,
                                           parentsType=rep('C',nParents))
      initialMops <- initialVariable$getMop()

      #cat('\n initialMops = ',length(initialMops))
      #print(initialMops)

      # check if the quick learn is selected
      if (quick)   return(initialMops)


      # save all the mops fitted
      fittedMops <- vector('list',maxTotalSplits/2)
      fittedMops[1:(2^nParents)] <- initialMops

      # number of fitted mops
      nFitted <- 2^nParents

      # calculate the BIC of the fit if there are observations
      if (length(data)==0)   return(initialMops)
      else   initialBic <- initialVariable$bic(data,dataParents)

      #cat('\n initialBic = ',initialBic)

      # continue splitting
      continue <- TRUE
      while (continue==TRUE)  {
        # list for the combinations of tmops, splitPoints and vector for BIC
        newMops <- vector('list',length=totalSplits * nParents)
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
          #cat('\n splitPoints = \n')
          #print(splitPoints)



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
            mops <- self$learn1DiscrParent(data=data,dataMin=dataMin,dataMax=dataMax,
                              maxDegree=maxDegree,parent=parents,dataParent=discreteParents,
                              factorsParent=1:nFactorsParent,stateParents=splitPoints,
                              fittedMops=fittedMops[1:nFitted],quickTmop=quickTmop)
            newVariable <- continuousVar$new(mop=mops[[1]],parents=parents,
                                                 parentsType=rep('C',nParents))
            newMops[[index]] <- newVariable$getMop()

            # calculate the BIC of the fit
            newBic[index] <- newVariable$bic(data,dataParents)

            #cat('\n fittedMops hechos = ',nFitted)
            #cat('\n nuevos fittedMops = ',mops[[2]])


            # make fittedMops bigger, if necessary
            if (nFitted>(length(fittedMops)-2))
              fittedMops <- c(fittedMops,vector('list',maxTotalSplits/2))

            # add the new mops to fittedMops
            if (length(mops[[2]])>0)  {
              fittedMops[(nFitted+1):(nFitted+length(mops[[2]]))] <- mops[[1]][mops[[2]]]
              nFitted <- nFitted + length(mops[[2]])
            }
            #cat('\n newMops[[',index,']] = \n')
            #print(newMops[[index]])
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
          initialMops <- newMops[[which.max(newBic)]]
          initialBic <- newBic[which.max(newBic)]
          initialSplitPoints <- newSplitPoints[[which.max(newBic)]]
          totalSplits <- totalSplits + 1
        }
        else   continue <- FALSE
      }

      #cat(' \n \n fittedMops = \n')
      #print(fittedMops)

      return(initialMops)
    },




    #' @description
        #' Learn a continuous variable with one or several discrete, continuous or pseudo-continuous
        #' parents from a dataset
    #'
    #' @param data Numeric vector with observations of the variable
    #' @param dataMin,dataMax Minimum and maximum value in the variable. By default, the maximum
    #'  and minimum of the observations provided
    #' @param maxDegree Maximum degree for the polynomial fit. By default, 7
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
    #'
    #' @returns List of \code{tmop} objects, one for each piece in the discretization of the
    #'   parents: a factor in continuous or pseudo-continuous parents and an interval in
    #'   continuous parents
    learn = function(data=NA,dataMin=NA,dataMax=NA,maxDegree=7,dataParents=NA,parents=NA,
                     parentsType=NA,dataParentsMin=NA,dataParentsMax=NA,factorsParents=NA,
                     maxBinarySplits=3,maxTotalSplits=NA,quick=NA,quickTmop=NA) {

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

        if (!all(is.na(parents)) && all(is.na(parentsType)))
          parentsType <<- sapply(1:nParents,   function(i)  computeVarType(dataParents[,i]))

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

        # calculate the maximum and minimum of data
        if (is.na(dataMin))  dataMin <<- min(as.numeric(data))
        if (is.na(dataMax))  dataMax <<- max(as.numeric(data))

        # calculate the factors of the discrete parents
        if (!all(is.na(parents)) & all(is.na(factorsParents)))  {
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

        # calculate quickTmop and check it is correct
        if (is.na(quickTmop))  quickTmop <<- FALSE
        else if (!is.logical(quickTmop))
          stop('The quickTmop method of learning is a logical parameter \n', call. <- FALSE)
      }




      # add the states of the discrete parents to the learnt continuous parents mops
      addStateParents = function(contParentsVar=NA,stateDiscParents=NA) {
        # list with the states of the parents of each mop
        stateContParents <- lapply(contParentsVar, function(mop)  mop$getStateParents())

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




      # position of each discrete and continuous parent
      #posDiscrParents <- which(parentsType!='C')
      #posContParents <- which(parentsType=='C')
      #cat('\n posDiscrParents = ',posDiscrParents, 'y posContParents = ',posContParents)

      # check all the parameters
      validateParameters()

      #cat('\n factorsParents en continuousVar = \n')
      #print(factorsParents)
      #cat('\n dataMin = ',dataMin,'  y dataMax = ',dataMax)




      # check if the variable has parents
      if (all(is.na(parents)))  {
        # learn as a variable with one parent
        variable <- self$learn1DiscrParent(data=data,dataMin=dataMin,dataMax=dataMax,
                                    maxDegree=maxDegree,dataParent=rep(1,length(data)),
                                    parent='p',factorsParent=1,quickTmop=quickTmop)[[1]]
        variable[[1]]$setParents(NA)
        variable[[1]]$setStateParents(NA)
      }
      else  {
        # depending on the type and number of parents
        if (length(posDiscrParents)==0)  {
          # only continuous parents
          variable <- self$learnContinuousParents(data=data,dataMin=dataMin,dataMax=dataMax,
                               maxDegree=maxDegree,dataParents=dataParents,parents=parents,
                               dataParentsMin=dataParentsMin,dataParentsMax=dataParentsMax,
                               maxBinarySplits=maxBinarySplits,maxTotalSplits=maxTotalSplits,
                               quick=quick,quickTmop=quickTmop)
        }
        else  {
          if (length(posContParents)==0)  {
            # only discrete parents
            if (length(posDiscrParents)==1)  {
              # only one discrete parent
              variable <- self$learn1DiscrParent(data=data,dataMin=dataMin,dataMax=dataMax,
                               maxDegree=maxDegree,dataParent=dataParents[,1],parent=parents,
                               factorsParent=factorsParents[[1]],quickTmop=quickTmop)[[1]]
            }
            else  {
              # several discrete parents
              # discretize all the discrete parents to reduce to one
              d <- super$combineDiscreteVar(dataParents,factorsParents)

              # discretized parents, their states and factors of the discretization
              discreteParents <- d[[1]]
              stateParents <- d[[2]]

              variable <- self$learn1DiscrParent(data=data,dataMin=dataMin,dataMax=dataMax,
                          maxDegree=maxDegree,dataParent=discreteParents,parent=parents,
                          factorsParent=1:length(stateParents),stateParents=stateParents,
                          quickTmop=quickTmop)[[1]]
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

              # initialize the list of mops
              variable <- vector('list',length=0)

              # for each combination of factors of the discrete parents
              for (i in 1:length(stateDiscParents))  {
                # select the observations of the current factor
                s <- discreteParents==i
                dataFactor <- data[s]
                dataParentFactor <- as.data.frame(dataParents[s,posContParents])

                # learn the continuous parents of each factor
                contParentsVar <- self$learnContinuousParents(data=dataFactor,
                        dataMin=dataMin,dataMax=dataMax,maxDegree=maxDegree,
                        dataParents=dataParentFactor,parents=parents[posContParents],
                        dataParentsMin=dataParentsMin,dataParentsMax=dataParentsMax,
                        maxBinarySplits=maxBinarySplits,maxTotalSplits=maxTotalSplits,
                        nData=length(data),quick=quick,quickTmop=quickTmop)

                #cat('\n variable de padres continuos para el factor',i,'= \n ')
                #print(contParentsVar)

                # add the new parent and state of the parent of the discrete variable
                newMop <- addStateParents(contParentsVar,stateDiscParents[[i]])

                # add the new mops to the general list
                variable <- append(variable,newMop)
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
                contParentsVar <- self$learnContinuousParents(data=dataFactor,dataMin=dataMin,
                        dataMax=dataMax,maxDegree=maxDegree,dataParents=dataParentFactor,
                        parents=parents[posContParents],dataParentsMin=dataParentsMin,
                        dataParentsMax=dataParentsMax,maxBinarySplits=maxBinarySplits,
                        maxTotalSplits=maxTotalSplits,nData=length(data),quick=quick,
                        quickTmop=quickTmop)

                #cat('\n variable de padres continuos para el factor',i,'= \n ')
                #print(contParentsVar)

                # add the new parent and state of the parent of the discrete variable
                newMop <- addStateParents(contParentsVar,list(factorsParents[[1]][i]))

                # add the new mops to the general list
                variable <- append(variable,newMop)
              }
            }
          }
        }
      }


      return(variable)
    },




    #' @description
        #' Predict a \code{continuousVar} object using a dataset containing new observations of
        #' the variable and its parents. Return an NA for the observations out of the domain of
        #' the variable. Error when the dataset is not well defined
    #'
    #' @param data Numeric vector with new observations of the variable
    #' @param dataParents Dataframe with new observations of all the parents
    #'
    #' @returns Vector with the same length of \code{data} for the predictions
    #'
    #' @examples
        #' \donttest{
        #' # necessary mopPieces
        #' mopPiece1 <- mopPiece$new(dom=c(0,10),coef=c(1,3,1))
        #' mopPiece2 <- mopPiece$new(dom=c(0,3),coef=c(2))
        #' mopPiece3 <- mopPiece$new(dom=c(3,10),coef=c(1,1))
        #' mopPiece4 <- mopPiece$new(dom=c(0,10),coef=c(0,1))
        #' mopPiece5 <- mopPiece$new(dom=c(0,4),coef=c(1))
        #' mopPiece6 <- mopPiece$new(dom=c(4,10),coef=c(1,2,1))
        #' mopPiece7 <- mopPiece$new(dom=c(0,10),coef=c(0,0,1))
        #' mopPiece8 <- mopPiece$new(dom=c(0,1),coef=c(5))
        #' mopPiece9 <- mopPiece$new(dom=c(1,7),coef=c(0,1))
        #' mopPiece10 <- mopPiece$new(dom=c(7,10),coef=c(3))
        #'
        #' # necessary MoPs
        #' mop1 <- mop$new(list(mopPiece1),parents=c('V1','V5'),stateParents=list(c(0,1),c(1,2)))
        #' mop2 <- mop$new(list(mopPiece2,mopPiece3),parents=c('V1','V5'),
        #'                 stateParents=list(c(0,1),c(2,3)))
        #' mop3 <- mop$new(list(mopPiece4),parents=c('V1','V5'),stateParents=list(c(1,2),c(1,2)))
        #' mop4 <- mop$new(list(mopPiece5,mopPiece6),parents=c('V1','V5'),
        #'                 stateParents=list(c(1,2),c(2,3)))
        #' mop5 <- mop$new(list(mopPiece7),parents=c('V1','V5'),stateParents=list(c(2,5),c(1,2)))
        #' mop6 <- mop$new(list(mopPiece8,mopPiece9,mopPiece10),parents=c('V1','V5'),
        #'                 stateParents=list(c(2,5),c(2,3)))
        #'
        #' # build the variable using mop objects
        #' variable1 <- continuousVar$new(mop=list(mop1,mop2,mop3,mop4,mop5,mop6),
        #'                                parents=c('V1','V5'),parentsType=c('C','C'),
        #'                                children=c('V6'))
        #'
        #' # predict a new dataset
        #' dP <- data.frame(c(1,2.3,4.1,4.5,3.1,0.3,2.8,1.3,1.4),c(1.2,2.9,2.1,1.5,1.3,2.9,1.3,1.8,
        #'                    1.6))
        #' variable1$predict(data=c(3,1,1,5,9,2,2,4,7),dataParents=dP)
        #' }
    predict = function(data=NA,dataParents=NA) {
      # check if the variable has parents
      if (all(is.na(private$parents)))   private$mop[[1]]$predict(x=data)
      else  {
        if (all(is.na(dataParents)) || all(is.na(data)))
          stop('The observations of the variable and the parents must be specified \n',call.<-FALSE)

        # select the mop that corresponds to each observation
        mopPosition <- self$selectMop(dataParents=dataParents)
        #mopTotal <- unique(mopPosition)

        # prediction in the used mop
        mapply(function(pos,d)  private$mop[[pos]]$predict(d),mopPosition,data)
        #sapply(mopTotal, function(i)  private$mop[[i]]$predict(data[which(mopPosition==i)]))
      }
    },





    #' @description
        #' Show all the fields of the \code{continuousVar} object on screen
    #'
    #' @param name Character with the name of the variable
    #'
    #' @examples
        #' \donttest{
        #' # necessary mopPieces
        #' mopPiece1 <- mopPiece$new(dom=c(0,10),coef=c(1,3,1))
        #' mopPiece2 <- mopPiece$new(dom=c(0,3),coef=c(2))
        #' mopPiece3 <- mopPiece$new(dom=c(3,10),coef=c(1,1))
        #' mopPiece4 <- mopPiece$new(dom=c(0,10),coef=c(0,1))
        #' mopPiece5 <- mopPiece$new(dom=c(0,4),coef=c(1))
        #' mopPiece6 <- mopPiece$new(dom=c(4,10),coef=c(1,2,1))
        #' mopPiece7 <- mopPiece$new(dom=c(0,10),coef=c(0,0,1))
        #' mopPiece8 <- mopPiece$new(dom=c(0,1),coef=c(5))
        #' mopPiece9 <- mopPiece$new(dom=c(1,7),coef=c(0,1))
        #' mopPiece10 <- mopPiece$new(dom=c(7,10),coef=c(3))
        #'
        #' # necessary MoPs
        #' mop1 <- mop$new(list(mopPiece1),parents=c('V1','V5'),stateParents=list(c(0,1),c(1,2)))
        #' mop2 <- mop$new(list(mopPiece2,mopPiece3),parents=c('V1','V5'),
        #'                 stateParents=list(c(0,1),c(2,3)))
        #' mop3 <- mop$new(list(mopPiece4),parents=c('V1','V5'),stateParents=list(c(1,2),c(1,2)))
        #' mop4 <- mop$new(list(mopPiece5,mopPiece6),parents=c('V1','V5'),
        #'                 stateParents=list(c(1,2),c(2,3)))
        #' mop5 <- mop$new(list(mopPiece7),parents=c('V1','V5'),stateParents=list(c(2,5),c(1,2)))
        #' mop6 <- mop$new(list(mopPiece8,mopPiece9,mopPiece10),parents=c('V1','V5'),
        #'                 stateParents=list(c(2,5),c(2,3)))
        #'
        #' # build the variable using mop objects
        #' variable1 <- continuousVar$new(mop=list(mop1,mop2,mop3,mop4,mop5,mop6),
        #'                                parents=c('V1','V5'),parentsType=c('C','C'),
        #'                                children=c('V6'))
        #'
        #' # show on screen
        #' variable1$print(name='Test variable')
        #' }
    print = function(name=NA) {
      self$summary(name)
      mapply(function(x,y)   x$print(y),private$mop,names(private$mop))

      invisible(private)
    },




    #' @description
        #' Show a summary of the \code{continuousVar} object on screen.
        #' Not include the \code{mop} objects
    #'
    #' @param name Character with the name of the variable
    summary = function(name=NA) {
      if (anyNA(private$dom))   cat('EMPTY CONTINUOUS VARIABLE')
      else  {
        if (is.na(name))   cat('CONTINUOUS VARIABLE')
        else   cat('VARIABLE ',name,'  (CONTINUOUS VARIABLE)')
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

        dom <- paste('[',private$dom[1],', ',private$dom[2],']',sep='')
        cat('\n It is defined in',dom,'and made of',private$nPieces,'mops \n')
      }
      invisible(private)
    },



    #' @description
        #' Create a \code{ggplot2} object to represent all the \code{mop} objects
    #'
    #' @param print Boolean to decide if the plot is shown on screen. By default, \code{TRUE}
    #' @param ncol Natural number to specify the number of columns to plot
    #' @param color Color of the lines (in HEX). By default, a combination of warm colors
    #' @param title Title of the plot
    #' @param linewidth Positive number to define the width of the line
    #'
    #' @returns \code{patchwork} package object to plot
    #'
    #' @examples
        #' \donttest{
        #' # necessary mopPieces
        #' mopPiece1 <- mopPiece$new(dom=c(0,10),coef=c(1,3,1))
        #' mopPiece2 <- mopPiece$new(dom=c(0,3),coef=c(2))
        #' mopPiece3 <- mopPiece$new(dom=c(3,10),coef=c(1,1))
        #' mopPiece4 <- mopPiece$new(dom=c(0,10),coef=c(0,1))
        #' mopPiece5 <- mopPiece$new(dom=c(0,4),coef=c(1))
        #' mopPiece6 <- mopPiece$new(dom=c(4,10),coef=c(1,2,1))
        #' mopPiece7 <- mopPiece$new(dom=c(0,10),coef=c(0,0,1))
        #' mopPiece8 <- mopPiece$new(dom=c(0,1),coef=c(5))
        #' mopPiece9 <- mopPiece$new(dom=c(1,7),coef=c(0,1))
        #' mopPiece10 <- mopPiece$new(dom=c(7,10),coef=c(3))
        #'
        #' # necessary MoPs
        #' mop1 <- mop$new(list(mopPiece1),parents=c('V1','V5'),stateParents=list(c(0,1),c(1,2)))
        #' mop2 <- mop$new(list(mopPiece2,mopPiece3),parents=c('V1','V5'),
        #'                 stateParents=list(c(0,1),c(2,3)))
        #' mop3 <- mop$new(list(mopPiece4),parents=c('V1','V5'),stateParents=list(c(1,2),c(1,2)))
        #' mop4 <- mop$new(list(mopPiece5,mopPiece6),parents=c('V1','V5'),
        #'                 stateParents=list(c(1,2),c(2,3)))
        #' mop5 <- mop$new(list(mopPiece7),parents=c('V1','V5'),stateParents=list(c(2,5),c(1,2)))
        #' mop6 <- mop$new(list(mopPiece8,mopPiece9,mopPiece10),parents=c('V1','V5'),
        #'                 stateParents=list(c(2,5),c(2,3)))
        #'
        #' # build the variable using mop objects
        #' variable1 <- continuousVar$new(mop=list(mop1,mop2,mop3,mop4,mop5,mop6),
        #'                                parents=c('V1','V5'),parentsType=c('C','C'),
        #'                                children=c('V6'))
        #'
        #' # show on screen
        #' variable1$plot(title='Test variable')
        #' variable1$plot(ncol=2,color='red',title='Test variable')
        #' variable1$plot(color='green',linewidth=3)
        #' }
    plot = function(print=TRUE,ncol=3,color=NA,title=NULL,linewidth=1.5) {
      # select colors
      if (all(is.na(color)))   color <- heat.colors(length(private$mop))

      # create the plot of each mop
      if (length(private$mop)==1)
        multiPlot <- private$mop[[1]]$plot(print=print,color=color,title=names(private$mop),
                                           linewidth=linewidth)
      else if (length(private$mop)>1)  {
        p <- mapply(function(x,y,z)   x$plot(print=FALSE,color=z,title=y,linewidth=linewidth),
                    private$mop,names(private$mop),color,SIMPLIFY=FALSE)

        # organize all the plots in a matrix
        multiPlot <- patchwork::wrap_plots(p,ncol=ncol)

        if (print)   print(multiPlot)
      }

      return(multiPlot)
    },




    #' @description
        #' Simulate observations of a \code{continuousVar} object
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
        #' data1 <- c('y','y','n','y','y','y','n','n','y','y','y','y','n','n','y','n','y',
        #'            'n','y','y','n','n','y','y','y','y','n','n','y','n')
        #' data2 <- c(15,22,1,37,35,30,10,6,5,2,45,21,9,1,21,12,25,33,47,50,29,11,3,21,17,
        #'            19,4,31,20,7)
        #' data3 <- c(4,8,4,5,6,20,3,11,2,4,1,11,8,14,8,4,9,6,4,11,6,6,2,4,6,13,4,17,10,19)
        #'
        #' # learn the variable from data
        #' variable1 <- continuousVar$new(data=data2,dataParents=as.data.frame(data1),
        #'                                parents=c('V1'))
        #' variable2 <- continuousVar$new(data=data3,maxDegree=3,
        #'                                dataParents=as.data.frame(cbind(data1,data2)),
        #'                                parents=c('V1','V2'),parentsType=c('D','C'),quick=TRUE,
        #'                                quickTmop=TRUE)
        #'
        #' # simulate new observations
        #' variable1$simulate(n=10,dataParents=as.data.frame(c('y','y','n','n','n','y','n','y','y',
        #'                    'y')))
        #' variable2$simulate(n=10,dataParents=as.data.frame(cbind(c('y','y','n','y','n','y','n',
        #'                    'y','n','y'),c(5,4,18,11,2,9,18,12,8,10))))
        #' }
    simulate = function(n=NA,dataParents=NA,seed=NA)  {
      if (all(is.na(n)))   stop('The number of observations must be specified \n', call.<-FALSE)

      # check if the variable has parents
      if (all(is.na(private$parents)))   private$mop[[1]]$simulate(n=n,seed=seed)
      else  {
        if (all(is.na(dataParents)))
          stop('The observations of the parents must be specified \n', call. <- FALSE)

        # select the mop that corresponds to each observation
        mopPosition <- self$selectMop(dataParents=dataParents)

        # number of observations in each mop
        extendedMop <- c(mopPosition,1:length(private$mop))
        nMop <- as.data.frame(table(extendedMop))[,2] - 1

        # simulate each mop
        simMop <- mapply(function(mop,n)   mop$simulate(n=n,seed=seed), private$mop,nMop)

        simulate <- rep(NA,n)
        for (i in 1:length(private$mop))   simulate[mopPosition==i] <- simMop[[i]]
        return(simulate)
      }
    },




    #' @description
        #' Calculate the BIC of a \code{continuousVar} object in a dataset
    #'
    #' @param data Vector with the observations of the continuous variable
    #' @param dataParents Dataframe with the observations of all the parents
    #'
    #' @returns BIC in the dataset
    #'
    #' @examples
        #' \donttest{
        #' # datasets
        #' data1 <- c('y','y','n','y','y','y','n','n','y','y','y','y','n','n','y','n','y','n',
        #'            'y','y','n','n','y','y','y','y','n','n','y','n')
        #' data2 <- c(15,22,1,37,35,30,10,6,5,2,45,21,9,1,21,12,25,33,47,50,29,11,3,21,17,19,4,31,
        #'            20,7)
        #' data3 <- c(4,8,4,5,6,20,3,11,2,4,1,11,8,14,8,4,9,6,4,11,6,6,2,4,6,13,4,17,10,19)
        #'
        #' # learn the variable from data
        #' variable1 <- continuousVar$new(data=data2,dataParents=as.data.frame(data1),
        #'                                parents=c('V1'))
        #' variable2 <- continuousVar$new(data=data3,maxDegree=3,
        #'                                dataParents=as.data.frame(cbind(data1,data2)),
        #'                                parents=c('V1','V2'),parentsType=c('D','C'),quick=TRUE,
        #'                                quickTmop=TRUE)
        #'
        #' # simulate new observations
        #' variable1$bic(data=c(12,7,20,34,30,3,5,10,28,10),
        #'               dataParents=as.data.frame(c('y','y','n','n','n','y','n','y','y','y')))
        #' variable2$bic(data=c(rep(5,3),17,rep(8,4),11,14),
        #'              dataParents=as.data.frame(cbind(c('y','y','n','y','n','y','n','y','n','y'),
        #'              c(5,4,18,11,2,9,18,12,8,10))))
        #' }
    bic = function(data=NA,dataParents=NA) {
      # check if the variable has parents
      if (all(is.na(private$parents))) {
        if (all(is.na(data)))
          stop('The observations of the variable must be specified \n', call. <- FALSE)

        private$mop[[1]]$bic(data)
      }
      else  {
        if (all(is.na(dataParents)) || all(is.na(data)))
          stop('The observations of the variable and parents must be specified\n',call.<-FALSE)

        # select the mop that corresponds to each observation and all the mops
        mopPosition <- self$selectMop(dataParents=dataParents)
        mopTotal <- unique(mopPosition)

        # bic in each of the used mop
        sum(sapply(mopTotal, function(i)  private$mop[[i]]$bic(data[which(mopPosition==i)])))
      }
    },




    #' @description
        #' Select the MoP from the \code{mop} list that corresponds to a given combination of
        #' states of the parents of the variable. One position for each observation of the parents
    #'
    #' @param dataParents Dataframe with the observations of all the parents
    #'
    #' @returns Numeric vector with the positions of the mop in the list of \code{mop} objects
    #'
    #' @keywords internal
    selectMop = function(dataParents=NA) {
      # list with the state of the parents of each mop
      stateParentsMop <- lapply(private$mop, function(mop)  mop$getStateParents())
      #cat('\n \n  stateParentsMop \n ')
      #print(private$mop[[1]]$getStateParents())
      #print(stateParentsMop)

      # for each observation of the dataframe
      positions <- lapply(1:nrow(dataParents), function(i) {
        obs <- as.list(dataParents[i,])

        # discrete and continuous parents
        discrete <- which(private$parentsType!='C')
        continuous <- which(private$parentsType=='C')

        # number of parents that correspond to the observation
        if (length(discrete)==1)  {
          nDiscrete <- vapply(stateParentsMop, function(st)
            sum(obs[[discrete]]==st[[discrete]]),integer(1))


          #cat('\n segunda componente = ',obs[2]==stateParentsMop[[1]][[2]])

        }
        else if (length(discrete)>1)  {
          nDiscrete <- vapply(stateParentsMop, function(st)
            sum(mapply(function(a,b)  a==b,obs[discrete],st[discrete])),integer(1))
          #nDiscrete <- vapply(stateParentsMop, function(st)
          #  sum(mapply(identical,obs[discrete],st[discrete])),integer(1))
          #nDiscrete <- sapply(stateParentsMop, function(st)   sum(sapply(discrete, function(j)
          #                                      obs[[j]] == st[[j]])))


          #cat('\n discrete = ',discrete)
          #cat('\n st = \n ')
          #print(stateParentsMop[[1]])
          #cat('\n obs = \n')
          #print(obs)
          #cat('\n primera componente = ',sum(mapply(identical,obs[discrete],
          #                      stateParentsMop[[1]][discrete])),integer(1))
          #cat('\n primera componente = ',sum(mapply(function(a,b) a==b ,
          #                      obs[discrete],stateParentsMop[[1]][discrete])),integer(1))
          #cat('\n primera componente = ',obs[[1]]==stateParentsMop[[1]][[1]])
          #cat('\n primera componente = ',identical(obs[[1]],stateParentsMop[[1]][[1]]))
        }
        else   nDiscrete <- 0

        if (length(continuous)>0)
          nContinuous <- sapply(stateParentsMop, function(st) sum(sapply(continuous,function(j)
                     as.numeric(obs[[j]]) >= st[[j]][1] && as.numeric(obs[[j]]) <= st[[j]][2])))
        else   nContinuous <- 0


        #cat('\n private$parentsType = ',private$parentsType)
        #cat('\n obs = \n')
        #print(obs)
        #cat('\n nDiscrete = ',nDiscrete,' y nContinuous = ',nContinuous)

        # total number of parents in each mop
        nParentsIn <- nDiscrete + nContinuous

        # one of the mop contains all the parents
        mopPosition <- which(nParentsIn==private$nParents)

        #cat('\n mopPosition = ',mopPosition)

        if (length(mopPosition)>=1)   return(mopPosition[1])
        else    stop('The states of the parents do not cover all the options \n',call.<-FALSE)
      })

      return(unname(unlist(positions)))
    }

  ),



  private = list(
    mop = NULL,
    dom = NULL,
    maxDeg = NULL
  ),

)




