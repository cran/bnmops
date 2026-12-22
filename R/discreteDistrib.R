
#' @title Probability distribution of a discrete variable Class
#'
#' @description
    #' Provides methods and utilities to define the probability distribution of a discrete
    #' variable given a single combination of states of the parents. Contains the probabilities,
    #' the factors, the name of the parents of the variable and the combination of their states
    #' that define the MoP
#'
#' @format An \code{\link[R6]{R6Class}} generator object
#'
#' @import R6
#' @importFrom ggplot2 ggplot aes geom_col ylim labs
#'
#' @export
#'
#' @examples
    #' # new objects
    #' discreteDistrib1 <- discreteDistrib$new(prob=c(0.3,0.1,0.6),factors=c('A1','A2','A3'),
    #'                                         parents=c('V2','V5','V6'),
    #'                                         stateParents=list('state1',c(3,5),'A'))
    #' discreteDistrib2 <- discreteDistrib$new(prob=c(0.1,0.3,0.1,0.2,0.1,0.2),factors=1:6,
    #'                                         parents='V4',stateParents=list('p'))
    #'
    #' # show on screen and plot
    #' discreteDistrib1$print()
    #' discreteDistrib1$plot()
    #' discreteDistrib2$plot(ylim=c(0,0.6),color='green',title='New plot')
    #'
    #' # predict the probabilities of new observations
    #' discreteDistrib2$predict(c(2,2,3,1,6,2,2,1,3,1,1,1,5,1,4))
    #'
    #' # simulate new observations
    #' discreteDistrib1$simulate(n=10)
    #' discreteDistrib2$simulate(n=10,seed=3)
    #'
    #' # compute the BIC of a set of observations
    #' discreteDistrib1$bic(c('A3','A3','A2','A3','A3','A2','A1','A2','A3','A3','A1','A1'))
discreteDistrib = R6::R6Class("discreteDistrib",
  public = list(

    #' @description
        #' Computes probabilities if \code{data} is provided, or create an object directly
        #' from pre-calculated probabilities if \code{prob} is provided instead. Input
        #' parameters are always validated
    #'
    #' @param prob Numeric vector with the probabilities in case they are known
    #' @param data Numeric or character vector with observations to compute the probabilities
    #' @param factors Character vector with all the factors of the variable
    #' @param parents Character vector with the names of the parents of the variable
    #' @param stateParents List with all the state of the parents of the variable. If the parent
    #'   is discrete, it's a character vector. If the parent is continuous, it's a numeric vector
    #'   of length 2 with the limits of the intervals of the partition
    #'
    #' @returns New object of the class \code{discreteDistrib.}. It includes the probabilities
    #'   \code{prob}, the factors of the variable \code{factors}, the name of the parents
    #'   \code{parents} and a list with the corresponding states of the parents \code{stateParents}
    #'
    #' @examples
        #' # create an empty object
        #' discreteDistrib1 <- discreteDistrib$new()
        #'
        #' # create an object using its probabilities and factors
        #' discreteDistrib2 <- discreteDistrib$new(prob=c(0.6,0.4),factors=c('Factor1','Factor2'),
        #'                                         parents=c('V2','V3'),
        #'                                         stateParents=list(c(0,4),'A'))
        #'
        #' # compute the probabilities using a dataset and factors
        #' discreteDistrib3 <- discreteDistrib$new(data=c('B','A','A','C','A','B','A','A','C','A'),
        #'                                         factors=c('A','B','C'))
        #' discreteDistrib4 <- discreteDistrib$new(data=c('B','A','A','C','A','B','A','A','C','A'),
        #'                                         factors=c('A','B','C','D'))
    initialize = function(prob=NA,data=NA,factors=NA,parents=NA,stateParents=NA) {
      if (!all(is.na(prob)))  {
        # create an object from class discreteDistrib
        private$prob <- prob
        private$factors <- factors
        private$nFactors <- length(private$factors)
      }

      else if (!all(is.na(data)) || (!all(is.na(factors)) & !all(is.na(parents)) & !all(is.na(stateParents))))  {
        # if the list of prob is empty, but not data or factors, calculate the probability
        if (all(is.na(factors)))     private$factors <- as.character(sort(unique(data)))
        else   private$factors <- factors
        private$prob <- self$marginalProb(data,factors)
        private$nFactors <- length(private$factors)
      }

      else  {
        # create an empty discreteDistrib
        private$prob <- prob
        private$factors <- factors
        private$nFactors <- 0
      }

      private$parents <- parents
      private$stateParents <- stateParents

      self$validate()
    },




    #' @description
        #' Access to the field \code{prob} that contains the probabilities of each factor of the
        #' discrete variable
    #'
    #' @returns Numeric vector with the probabilities of each factor
    getProb = function() {   private$prob   },




    #' @description
        #' Access to the field \code{factors} that contains all the factors of the discrete
        #' variable
    #'
    #' @returns Character vector with all the factors
    getFactors = function() {   private$factors   },




    #' @description
        #' Access to the field \code{nFactors} that contains the number of factors of the discrete
        #' variable
    #'
    #' @returns Number of factors
    getNFactors = function() {   private$nFactors   },




    #' @description
        #' Access to the field \code{parents} that contains the name of the parents of the
        #' discrete variable
    #'
    #' @returns Character vector with the names of the parents of the variable
    getParents = function() {   private$parents   },




    #' @description
        #' Access to the field \code{stateParents} that contains the states of the parents of the
        #' discrete variable
    #'
    #' @returns List with all the state of the parents of the variable. If the parent is discrete,
    #'   it's a character vector. If the parent is continuous, it's a numeric vector of length 2
    #'   with the limits of the intervals of the partition
    getStateParents = function() {   private$stateParents   },




    #' @description
        #' Modify the field \code{prob} that contains the probabilities of each factor of the
        #' discrete variable
    #'
    #' @param prob Numeric vector with the new probabilities
    setProb = function(prob)  {   private$prob <- prob   },




    #' @description
        #' Modify the field \code{factors} that contains all the factors of the discrete variable
    #'
    #' @param factors Character vector with the new factors
    setFactors = function(factors)  {   private$factors <- factors   },




    #' @description
        #' Modify the field \code{nFactors} that contains the number of factors of the discrete
        #' variable
    setNFactors = function()  {   private$nFactors <- length(private$factors)   },




    #' @description
        #' Modify the field \code{parents} that contains the name of the parents of the discrete
        #' variable
    #'
    #' @param parents Character vector with the new names of the parents of the variable
    setParents = function(parents)  {   private$parents <- parents   },




    #' @description
        #' Modify the field \code{stateParents} that contains the states of the parents of the
        #' discrete variable
    #'
    #' @param stateParents List with the new states of the parents of the variable. If the parent
    #'   is discrete, it's a character vector. If the parent is continuous, it's a numeric vector
    #'   with the limits of the intervals of the partition
    setStateParents = function(stateParents)  {   private$stateParents <- stateParents   },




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
          stop('All the name of the parents must be characters \n', call. <- FALSE)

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
        #' Check if the all the fields of the class are well defined. By default, the parameters
        #' correspond to the fields of the object. Executed when an object is created.
        #' \code{prob} must be a numeric vector, \code{factors} must be a character vector with
        #' the same length as \code{prob}. The vector \code{parents} must be character. The list
        #' \code{stateParents} must have the same length as \code{parents}. It returns an error
        #' if not. To be used when the object was modified
    #'
    #' @param prob Numeric vector with the probabilities
    #' @param factors Character vector with all the factors of the variable
    #' @param parents Character vector with the names of the parents of the variable
    #' @param stateParents List of the states of the parents (same order)
    #'
    #' @examples
        #' # define the object
        #' discreteDistrib1 <- discreteDistrib$new()
        #'
        #' # error in the number of factors
        #' # discreteDistrib1$validate(prob=c(0.1,0.3,0.1,0.2,0.1,0.2),factors=1:3)
        #'
        #' # error in the sum of probabilities
        #' # discreteDistrib1$validate(prob=c(0.1,0.5,0.1),factors=1:3)
    validate = function(prob=private$prob,factors=private$factors,parents=private$parents,
                        stateParents=private$stateParents) {
      # check if the discreteDistrib is not completely empty
      if (!all(is.na(prob)) | !all(is.na(factors)) | !all(is.na(parents)) | !all(is.na(stateParents)))  {
        # probabilities must be numeric
        if (!is.numeric(prob))
          stop('All the probabilities must be numeric \n', call.<-FALSE)

        # probabilities cannot contain NAs
        if (sum(as.numeric(is.na(prob)))>0)
          stop('All the values in the probabilities must be non-missing \n', call.<-FALSE)

        # the sum of the probabilities must be 1
        if (abs(sum(prob)-1)>0.00001)
          stop('The probabilities must add up to 1 \n', call.<-FALSE)

        # the length of prob and factors must be the same
        if (length(prob) != length(factors))
          stop('There must be the same number of probabilities and factors \n', call.<-FALSE)

        # validate the parents
        self$validateParents()
      }

      invisible(private)
    },




    #' @description
        #' compare if two objects of the class are equal
    #'
    #' @param otherDiscreteDistrib Second object of discreteDistrib class to compare
    #'
    #' @returns \code{TRUE/FALSE}
    #'
    #' @examples
        #' # create the objects
        #' discreteDistrib1 <- discreteDistrib$new(prob=c(0.1,0.1,0.8),factors=c('A','B','C'),
        #'                                         parents=c('V2','V5','V6'),
        #'                                         stateParents=list('state1',c(1,2),'A'))
        #' discreteDistrib2 <- discreteDistrib$new(prob=c(0.1,0.1,0.8),factors=c('A','B','C'),
        #'                                         parents=c('V2','V5','V6'),
        #'                                         stateParents=list('state1',c(1,2),'A'))
        #' discreteDistrib3 <- discreteDistrib$new(prob=c(0.1,0.1,0.8),factors=c('A','B','C'),
        #'                                         parents=c('V2','V5','V7'),
        #'                                         stateParents=list('state1',c(1,2),'A'))
        #'
        #' # discreteDistrib1 and discreteDistrib2 are the same, but not discreteDistrib3
        #' discreteDistrib1$equals(discreteDistrib2)
        #' discreteDistrib1$equals(discreteDistrib3)
    equals = function(otherDiscreteDistrib)  {
      if (identical(private$prob,otherDiscreteDistrib$getProb()) &&
          identical(private$factors,otherDiscreteDistrib$getFactors()) &&
          identical(private$nFactors,otherDiscreteDistrib$getNFactors()) &&
          identical(private$parents,otherDiscreteDistrib$getParents()) &&
          identical(private$stateParents,otherDiscreteDistrib$getStateParents()))
        return(TRUE)
      else   return(FALSE)
    },




    #' @description
        #' Predict a set of x-values checking if they are one of the factors, error if not
    #'
    #' @param x Vector with values to predict
    #'
    #' @returns Vector with the same length of x for the predictions
    #'
    #' @examples
        #' # create an object
        #' discreteDistrib1 <- discreteDistrib$new(prob=c(0.3,0.1,0.6),factors=c('A','B','C'))
        #'
        #' # predict
        #' discreteDistrib1$predict(c('B','B','B','B','A','C'))
        #'
        #' # error when the observations don't belong to the factors
        #' # discreteDistrib1$predict(c('B','D'))
    predict = function(x)  {
      # start with probability 0 for each observation
      y <- numeric(length(x))

      # check if all the observations belong to the factors
      if (!all(x %in% private$factors))
        stop('The observations to predict must belong to any of the factors \n',call. <- FALSE)
      else  {
        # each factor
        for (i in 1:length(private$factors))
          y[private$factors[i]==x] <- private$prob[i]
      }

      return(y)
    },




    #' @description
        #' Show all the fields of the  \code{discreteDistrib} object on screen
    #'
    #' @param nPiece In a discrete variable, position in the list of discreteDistrib elements. Not shown when it's empty
    print = function(nPiece=NULL) {
      if (length(nPiece)>0)     cat('\n \n',nPiece,'\n',sep='')

      if (anyNA(private$prob)){
        # check the number of parents
        if (anyNA(private$parents))
          cat('empty discrete distribution not associated with any state of the parents')
        else  {
          cat('empty discrete distribution corresponding to the states:')
          mapply(function(x,y){
            cat('\n ',x,'= ')
            if (length(y)==2)   cat('[',y[1],',',y[2],']',sep='')
            else   cat(y)},
            private$parents,private$stateParents)
        }
      }
      else  {
        # check the number of parents
        if (anyNA(private$parents))
          cat('discrete distribution not associated with any state of the parents')
        else  {
          cat('discrete distribution corresponding to the states:')
          mapply(function(x,y){
            cat('\n ',x,'= ')
            if (length(y)==2)   cat('[',y[1],',',y[2],']',sep='')
            else   cat(y)},
            private$parents,private$stateParents)
        }

        cat('\n \nit has',private$nFactors,'factors, which are: ',
            private$factors)
        cat('\n   probabilities: ',private$prob,'\n')
      }

      invisible(private)
    },




    #' @description
        #' Make a barplot of the probabilities using \code{ggplot2} package
    #'
    #' @param ylim Numeric vector with the limits of Y-axis (min,max). By default, the maximum probability
    #' @param print Boolean to decide if the plot is shown on screen. \code{TRUE} by default
    #' @param color Color of the bars (in HEX)
    #' @param title Title of the plot
    #' @param stateParents Boolean to decide if the states of the parents are included. \code{TRUE} by default
    #'
    #' @returns \code{ggplot2} object to plot
    #'
    #' @examples
        #' # create an object
        #' discreteDistrib1 <- discreteDistrib$new(prob=c(0.25,0.25,0.05,0.45),
        #'                                         factors=c(3,8,12,20),parents='V1',
        #'                                         stateParents=list('Green'))
        #'
        #' # default plot
        #' discreteDistrib1$plot()
        #'
        #' # change y-axis, color and title
        #' discreteDistrib1$plot(ylim=c(0,0.6),color='red',title='New plot')
    plot = function(ylim=NULL,print=TRUE,color="#0072B2",title=NULL,stateParents=TRUE) {
      # validate the discreteDistrib
      self$validate()

      # calculate the maximum probability when there is no ylim
      if (all(is.na(ylim)))   ylim <- c(0,max(private$prob))

      # caption with the states of the parents
      if (all(is.na(private$parents)))   caption <- NULL
      else  {
        caption <- paste(unname(unlist(mapply(function(x,y){
          if (length(y)==2)   paste(x,'=','[',y[1],',',y[2],']   ',sep='')
          else   paste(x,'=',y,'   ',sep='')},
          private$parents,private$stateParents))),collapse='')
      }

      # create a dataframe
      df = data.frame(factors=private$factors, prob=private$prob)

      # join the layers and include the graphical characteristics
      p <- ggplot2::ggplot(df,ggplot2::aes(x=factors, y=prob)) +
        ggplot2::geom_col(fill=color) +
        ggplot2::ylim(ylim) +
        ggplot2::labs(y='prob',x='factors',title=title,caption=caption)

      if (print)   print(p)
      return(p)




      barplot(private$prob,names=private$factors,xlab='Factors',ylab='prob',
              main=paste('Plot for the states of the parent:  ',
              paste(private$stateParents,collapse=',  ')),col=col)

      invisible(private)
    },




    #' @description
        #' Calculate the probabilities and factors from a set of data applying Lagrange smoothing.
        #' It's possible to specify factors not included in \code{data}
    #'
    #' @param data Vector with the observations
    #' @param factors Vector with all the factors of the variable. By default the factors included in data
    #'
    #' @returns Numeric vector with the probability of each factor
    #'
    #' @keywords internal
    marginalProb = function(data=NA,factors=NA)  {
      # data cannot contain NAs
      if (sum(is.na(data))>0)
        stop('All the observations must be non-missing \n', call. <- FALSE)

      if (all(is.na(factors)))   factors <- unique(data)

      # add all the factors to the dataset (to avoid probability 0)
      extendedData <- append(data,factors)

      # different values of the extended data and the frequency
      prob <- as.data.frame(table(extendedData))

      # subtract one extra data to each value in order to exclude the previous one added apply Laplace smoothing
      prob[,2] / length(extendedData)
    },




    #' @description
        #' Simulate observations of a \code{discreteDistrib} object
    #'
    #' @param n Natural number with the number of observations to simulate
    #' @param seed Seed for random probabilities
    #'
    #' @returns Vector with \code{n} simulated observations
    #'
    #' @examples
        #' # create an object
        #' discreteDistrib1 <- discreteDistrib$new(prob=c(0.2,0.1,0.7),factors=c(3,8,12),
        #'                                         parents='V1',stateParents=list('Green'))
        #'
        #' # simulation of 20 elements
        #' discreteDistrib1$simulate(20)
        #' discreteDistrib1$simulate(n=20,seed=5)
    simulate = function(n=NA,seed=NA)  {
      if (all(is.na(n)))   stop('The number of observations must be specified \n', call.<-FALSE)

      # random elements from factor
      if (!all(is.na(seed))){
        if (!is.numeric(seed))   stop('The seed must be numeric \n',call. <- FALSE)
        else    set.seed(seed)
      }
      sample(private$factors,n,replace=TRUE,prob=private$prob)
    },




    #' @description
        #' Calculate the BIC of a \code{discreteDistrib} object in a dataset
    #'
    #' @param data Vector with the observations
    #'
    #' @returns BIC in the dataset
    #'
    #' @examples
        #' # create an object
        #' discreteDistrib1 <- discreteDistrib$new(prob=c(0.2,0.1,0.7),factors=c('A','B','C'))
        #'
        #' # BIC of a set of 10 observations
        #' discreteDistrib1$bic(c('B','A','A','C','A','C','A','A','B','C'))
    bic = function(data=NA)  {
      # predict using the mop and calculate the logarithm
      logY <- log10(self$predict(data))
      sum(logY) - (length(private$prob) - 1) / 2 * log10(length(data))
    }

  ),


  private = list(
    prob = NULL,
    factors = NULL,
    nFactors = NULL,
    parents = NULL,
    stateParents = NULL
  ),

)








