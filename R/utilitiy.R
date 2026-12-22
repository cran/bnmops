


#' @title Compute the Type of Variable for Hybrid Dataset
#'
#' @description
    #' Compute the type of variable from a dataset. Discrete when it is a character vector or
    #' numeric and the number of factors is equal or less than 10, pseudo-continuous when the
    #' number is between 10 and 5% of the size of the dataset and continuous when the number
    #' is higher than 10 and 5% of the size of the dataset. Used when fitting a single variable
    #' of a dataset
#'
#' @param data Vector with the observations of the variable
#'
#' @return Character with the type of variable (C for continuous, D for discrete and P-C for
#'   pseudo-continuous)
#'
#' @export
#'
#' @examples
    #' # datasets
    #' data1 <- c(rep(1,8),rep(2,5),rep(3,15))
    #' data2 <- rnorm(100,mean=1,sd=2)
    #' data3 <- c(rep(0,500),1,2,2,6,10,3,11,15,9,7,20)
    #' data4 <- c('e','a','a','b','b','b','d','e','f','a','c','c','a','b','a','f','f')
    #' data5 <- c(1:20,rep(5,40),rep(2,30),25,33,rep(50,8))
    #' data6 <- c(rep('A',30),rep('B',40),rep('C',10),rep('D',20))
    #' data7 <- data.frame(V1=data2,V2=data5,V3=data6)
    #'
    #' # compute the type of variable
    #' computeVarType(data1)
    #' computeVarType(data5)
    #' computeVarType(data7)
computeVarType = function(data=NA) {

  computeOneVar = function(x){
    if (is.character(x) || length(table(x))<=10)   return('D')
    else if (length(table(x))<=0.05*length(x))   return('P-C')
    else   return('C')
  }

  if (all(is.na(data)))   stop('Data must be specified \n',call.<-FALSE)

  # when data is a single variable or a dataset
  if (is.vector(data))   computeOneVar(data)
  else   sapply(1:ncol(data),function(i)  computeOneVar(x=data[,i]))
}













#' @title Discretize a single variable
#'
#' @description
    #' Discretize a continuous variable using either \code{equal-width}, \code{equal-frequency}
    #' or a customized discretization specifying the split points
#'
#' @param data Vector with the observations of the variable
#' @param dom Numeric vector of length 2 with the domain of the variable (min,max)
#' @param nFactors Natural number with the number of factors to use in the discretization. By
#'   default, 5
#' @param splitPoints Numeric vector with the points to use in the discretization in case it
#'   is specified by the user. Must be sorted and include the extremes of the domain
#' @param method Character with the type of discretization. Options: \code{equal-width},
#'   \code{equal-frequency} or \code{other} in case the split points are specified. By defautl,
#'   \code{equal-width}
#'
#' @returns List containing:
#' \describe{
#'   \item{\code{splitPoints}}{Numeric vector with the split points of the discretization)}
#'   \item{\code{discreteData}}{Numeric vector with the observation of the discretized
#'   variable. Same length as \code{data}}
#' }
#'
#' @export
#'
#' @examples
    #' # datasets
    #' data1 <- c(1:20,rep(5,30),rep(2,10),25,33,rep(50,15))
    #' data2 <- c(rep(0,500),1,2,2,6,10,3,11,15,9,7,20)
    #'
    #' # discretization
    #' discretizeVar(data=data2,nFactors=3)
    #' discretizeVar(data=data1,nFactors=3,method='equal-frequency')
    #' discretizeVar(data=data2,splitPoints=c(0,0.5,9,20),method='other')
discretizeVar = function(data=NA,dom=NA,nFactors=NA,splitPoints=NA,method=NA)  {
  if (is.na(nFactors))   nFactors <- 5
  if (is.na(method))   method <- 'equal-width'
  if (all(is.na(dom)))   dom <- c(min(data),max(data))

  #cat('\n nFactors = ',nFactors)
  #cat('\n splitPoints = ',splitPoints)
  #cat('\n method = ',method)


  if (method=='equal-width' & all(is.na(splitPoints)))  {
    # add the extremes of the interval to data
    dataAmp <- c(dom,data)

    # obtain the split points and discretize
    splitPoints <- seq(dom[1],dom[2],length.out=nFactors+1)
    discreteData <- as.integer(cut(dataAmp,breaks=nFactors,labels=FALSE,include.lowest=TRUE))

    # take off the extremes of the interval
    discreteData <- discreteData[-c(1,2)]
  }
  else if (method=='equal-frequency')  {
    # obtain the split points and adjust to the domain
    splitPoints <- unique(stats::quantile(data,probs=seq(0,1,length.out=nFactors+1)))
    splitPoints[1] <- dom[1]
    splitPoints[length(splitPoints)] <- dom[2]

    #cat('\n nFactors = ',nFactors)
    #cat('\n splitPoints = ',splitPoints)

    # discretize and take off the extremes of the interval
    discreteData <- as.integer(cut(data,breaks=splitPoints,labels=FALSE,include.lowest=TRUE))
  }
  else  {
    if (all(is.na(splitPoints)))
      stop('The split points must be specified \n',call.<-FALSE)
    else  {
      # add the min and max of the data to splitPoints and discretize
      discreteData <- as.integer(cut(data,breaks=splitPoints,labels=FALSE,include.lowest=TRUE))
    }
  }

  return(list(splitPoints,discreteData))
}









#' @title Discretize a dataset
#' @description
    #' Discretize the indicated variables in a dataset
#'
#' @param data Dataframe with the observations of all the variables
#' @param toDiscretize Character vector with the variables that have to be discretized. By
#'   default, none
#' @param dom List containing the domain of each variable. They are numeric vectors of
#'   length 2 (min,max). Not used elements corresponding to non-discretizable variables
#' @param nFactors Numeric vector containing the number of factors to use in the
#'   discretization of each variable. By default, 5. Not used elements corresponding to
#'   non-discretizable variables
#' @param splitPoints List containing the split points to use in the discretization of each
#'   variable. Must be sorted and include the extremes of the domain. Not used elements
#'   corresponding to non-discretizable variables
#' @param discretizeMethod Character with the type of discretization. Options:
#'   \code{equal-width}, \code{equal-frequency} or \code{other} in case the split points are
#'   specified. By default, \code{equal-width}. Used in pseudo-continuous variables and
#'   discrete variables in case it is specified
#'
#' @returns List containing:
#' \describe{
#'   \item{\code{splitPoints}}{List containing the split points in the discretization of
#'   each variable. It is a sorted numeric vector including the extremes of the domain}
#'   \item{\code{discreteData}}{Dataframe with the same variables as \code{data} changing
#'   each variable by its discretization}
#' }
#'
#' @export
discretizeDataset = function(data=NA,toDiscretize=NA,dom=NA,nFactors=NA,splitPoints=NA,
                      discretizeMethod=NA)  {
  if (all(is.na(toDiscretize)))   return(invisible)
  else   {
    # variables to discretize
    discretizeIdx <- unname(sapply(toDiscretize, function(x)  which(x==colnames(data))))

    # convert the NA's parameters to lists
    if (all(is.na(dom)))   dom <- as.list(rep(NA,ncol(data)))
    if (all(is.na(nFactors)))   nFactors <- rep(NA,ncol(data))
    if (all(is.na(splitPoints)))   splitPoints <- as.list(rep(NA,ncol(data)))

    if (length(discretizeIdx)>0) {
      for (i in discretizeIdx) {
        l <- discretizeVar(data=data[,i],dom=dom[[i]],nFactors=nFactors[i],
                           splitPoints=splitPoints[[i]],method=discretizeMethod)
        splitPoints[[i]] <- l[[1]]
        data[,i] <- l[[2]]
      }
    }
  }
  return(list(splitPoints,data))
}





