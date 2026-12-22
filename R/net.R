
#' @title Hybrid Bayesian Network Class
#'
#' @description
    #' Represents an unrestricted hybrid Bayesian network. Supports modeling complex probabilistic
    #' structures with discrete, continuous, and pseudo-continuous variables without constraints
    #' on the number or types of parent nodes
#'
#' @details
    #' The \code{net} class represents the primary container for the network architecture. It
    #' manages the directed acyclic graph (DAG) structure by storing the network's links and a
    #' list of \code{variable} objects, one for each variable of the net
#'
#' @format An \code{\link[R6]{R6Class}} generator object.
#'
#' @import R6
#' @importFrom Rgraphviz renderGraph
#' @importFrom bnlearn model2network graphviz.plot
#' @importFrom graph nodeRenderInfo
#' @importFrom igraph is_dag graph_from_adjacency_matrix
#' @importFrom infotheo condinformation
#'
#' @export
#'
#' @examples
    #' \donttest{
    #' # synthetic dataset
    #' data('dataSchool')
    #'
    #' # learn network using HC algorithm
    #' net1 <- net$new(data=dataSchool,method='HC',scoreType='bic',scoreImp=0,seed=20)
    #'
    #' # learn network using MMHC algorithm
    #' net2 <- net$new(data=dataSchool,method='MMHC',seed=20)
    #' }
net = R6::R6Class("net",
  public = list(

    #' @description
        #' Initializes a Bayesian Network using empirical data or pre-calculated structure and
        #' variable models. Input parameters are always validated
    #'
    #' @details
        #' The initialization follows a different path depending on the provided input:
        #' \itemize{
        #'   \item If sample data is provided, a process of learning the structure and parametric
        #'         models is carried out from the input dataset. The algorithms used are
        #'         Hill-Climbing (\code{HC}) and Max-Min Hill-Climbing (\code{MMHC})
        #'   \item If pre-computed \code{\link{variable}} objects and structure are provided, the
        #'         instance is built directly using them
        #' }
    #'
    #' @param variables List of \code{variable} objects, one for each variable of the dataset
    #' @param links List with character vectors of length 2 containing the arcs of the net
    #'   (start,end)
    #' @param data Dataframe with the observations of all the variables
    #' @param varNames Character vector with the names of all the variables
    #' @param varTypes Character vector with the type of all the variables (C for continuous,
    #'   D for discrete and P-C for pseudo-continuous)
    #' @param method Character with the method used for learning the strcture of the net
    #'   (\code{HC} or \code{MMHC}). By default, \code{HC}
    #' @param test Percentage of the observations corresponding to the test. Between 0 and 1
    #' @param toDiscretize Character with the kind of variables that have to be discretized.
    #'   (\code{no} for none, \code{P-C} for pseudo-continuous variables only or \code{all} for
    #'   all the continuous variables)
    #' @param dataMin,dataMax Numeric vectors with minimum and maximum value of all the
    #'   variables. Vectors of length equal to the number of variable of the nets. Not used
    #'   elements corresponding to discrete or pseudo-continuous variables. By default, the
    #'   maximum and minimum of the observations provided
    #' @param maxDegree Maximum degree for the polynomial fit. By default, 7
    #' @param dataDisc Dataframe discretized from \code{data}. Used when the structure was
    #'   previously computed and continuous and pseudo-continuous variables discretized
    #' @param splitPoints Numeric vector with the points to use in the discretization in case it
    #'   is specified by the user. Must be sorted and include the extremes of the domain
    #' @param factors List containing character vectors with all the factors of all the variables.
    #'   List of length equal to the number of variables of the net. Not used elements
    #'   corresponding to continuous variables
    #' @param nFactors Numeric vector with the number of factors to use in the discretization of
    #'   each variable. Vector of length equal to the number of variables of the net. Not used
    #'   elements corresponding to discrete or continuous variables that are not discretized. By
    #'   default, 5. Used in pseudo-continuous variables
    #' @param discretizeMethod Character with the type of discretization. Options:
    #'   \code{equal-width}, \code{equal-frequency} or \code{other} in case the split points are
    #'   specified. By default, \code{equal-width}. Used in pseudo-continuous variables and
    #'   discrete variables in case it is specified
    #' @param testDep Character with the score used in tests of dependence between variables in
    #'   algorithm \code{MMHC}. By default, mutual information (\code{MI})
    #' @param thresholdMI Non-negative numeric value specifying the minimum mutual information
    #'   threshold required to establish a dependence link between two variables. Pairs with
    #'   mutual information below this value are considered independent in algorithm \code{MMHC}.
    #'   Must be between 0 and 1. By default, \code{0.05}
    #' @param scoreType Character with the used score to compare two different nets. The score of
    #'   the global net is the sum of the score of each variable. Options: Bayesian Information
    #'   Criterion \code{bic} or Extended Bayesian Information Criterion \code{ebic}. By default,
    #'   \code{bic}
    #' @param sigmaEbic Non-negative number value for the penalty constant used in \code{ebic}.
    #'   By default, 0.5
    #' @param scoreImp Non-negative number value with the percentage of necessary improvement
    #'   in the score of the net to add a new link in \code{HC} algorithm. Used to naturally
    #'   reduce the number of links in a net. By default, 0, no increase is applied
    #' @param availableLinks List with character vectors of length 2 containing the candidate
    #'   arcs that the learning algorithm is permitted to evaluate. By default, \code{NULL},
    #'   all possible variable pairs are considered. Used in \code{HC} algorithm
    #' @param whiteList List with character vectors of length 2 containing the links that
    #'   must be mandatorily included in the learned network structure regardless of score or
    #'   independence tests. Used in \code{HC} algorithm
    #' @param blackList List with character vectors of length 2 containing the links that
    #'   are strictly prohibited and cannot be included in the learned network structure.
    #'   Used in \code{HC} algorithm
    #' @param nMaxParents Natural number with the maximum number of parents per variable. By
    #'   default, \code{NA}, no limitation
    #' @param quick Boolean to decide if a efficient process to discretize the continuous parents
    #'   is used. It splits each parent into 2 halves and stop the process. By default, \code{FALSE}
    #' @param quickTmop Boolean to decide if a efficient process to learn each tMoP is used. It
    #'   reduces the number of kernel points and simplify its computing and set the degree of
    #'   the polynomials. By default, \code{FALSE}
    #' @param seed Non-negative number to set the seed when randomly split the dataset in train
    #'   and test
    #'
    #' @returns New object of class \code{net} containing:
    #' \describe{
    #'   \item{\code{variable}}{List of \code{variable} objects containing parametric fit of a
    #'   variable that can be discrete from \code{discreteVar} class, continuous from
    #'   \code{continuousVar} or pseudo-continuous from \code{psContinuousVar}}
    #'   \item{\code{links}}{List with character vectors of length 2 containing the arcs of the
    #'   net (start,end)}
    #' }
    #'
    #' @examples
        #' # create testing net
        #' net1 <- makeTestingNet1()
        #' net2 <- makeTestingNet2()
    initialize = function(variables=NA,links=NA,data=NA,varNames=NA,varTypes=NA,method=NA,test=NA,
                          toDiscretize=NA,dataMin=NA,dataMax=NA,maxDegree=NA,dataDisc=NA,
                          splitPoints=NA,factors=NA,nFactors=NA,discretizeMethod=NA,testDep=NA,
                          thresholdMI=NA,scoreType=NA,sigmaEbic=NA,scoreImp=NA,availableLinks=NA,
                          whiteList=NA,blackList=NA,nMaxParents=NA,quick=NA,quickTmop=NA,seed=NA) {
      # if the list variables is empty
      if (all(is.na(variables)))   {
        if (all(is.na(data)))   {
          # if data is also empty, create an empty net
          private$variables <- NA
          private$links <- NA
        }
        else   {
          if (all(is.na(links)))  {
            # learn the net checking the method
            if (all(is.na(method)) || method=='HC')  {
              v <- self$learnHC(data=data,varNames=varNames,varTypes=varTypes,test=test,
                                toDiscretize=toDiscretize,dataMin=dataMin,dataMax=dataMax,
                            maxDegree=maxDegree,splitPoints=splitPoints,factors=factors,
                            nFactors=nFactors,discretizeMethod=discretizeMethod,scoreType=scoreType,
                            sigmaEbic=sigmaEbic,scoreImp=scoreImp,availableLinks=availableLinks,
                            whiteList=whiteList,blackList=blackList,nMaxParents=nMaxParents,
                            quick=quick,quickTmop=quickTmop,seed=seed)
              private$variables <- v[[2]]
              private$links <- v[[1]]
            }
            else if (method=='MMHC')  {
              v <- self$learnMMHC(data=data,varNames=varNames,varTypes=varTypes,test=test,
                                  toDiscretize=toDiscretize,dataMin=dataMin,dataMax=dataMax,
                            maxDegree=maxDegree,splitPoints=splitPoints,factors=factors,
                            nFactors=nFactors,discretizeMethod=discretizeMethod,testDep=testDep,
                            thresholdMI=thresholdMI,scoreType=scoreType,sigmaEbic=sigmaEbic,
                            scoreImp=scoreImp,whiteList=whiteList,blackList=blackList,
                            nMaxParents=nMaxParents,quick=quick,quickTmop=quickTmop,seed=seed)
              private$variables <- v[[2]]
              private$links <- v[[1]]
            }
            else    stop('The method must be: HC or MMHC \n', call. <- FALSE)
          }
          else  {
            # learn the net using the links
            v <- self$learnWithLinks(data=data,links=links,varNames=varNames,varTypes=varTypes,
                                     toDiscretize=toDiscretize,dataMin=dataMin,dataMax=dataMax,
                                maxDegree=maxDegree,dataDisc=dataDisc,splitPoints=splitPoints,
                                factors=factors,nFactors=nFactors,discretizeMethod=discretizeMethod)
            private$variables <- v
            private$links <- links
          }
        }
      }
      else  {
        # create the net
        private$variables <- variables
        if (all(is.na(varNames)))  {
          if (all(is.na(names(variables))))
            varNames <- paste0('V',1:length(variables))
          else
            varNames <- names(variables)
        }
        names(private$variables) <- varNames

        # set the links depending on the type of element
        if (all(is.na(links)))   private$links <- NA
        else  {
          # check if the matrix or list is correct
          self$validateLinks(links=links,varNames=varNames)
          if (is.list(links))   private$links <- links
          else   private$links <- self$convertLinksToList(links=links,varNames=varNames)
        }
      }

      self$validate()
    },




    #' @description
        #' Access to the field \code{variables} that contains the parametric fit of all the
        #' variables of the net
    #'
    #' @returns List of \code{variable} objects, one for each variable of the dataset
    getVariables = function()  {   private$variables   },




    #' @description
        #' Access to the field \code{links} that contains the structure of the net
    #'
    #' @returns List with character vectors of length 2 containing the arcs of the net (start,end)
    getLinks = function()  {   private$links   },




    #' @description
        #' Get the name of each variable of the net
    #'
    #' @returns Character vector with the name of each \code{variable} object
    getVarNames = function()    {   names(private$variables)   },




    #' @description
        #' Get the type of each variable of the net (C for continuous, D for discrete and
        #' P-C for pseudo-continuous)
    #'
    #' @returns Character vector with the type of each \code{variable} object
    getVarTypes = function()  {
      varTypes <- unlist(lapply(1:length(private$variables),
                                function(i)  private$variables[[i]]$getVarType()))
      names(varTypes) <- names(private$variables)
      return(varTypes)
    },




    #' @description
        #' Modify the field \code{variables}. It contains the parametric fit of all the variables
        #' of the net
    #'
    #' @param variables List of \code{variable} objects, one for each variable of the dataset
    setVariables = function(variables)  {   private$variables <- variables   },




    #' @description
        #' Modify the field \code{links}. It contains the structure of the net
    #'
    #' @param links Structure of the net. It can be a list with character vectors of length 2
    #'   containing the arcs of the net (start,end) or an adjacency matrix
    setLinks = function(links)  {
      self$validateLinks(links)
      if (is.matrix(links))   private$links <- self$convertLinksToList(links)
      else   private$links <- links

      self$validate()
    },







    #' @description
        #' Change the structure of the object that contains the links of the net. In this case
        #' from a list of length 2 containing the arcs of the net (start,end) to an adjacency
        #' matrix
    #'
    #' @param links List with vectors of length 2 containing the arcs of the net (start,end)
    #' @param varNames Character vector with the names of all the variables
    #'
    #' @returns Adjacency matrix
    #'
    #' @examples
        #' \donttest{
        #' # necessary net
        #' net0 <- net$new()
        #'
        #' # lists of links
        #' l1 <- list(c('V3','V2'),c('V2','V4'),c('V2','V1'),c('V2','V5'))
        #' l2 <- list(c('C','B'),c('B','D'),c('B','A'))
        #'
        #' # convert lists to adjacency matrices
        #' net0$convertLinksToMatrix(links=l1,varNames=c('V1','V2','V3','V4','V5','V6'))
        #' net0$convertLinksToMatrix(links=l1,varNames=c('V1','V2','V3','V4','V5'))
        #' net0$convertLinksToMatrix(links=l2,varNames=c('A','B','C','D'))
        #' }
    convertLinksToMatrix = function(links=NA,varNames=NA)  {
      # check if the list is well defined
      if (!all(sapply(links,is.character)) || !all(lengths(links)==2))
        stop('The list of links must be character and made by vectors of length 2 \n',call.<-FALSE)

      # compute the number of nodes of the net and name of variables
      if (all(is.na(varNames)))   varNames <- sort(unique(unlist(links)))
      nNodes <- length(varNames)

      # convert the links to a matrix with two columns
      i <- do.call(rbind,lapply(links, function(l)  match(l,varNames)))

      # create an empty matrix and set the arcs
      m <- matrix(0,nNodes,nNodes)
      m[i] <- 1
      colnames(m) <- varNames
      rownames(m) <- varNames

      return(m)
    },




    #' @description
        #' Change the structure of the object that contains the links of the net. In this case
        #' from an adjacency matrix to a list of length 2 containing the arcs of the net
        #' (start,end)
    #'
    #' @param links Adjacency matrix
    #' @param varNames Character vector with the names of all the variables
    #'
    #' @returns List with vectors of length 2 containing the arcs of the net (start,end)
    #'
    #' @examples
        #' \donttest{
        #' # necessary net
        #' net0 <- net$new()
        #'
        #' # adjacency matrices
        #' m1 <- matrix(c(0,1,rep(0,5),1,rep(0,8),1,rep(0,4),1,rep(0,3)),nrow=5)
        #' m2 <- m1
        #' m3 <- m1
        #' colnames(m1) <- c('V1','V2','V3','V4','V5')
        #' rownames(m1) <- c('V1','V2','V3','V4','V5')
        #' colnames(m2) <- c('A','B','C','D','E')
        #' rownames(m2) <- c('A','B','C','D','E')
        #'
        #' # convert adjacency matrices to lists
        #' net0$convertLinksToList(links=m1)
        #' net0$convertLinksToList(links=m2)
        #' net0$convertLinksToList(links=m3,varNames=c('salary','car','nation','status','age'))
        #' }
    convertLinksToList = function(links=NA,varNames=NA)  {
      if (all(is.na(varNames)))  {
        if (length(colnames(links))==0)   varNames <- paste0('V',1:ncol(links))
        else   varNames <- colnames(links)
      }

      i <- which(links==1,arr.ind=TRUE)
      lapply(1:nrow(i), function(k)  varNames[as.integer(i[k,])])
    },




    #' @description
        #' Check if the links of the net is well defined. It returns an error if not. It can be
        #' an adjacency matrix or a list of vectors of length 2 containing each arc
    #'
    #' @param links Adjacency matrix or list with vectors of length 2 containing the arcs of
    #'   the net (start,end)
    #' @param varNames Character vector with the names of all the variables
    #'
    #' @keywords internal
    validateLinks = function(links=private$links,varNames=NA) {

      # validate the conditions of the structure as an adjacency matrix
      validateMatrix = function(m) {
        # the matrix must be made by 0 and 1
        if (!is.numeric(m) || !all(m %in% c(0,1)))
          stop('All the values in links must be 0 and 1 \n', call. <- FALSE)

        # the diagonal must be made by 0
        if (!all(diag(m)==0))
          stop('A variable cannot be linket to itself \n', call. <- FALSE)

        # the matrix cannot contain loops
        if (!igraph::is_dag(igraph::graph_from_adjacency_matrix(m,mode='directed')))
          stop('The structure cannot contain loops \n', call. <- FALSE)
      }



      # check when links is not empty
      if (!all(is.na(links)))  {
        # when it is a matrix
        if (is.matrix(links))   validateMatrix(links)

        # when it is a list
        else if (is.list(links))  {
          # convert the list to an adjacency matrix and validate
          m <- self$convertLinksToMatrix(links=links,varNames=varNames)
          validateMatrix(m)
        }
        else   stop('Links must be an adjacency matrix or a list of arcs \n', call. <- FALSE)
      }

      invisible(private)
    },




    #' @description
        #' Check if the all the fields of the class are well defined. Executed when an object is
        #' created. \code{links} must be an adjacency matrix or a list of vectors of length 2
        #' containing each arc, \code{parents} and \code{children} must agree with \code{links}.
        #' Each object from class \code{variable} is validated. To be used when the object was
        #' modified
    #'
    #' @examples
        #' # create testing net and validate
        #' net1 <- makeTestingNet1()
        #' net1$validate()
    validate = function() {
      # check if the net is not completely empty
      if (!all(is.na(private$variables)) | !all(is.na(private$links)))  {
        # validate the links
        #validateLinks(private$links)

        # check parents and children of each variable in links
        l <- c()
        for (i in 1:length(private$variables)) {
          parents <- private$variables[[i]]$getParents()
          children <- private$variables[[i]]$getChildren()

          # create the links
          if (!all(is.na(parents)))
            l <- rbind(l,cbind(parents,rep(names(private$variables)[i],length(parents))))
          if (!all(is.na(children)))
            l <- rbind(l,cbind(rep(names(private$variables)[i],length(children)),children))

          #if (!all(is.na(posParents)))
          #  l <- rbind(l,cbind(posParents,rep(i,length(posParents))))
          #if (!all(is.na(posChildren)))
          #  l <- rbind(l,cbind(rep(i,length(posChildren)),posChildren))
        }

        # convert list of links to matrix
        matrixLinks <- do.call(rbind, private$links)

        # create keys for each links
        keyLinks <- paste(matrixLinks[,1],matrixLinks[,2],sep = "-")
        keyL  <- paste(l[,1],l[,2],sep = "-")

        #cat('\n keyLinks = ',keyLinks)
        #cat('\n keyL = ',keyL)
        #cat('\n cond = ',all(keyL %in% keyLinks))
        #cat('\n nrow(l) = ',nrow(l),'  y longitud de links = ',length(private$links))

        # check if all the rows of l are in the links
        if (!all(keyL %in% keyLinks) || nrow(l)!=2*length(private$links))
          stop('Links must match with the links of the variables \n', call. <- FALSE)

        # validate each variable
        lapply(private$variables,function(x)  x$validate())
      }

      invisible(private)
    },




    #' @description
        #' Compute the type of each variable according to the variables that will be discretized
        #' It can discretize all the continuous variables, only pseudo-continuous variables or
        #' none of them
    #'
    #' @param data Dataframe with the observations of all the variables
    #' @param toDiscretize Character with the kind of variables that have to be discretized.
    #'   (\code{no} for none, \code{P-C} for pseudo-continuous variables only or \code{all} for
    #'   all the continuous variables)
    computeVarTypes = function(data=NA,toDiscretize=NA) {

      # no discretize
      discretizeNo = function(i) {
        #' discrete variable
        if (is.character(data[,i]) || length(table(data[,i]))<=10)   type <- 'D'
        else   type <- 'C'
        return(type)
      }


      # discretize only pseudo-continuous variables
      discretizePC = function(i) {
        if (is.character(data[,i]) || length(table(data[,i]))<=10)   type <- 'D'
        else if (length(table(data[,i]))<=0.05*nrow(data))   type <- 'P-C'
        else   type <- 'C'
        return(type)
      }


      # discretize all non discrete variables
      discretizeAll = function(i) {
        if (is.character(data[,i]) || length(table(data[,i]))<=10)   type <- 'D'
        else   type <- 'P-C'
        return(type)
      }


      if (is.na(toDiscretize) || toDiscretize=='P-C')
        varTypes <- sapply(1:ncol(data),function(i)  discretizePC(i))
      else if (toDiscretize=='no')
        varTypes <- sapply(1:ncol(data),function(i)  discretizeNo(i))
      else if (toDiscretize=='all')
        varTypes <- sapply(1:ncol(data),function(i)  discretizeAll(i))
      else   stop('The options to discretize must be: no, P-C or all \n', call. <- FALSE)

      return(varTypes)
    },




    #' @description
        #' Discretize the necessary variables of the dataset as a previous step to learn a
        #' Bayesian Network. It can discretize all the continuous variables, only pseudo-continuous
        #' variables or none of them
    #'
    #' @param data Dataframe with the observations of all the variables
    #' @param varTypes Character vector with the type of all the variables (C for continuous,
    #'   D for discrete and P-C for pseudo-continuous)
    #' @param toDiscretize Character with the kind of variables that have to be discretized.
    #'   (\code{no} for none, \code{P-C} for pseudo-continuous variables only or \code{all} for
    #'   all the continuous variables)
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
    #' @keywords internal
    discretize = function(data=NA,varTypes=NA,toDiscretize=NA,dom=NA,nFactors=NA,splitPoints=NA,
                          discretizeMethod=NA)  {
      if (all(is.na(toDiscretize)))   toDiscretize <- 'P-C'
      if (all(is.na(varTypes)))   varTypes <- self$computeVarTypes(data=data,toDiscretize=toDiscretize)

      # variables to discretize
      discretizeIdx <- which(varTypes=='P-C')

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

      return(list(splitPoints,data))
    },







    #' @description
        #' Check if all the parameters of the method \code{learn} are well defined
    #'
    #' @param data Dataframe with the observations of all the variables
    #' @param varNames Character vector with the names of all the variables
    #' @param varTypes Character vector with the type of all the variables (C for continuous,
    #'   D for discrete and P-C for pseudo-continuous)
    #' @param test Percentage of the observations corresponding to the test. Between 0 and 1
    #' @param toDiscretize Character with the kind of variables that have to be discretized.
    #'   (\code{no} for none, \code{P-C} for pseudo-continuous variables only or \code{all} for
    #'   all the continuous variables)
    #' @param testDep Character with the score used in tests of dependence between variables in
    #'   algorithm \code{MMHC}. By default, mutual information (\code{MI})
    #' @param thresholdMI Non-negative numeric value specifying the minimum mutual information
    #'   threshold required to establish a dependence link between two variables. Pairs with
    #'   mutual information below this value are considered independent in algorithm \code{MMHC}.
    #'   Must be between 0 and 1. By default, \code{0.05}
    #' @param scoreType Character with the used score to compare two different nets. The score of
    #'   the global net is the sum of the score of each variable. Options: Bayesian Information
    #'   Criterion \code{bic} or Extended Bayesian Information Criterion \code{ebic}. By default,
    #'   \code{bic}
    #' @param sigmaEbic Non-negative number value for the penalty constant used in \code{ebic}.
    #'   By default, 0.5
    #' @param nMaxParents Natural number with the maximum number of parents per variable. By
    #'   default, \code{NA}, no limitation
    #' @param scoreImp Non-negative number value with the percentage of necessary improvement
    #'   in the score of the net to add a new link in \code{HC} algorithm. Used to naturally
    #'   reduce the number of links in a net. By default, 0, no increase is applied
    #' @param availableLinks List with character vectors of length 2 containing the candidate
    #'   arcs that the learning algorithm is permitted to evaluate. By default, \code{NULL},
    #'   all possible variable pairs are considered. Used in \code{HC} algorithm
    #' @param whiteList List with character vectors of length 2 containing the links that
    #'   must be mandatorily included in the learned network structure regardless of score or
    #'   independence tests. Used in \code{HC} algorithm
    #' @param blackList List with character vectors of length 2 containing the links that
    #'   are strictly prohibited and cannot be included in the learned network structure.
    #'   Used in \code{HC} algorithm
    #' @param quick Boolean to decide if a efficient process to discretize the continuous parents
    #'   is used. It splits each parent into 2 halves and stop the process. By default, \code{FALSE}
    #' @param quickTmop Boolean to decide if a efficient process to learn each tMoP is used. It
    #'   reduces the number of kernel points and simplify its computing and set the degree of
    #'   the polynomials. By default, \code{FALSE}
    #' @param seed Non-negative number to set the seed when randomly split the dataset in train
    #'   and test
    #'
    #' @returns List containing the previous parameters: \code{varNames},\code{varTypes},
    #'   \code{test},\code{testDep},\code{pValueDep},\code{nMaxParents},\code{scoreImp},
    #'   \code{quick},\code{seed} and \code{selectVar}, which contain all the variables
    #'
    #' @keywords internal
    validateLearnParameters = function(data=NA,varNames=NA,varTypes=NA,test=NA,toDiscretize=NA,
                                       testDep=NA,thresholdMI=NA,scoreType=NA,sigmaEbic=NA,
                                       nMaxParents=NA,scoreImp=NA,availableLinks=NA,whiteList=NA,
                                       blackList=NA,quick=NA,quickTmop=NA,seed=NA) {
      # data
      if (all(is.na(data)))   stop('The dataset must be specified \n', call. <- FALSE)

      # varNames
      if (all(is.na(varNames)))   varNames <- names(data)
      else if (!is.character(varNames) || length(varNames)!=ncol(data))
        stop('The name must be specified for each variable \n', call. <- FALSE)

      # test
      if (is.na(test))   test <- 0.2
      else if (!is.numeric(test) || test<=0 || test>0.5)
        stop('The percentage of observation for test must be less than 50% \n', call. <- FALSE)

      # toDiscretize
      if (all(is.na(toDiscretize)))   toDiscretize <- 'P-C'
      else if (!toDiscretize %in% c('no','P-C','all'))
        stop('The variables to discretize must be: no, P-C or all \n', call. <- FALSE)

      # testDep
      if (is.na(testDep))   testDep <- 'mi'
      else if (!testDep %in% c('mi'))
        stop('The test of dependence must be: mi \n', call. <- FALSE)

      # thresholdMI
      if (all(is.na(thresholdMI)))   thresholdMI <- 0.05
      else if (!is.numeric(thresholdMI) || thresholdMI<=0 || thresholdMI>=1)
        stop('The p-value for dependence must be a number between 0 and 1 \n', call. <- FALSE)

      # varTypes
      if (all(is.na(varTypes)))   varTypes <- self$computeVarTypes(data,toDiscretize)
      else if (length(varTypes)!=ncol(data))
        stop('The type must be specified for each variable \n', call. <- FALSE)
      else if (sum(is.na(match(varTypes,c('D','C','P-C'))))>0)
        stop('The type of variable must be D, C or P-C \n', call. <- FALSE)
      names(varTypes) <- varNames

      # scoreType
      if (is.na(scoreType))   scoreType <- 'bic'
      else if (!scoreType %in% c('bic','ebic'))
        stop('The type of global score must be: bic or ebic \n', call. <- FALSE)

      # sigmaEbic
      if (all(is.na(sigmaEbic)))   sigmaEbic <- 0.5
      else if (!is.numeric(sigmaEbic) || sigmaEbic<0 || sigmaEbic>1)
        stop('Sigma must be a number between 0 and 1 \n', call. <- FALSE)

      # nMaxParents
      if (all(is.na(nMaxParents)))   nMaxParents <- ncol(data) - 1
      else if (nMaxParents!=as.integer(nMaxParents) || nMaxParents<=0)
        stop(' The maximum number of parents must be a positive integer \n', call. <- FALSE)

      # scoreImp
      if (is.na(scoreImp))   scoreImp <- 0
      else if (!is.numeric(scoreImp) || scoreImp<0)
        stop('The percentage of improvement in score must be a number greate than 1 \n',
             call. <- FALSE)

      # availableLinks
      self$validateLinks(links=availableLinks,varNames=varNames)

      # include all the variables despite there is a list of available links
      selectVar <- 1:length(varNames)

      # whiteList
      self$validateLinks(links=whiteList,varNames=varNames)

      # blackList
      if (!all(is.na(blackList)))  {
        if (!all(sapply(blackList,is.character)) || !all(lengths(blackList)==2))
          stop('The blackList must be character and made by vectors of length 2 \n',call.<-FALSE)

        links <- unique(unlist(blackList))
        if (any(is.na(match(links,varNames))))
          stop('The blackList must contain only variables of the dataset \n',call.<-FALSE)
      }

      # whiteList and blackList
      if (!all(is.na(whiteList)) & !all(is.na(blackList)))  {
        m <- any(vapply(whiteList,function(w)  any(vapply(blackList,function(b) identical(b,w),
                                                          logical(1))),logical(1)))
        if (m)   stop('The whiteList and blackList must be disjoints \n', call. <- FALSE)
      }

      # whiteList and availableLinks
      if (!all(is.na(whiteList)) & !all(is.na(availableLinks)))  {
        m <- all(vapply(whiteList,function(w)  any(vapply(availableLinks,function(p)
                                               identical(p,w),logical(1))),logical(1)))
        if (!m)   stop('The possible links must contain the whiteList \n', call. <- FALSE)
      }

      # quick
      if (is.na(quick))  quick <- FALSE
      else if (!is.logical(quick))
        stop('The quick method of learning must be logical \n', call. <- FALSE)

      # quickTmop
      if (is.na(quickTmop))  quickTmop <- FALSE
      else if (!is.logical(quickTmop))
        stop('The quickTmop method of learning must be logical \n', call. <- FALSE)

      # seed
      if (!all(is.na(seed)) && !is.numeric(seed))
        stop('The seed must be numeric \n',call. <- FALSE)

      l <- list(varNames[selectVar],varTypes[selectVar],test,testDep,thresholdMI,scoreType,
                sigmaEbic,nMaxParents,scoreImp,quick,quickTmop,seed,selectVar)
      names(l) <- c('varNames','varTypes','test','testDep','thresholdMI','scoreType','sigmaEbic',
                    'nMaxParents','scoreImp','quick','quickTmop','seed','selectVar')
      return(l)
    },




    #' @description
        #' Compute necessary parameters to run the method \code{learn}
    #'
    #' @param data Dataframe with the observations of all the variables
    #' @param varNames Character vector with the names of all the variables
    #' @param varTypes Character vector with the type of all the variables (C for continuous,
    #'   D for discrete and P-C for pseudo-continuous)
    #' @param dataMin,dataMax Numeric vectors with minimum and maximum value of all the
    #'   variables. Vectors of length equal to the number of variable of the nets. Not used
    #'   elements corresponding to discrete or pseudo-continuous variables. By default, the
    #'   maximum and minimum of the observations provided
    #' @param maxDegree Maximum degree for the polynomial fit. By default, 7
    #' @param dataDisc Dataframe discretized from \code{data}. Used when the structure was
    #'   previously computed and continuous and pseudo-continuous variables discretized
    #' @param splitPoints Numeric vector with the points to use in the discretization in case it
    #'   is specified by the user. Must be sorted and include the extremes of the domain
    #' @param factors List containing character vectors with all the factors of all the variables.
    #'   List of length equal to the number of variables of the net. Not used elements
    #'   corresponding to continuous variables
    #' @param nFactors Numeric vector with the number of factors to use in the discretization of
    #'   each variable. Vector of length equal to the number of variables of the net. Not used
    #'   elements corresponding to discrete or continuous variables that are not discretized. By
    #'   default, 5. Used in pseudo-continuous variables
    #' @param discretizeMethod Character with the type of discretization. Options:
    #'   \code{equal-width}, \code{equal-frequency} or \code{other} in case the split points are
    #'   specified. By default, \code{equal-width}. Used in pseudo-continuous variables and
    #'   discrete variables in case it is specified
    #'
    #' @returns List containing the previous parameters: \code{dataMin}, \code{dataMax},
    #'   \code{dataDisc}, \code{splitPoints}, \code{factors} and \code{nFactors}
    #'
    #' @keywords internal
    computeLearnParameters = function(data=NA,varNames=NA,varTypes=NA,dataMin=NA,dataMax=NA,
                                      maxDegree=NA,dataDisc=NA,splitPoints=NA,factors=NA,
                                      nFactors=NA,discretizeMethod=NA) {
      # dataMin and dataMax
      if (all(is.na(dataMin)))   dataMin <- as.numeric(sapply(data,min,na.rm=TRUE)) - 0.00001
      if (all(is.na(dataMax)))   dataMax <- as.numeric(sapply(data,max,na.rm=TRUE)) + 0.00001
      #if (all(is.na(dataMin)))   dataMin <- as.numeric(sapply(data,min,na.rm=TRUE))
      #if (all(is.na(dataMax)))   dataMax <- as.numeric(sapply(data,max,na.rm=TRUE))
      else  {
        if (!is.numeric(dataMin) | !is.numeric(dataMax))
          stop('The minimum and maximum of data must be numeric \n', call. <- FALSE)
        if (min(dataMax[which(varTypes=='C')]-dataMin[which(varTypes=='C')],na.rm=TRUE)<=0)
          stop('The maximum of each variable must be higher than the minimum \n', call. <- FALSE)
      }
      names(dataMin) <- varNames
      names(dataMax) <- varNames

      # maxDegree
      if (all(is.na(maxDegree)))   maxDegree <- 7

      # dom
      extremes <- cbind(dataMin,dataMax)
      dom <- lapply(1:nrow(extremes), function(k)  extremes[k,])
      names(dom) <- varNames

      # discretize
      if (all(is.na(dataDisc)))  {
        l <- self$discretize(data=data,varTypes=varTypes,dom=dom,nFactors=nFactors,
                             splitPoints=splitPoints,discretizeMethod=discretizeMethod)
        dataDisc <- l[[2]]
        splitPoints <- l[[1]]
      }

      # factors
      if (all(is.na(factors)))  {
        factors <- lapply(dataDisc,unique)
        factors <- lapply(factors,as.character)

        # factors in pseudo-continuous variables
        pcVariables <- which(varTypes=='P-C')
        factors[pcVariables] <- lapply(pcVariables,function(i)
          as.character(1:(length(splitPoints[[i]])-1)))
        nFactors <- lengths(factors)
      }
      names(factors) <- varNames
      names(nFactors) <- varNames
      names(splitPoints) <- varNames

      l <- list(dataMin,dataMax,dom,maxDegree,dataDisc,splitPoints,factors,nFactors)
      names(l) <- c('dataMin','dataMax','dom','maxDegree','dataDisc','splitPoints','factors',
                    'nFactors')
      return(l)
    },




    #' @description
        #' Compute the parametrical fit of all the variables of a dataset given the structure
        #' of the net. An object of class \code{variable} is created for each variable
    #'
    #' @param data Dataframe with the observations of all the variables
    #' @param links Adjacency matrix or list with vectors of length 2 containing the arcs of
    #'   the net (start,end)
    #' @param varNames Character vector with the names of all the variables
    #' @param varTypes Character vector with the type of all the variables (C for continuous,
    #'   D for discrete and P-C for pseudo-continuous)
    #' @param toDiscretize Character with the kind of variables that have to be discretized.
    #'   (\code{no} for none, \code{P-C} for pseudo-continuous variables only or \code{all} for
    #'   all the continuous variables)
    #' @param dataMin,dataMax Numeric vectors with minimum and maximum value of all the
    #'   variables. Vectors of length equal to the number of variable of the nets. Not used
    #'   elements corresponding to discrete or pseudo-continuous variables. By default, the
    #'   maximum and minimum of the observations provided
    #' @param maxDegree Maximum degree for the polynomial fit. By default, 7
    #' @param dataDisc Dataframe discretized from \code{data}. Used when the structure was
    #'   previously computed and continuous and pseudo-continuous variables discretized
    #' @param splitPoints Numeric vector with the points to use in the discretization in case it
    #'   is specified by the user. Must be sorted and include the extremes of the domain
    #' @param factors List containing character vectors with all the factors of all the variables.
    #'   List of length equal to the number of variables of the net. Not used elements
    #'   corresponding to continuous variables
    #' @param nFactors Numeric vector with the number of factors to use in the discretization of
    #'   each variable. Vector of length equal to the number of variables of the net. Not used
    #'   elements corresponding to discrete or continuous variables that are not discretized. By
    #'   default, 5. Used in pseudo-continuous variables
    #' @param discretizeMethod Character with the type of discretization. Options:
    #'   \code{equal-width}, \code{equal-frequency} or \code{other} in case the split points are
    #'   specified. By default, \code{equal-width}. Used in pseudo-continuous variables and
    #'   discrete variables in case it is specified
    #'
    #' @returns List of \code{variable} objects, one for each variable of the dataset. If a
    #'   variable is not linked to any other (isolated variable), it is still fitted
    #'
    #' @examples
        #' \donttest{
        #' # synthetic dataset
        #' data('dataSchool')
        #'
        #' # necessary net
        #' net0 <- net$new()
        #'
        #' # list of links
        #' links <- list(c('study','sleep'),c('sleep','attend'),c('study','mark'))
        #'
        #' # learn the net
        #' net0$learnWithLinks(data=dataSchool,links=links)
        #' }
    learnWithLinks = function(data=NA,links=NA,varNames=NA,varTypes=NA,toDiscretize=NA,
                              dataMin=NA,dataMax=NA,maxDegree=NA,dataDisc=NA,splitPoints=NA,
                              factors=NA,nFactors=NA,discretizeMethod=NA) {
      # check all the parameters
      p <- self$validateLearnParameters(data=data,varNames=varNames,varTypes=varTypes,
                                        toDiscretize=toDiscretize)
      varNames <- p$varNames
      varTypes <- p$varTypes
      #toDiscretize <- p$toDiscretize
      nVar <- ncol(data)

      # validate the links
      self$validateLinks(links=links,varNames=varNames)

      # convert the list of links to matrix or list (parents in rows)
      if (all(is.na(links)))   stop('The links must be specified \n', call. <- FALSE)
      else if (is.list(links))   matrixLinks <- self$convertLinksToMatrix(links,varNames)
      else  {
        matrixLinks <- links
        links <- self$convertLinksToList(links)
      }

      # the rest of the parameters
      p <- self$computeLearnParameters(data=data,varNames=varNames,varTypes=varTypes,
                            dataMin=dataMin,dataMax=dataMax,maxDegree=maxDegree,
                            dataDisc=dataDisc,splitPoints=splitPoints,factors=factors,
                            nFactors=nFactors,discretizeMethod=discretizeMethod)
      dataMin <- p$dataMin
      dataMax <- p$dataMax
      maxDegree <- p$maxDegree
      data <- p$dataDisc
      splitPoints <- p$splitPoints
      factors <- p$factors
      nFactors <- p$nFactors

      # variables with and without parents to estimate
      varWithParents <- unique(sapply(links,'[',2))
      #varNoParents <- setdiff(unique(sapply(links,'[',1)),varWithParents)
      varNoParents <- varNames[-match(varWithParents,varNames)]

      # initialize the variables
      variables <- vector('list',nVar)
      names(variables) <- varNames
      var0 <- variable$new()

      # variables without parents
      for (i in 1:length(varNoParents))  {
        # select the children
        children <- which(matrixLinks[varNoParents[i],]==1)

        v <- varNoParents[i]
        #cat('\n \n Variable = ',varNoParents[i],' con hijos = ',children)
        #cat('\n varTypes[v] = ',varTypes[v])
        #cat('\n v = ',v)
        #cat('\n data = ',data[,v])

        variables[[varNoParents[i]]] <- var0$learn(varType=varTypes[v],data=data[,v],
                            dataMin=dataMin[v],dataMax=dataMax[v],maxDegree=maxDegree,
                            factors=factors[[v]],discretize=FALSE,dom=c(dataMin[v],dataMax[v]),
                            nFactors=nFactors[v],splitPoints=splitPoints[[v]],
                            children=varNames[children])
      }

      # variables with parents
      for (i in 1:length(varWithParents))  {
        # select the parents and children
        parents <- which(matrixLinks[,varWithParents[i]]==1)
        parentsCont <- parents[varTypes[parents]=='C']
        parentsDisc <- parents[varTypes[parents]!='C']
        children <- which(matrixLinks[varWithParents[i],]==1)

        # learn the variable
        v <- varWithParents[i]
        variables[[v]] <- var0$learn(varType=varTypes[v],data=data[,v],dataMin=dataMin[v],
                        dataMax=dataMax[v],maxDegree=maxDegree,factors=factors[[v]],
                        discretize=FALSE,dom=c(dataMin[v],dataMax[v]),nFactors=nFactors[v],
                        splitPoints=splitPoints[[v]],dataParents=data.frame(data[,parents]),
                        parents=varNames[parents],parentsType=varTypes[parents],
                        dataParentsMin=dataMin[parentsCont],dataParentsMax=dataMax[parentsCont],
                        factorsParents=as.list(factors[parentsDisc]),children=varNames[children])
      }

      return(variables[sort(c(varWithParents,varNoParents))])
    },




    #' @description
        #' Learn the structure and the parametric fit of a hybrid Bayesian Network from a dataset
        #' using the Hill-Climbing algorithm. It splits the dataset in train and test to validate
        #' each net
        #'
    #' @param data Dataframe with the observations of all the variables
    #' @param varNames Character vector with the names of all the variables
    #' @param varTypes Character vector with the type of all the variables (C for continuous,
    #'   D for discrete and P-C for pseudo-continuous)
    #' @param test Percentage of the observations corresponding to the test. Between 0 and 1
    #' @param toDiscretize Character with the kind of variables that have to be discretized.
    #'   (\code{no} for none, \code{P-C} for pseudo-continuous variables only or \code{all} for
    #'   all the continuous variables)
    #' @param dataMin,dataMax Numeric vectors with minimum and maximum value of all the
    #'   variables. Vectors of length equal to the number of variable of the nets. Not used
    #'   elements corresponding to discrete or pseudo-continuous variables. By default, the
    #'   maximum and minimum of the observations provided
    #' @param maxDegree Maximum degree for the polynomial fit. By default, 7
    #' @param splitPoints Numeric vector with the points to use in the discretization in case it
    #'   is specified by the user. Must be sorted and include the extremes of the domain
    #' @param factors List containing character vectors with all the factors of all the variables.
    #'   List of length equal to the number of variables of the net. Not used elements
    #'   corresponding to continuous variables
    #' @param nFactors Numeric vector with the number of factors to use in the discretization of
    #'   each variable. Vector of length equal to the number of variables of the net. Not used
    #'   elements corresponding to discrete or continuous variables that are not discretized. By
    #'   default, 5. Used in pseudo-continuous variables
    #' @param discretizeMethod Character with the type of discretization. Options:
    #'   \code{equal-width}, \code{equal-frequency} or \code{other} in case the split points are
    #'   specified. By default, \code{equal-width}. Used in pseudo-continuous variables and
    #'   discrete variables in case it is specified
    #' @param scoreType Character with the used score to compare two different nets. The score of
    #'   the global net is the sum of the score of each variable. Options: Bayesian Information
    #'   Criterion \code{bic} or Extended Bayesian Information Criterion \code{ebic}. By default,
    #'   \code{bic}
    #' @param sigmaEbic Non-negative number value for the penalty constant used in \code{ebic}.
    #'   By default, 0.5
    #' @param scoreImp Non-negative number value with the percentage of necessary improvement
    #'   in the score of the net to add a new link in \code{HC} algorithm. Used to naturally
    #'   reduce the number of links in a net. By default, 0, no increase is applied
    #' @param availableLinks List with character vectors of length 2 containing the candidate
    #'   arcs that the learning algorithm is permitted to evaluate. By default, \code{NULL},
    #'   all possible variable pairs are considered. Used in \code{HC} algorithm
    #' @param whiteList List with character vectors of length 2 containing the links that
    #'   must be mandatorily included in the learned network structure regardless of score or
    #'   independence tests. Used in \code{HC} algorithm
    #' @param blackList List with character vectors of length 2 containing the links that
    #'   are strictly prohibited and cannot be included in the learned network structure.
    #'   Used in \code{HC} algorithm
    #' @param nMaxParents Natural number with the maximum number of parents per variable. By
    #'   default, \code{NA}, no limitation
    #' @param quick Boolean to decide if a efficient process to discretize the continuous parents
    #'   is used. It splits each parent into 2 halves and stop the process. By default, \code{FALSE}
    #' @param quickTmop Boolean to decide if a efficient process to learn each tMoP is used. It
    #'   reduces the number of kernel points and simplify its computing and set the degree of
    #'   the polynomials. By default, \code{FALSE}
    #' @param seed Non-negative number to set the seed when randomly split the dataset in train
    #'   and test
    #'
    #' @returns Object from class \code{net} containing the structure of the net \code{links}
    #'   and a list of \code{variable} objects containing the parametric fit of each one
    #'
    #'
    learnHC = function(data=NA,varNames=NA,varTypes=NA,test=NA,toDiscretize=NA,dataMin=NA,
                       dataMax=NA,maxDegree=NA,splitPoints=NA,factors=NA,nFactors=NA,
                       discretizeMethod=NA,scoreType=NA,sigmaEbic=NA,scoreImp=NA,availableLinks=NA,
                       whiteList=NA,blackList=NA,nMaxParents=NA,quick=NA,quickTmop=NA,seed=NA) {




      # learn the variable X with parent Y
      learnVariable1Parent = function(X,Y) {
        # position of variables in the dataframe
        i <- match(X,varNames)
        j <- match(Y,varNames)

        # learn the variable
        var <- var0$learn(varType=varTypes[i],data=dataTrain[,i],dataMin=dataMin[i],
                      dataMax=dataMax[i],maxDegree=maxDegree,factors=factors[[i]],
                      discretize=FALSE,dom=c(dataMin[i],dataMax[i]),nFactors=nFactors[i],
                      splitPoints=splitPoints[[i]],dataParents=data.frame(dataTrain[,j]),
                      parents=varNames[j],parentsType=varTypes[j],dataParentsMin=dataMin[j],
                      dataParentsMax=dataMax[j],factorsParents=list(factors[[j]]),quick=quick,
                      quickTmop=quickTmop)

        #cat('\n variable(',i,' ',j,') \n')
        #cat('\n factors = \n')
        #print(factors)
        #cat('\n dataParents = ',dataTrain[,j],'\n')
        #var$print()


        var$bic(data=dataTest[,i],dataParents=data.frame(dataTest[,j]))
      }





      # update the computed score and calculate the global score of a new net
      scoreNewNet = function(links=NA,matrixLinks=NA) {
        # initialize the score of the net
        scoreNet <- 0

        # variables with and without parents to estimate
        varWithParents <- match(unique(sapply(links,'[',2)),varNames)
        varNoParents <- c(1:nVar)[-varWithParents]
        #varNoParents <- varNames[-match(varWithParents,varNames)]

        #cat('\n \n \n variables con padres = ',varWithParents,'y sin padres = ',varNoParents)

        # variables without parents
        posComputed <- which(fitted$variables %in% varNames[varNoParents] &
                               is.na(fitted$parents))
        #posComputed <- which(fitted$variables %in% varNoParents & is.na(fitted$parents))
        scoreNet <- scoreNet + sum(fitted$score[posComputed])

        # variables with parents
        for (i in 1:length(varWithParents))  {
          # select the parents
          parents <- which(matrixLinks[,varWithParents[i]]==1)
          parentsCont <- parents[varTypes[parents]=='C']
          parentsDisc <- parents[varTypes[parents]!='C']


          #cat('\n \n Para estimar = ',varWithParents[i],' y padres = ',parents)
          #cat('\n padres continuos = ',parentsCont,'  discretos = ',parentsDisc)


          # check if the varWithParents and parents are already fitted
          usedChildren <- vapply(fitted$variables,function(c)
                                          identical(c,varNames[varWithParents[i]]),logical(1))
          usedParents <- vapply(fitted$parents,function(c)
                                          identical(c,varNames[parents]),logical(1))

          # position of the score when it was already fitted
          posComputed <- which(usedChildren & usedParents==TRUE)
          #cat('\n VARIABLES CON PADRES')
          #cat('\n usedChildren = ',usedChildren)
          #cat('\n usedParents = ',usedParents)
          #cat('\n posComputed = ',posComputed)


          if (length(posComputed)>0)   scoreNet <- scoreNet + fitted$score[posComputed]
          else  {
            v <- varWithParents[i]


            #if (length(parents)>2)  {
            #   t1 = Sys.time()
            #   cat('\n \n \n nueva variable ',varNames[v],' con padres ',varNames[parents])

            #   cat('\n    varType = ',varTypes[v])
            #   cat('\n    dataMin = ',dataMin[v])
            #   cat('\n    dataMax = ',dataMax[v])
            #   #cat('\n    factors = ',factors[[v]])
            #   cat('\n    parentsType = ',varTypes[parents])
            #   cat('\n    numero observaciones = ',nrow(data))
            #   cat('\n    dataParentsMin = ',dataMin[parentsCont])
            #   cat('\n    dataParentsMax = ',dataMax[parentsCont])
            #   cat('\n    factorsParents total = ',prod(lengths(factors[parentsDisc])))
            #   print(factors[parentsDisc])
            #   cat('\n   data = ')
            #   print(dataTrain[,v])
            #   cat('\n   dataParents = ')
            #   print(dataTrain[,parents])


            #}




            # learn the variable
            var <- var0$learn(varType=varTypes[v],data=dataTrain[,v],dataMin=dataMin[v],
                        dataMax=dataMax[v],factors=factors[[v]],discretize=FALSE,
                        dom=c(dataMin[v],dataMax[v]),maxDegree=maxDegree,nFactors=nFactors[v],
                        splitPoints=splitPoints[[v]],dataParents=dataTrain[,parents],
                        parents=varNames[parents],parentsType=varTypes[parents],
                        dataParentsMin=dataMin[parentsCont],dataParentsMax=dataMax[parentsCont],
                        factorsParents=factors[parentsDisc],quick=quick,quickTmop=quickTmop)

            #if (length(parents)>2)  cat('\n     Termina variable y empieza BIC con tiempo ',
            #                            Sys.time()-t1)


            # compute the score
            score <- var$bic(data=dataTest[,v],dataParents=dataTest[,parents])
            scoreNet <- scoreNet + score

            #if (length(parents)>2)  cat('\n     Termina BIC con tiempo total',Sys.time()-t1)


            # update the number of fitted variables
            nFitted <<- nFitted + 1

            # make fitted bigger, if necessary
            if (nFitted>nrow(fitted))  {
              newFitted <- data.frame(score=numeric(size),variables=character(size),
                                      stringsAsFactors=FALSE)
              newFitted$parents <- vector('list',size)
              fitted <<- rbind(fitted,newFitted)
            }

            # update the fitted variables, parents and score
            fitted$variables[nFitted] <<- varNames[v]
            fitted$parents[[nFitted]] <<- varNames[parents]
            fitted$score[nFitted] <<- score

            #cat('\n nuevo fitted = \n')
            #print(fitted[nFitted,])
          }
        }

        # when computing the ebic
        if (scoreType=='ebic')  {
          # used variables
          a <- apply(matrixLinks,2,sum) + apply(matrixLinks,1,sum)
          scoreNet <- scoreNet - sigmaEbic * length(which(a>0)) * log10(match(1,matrixLinks))
        }

        return(scoreNet)
      }







      # check all the parameters
      p <- self$validateLearnParameters(data=data,varNames=varNames,varTypes=varTypes,test=test,
                          toDiscretize=toDiscretize,scoreType=scoreType,sigmaEbic=sigmaEbic,
                          nMaxParents=nMaxParents,scoreImp=scoreImp,availableLinks=availableLinks,
                          whiteList=whiteList,blackList=blackList,quick=quick,quickTmop=quickTmop,
                          seed=seed)
      varNames <- p$varNames
      varTypes <- p$varTypes
      selectVar <- p$selectVar
      test <- p$test
      scoreType <- p$scoreType
      sigmaEbic <- p$sigmaEbic
      nMaxParents <- p$nMaxParents
      scoreImp <- p$scoreImp
      quick <- p$quick
      quickTmop <- p$quickTmop
      seed <- p$seed

      # the rest of the parameters using the selected variables
      p <- self$computeLearnParameters(data=data[,selectVar],varNames=varNames,varTypes=varTypes,
                                dataMin=dataMin[selectVar],dataMax=dataMax[selectVar],
                                maxDegree=maxDegree,splitPoints=splitPoints[selectVar],
                                factors=factors[selectVar],nFactors=nFactors[selectVar],
                                discretizeMethod=discretizeMethod)
      dataMin <- p$dataMin
      dataMax <- p$dataMax
      maxDegree <- p$maxDegree
      dataDisc <- p$dataDisc
      splitPoints <- p$splitPoints
      factors <- p$factors
      nFactors <- p$nFactors
      #dataMin <- p$dataMin[selectVar]
      #dataMax <- p$dataMax[selectVar]
      #maxDegree <- p$maxDegree
      #dataDisc <- p$dataDisc[,selectVar]
      #splitPoints <- p$splitPoints[selectVar]
      #factors <- p$factors[selectVar]
      #nFactors <- p$nFactors[selectVar]

      # dataTrain and dataTest
      if (!all(is.na(seed)))   set.seed(seed)
      selectTest <- sample(1:nrow(dataDisc),floor(nrow(dataDisc)*test))
      dataTrain <- dataDisc[-selectTest,]
      dataTest <- dataDisc[selectTest,]





      #cat('\n varTypes = ',varTypes)
      #cat('\n splitPoints = ',splitPoints[[5]])
      #cat('\n factors = ',factors[[5]])

      # when availableLinks is included
      if (!all(is.na(availableLinks)))  {
        # used variables
        #varNames <- sort(unique(unlist(availableLinks)))
        # change the direction of the links
        availableLinks2 <- lapply(availableLinks, function(x) x[c(2, 1)])
        availableLinks <- c(availableLinks,availableLinks2)
      }

      nVar <- length(varNames)

      # create a dataframe to save the fitted variables
      size <- 2 * nVar^2
      fitted <- data.frame(score=numeric(size),variables=character(size),stringsAsFactors=FALSE)
      fitted$parents <- vector('list',size)

      # number of fitted variables
      nFitted <- nVar^2

      # learn all the variables with no parents and compute their bic
      fitted$variables[1:nVar] <- varNames
      fitted$parents[1:nVar] <- as.list(rep(NA,nVar))
      var0 <- variable$new()
      fitted$score[1:nVar] <- sapply(1:nVar,function(i) {
        #cat('\n variable ',varNames[i],'. Minimo = ',dataMin[i],' y maximo = ',dataMax[i])
        #cat('\n dataTrain = ',max(dataTrain[,i])<dataMax[i])

                      v <- var0$learn(varType=varTypes[i],data=dataTrain[,i],dataMin=dataMin[i],
                                      dataMax=dataMax[i],maxDegree=maxDegree,
                                      factors=as.character(factors[[i]]),discretize=FALSE,
                                      dom=c(dataMin[i],dataMax[i]),nFactors=nFactors[i],
                                      splitPoints=splitPoints[[i]],quickTmop=quickTmop)
                        v$bic(data=dataTest[,i])
      })

      # all possible links
      if (all(is.na(availableLinks)))  {
        pairsPos <- which(!diag(nVar),arr.ind=TRUE)
        pairs <- apply(pairsPos,2,function(row)  varNames[row])
      }
      else
        pairs <- do.call(rbind,lapply(availableLinks, function(l)  varNames[match(l,varNames)]))
      colnames(pairs) <- NULL


      # learn all the variables with one parent and compute their score
      k <- (nVar+1):(nVar+1+nrow(pairs)-1)
      #k <- (nVar+1):(nVar^2)
      fitted$variables[k] <- mapply(function(i,j)  i, pairs[,1],pairs[,2])
      fitted$parents[k] <- as.list(mapply(function(i,j)   j, pairs[,1],pairs[,2]))
      fitted$score[k] <- mapply(learnVariable1Parent,pairs[,1],pairs[,2])

      cat('\n fitted = \n')
      print(fitted[1:(nVar^2+5),])

      #cat('\n pairs = \n')
      #print(pairs)


      # initialize variables and links checking the whiteList
      if (!all(is.na(whiteList)))  {
        initialLinks <- whiteList
        matrixLinks <- self$convertLinksToMatrix(initialLinks,varNames)
        initialScore <- scoreNewNet(initialLinks,matrixLinks)
      }
      else  {
        initialLinks <- list()
        initialScore <- -Inf
      }
      nChanges <- 0

      # continue splitting
      continue <- TRUE
      while (continue)  {
        # new score and links
        newScore <- c()
        newLinks = list()

        # OPTION 1: add a new link (DEBEN SER BUCLES PORQUE MODIFICAN EL OBJETO FITTED)

        #cat('\n \n \n AÑADIR LINKS')
        for (i in 1:nrow(pairs))  {
          # check if the new link is already added or in blackList
          a <- any(vapply(initialLinks,function(ini)   identical(ini,pairs[i,]),logical(1)))
          b <- any(vapply(blackList,function(b)   identical(b,pairs[i,]),logical(1)))

          if (!a & !b)  {
            # create the new links and convert to matrix
            newLinks1 <- c(initialLinks,list(pairs[i,]))
            matrixLinks1 <- self$convertLinksToMatrix(newLinks1,varNames)

            # number of parents of each variable
            nParents <- apply(matrixLinks1,2,sum)

            if (max(nParents)>nMaxParents)   cat('\n numero de padres = ',nParents)
            #cat('\n newLinks1 = \n')
            #print(newLinks1)




            # check the loops and the number of parents
            if (max(nParents)<=nMaxParents && tryCatch({self$validateLinks(links=newLinks1,
                                  varNames=varNames); TRUE},error=function(e) FALSE))  {
              # compute score and update
              s <- scoreNewNet(newLinks1,matrixLinks1)
              newScore <- c(newScore,s)
              newLinks <- c(newLinks,list(newLinks1))
            }
          }
        }



        # OPTION 2: remove an existing link

        #cat('\n \n \n ELIMINAR LINKS')
        if (length(initialLinks)>2)  {
          for (i in 1:length(initialLinks))  {
            # check if the link is in whiteList
            w <- any(vapply(whiteList,function(w)  identical(initialLinks[[i]],w),logical(1)))

            if (!w)  {
              # create the new links
              newLinks2  <- initialLinks[-i]

              #cat('\n newLinks2 = \n')
              #print(newLinks2)

              # check if the links make an adjacency matrix
              if (tryCatch({self$validateLinks(links=newLinks2,varNames=varNames); TRUE},
                           error=function(e) FALSE)){
                # convert the list of links to matrix (parents in rows)
                matrixLinks2 <- self$convertLinksToMatrix(newLinks2,varNames)

                # compute score and update
                s <- scoreNewNet(newLinks2,matrixLinks2)
                newScore <- c(newScore,s)
                newLinks <- c(newLinks,list(newLinks2))
              }
            }
          }
        }



        # OPTION 3: reverse an existing link

        #cat('\n \n \n CAMBIARR LINKS')
        if (length(initialLinks)>0)  {
          for (i in 1:length(initialLinks))  {
            # check if the link is in whiteList or blackList
            w <- any(vapply(whiteList,function(w)  identical(initialLinks[[i]],w),logical(1)))
            b <- any(vapply(blackList,function(b)  identical(initialLinks[[i]][2:1],b),
                                                                        logical(1)))

            if (!w & !b)  {
              # create the new links
              newLinks3 <- initialLinks
              newLinks3[[i]]  <- initialLinks[[i]][2:1]


              #cat('\n newLinks3 = \n')
              #print(newLinks3)

              # check if the links make an adjacency matrix
              if (tryCatch({self$validateLinks(links=newLinks3,varNames=varNames); TRUE},
                           error=function(e) FALSE)){
                # convert the list of links to matrix (parents in rows)
                matrixLinks3 <- self$convertLinksToMatrix(newLinks3,varNames)

                # compute score and update
                s <- scoreNewNet(newLinks3,matrixLinks3)
                newScore <- c(newScore,s)
                newLinks <- c(newLinks,list(newLinks3))
              }
            }
          }
        }

        # condition depending on the sign of the score
        rise <- scoreImp / nVar
        cond1 <- (initialScore<0) & (max(newScore)<0) & (max(newScore)>initialScore*(1-rise))
        cond2 <- (initialScore>0) & (max(newScore)>0) & (max(newScore)>initialScore*(1+rise))
        cond3 <- (initialScore<=0) & (max(newScore)>=0)


        #cat('\n \n newLinks con su score = \n')
        #p <- lapply(newLinks,function(x)  x[[length(x)]])
        #p <- as.data.frame(do.call(rbind,lapply(p, function(x) x)))
        #p <- cbind(p,newScore)
        #p <- p[order(p[,3]),];
        #print(p)
        #cat('\n \n \n newScore = ',max(newScore))
        #cat('\n initialScore = ',initialScore)
        #cat('\n percentage = ',1-max(newScore)/initialScore,  ' con rise = ',rise)

        #cat('\n cond1 = ',cond1, ' cond2 = ',cond2,' y cond3 = ',cond3)



        if (cond1 | cond2 | cond3)  {
          # update links and score
          initialLinks <- newLinks[[which.max(newScore)]]
          initialScore <- newScore[which.max(newScore)]
          nChanges <- nChanges + 1

          #cat('\n links añadidos = \n')
          #print(initialLinks)
        }
        else   continue <- FALSE
      }

      # learn the variables of the final net
      variables <- self$learnWithLinks(data=dataTrain,links=initialLinks,varNames=varNames,
                                  varTypes=varTypes,toDiscretize='no',dataMin=dataMin,
                                  dataMax=dataMax,maxDegree=maxDegree,dataDisc=dataTrain,
                                  splitPoints=splitPoints,factors=factors,nFactors=nFactors)

      return(list(initialLinks,variables))
    },






    #' @description
        #' Learn the structure and the parametric fit of a hybrid Bayesian Network from a dataset
        #' using the Max-Min Hill-Climbing algorithm. It splits the dataset in train and test to
        #' validate each net
    #'
    #' @param data Dataframe with the observations of all the variables
    #' @param varNames Character vector with the names of all the variables
    #' @param varTypes Character vector with the type of all the variables (C for continuous,
    #'   D for discrete and P-C for pseudo-continuous)
    #' @param test Percentage of the observations corresponding to the test. Between 0 and 1
    #' @param toDiscretize Character with the kind of variables that have to be discretized.
    #'   (\code{no} for none, \code{P-C} for pseudo-continuous variables only or \code{all} for
    #'   all the continuous variables)
    #' @param dataMin,dataMax Numeric vectors with minimum and maximum value of all the
    #'   variables. Vectors of length equal to the number of variable of the nets. Not used
    #'   elements corresponding to discrete or pseudo-continuous variables. By default, the
    #'   maximum and minimum of the observations provided
    #' @param maxDegree Maximum degree for the polynomial fit. By default, 7
    #' @param dataDisc Dataframe discretized from \code{data}. Used when the structure was
    #'   previously computed and continuous and pseudo-continuous variables discretized
    #' @param splitPoints Numeric vector with the points to use in the discretization in case it
    #'   is specified by the user. Must be sorted and include the extremes of the domain
    #' @param factors List containing character vectors with all the factors of all the variables.
    #'   List of length equal to the number of variables of the net. Not used elements
    #'   corresponding to continuous variables
    #' @param nFactors Numeric vector with the number of factors to use in the discretization of
    #'   each variable. Vector of length equal to the number of variables of the net. Not used
    #'   elements corresponding to discrete or continuous variables that are not discretized. By
    #'   default, 5. Used in pseudo-continuous variables
    #' @param discretizeMethod Character with the type of discretization. Options:
    #'   \code{equal-width}, \code{equal-frequency} or \code{other} in case the split points are
    #'   specified. By default, \code{equal-width}. Used in pseudo-continuous variables and
    #'   discrete variables in case it is specified
    #' @param testDep Character with the score used in tests of dependence between variables in
    #'   algorithm \code{MMHC}. By default, mutual information (\code{MI})
    #' @param thresholdMI Non-negative numeric value specifying the minimum mutual information
    #'   threshold required to establish a dependence link between two variables. Pairs with
    #'   mutual information below this value are considered independent in algorithm \code{MMHC}.
    #'   Must be between 0 and 1. By default, \code{0.05}
    #' @param scoreType Character with the used score to compare two different nets. The score of
    #'   the global net is the sum of the score of each variable. Options: Bayesian Information
    #'   Criterion \code{bic} or Extended Bayesian Information Criterion \code{ebic}. By default,
    #'   \code{bic}
    #' @param sigmaEbic Non-negative number value for the penalty constant used in \code{ebic}.
    #'   By default, 0.5
    #' @param scoreImp Non-negative number value with the percentage of necessary improvement
    #'   in the score of the net to add a new link in \code{HC} algorithm. Used to naturally
    #'   reduce the number of links in a net. By default, 0, no increase is applied
    #' @param whiteList List with character vectors of length 2 containing the links that
    #'   must be mandatorily included in the learned network structure regardless of score or
    #'   independence tests. Used in \code{HC} algorithm
    #' @param blackList List with character vectors of length 2 containing the links that
    #'   are strictly prohibited and cannot be included in the learned network structure.
    #'   Used in \code{HC} algorithm
    #' @param nMaxParents Natural number with the maximum number of parents per variable. By
    #'   default, \code{NA}, no limitation
    #' @param quick Boolean to decide if a efficient process to discretize the continuous parents
    #'   is used. It splits each parent into 2 halves and stop the process. By default, \code{FALSE}
    #' @param quickTmop Boolean to decide if a efficient process to learn each tMoP is used. It
    #'   reduces the number of kernel points and simplify its computing and set the degree of
    #'   the polynomials. By default, \code{FALSE}
    #' @param seed Non-negative number to set the seed when randomly split the dataset in train
    #'   and test
    #'
    #' @returns Object from class \code{net} containing the structure of the net \code{links}
    #'   and a list of \code{variable} objects containing the parametric fit of each one
    #'
    #'
    #'
    #'
    learnMMHC = function(data=NA,varNames=NA,varTypes=NA,test=NA,toDiscretize=NA,
                         dataMin=NA,dataMax=NA,maxDegree=NA,dataDisc=NA,splitPoints=NA,
                         factors=NA,nFactors=NA,discretizeMethod=NA,testDep=NA,thresholdMI=NA,
                         scoreType=NA,sigmaEbic=NA,scoreImp=NA,whiteList=NA,blackList=NA,
                         nMaxParents=NA,quick=NA,quickTmop=NA,seed=NA) {


      # compute the mutual information of each pair of variables without conditioning
      computeMarginalMI = function() {
        # all possible pairs of variables
        comb <- combn(1:nVar,2)

        # mutual information of each pair
        fMI = function(x)  infotheo::condinformation(dataDiscMI[,x[1]],dataDiscMI[,x[2]])
        MI <- apply(comb,2,fMI)

        # convert the vector of mutual information in an upper triangular matrix
        m <- matrix(0,nVar,nVar)
        m[t(comb)] <- MI
        rownames(m) <- varNames
        colnames(m) <- varNames

        matrixMI <- m + t(m)
        return(matrixMI)
      }




      # compute the mutual information of a pair of variables conditioned to a set of variables
      computeConditionalMI = function(X,Y,S) {
        # combine the factors of the set to make the condition
        if (length(S)>1)   combinedVar <- var0$combineDiscreteVar(dataDiscMI[S])
        else   combinedVar <- dataDiscMI[S]

        # mutual information
        infotheo::condinformation(dataDiscMI[X],dataDiscMI[Y],combinedVar[[1]])
      }




      # select the subset of PC which minimizes the MI
      computeMinMI = function(X,Y,PC) {
        if (length(PC)==1)    conditionalMI <- computeConditionalMI(X,Y,PC)
        else  {
          # subsets of PC
          subsets <- lapply(1:length(PC), function(k)  combn(PC,k,simplify=FALSE))
          subsets <- unlist(subsets,recursive=FALSE)

          # MI conditioned to each subset of PC
          conditionalMI <- unlist(lapply(subsets, function(S)  computeConditionalMI(X,Y,S)))
        }

        return(min(c(conditionalMI,marginalMI[X,Y])))
      }




      # select the variables of PC which are independent to X to reduce
      reducePC = function(X,Y,PC) {
        # PC without Y
        PCreduced <- PC[-match(Y,PC)]
        MI <- computeConditionalMI(X,Y,PCreduced)

        if (MI<thresholdMI)   return(FALSE)
        else   return(TRUE)
      }



      # obtain the set of parents and children of the variable X
      computePC = function(X) {
        # initialize PC
        PC <- rep(NA,nVar-1)

        # add the first variable to the PC
        initialMI <- marginalMI[X,colnames(marginalMI)!=X]
        if (max(initialMI)<thresholdMI)  return(NA)
        else  {
          PC[1] <- varNames[which.max(marginalMI[X,])]

          #cat('\n \n \n  X = ',X)
          #cat('\n initialMI = ',initialMI)
          #cat('\n primer PC = ',PC[1])


          # continue
          continue <- TRUE
          nVarIncluded <- 1
          while (continue)  {
            # select variables not included in PC
            Y <- varNames[-c(match(X,varNames),match(PC[1:nVarIncluded],varNames))]

            # compute the minimum MI of each variable conditioned to the subsets of PC
            minMI <- sapply(Y, function(y)   computeMinMI(X,y,PC[1:nVarIncluded]),simplify=TRUE)

            #cat('\n \n variables sin introducir = ',Y)
            #cat('\n variables a las que se condiciona = ',PC[1:nVarIncluded])
            #cat('\n minMI = ',minMI)


            if (max(minMI)<thresholdMI)   continue <- FALSE
            else  {
              nVarIncluded <- nVarIncluded + 1
              PC[nVarIncluded] <- Y[which.max(minMI)]
              # check if all the variables are included
              if (nVarIncluded==nVar-1)   continue <- FALSE
            }
          }

          # select variables included
          PC <- PC[1:nVarIncluded]

          # check variables included in PC to reduce
          maintain <- rep(TRUE,length(PC))
          if (length(PC)>1)
            for (i in 1:length(PC))     maintain[i] <- reducePC(X,PC[i],PC)

          #cat('\n maintain = ',maintain)
          #cat('\n PC = ',PC)
          #cat('\n PC[maintain] = ',PC[maintain])

          return(PC[maintain])
        }
      }





      # check all the parameters
      p <- self$validateLearnParameters(data=data,varNames=varNames,varTypes=varTypes,test=test,
                            toDiscretize=toDiscretize,testDep=testDep,thresholdMI=thresholdMI,
                            scoreType=scoreType,sigmaEbic=sigmaEbic,nMaxParents=nMaxParents,
                            scoreImp=scoreImp,quick=quick,quickTmop=quickTmop,seed=seed)
      varNames <- p$varNames
      varTypes <- p$varTypes
      test <- p$test
      testDep <- p$testDep
      thresholdMI <- p$thresholdMI
      scoreType <- p$scoreType
      sigmaEbic <- p$sigmaEbic
      nMaxParents <- p$nMaxParents
      scoreImp <- p$scoreImp
      quick <- p$quick
      quickTmop <- p$quickTmop
      seed <- p$seed

      # the rest of the parameters
      p <- self$computeLearnParameters(data=data,varNames=varNames,varTypes=varTypes,
                              dataMin=dataMin,dataMax=dataMax,maxDegree=maxDegree,
                              splitPoints=splitPoints,factors=factors,nFactors=nFactors,
                              discretizeMethod=discretizeMethod)
      dataMin <- p$dataMin
      dataMax <- p$dataMax
      dom <- p$dom
      maxDegree <- p$maxDegree
      dataDisc <- p$dataDisc
      splitPoints <- p$splitPoints
      factors <- p$factors
      nFactors <- p$nFactors

      nVar <- ncol(data)


      # discretize all the continuous variables to use in the mutual information
      varTypesMI <- ifelse(varTypes=='C','P-C',varTypes)
      dataDiscMI <- self$discretize(data=data,varTypes=varTypesMI,dom=dom)[[2]]
      dataDiscMI[which(varTypes=='D')] <- lapply(dataDiscMI[which(varTypes=='D')],as.factor)

      # compute the non-conditional mutual information
      marginalMI <- computeMarginalMI()


      #cat('\n MI marginal = \n')
      #print(marginalMI)

      # set of parents and children of each variable
      var0 <- variable$new()

      # discretization used in the conditional subsets for MI
      nFactors <- rep (NA,nVar)
      nFactors[varTypesMI=='P-C'] <- 2
      dataMIcond <- self$discretize(data=data,varTypes=varTypesMI,dom=dom,nFactors=nFactors)[[2]]


      #cat('\n dataMIcond = \n')
      #print(dataMIcond[1:30,])


      # each variable
      PC <- sapply(varNames,function(v)  computePC(v),simplify=FALSE)

      #cat('\n PC de cada variable = \n ')
      #print(PC)




      # remove empty PC
      PC <- PC[!is.na(PC)]

      # set of undirected arcs from each PC
      possibleLinks <- vector('list',length(PC))
      for (i in 1:length(PC))
        possibleLinks[[i]] <- sapply(PC[[i]],function(x)   c(names(PC)[i],x))
      possibleLinks <- Reduce(cbind,possibleLinks)

      # add the whiteList
      if (!all(is.na(whiteList)))  {
        w <- do.call(cbind,lapply(whiteList, function(w)  match(w,varNames)))
        possibleLinks <- cbind(possibleLinks,w)
      }

      # quit repeated arcs checking if there is only one link
      if (ncol(possibleLinks)==2)   possibleLinks <- as.matrix(possibleLinks[,1])
      else  {
        possibleLinks <- apply(possibleLinks,2,sort)
        possibleLinks <- possibleLinks[,!duplicated(t(possibleLinks))]
      }
      colnames(possibleLinks) <- NULL

      cat('\n posibles links = \n ')
      print(possibleLinks)

      # convert links to a list
      possibleLinks <- lapply(1:ncol(possibleLinks), function(i)  possibleLinks[,i])

      # hill climbing algorithm
      self$learnHC(data=data,varNames=varNames,varTypes=varTypes,test=test,
                   toDiscretize=toDiscretize,dataMin=dataMin,dataMax=dataMax,
                   maxDegree=maxDegree,splitPoints=splitPoints,factors=factors,nFactors=nFactors,
                   discretizeMethod=discretizeMethod,scoreType=scoreType,sigmaEbic=sigmaEbic,
                   scoreImp=scoreImp,availableLinks=possibleLinks,whiteList=whiteList,
                   blackList=blackList,nMaxParents=nMaxParents,quick=quick,quickTmop=quickTmop,
                   seed=seed)
    },







    #' @description
        #' Show all the fields of the \code{net} object on screen
    #'
    #' @examples
        #' # create testing net and show on screen
        #' net1 <- makeTestingNet1()
        #' net1$print()
    print = function() {
      self$summary()
      mapply(function(x,y) {
        cat('\n \n \n')
        x$print(y)},
        private$variables,names(private$variables))

      invisible(private)
    },




    #' @description
        #' Show a summary of the \code{net} object on screen. Not include the \code{variable}
        #' objects
    summary = function() {
      if (anyNA(private$variables))   cat('EMPTY BAYESIAN NETWORK')
      else  {
        cat('BAYESIAN NETWORK')
        cat('\n Variables:  ')
        m <- mapply(function(x,y){
          p <- paste(x,' (',y,')',sep='')
          cat(p,'   ')
          invisible(x)}
          ,names(private$variables),self$getVarTypes())

        cat('\n Links:  ')
        if (all(is.na(private$links)))   cat('-')
        else  {
          cat('(parents in rows and children in columns) \n')
          m <- self$convertLinksToMatrix(links=private$links,varNames=names(private$variables))
          rownames(m) <- names(private$variables)
          colnames(m) <- names(private$variables)
          print(m,length(private$variables))
        }
      }

      invisible(private)
    },



    #' @description
        #' Create a \code{bnlearn} object to represent the structure of the net. Continuous
        #' variables nodes are represented in red, discrete nodes in blue and pseudo-continuou
        #' nodes in purple
    #'
    #' @examples
        #' # create testing net and plot on screen
        #' net1 <- makeTestingNet1()
        #' net1$plot()
    plot = function() {
      # build the graph object and plot it
      if(!all(is.na(private$variables)))  {
        # adjacency matrix
        varNames <- self$getVarNames()
        links <- self$convertLinksToMatrix(private$links,varNames)
        varTypes <- self$getVarTypes()

        # variable with parents
        varWithParents <- unique(sapply(private$links,'[',2))

        a <- rep('',length(varWithParents))
        for (i in 1:length(a))  {
          # parents of the variable
          parents <- which(links[,varWithParents[i]]==1)
          linksParents <- paste0(varNames[parents],collapse=':')
          a[i] <- paste('[',varWithParents[i],'|',linksParents,']',sep='')
        }
        linksWithParets <- paste0(a,collapse='')

        # variables without parents
        varNoParents <- varNames[-match(varWithParents,varNames)]

        a <- rep('',length(varNoParents))
        for (i in 1:length(a))   a[i] <- paste('[',varNoParents[i],']',sep='')
        linksNoParets <- paste0(a,collapse='')

        #cat('\n links = ',linksNoParets,linksWithParets)


        # DAG
        dag <- bnlearn::model2network(paste(linksNoParets,linksWithParets,sep=''))

        # type of variables
        nodesDisc <- varNames[varTypes=='D']
        nodesPsCont <-  varNames[varTypes=='P-C']
        nodesCont <-  varNames[varTypes=='C']

        # build the graph and colour it
        g <- bnlearn::graphviz.plot(dag, shape="ellipse", render=FALSE)
        nAttrs <- graph::nodeRenderInfo(g)
        nAttrs$fill[nodesDisc] <- "skyblue"
        nAttrs$fill[nodesPsCont] <- "thistle"
        nAttrs$fill[nodesCont] <- "lightcoral"
        nAttrs$style <- "filled"
        graph::nodeRenderInfo(g) <- nAttrs

        # plot
        Rgraphviz::renderGraph(g)
      }

      #if(!all(is.na(private$variables)))
      #  plot(igraph::graph_from_adjacency_matrix(self$convertLinksToMatrix(private$links)),
      #       vertex.label=names(private$variables))

      invisible(private)
    },




    #' @description
        #' Simulate a dataset using the structure and parametric fit of each \code{variable} object
    #'
    #' @param n Natural number with the number of observations to simulate
    #' @param seed Seed for random probabilities
    #'
    #' @returns Dataframe with \code{n} simulated observations
    #'
    #' @examples
        #' # create testing net and simulate
        #' net2 <- makeTestingNet2()
        #' net2$simulate(n=20,seed=5)
    simulate = function(n=NA,seed=NA)  {
      if (all(is.na(n)))   stop('The number of observations must be specified \n', call.<-FALSE)

      # convert the list of links to matrix (parents in rows)
      matrixLinks <- self$convertLinksToMatrix(private$links)

      # names of the variables
      varNames <- names(private$variables)
      linksNames <- rownames(private$matrixLinks)

      # variables with and without parents to estimate
      varWithParents <- unique(sapply(private$links,'[',2))
      varNoParents <- setdiff(unique(sapply(private$links,'[',1)),varWithParents)

      # initialize the dataframe
      data <- as.data.frame(matrix(NA,nrow=n,ncol=length(private$variables)))
      colnames(data) <- varNames

      # variables without parents
      for (i in 1:length(varNoParents))  {
        v <- which(varNoParents[i]==varNames)

        # simulate the variable
        data[,v] <- private$variables[[v]]$simulate(n=n,seed=seed)
      }

      # variables with parents
      for (i in 1:length(varWithParents))  {
        v <- which(varWithParents[i]==varNames)

        # select the parents
        parents <- names(which(matrixLinks[,v]==1))
        vParents <- match(parents,varNames)
        dataParents <- as.data.frame(data[,vParents])
        colnames(dataParents) <- parents

        # simulate the variable
        data[,v] <- private$variables[[v]]$simulate(n=n,dataParents=dataParents,seed=seed)
        #cat('\n \n Variable = ',v,' con padres = ',parents)
      }

      return(data)
    },





    #' @description
        #' Calculate the global score of a Bayesian network in a dataset
    #'
    #' @param data Dataframe with the observations of all the variables
    #' @param discretize Boolean to decide if the new observations have to be discretized using
    #'   the split points. By default, \code{TRUE}
    #' @param type Character with the used score. The score of the global net is the sum of the
    #'   score of each variable. Options: Bayesian Information Criterion \code{bic} or Extended
    #'   Bayesian Information Criterion \code{ebic}. By default, \code{bic}
    #' @param sigmaEbic Non-negative number value for the penalty constant used in \code{ebic}.
    #'   By default, 0.5
    #' @param by.node Compute the score node by node. By default, \code{FALSE}
    #'
    #' @returns score in the dataset
    #'
    #' @examples
        #' \donttest{
        #' # create testing net
        #' net1 <- makeTestingNet1()
        #'
        #' # necessary dataset
        #' d1 <- c(0.3,0.9,0.3,0.5,0.2,0.7,0.8)
        #' d2 <- c('b','a','b','a','a','c','c')
        #' d3 <- c('f2','f2','f1','f2','f1','f2','f1')
        #' d4 <- c(0.22,0.19,0.03,0.21,0.11,0.09,0.06)
        #' d <- data.frame(V1=d1,V2=d2,V3=d3,V4=d4)
        #'
        #' # compute score
        #' net1$score(data=d)
        #' net1$score(data=d,type='ebic',sigmaEbic=0.3,by.node=TRUE)
        #' net1$score(data=d,type='ebic')
        #' }
    score = function(data=NA,discretize=FALSE,type=NA,sigmaEbic=NA,by.node=FALSE) {


      # calculate the BIC of a Bayesian network
      computeBic = function() {

        # calculate the bic of one variable selecting the dataframe
        bicVariable = function(i) {
          variable <- private$variables[[i]]
          # check if the variable has parents
          if (all(is.na(variable$getParents())))   variable$bic(data[,varNames[i]])
          else  {
            # position of the parents
            posParents <- match(variable$getParents(),varNames)

            #cat('\n variable ',varNames[i],'con padres ',varNames[posParents])


            variable$bic(data=data[,varNames[i]],
                         dataParents=as.data.frame(data[,varNames[posParents]]))
          }
        }

        # bic of each variable
        sapply(1:length(private$variables),function(i)  bicVariable(i))
      }



      # validate the type of score
      if (is.na(type))   type <- 'bic'
      else if (!type %in% c('bic','ebic'))
        stop('The type of global score must be: bic or ebic \n', call. <- FALSE)

      # validate sigmaEbic
      if (all(is.na(sigmaEbic)))   sigmaEbic <- 0.5
      else if (!is.numeric(sigmaEbic) || sigmaEbic<0 || sigmaEbic>1)
        stop('Sigma must be a number between 0 and 1 \n', call. <- FALSE)

      varNames <- self$getVarNames()

      # discretize data
      if (discretize)  {
        # variables to discretize
        discretizeIdx <- which(self$getVarTypes()=='P-C')

        if (length(discretizeIdx)>0)  {
          for (i in discretizeIdx) {
            # get the split points and discretize
            splitPoints <- private$variables[[i]]$getSplitPoints()
            data[,i] <- discretize(data=data[,i],splitPoints=splitPoints)[[2]]
          }
        }
      }

      # compute the normal BIC
      bic <- computeBic()

      # calculate the score by node or total
      if (type=='bic')  {
        if (by.node==FALSE)   return(sum(bic))
        else  {
          names(bic) <- varNames
          return(bic)
        }
      }
      else  {
        if (by.node==FALSE)
          return(sum(bic) - sigmaEbic * length(private$links) * log10(length(private$variables)))
        else  {
          score <- c(bic,- sigmaEbic * length(private$links) * log10(length(private$variables)))
          names(score) <- c(varNames,'penalty')
          return(score)
        }
      }
    }


  ),


  private = list(
    variables = NULL,
    links = NULL
  ),

)





