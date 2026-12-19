### getVcov.R --- 
#----------------------------------------------------------------------
## Author: Thomas Alexander Gerds
## Created: Feb 23 2018 (14:03) 
## Version: 
## Last-Updated: Sep 28 2018 (09:55) 
##           By: Thomas Alexander Gerds
##     Update #: 34
#----------------------------------------------------------------------
## 
### Commentary: 
## 
### Change Log:
#----------------------------------------------------------------------
## 
### Code:
getVcov <- function(data,IF.name,times=NULL){
    model <- NULL
    models <- data[,unique(model)]
    byvars <- "model"
    if (!is.null(times)){
        byvars <- c("model","times")
        AllComb <- expand.grid(times=data[,unique(times)],model=models)
        allnames <- paste0("model=",AllComb$model,", times=",AllComb$times)
    } else {
        AllComb <- data.frame(model=models)
        allnames <- as.character(models)
    }
    # Extract each influence vector once, preserving the original model/time
    # order. stats::cov computes all crossproducts without repeated table scans.
    groups <- data[,list(values=list(.SD[[1L]])),by=byvars,.SDcols=IF.name]
    vectors <- groups[AllComb,on=byvars][["values"]]
    N <- length(vectors[[1L]])
    if (any(lengths(vectors) != N)) stop("Unequal influence-vector lengths.")
    matVoCov <- stats::cov(do.call(cbind,vectors))/N
    dimnames(matVoCov) <- list(allnames,allnames)
    matVoCov
}
