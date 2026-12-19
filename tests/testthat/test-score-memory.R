library(survival)
library(prodlim)

test_that("model blocks preserve scores, inference and requested subject-level output", {
    for (outcome in c("binary","survival","competing.risks")){
        set.seed(52)
        d <- sampleData(50,outcome=outcome)
        if(outcome == "binary"){
            form <- Y~1
            models <- setNames(replicate(5,runif(50),simplify=FALSE),letters[1:5])
            args <- list()
        } else {
            form <- if(outcome == "survival") Surv(time,event)~X1 else Hist(time,event)~X1
            models <- setNames(replicate(5,matrix(runif(100),50,2),simplify=FALSE),letters[1:5])
            args <- list(times=c(2,4),censoring.save.memory=TRUE)
        }
        base <- c(list(object=models,formula=form,data=d,contrasts=FALSE,
                       summary=c("risks","IPA","ibs"),plots=c("ROC","Calibration"),
                       keep=c("iid","residuals"),verbose=0),args)
        full <- do.call(Score,base)
        for(size in c(1,2,4)){
            blocked <- do.call(Score,c(base,list(model.batch.size=size)))
            for(field in c("AUC","Brier","IPA","risks","ROC","Calibration")){
                expect_equal(blocked[[field]],full[[field]],tolerance=1e-8)
            }
        }
        base$null.model <- FALSE
        base$summary <- "ibs"
        base$keep <- character()
        full <- do.call(Score,base)
        blocked <- do.call(Score,c(base,list(model.batch.size=2)))
        for(field in c("AUC","Brier","ROC","Calibration")){
            expect_equal(blocked[[field]],full[[field]],tolerance=1e-8)
        }
    }
})

test_that("model batching validates unsupported joint calculations", {
    d <- data.frame(y=rep(0:1,each=5))
    m <- list(a=rep(.3,10),b=rep(.6,10))
    for(size in list(0,NA,1.5,c(1,2),-Inf)){
        expect_error(Score(m,y~1,data=d,model.batch.size=size),"positive integer")
    }
    expect_error(Score(m,y~1,data=d,model.batch.size=1),"contrasts=FALSE")
    expect_error(Score(m,y~1,data=d,model.batch.size=1,contrasts=FALSE,keep="vcov"),"vcov")
    fit <- glm(y~1,data=d,family=binomial())
    expect_error(Score(list(a=fit,b=fit),y~1,data=d,model.batch.size=1,
                       contrasts=FALSE,split.method="cv2"),"split.method")
})

test_that("streamed bootstrap metrics equal retained-prediction calculations", {
    for(outcome in c("binary","survival","competing.risks")){
        set.seed(12)
        d <- sampleData(100,outcome=outcome)
        if(outcome == "binary"){
            form <- Y~1
            fit <- glm(Y~X1+X2,data=d,family=binomial())
            extra <- list()
        }else{
            form <- if(outcome == "survival") Surv(time,event)~X1+X2 else Hist(time,event)~X1+X2
            fit <- if(outcome == "survival") coxph(form,data=d,x=TRUE,y=TRUE) else CSC(form,data=d)
            fit$call$formula <- form
            extra <- list(times=c(2,4))
        }
        base <- c(list(object=list(a=fit,b=fit),formula=form,data=d,split.method="bootcv",
                       B=4,seed=19,keep="cv",plots="ROC",progress.bar=NULL,verbose=0),extra)
        streamed <- do.call(Score,c(base,list(summary=c("IPA","ibs"))))
        retained <- do.call(Score,c(base,list(summary=c("risks","IPA","ibs"))))
        for(m in c("AUC","Brier","ROC")) expect_equal(streamed[[m]],retained[[m]])
        base$se.fit <- FALSE
        base$plots <- NULL
        streamed <- do.call(Score,base)
        retained <- do.call(Score,c(base,list(summary="risks")))
        for(m in c("AUC","Brier")) expect_equal(streamed[[m]],retained[[m]])
    }
})

test_that("covariance uses the same subject alignment as pairwise calculations", {
    set.seed(18)
    influence <- matrix(rnorm(12*6),12,6)
    for(with.times in c(FALSE,TRUE)){
        groups <- if(with.times) expand.grid(times=c(2,4),model=c("m3","m1","m2")) else
            data.frame(model=letters[1:6])
        dt <- data.table::rbindlist(lapply(seq_len(nrow(groups)),function(j){
            data.table::as.data.table(cbind(groups[rep(j,12),,drop=FALSE],ID=1:12,IF=influence[,j]))
        }))
        got <- riskRegression:::getVcov(dt,"IF",times=if(with.times) TRUE else NULL)
        expect_equal(unname(got),unname(cov(influence)/12))
        dt$IF[2] <- NA_real_
        got <- riskRegression:::getVcov(dt,"IF",times=if(with.times) TRUE else NULL)
        missing <- influence; missing[2,1] <- NA_real_
        expect_equal(unname(got),unname(cov(missing)/12))
    }
})

test_that("linear-time left IBS agrees with the original integral", {
    old <- function(times,brier){
        sapply(times,function(t){
            if(t <= 0) return(0)
            x <- c(0,times); y <- c(0,brier)
            take <- x >= 0 & x < t
            if(anyNA(y[take])) return(NA_real_)
            sum(y[take]*diff(c(x[take],t)))/t
        })
    }
    set.seed(17)
    for(with.zero in c(FALSE,TRUE)){
        times <- sort(runif(500))
        if(with.zero) times <- c(0,times)
        scores <- runif(length(times))
        expect_equal(riskRegression:::integratedBrier(times,scores),old(times,scores))
        scores[100] <- NA_real_
        expect_equal(riskRegression:::integratedBrier(times,scores),old(times,scores))
    }
})
