library(survival)
library(prodlim)

test_that("binary bootstrap AUC does not depend on the ROC plotting grid", {
    set.seed(47)
    d <- data.frame(y=rep(0:1,each=50),x=rnorm(100)+rep(0:1,each=50))
    fit <- glm(y~x,data=d,family=binomial())
    args <- list(object=list(a=fit),formula=y~1,data=d,metrics="auc",
                 split.method="bootcv",B=5,seed=10,progress.bar=NULL,verbose=0)
    plain <- do.call(Score,args)
    for (grid in list(seq(0,1,.01),c(.9,.2,.6),c(.2,.6,.9,.2))){
        plotted <- do.call(Score,c(args,list(plots="ROC",breaks=grid)))
        expect_equal(plotted$AUC,plain$AUC)
        expect_true(all(plotted$AUC$score$AUC > .8))
    }
})

test_that("repeated CV and LOOB retain the ROC grid and risk summaries", {
    set.seed(47)
    d <- data.frame(y=rep(0:1,each=40),x=rnorm(80)+rep(0:1,each=40))
    fit <- glm(y~x,data=d,family=binomial())
    grid <- seq(0,1,.1)
    for (method in c("cv4","loob")){
        for (direction in c("vertical","horizontal")){
            z <- Score(list(a=fit),y~1,data=d,metrics="auc",plots="ROC",
                       summary="risks",split.method=method,B=3,seed=10,
                       progress.bar=NULL,verbose=0,roc.method=direction,roc.grid=grid)
            coordinate <- if (direction == "vertical") "FPR" else "TPR"
            expect_equal(sort(z$ROC$plotframe[[coordinate]]),grid)
            expect_equal(nrow(z$ROC$plotframe),length(grid))
            expect_true("risk" %in% names(z$risks$score))
        }
    }
})

test_that("crossvalidated AUC uses censoring weights for each horizon", {
    for (outcome in c("survival","competing.risks")){
        set.seed(18)
        d <- sampleData(120,outcome=outcome)
        form <- if(outcome == "survival") Surv(time,event)~X1+X2 else Hist(time,event)~X1+X2
        fit <- if(outcome == "survival") coxph(form,data=d,x=TRUE,y=TRUE) else CSC(form,data=d)
        fit$call$formula <- form
        for (censoring in c("km","cox")){
            args <- list(object=list(a=fit),formula=form,data=d,metrics="auc",cause=1,
                         split.method="cv5",B=2,seed=10,progress.bar=NULL,verbose=0,
                         cens.model=censoring,censoring.save.memory=TRUE,contrasts=FALSE)
            multi <- do.call(Score,c(args,list(times=c(3,6))))$AUC$score
            single <- do.call(Score,c(args,list(times=6)))$AUC$score
            expect_equal(multi[multi$times==6,],single,tolerance=1e-8)
        }
    }
})

test_that("merged evaluation times are unique and matrix columns follow the grid", {
    d <- data.frame(time=c(5,2,1,4,3,6),status=c(0,1,1,0,1,0))
    fit <- prodlim(Hist(time,status)~1,data=d)
    expanded <- Score(list(a=fit),Surv(time,status)~1,data=d,times=c(2,5,2),
                      use.event.times=TRUE,metrics="brier",se.fit=FALSE)
    explicit <- Score(list(a=fit),Surv(time,status)~1,data=d,times=0:6,
                      metrics="brier",se.fit=FALSE)
    expect_equal(expanded$times,0:6)
    expect_equal(expanded$Brier,explicit$Brier)
    risks <- cbind(seq(.2,.7,.1),seq(.1,.6,.1),rep(.8,6))
    for (nt in list(c(4,2,8),c(4,2,4,8))){
        r <- if(length(nt)==3L) risks else risks[,c(1,2,1,3)]
        z <- Score(list(a=r),Surv(time,status)~1,data=d,times=nt,verbose=0)
        ref <- Score(list(a=risks[,c(2,1)]),Surv(time,status)~1,data=d,times=c(2,4))
        expect_equal(z$Brier,ref$Brier)
        expect_equal(z$AUC,ref$AUC)
    }
    one <- Score(list(a=risks[,c(2,3)]),Surv(time,status)~1,data=d,times=c(2,8),verbose=0)
    ref <- Score(list(a=risks[,2,drop=FALSE]),Surv(time,status)~1,data=d,times=2)
    expect_equal(one$Brier,ref$Brier)
})

test_that("optional covariance output handles absent metrics and disabled inference", {
    d <- data.frame(y=c(0,0,1,1,0,1))
    models <- list(a=c(.1,.3,.4,.7,.2,.8),b=c(.2,.4,.5,.9,.3,.6))
    for(metric in list("brier","auc",c("auc","brier"))){
        out <- Score(models,y~1,data=d,metrics=metric,keep="vcov")
        for(m in out$metrics) expect_true(is.matrix(out[[m]]$vcov))
        no.se <- Score(models,y~1,data=d,metrics=metric,keep="vcov",se.fit=FALSE)
        for(m in no.se$metrics) expect_null(no.se[[m]]$vcov)
    }
})

test_that("missing predictions fail independently of verbosity", {
    d <- data.frame(y=c(0,0,1,1))
    for(v in c(-1,0,1,2,3)){
        expect_error(suppressMessages(capture.output(
            Score(list(a=c(.1,NA,.6,.7)),y~1,data=d,verbose=v))),
            "Missing values in predicted risk")
    }
})

test_that("binary event labels and the null model use the requested cause", {
    p <- c(.1,.2,.3,.6,.7,.8)
    for(y in list(c(0,0,0,0,1,1),c(1,1,1,1,2,2),
                  c("no","no","no","no","yes","yes"),
                  factor(c("no","no","no","no","yes","yes")))){
        d <- data.frame(y=y)
        for(event in unique(y)){
            z <- Score(list(a=p),y~1,data=d,cause=event,summary="IPA")
            ref <- Score(list(a=p),y~1,data=data.frame(y=as.numeric(y==event)),summary="IPA")
            for(m in c("AUC","Brier","IPA")) expect_equal(z[[m]],ref[[m]])
        }
        expect_error(Score(list(a=p),y~1,data=d,cause="unknown"),"Requested cause")
    }
    d <- data.frame(y=factor(c(rep("no",40),rep("yes",20))),x=seq_len(60))
    fit <- glm(y~1,data=d,family=binomial())
    z <- Score(list(a=fit),y~1,data=d,cause="yes",split.method="cv3",B=2,
               seed=9,progress.bar=NULL,verbose=0)
    expect_true(all(is.finite(z$Brier$score$Brier)))
})

test_that("marginal binary AUC inference agrees with full DeLong covariance", {
    set.seed(10)
    d <- data.frame(y=rep(0:1,each=20))
    models <- setNames(replicate(5,round(runif(40),1),simplify=FALSE),letters[1:5])
    small <- Score(models,y~1,data=d,metrics="auc",contrasts=FALSE)
    full <- Score(models,y~1,data=d,metrics="auc",contrasts=FALSE,keep="vcov")
    expect_equal(small$AUC$score,full$AUC$score)
    expect_equal(small$AUC$score$se,unname(sqrt(diag(full$AUC$vcov))))
})

test_that("a single LOOB split aligns weights with subjects that are out of bag", {
    set.seed(74)
    d <- data.frame(y=rep(0:1,each=40),x=rnorm(80)+rep(0:1,each=40))
    fit <- glm(y~x,data=d,family=binomial())
    z <- Score(list(a=fit),y~1,data=d,metrics="auc",summary="risks",
               null.model=FALSE,split.method="loob",B=1,seed=10,verbose=0,progress.bar=NULL)
    oob <- z$risks$score
    y <- oob$riskRegression_event
    ranks <- rank(oob$risk)
    expected <- (sum(ranks[y==1])-sum(y==1)*(sum(y==1)+1)/2)/(sum(y==1)*sum(y==0))
    expect_lt(nrow(oob),nrow(d))
    expect_equal(z$AUC$score$AUC,expected)
})


test_that("Score is silent by default during resampling", {
    d <- data.frame(y = rep(0:1, 30), x = seq_len(60))
    fit <- glm(y ~ x, data = d, family = binomial())
    expect_silent(Score(list(model = fit), y ~ 1, data = d,
                        metrics = "brier", null.model = FALSE, se.fit = FALSE,
                        split.method = "cv3", B = 1, seed = 41))
})
