## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  cache.path = "vignette-cache/forests/"
)
library(semtree)

## ----loaddata-----------------------------------------------------------------
library(psychTools)
data(affect)

affect <- affect[complete.cases(affect$state2), ]
affect$BDI <- NULL # Drop affect because it is NA
affect$Study <- NULL # Drop Study because it is constant

knitr::kable(head(affect))

affect$Film <- as.factor(affect$Film)
affect$lie <- as.ordered(affect$lie)
affect$imp <- as.ordered(affect$imp)

## ----omxspecification---------------------------------------------------------
library(OpenMx)
manifests<-c("state2")
latents<-c()
model <- mxModel("Univariate Normal Model", 
type="RAM",
manifestVars = manifests,
latentVars = latents,
mxPath(from="one",to=manifests, free=c(TRUE), 
       value=c(50.0) , arrows=1, label=c("mu") ),
mxPath(from=manifests,to=manifests, free=c(TRUE), 
       value=c(100.0) , arrows=2, label=c("sigma2") ),
mxData(affect, type = "raw")
);

result <- mxRun(model)

## -----------------------------------------------------------------------------
summary(result)

## ----createcontrol------------------------------------------------------------
control <- semforest_score_control(num.trees = 50)
print(control)

## ----forest_load, eval=TRUE, echo=FALSE, message=FALSE------------------------
forest <- readRDS("precomputed/forests_rmd_forest.rds")

## ----forest, eval=FALSE, message=FALSE, echo=TRUE, warning=FALSE, results="hide"----
# set.seed(123)
# forest <- semforest( model=model,
#                      data = affect,
#                      control = control,
#                      covariates = c("Film", "state1",
#                                     "PA2","NA2","TA2"))

## ----varimp_load, eval=TRUE, echo=FALSE, message=FALSE------------------------
vim <- readRDS("precomputed/forests_rmd_vim.rds")

## ----varimp, cache=TRUE, dependson="forest", eval=FALSE-----------------------
# vim <- varimp(forest)
# print(vim, sort.values=TRUE)
# plot(vim)

## ----printandplot-------------------------------------------------------------
print(vim, sort.values=TRUE, aggregate="median")
plot(vim, aggregate="median")

## ----plotvimc-----------------------------------------------------------------
plot(vim, convergence=TRUE)

## ----pdp_load, eval=TRUE, echo=FALSE, message=FALSE---------------------------
pdp <- readRDS("precomputed/forests_rmd_pdp.rds")

## ----pdp, cache=TRUE, dependson="forest", eval=FALSE--------------------------
# pdp <- partialDependence(forest,reference.var = "TA2")

## ----plotpdp------------------------------------------------------------------
plot(pdp, parameter="mu")

