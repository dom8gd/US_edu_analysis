# funding district poverty levels
library(MASS)
library(caret)
library(pls)
set.seed(1234)

flag11 <- createDataPartition(northeast$necm_ppcstot_state, times=1, p=0.7, list=FALSE)
flag12 <- createDataPartition(south$necm_ppcstot_state, times=1, p=0.7, list=FALSE)
flag13 <- createDataPartition(midwest$necm_ppcstot_state, times=1, p=0.7, list=FALSE)
flag14 <- createDataPartition(west$necm_ppcstot_state, times=1, p=0.7, list=FALSE)

netrain1 <- northeast[flag11,]
netest1 <- northeast[-flag11,]
sotrain1 <- south[flag12,]
sotest1 <- south[-flag12,]
mwtrain1 <- midwest[flag13,]
mwtest1 <- midwest[-flag13,]
wetrain1 <- west[flag14,]
wetest1 <- west[-flag14,]

## northeast
which(colnames(netrain1) == "necm_ppcstot_q1")
which(colnames(netrain1) == "necm_ppcstot_q2")
which(colnames(netrain1) == "necm_ppcstot_q3")
which(colnames(netrain1) == "necm_ppcstot_q4")
which(colnames(netrain1) == "necm_ppcstot_q5")
# 17, 21, 24, 27, 30

ne.pls <- plsr(necm_ppcstot_state ~ necm_ppcstot_q1+necm_ppcstot_q2+necm_ppcstot_q3+necm_ppcstot_q4+necm_ppcstot_q5, 
               data=netrain1, validation="CV")
validationplot(ne.pls)
opt.ncomp <- which.min(ne.pls$validation$adj)
# all 5 components
cv.pcr <- train(necm_ppcstot_state ~ necm_ppcstot_q1+necm_ppcstot_q2+necm_ppcstot_q3+necm_ppcstot_q4+necm_ppcstot_q5, 
                data=netrain1, 
                method="pcr", 
                trControl=TC, tuneLength=opt.ncomp)
nepcr.pred <- predict(cv.pcr, ncomp=opt.ncomp, newdata = netest1[,c(17, 21, 24, 27, 30)])


cv.pls <- train(necm_ppcstot_state ~ necm_ppcstot_q1+necm_ppcstot_q2+necm_ppcstot_q3+necm_ppcstot_q4+necm_ppcstot_q5, 
                data=netrain1, 
                method="pls", 
                trControl=TC, tuneLength=opt.ncomp)
nepls.pred <- predict(cv.pls, ncomp=opt.ncomp, newdata = netest1[,c(17, 21, 24, 27, 30)])

mean((netest1$necm_ppcstot_state -nepls.pred)^2)
# pls-mse = 32328.13


## south
so.pls <- train(necm_ppcstot_state ~ necm_ppcstot_q1+necm_ppcstot_q2+necm_ppcstot_q3+necm_ppcstot_q4+necm_ppcstot_q5, 
                data=sotrain1,, 
                method="pls", 
                trControl=TC, tuneLength=opt.ncomp)
sopls.pred <- predict(so.pls, ncomp=opt.ncomp, newdata = sotest1[,c(17, 21, 24, 27, 30)])

mean((sopls.pred - sotest1$necm_ppcstot_state)^2)
# pls-mse = 22526.71


# midwest
mw.pls <- train(necm_ppcstot_state ~ necm_ppcstot_q1+necm_ppcstot_q2+necm_ppcstot_q3+necm_ppcstot_q4+necm_ppcstot_q5, 
                data=mwtrain1,, 
                method="pls", 
                trControl=TC, tuneLength=opt.ncomp)
mwpls.pred <- predict(mw.pls, ncomp=opt.ncomp, newdata = mwtest1[,c(17, 21, 24, 27, 30)])

mean((mwpls.pred - mwtest1$necm_ppcstot_state)^2)
# pls-mse = 26183.34


# west
we.pls <- train(necm_ppcstot_state ~ necm_ppcstot_q1+necm_ppcstot_q2+necm_ppcstot_q3+necm_ppcstot_q4+necm_ppcstot_q5, 
                data=wetrain1, 
                method="pls", 
                trControl=TC, tuneLength=opt.ncomp)
wepls.pred <- predict(we.pls, ncomp=opt.ncomp, newdata = wetest1[,c(17, 21, 24, 27, 30)])

mean((wepls.pred - wetest1$necm_ppcstot_state)^2)
# pls-mse = 143078.3

