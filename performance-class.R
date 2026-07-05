# binary classification for avg. test scores
library(caret)
library(MASS)
library(e1071)
library(pROC)
set.seed(1234)

# is actual spending per pupil predictable from racial demographics

fund01 <- I(northeastdem$ppcstot >= median(northeastdem$ppcstot))
nedem1 <- data.frame(fund01, northeastdem[,-3])
nedem1$fund01[nedem1$fund01 == TRUE] <- 1
nedem1$fund01[nedem1$fund01 == FALSE] <- 0

nedem1 <- na.omit(nedem1[sample(1:nrow(nedem1),1000, replace=FALSE),])


fund02 <- I(southdem$ppcstot >= median(southdem$ppcstot))
sodem1 <- data.frame(fund02, southdem[,-3])
sodem1$fund02[sodem1$fund02 == TRUE] <- 1
sodem1$fund02[sodem1$fund02 == FALSE] <- 0

sodem1 <- na.omit(sodem1[sample(1:nrow(sodem1),1000, replace=FALSE),])


fund03 <- I(midwestdem$ppcstot >= median(midwestdem$ppcstot))
mwdem1 <- data.frame(fund03, midwestdem[,-3])
mwdem1$fund03[mwdem1$fund03 == TRUE] <- 1
mwdem1$fund03[mwdem1$fund03 == FALSE] <- 0

mwdem1 <- na.omit(mwdem1[sample(1:nrow(mwdem1),1000, replace=FALSE),])

fund04 <- I(westdem$ppcstot >= median(westdem$ppcstot))
wedem1 <- data.frame(fund04, westdem[,-3])
wedem1$fund04[wedem1$fund04 == TRUE] <- 1
wedem1$fund04[wedem1$fund04 == FALSE] <- 0
we.sample <- sample(wedem1$fund04, 1000)

wedem1 <- na.omit(wedem1[sample(1:nrow(wedem1),1000, replace=FALSE),])


flag1 <- createDataPartition(nedem1$fund01, times=1, p=0.7, list=FALSE)
flag2 <- createDataPartition(sodem1$fund02, times=1, p=0.7, list=FALSE)
flag3 <- createDataPartition(mwdem1$fund03, times=1, p=0.7, list=FALSE)
flag4 <- createDataPartition(wedem1$fund04, times=1, p=0.7, list=FALSE)

netrain <- nedem1[flag1,]
netest <- nedem1[-flag1,]
sotrain <- sodem1[flag2,]
sotest <- sodem1[-flag2,]
mwtrain <- mwdem1[flag3,]
mwtest <- mwdem1[-flag3,]
wetrain <- wedem1[flag4,]
wetest <- wedem1[-flag4,]

TC <- trainControl(method="cv", number = 10)


## KNN

# northeast
knn.ne <- train(as.factor(fund01)~amind+asian+black+hisp+multi+pac+white, 
                method="knn",
                data=netrain, trControl=TC)
plot(knn)
knn.ne$bestTune
# best k = 9
ne.pred <- predict(knn.ne, newdata=netest[,-1], type="raw")
ne.class <- table(ne.pred, netest$fund01)
1 - (sum(diag(ne.class))/sum(ne.class))


# south
knn.so <- train(as.factor(fund02)~amind+asian+black+hisp+multi+pac+white, 
                method="knn",
                data=sotrain, trControl=TC)
plot(knn.so)
knn.so$bestTune
# best k = 5
so.pred <- predict(knn.so, newdata=sotest[,-1], type="raw")
so.class <- table(so.pred, sotest$fund02)
1 - (sum(diag(so.class))/sum(so.class))


# midwest
knn.mw <- train(as.factor(fund03)~amind+asian+black+hisp+multi+pac+white, 
                method="knn",
                data=mwtrain, trControl=TC)
plot(knn.mw)
knn.mw$bestTune
# best k = 9
mw.pred <- predict(knn.mw, newdata=mwtest[,-1], type="raw")
mw.class <- table(mw.pred, mwtest$fund03)
1 - (sum(diag(mw.class))/sum(mw.class))


# west
knn.we <- train(as.factor(fund04)~amind+asian+black+hisp+multi+pac+white, 
                method="knn",
                data=wetrain, trControl=TC)
plot(knn.we)
knn.we$bestTune
# best k = 5
we.pred <- predict(knn.we, newdata=wetest[,-1], type="raw")
we.class <- table(we.pred, wetest$fund04)
1 - (sum(diag(mw.class))/sum(mw.class))




## logistic reg.

# northeast
log.ne <- train(as.factor(fund01)~amind+asian+black+hisp+multi+pac+white, 
                method="glm", family="binomial", data=netrain, trControl=TC)
yhat.ne <- predict(log.ne, newdata=netest[,-1])
ne.log.table <- table(yhat.ne, netest$fund01)
1 - (sum(diag(ne.log.table))/sum(ne.log.table))


# south
log.so <- train(as.factor(fund02)~amind+asian+black+hisp+multi+pac+white, 
                method="glm", family="binomial", data=sotrain, trControl=TC)
yhat.so <- predict(log.so, newdata=sotest[,-1])
so.log.table <- table(yhat.so, sotest$fund02)
1 - (sum(diag(so.log.table))/sum(so.log.table))


# midwest
log.mw <- train(as.factor(fund03)~amind+asian+black+hisp+multi+pac+white, 
                method="glm", family="binomial", data=mwtrain, trControl=TC)
yhat.mw <- predict(log.mw, newdata=mwtest[,-1])
mw.log.table <- table(yhat.mw, mwtest$fund03)
1 - (sum(diag(mw.log.table))/sum(mw.log.table))


# west
log.we <- train(as.factor(fund04)~amind+asian+black+hisp+multi+pac+white, 
                method="glm", family="binomial", data=wetrain, trControl=TC)
yhat.we <- predict(log.we, newdata=wetest[,-1])
we.log.table <- table(yhat.we, wetest$fund04)
1 - (sum(diag(we.log.table))/sum(we.log.table))




## RBF for non-linearly separable data classes
# north
ne.svm <- svm(as.factor(fund01)~amind+asian+black+hisp+multi+pac+white, data=netrain, kernel="radial")
ne.yhat1 <- predict(ne.svm, netest[,-1])
ne.svm.table <- table(ne.yhat1, netest[,1])
1 - (sum(diag(ne.svm.table))/sum(ne.svm.table))


# south
so.svm <- svm(as.factor(fund02)~amind+asian+black+hisp+multi+pac+white, data=sotrain, kernel="radial")
so.yhat1 <- predict(so.svm, sotest[,-1])
so.svm.table <- table(so.yhat1, sotest[,1])
1 - (sum(diag(so.svm.table))/sum(so.svm.table))


# midwest
mw.svm <- svm(as.factor(fund03)~amind+asian+black+hisp+multi+pac+white, data=mwtrain, kernel="radial")
mw.yhat1 <- predict(mw.svm, mwtest[,-1])
mw.svm.table <- table(mw.yhat1, mwtest[,1])
1 - (sum(diag(mw.svm.table))/sum(mw.svm.table))


# west
we.svm <- svm(as.factor(fund04)~amind+asian+black+hisp+multi+pac+white, data=wetrain, kernel="radial")
we.yhat1 <- predict(we.svm, wetest[,-1])
we.svm.table <- table(we.yhat1, wetest[,1])
1 - (sum(diag(we.svm.table))/sum(we.svm.table))


# AUC
set.seed(12345)

## KNN
par(mfrow=c(2,2))
knnroc.ne <- roc(ne.pred, netest[,1])
plot(knnroc.ne, main="NE-KNN")
auc(knnroc.ne)

knnroc.so <- roc(so.pred, sotest[,1])
plot(knnroc.so, main="SO-KNN")
auc(knnroc.so)

knnroc.mw <- roc(mw.pred, mwtest[,1])
plot(knnroc.mw, main="MW-KNN")
auc(knnroc.mw)

knnroc.we <- roc(we.pred, wetest[,1])
plot(knnroc.we, main="WE-KNN")
auc(knnroc.we)


# Log.
par(mfrow=c(2,2))
logroc.ne <- roc(yhat.ne, netest[,1])
plot(logroc.ne, main="NE-Log.")
auc(logroc.ne)

logroc.so <- roc(yhat.so, sotest[,1])
plot(logroc.so, main="SO-Log.")
auc(logroc.so)

logroc.mw <- roc(yhat.mw, mwtest[,1])
plot(logroc.mw, main="MW-Log.")
auc(logroc.mw)

logroc.we <- roc(yhat.we, wetest[,1])
plot(logroc.we, main="WE-Log.")
auc(logroc.we)

# SMV-rbf
par(mfrow=c(2,2))
svmroc.ne <- roc(ne.yhat1, netest[,1])
plot(svmroc.ne, main="NE-SVM")
auc(svmroc.ne)

svmroc.so <- roc(so.yhat1, sotest[,1])
plot(svmroc.so, main="SO-SVM")
auc(svmroc.so)

svmroc.mw <- roc(mw.yhat1, mwtest[,1])
plot(svmroc.mw, main="MW-SVM")
auc(svmroc.mw)

svmroc.we <- roc(we.yhat1, wetest[,1])
plot(svmroc.we, main="WE-SVM")
auc(svmroc.we)


# wilcoxon tests
## SVM vs KNN
wilcox.test(as.numeric(ne.yhat1), as.numeric(ne.pred))
wilcox.test(as.numeric(so.yhat1), as.numeric(so.pred))
wilcox.test(as.numeric(mw.yhat1), as.numeric(mw.pred))
wilcox.test(as.numeric(we.yhat1), as.numeric(we.pred))
## SVM vs. Log.
wilcox.test(as.numeric(ne.yhat1), as.numeric(yhat.ne))
wilcox.test(as.numeric(so.yhat1), as.numeric(yhat.so))
wilcox.test(as.numeric(mw.yhat1), as.numeric(yhat.mw))
wilcox.test(as.numeric(we.yhat1), as.numeric(yhat.we))

