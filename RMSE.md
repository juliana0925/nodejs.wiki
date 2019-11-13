
rm(list=ls())
set.seed(1000)
setwd('')
getwd()
ds <- read.csv('adult.csv')
names(ds) <- tolower(names(ds))
str(ds)
head(ds)
ds.bu <- read.csv('adult.csv')

library(plyr)

# test$income = revalue(test$income,  replace=c("0"="FALSE", "1"="TRUE"))

# 데이터 너무 많아서 20%만 취함
idx <- sample(nrow(ds), 0.2*nrow(ds))
ds <- ds[idx,]

# train, test 셋으로 나눔
index <- sample(nrow(ds), 0.8*nrow(ds))
train <- ds[index,]
test <- ds[-index,]

# glm을 써본다.
summary(fit <- glm(income~., train, family=binomial))
stepwise.aic <- step(fit, direction="both")
fit <- glm(income~age + workclass + education + occupation + relationship + 
             sex + capital.gain + capital.loss + hours.per.week, train, family=binomial)
pred <- predict(fit, newdata=test[, -15], type='response')
cutoff.1 <- ifelse(pred >= 0.5, '>50K', '<=50K')
cutoff.2 <- ifelse(pred >= 0.6, '>50K', '<=50K')
cutoff.3 <- ifelse(pred >= 0.7, '>50K', '<=50K')
table_mat1 <- table(cutoff.1, test$income);table_mat1
table_mat2 <- table(cutoff.2, test$income);table_mat2
table_mat3 <- table(cutoff.3, test$income);table_mat3

library(caret)
confusionMatrix(factor(cutoff.1, labels=c('<=50K', '>50K')), test$income)
confusionMatrix(factor(cutoff.2, labels=c('<=50K', '>50K')), test$income)
confusionMatrix(factor(cutoff.3, labels=c('<=50K', '>50K')), test$income)

accuracy_Test1 <- sum(diag(table_mat1)) / sum(table_mat1);accuracy_Test1;
accuracy_Test2 <- sum(diag(table_mat2)) / sum(table_mat2);accuracy_Test2;
accuracy_Test3 <- sum(diag(table_mat3)) / sum(table_mat3);accuracy_Test3;

cbind(accuracy_Test1, accuracy_Test2, accuracy_Test3)
# Prediction FALSE TRUE
# FALSE   897   82
# TRUE    135  189
# 
# Accuracy : 0.8335
# 95% CI : (0.8121, 0.8533)
# No Information Rate : 0.792
# P-Value [Acc > NIR] : 9.099e-05
# 
# Kappa : 0.5285
# 
# Mcnemar's Test P-Value : 0.0004156
# 
#             Sensitivity : 0.8692
#             Specificity : 0.6974
#          Pos Pred Value : 0.9162
#          Neg Pred Value : 0.5833
#              Prevalence : 0.7920
#          Detection Rate : 0.6884
#    Detection Prevalence : 0.7513
#       Balanced Accuracy : 0.7833
# 
#        'Positive' Class : FALSE
       
cfm <- function(cutoff){
  x <- table(pred>cutoff,test$income)
  tp <- x[2,2]
  tn <- x[1,1]
  fp <- x[2,1]
  fn <- x[1,2]
  
  round(c(cutoff,
          tpr <- x[1,1]/(x[1,1]+x[2,1]),
          fpr <- x[2,2]/(x[1,2]+x[2,2])
  ), digits=2)
}

cfm(0.9)
sapply(seq(0.9,0.1,-0.1),cfm)

# [,1] [,2] [,3] [,4] [,5] [,6] [,7] [,8] [,9]
# [1,] 0.90 0.80 0.70 0.60 0.50  0.4 0.30 0.20 0.10
# [2,] 0.14 0.24 0.36 0.47 0.58  0.7 0.80 0.89 0.94
# [3,] 0.00 0.01 0.03 0.05 0.08  0.1 0.14 0.22 0.35



library(ROCR)
pr <- prediction(pred, test$income)
prf <- performance(pr, measure = 'tpr', x.measure = 'fpr')

plot(prf)
abline(0,1)

performance(pr, 'auc')@y.values[[1]]

# 함수
cfm <- function(cutoff) {
  x <- table(pred> cutoff, test$income)
  tp <- x[2,2]
  fp <- x[2,1]
  fn <- x[1,2]
  tn <- x[1,1]
  c(round((cutoff),2),
    round((tpr <- tp / (tp + fn)),2),
    round((fpr <- fp / (fp + tn)),2)
  )
}

(cfm(0.9))

sapply(seq(0.9,0.5,-0.1), cfm)

# [,1] [,2] [,3] [,4] [,5]
# [1,] 0.90 0.80 0.70 0.60 0.50
# [2,] 0.14 0.26 0.39 0.50 0.58
# [3,] 0.00 0.01 0.02 0.05 0.08

head( cutoffs <- data.frame(cut = prf@alpha.values[[1]], 
                            fpr = prf@x.values[[1]], 
                            tpr = prf@y.values[[1]])
      , 10)

head( cutoffs$sum <- cutoffs$tpr + (1 - cutoffs$fpr), 10)

library(dplyr)
head(cutoffs.sort <- arrange(cutoffs, desc(sum)))


# confusion matrix
if (!require("caret")) iinstall.packages('caret')
library(caret)
cutoff.1 <- ifelse(pr >= 0.26, 1, 0)
cutoff.2 <- ifelse(pr >= 0.5, 1, 0)
summary(cutoff.1)
summary(cutoff.2)

table(te$income)
table(te$income, cutoff.1)
table(te$income, cutoff.2)



# 전처리 해보기
# 미국 사람들만을 대상으로 하기에 data중 country가 usa인것만 가져온다.
library(dplyr)
ds1 <- filter(ds.bu, ds.bu$native.country == 'United-States')
colSums(is.na(ds1))
ds;
str(ds1)
#workclass ? 제외
ds1 <- ds1[!(ds1$workclass == "?"),]
ds1 <- ds1[!(ds1$occupation == "?"),]
library(plyr)
# 고등학교 중퇴 항목 추가(학력란에 특정 grade만 적어놓은 경우 고등학교 중퇴로 변경)
ds1$education <- ifelse(grepl('th', ds1$education), "HS-drop", as.character(ds1$education))
ds1$education <- as.factor(ds1$education)

# fnlwgt(의미없는 데이터), education.num은 education과 중복되는것 같아 일단 제거.
ds1<-ds1[,-c(3,5,14)]
head(ds1)
str(ds1)

# 나이를 범주화
agegroup = cut(ds1$age,breaks = c(10, 20, 30, 40, 50, 60, 70, 80, 90),
               labels = c("10s","20s","30s","40s","50s","60s","70s","80s"))
head(agegroup)

# 이 컬럼을 원 데이터에 추가한다.
ds1 <- mutate(ds1, agegroup)
head(ds1)
str(ds1)

set.seed(1000)


str(ds1)
library(plyr)

# ds1$income = revalue(ds1$income, replace=c("<=50K"="FALSE", ">50K"="TRUE"))

colSums(is.na(ds1))


# train, test 셋으로 나눔
index <- sample(nrow(ds1), 0.8*nrow(ds1))
train1 <- ds1[index,]
test1 <- ds1[-index,]
str(test1)

# glm을 써본다.
summary(fit1 <- glm(income ~ ., train1, family=binomial))
stepwise.aic <- step(fit1, direction="both")

fit1 <- glm(income~ age + workclass + education + marital.status + occupation + 
              relationship + race + sex + capital.gain + capital.loss + 
              hours.per.week + agegroup, train1, family=binomial)
pred1 <- predict(fit1, newdata=test1[, -15], type='response')
summary(fit1)
cutoff.11 <- ifelse(pred1 >= 0.5, '>50K', '<=50K')
cutoff.22 <- ifelse(pred1 >= 0.6, '>50K', '<=50K')
cutoff.33 <- ifelse(pred1 >= 0.7, '>50K', '<=50K')
table_mat11 <- table(cutoff.11, test1$income);table_mat1
table_mat22 <- table(cutoff.22, test1$income);table_mat2
table_mat33 <- table(cutoff.33, test1$income);table_mat3

library(caret)
confusionMatrix(factor(cutoff.11, labels=c('<=50K', '>50K')), test1$income)
confusionMatrix(factor(cutoff.22, labels=c('<=50K', '>50K')), test1$income)
confusionMatrix(factor(cutoff.33, labels=c('<=50K', '>50K')), test1$income)

accuracy_Test11 <- sum(diag(table_mat11)) / sum(table_mat11);accuracy_Test1;
accuracy_Test22 <- sum(diag(table_mat22)) / sum(table_mat22);accuracy_Test2;
accuracy_Test33 <- sum(diag(table_mat33)) / sum(table_mat33);accuracy_Test3;

cbind(accuracy_Test1, accuracy_Test2, accuracy_Test3)


library(randomForest)
str(train1)
# test1$income = revalue(test1$income,  replace=c("FALSE"=0, "TRUE"=1))

train1.answer <- train1[,12]
test1.answer <- test1[,12]

str(train1)
(fit2 <- randomForest(income ~., data=train1,na.action = na.omit))
# Call:
#   randomForest(formula = income ~ ., data = train1, na.action = na.omit) 
# Type of random forest: classification
# Number of trees: 500
# No. of variables tried at each split: 3
# 
# OOB estimate of  error rate: 15.39%
# Confusion matrix:
#   0   1 class.error
# 0 2765 260  0.08595041
# 1  381 759  0.33421053

#트리 500개 OOB오차범위는 15.39%


# 이걸 함수로 만들자. 0.8460131
x <- fit2$confusion
sum(diag(x))/sum(x)

acc <- function(model){
  x <- model$confusion
  sum(diag(x))/ sum(x)
}
acc(fit2)
# 0.8460131  

#랜덤 포레스트 파라미터 값 조정 ()
# classification의 경우 sqrt(변수갯수)를 사용
(fit2 <- randomForest(income ~., data=train1, ntree=400, mtry=floor(sqrt(12)), na.action = na.omit))
acc(fit2) #0.8409696

#중요 변수 확인
(fit3 <- randomForest(income ~ relationship+marital.status+age+occupation+
                        education+capital.gain+hours.per.week+agegroup+workclass+
                        capital.loss, data=train1,  importance=T, ntree=500, mtry=3, na.action = na.omit))
importance(fit2) # petal.width가 중요도가 높다. #gini가 클수록 중요도가 높다.
acc(fit2) 
acc(fit3) 
cbind(acc(fit2), acc(fit3), acc(fit4))
varImpPlot(fit2)

#최적의 파라미터값 구하기 (ntree, mtry)
ntree  <-  c(400,500,600)
mtry  <- c(2:4)
param <- data.frame(n=ntree,m=mtry)
param

#for문으로 돌림
for (i in param$n) {
  cat('ntree = ' ,i,'\n')
  for (j in param$m) {
    cat('mtry = ' ,j,'\n')
    fit_census  <-  randomForest(income ~ relationship+marital.status+age+occupation+
                                   education+capital.gain+hours.per.week+agegroup+workclass+
                                   capital.loss, data=train1,ntree=i,mtry=j,na.action = na.omit)
    print(fit_census)
    print(acc(fit_census))
  }
}

#최적
(fit4 <- randomForest(income ~ relationship+marital.status+age+occupation+
education+capital.gain+hours.per.week+agegroup+workclass+
capital.loss, data=train1,  importance=T, ntree=600, mtry=2, na.action = na.omit))
importance(fit4)
acc(fit4)


# Confusion Matrix and Statistics
# 
# Reference
# Prediction FALSE TRUE
# FALSE   664  100
# TRUE     67  189
# 
# Accuracy : 0.8363          
# 95% CI : (0.8121, 0.8585)
# No Information Rate : 0.7167          
# P-Value [Acc > NIR] : < 2e-16         
# 
# Kappa : 0.5824          
# 
# Mcnemar's Test P-Value : 0.01328         
#                                           
#             Sensitivity : 0.9083          
#             Specificity : 0.6540          
#          Pos Pred Value : 0.8691          
#          Neg Pred Value : 0.7383          
#              Prevalence : 0.7167          
#          Detection Rate : 0.6510          
#    Detection Prevalence : 0.7490          
#       Balanced Accuracy : 0.7812          
#                                           
#        'Positive' Class : FALSE 

library(caret)
library(car)
rpred <- predict(fit4, newdata=test1)
confusionMatrix(rpred, test1$income)
# Confusion Matrix and Statistics

# Reference
# Prediction <=50K >50K
# <=50K   824  120
# >50K     54  168
# 
# Accuracy : 0.8508         
# 95% CI : (0.829, 0.8707)
# No Information Rate : 0.753          
# P-Value [Acc > NIR] : < 2.2e-16      
# 
# Kappa : 0.5654         
# 
# Mcnemar's Test P-Value : 8.323e-07      
#                                          
#             Sensitivity : 0.9385         
#             Specificity : 0.5833         
#          Pos Pred Value : 0.8729         
#          Neg Pred Value : 0.7568         
#              Prevalence : 0.7530         
#          Detection Rate : 0.7067         
#    Detection Prevalence : 0.8096         
#       Balanced Accuracy : 0.7609         
#                                          
#        'Positive' Class : <=50K 


train2 <- train1
test2 <- test1

# 1. rpart 패키지를 사용한 의사결정나무 분석 ------------------------------------------------
library(rpart)
rpartmod <- rpart(income ~ relationship+marital.status+age+occupation+
                    education+capital.gain+hours.per.week+agegroup+workclass+
                    capital.loss, data= train2, method="class")
plot(rpartmod)
text(rpartmod )

install.packages("rattle")
library(rattle)				# Fancy tree plot
library(rpart.plot)			# Enhanced tree plots
library(RColorBrewer)			# Color selection for fancy tree 

fancyRpartPlot(rpartmod)

# 가지치기(Pruning) -----------------------------------------------------------
library(rpart)
printcp(rpartmod )
plotcp(rpartmod )

ptree <- 
  prune(rpartmod, cp= rpartmod$cptable[which.min(rpartmod$cptable[,"xerror"]),"CP"])
plot(ptree )
text(ptree)
fancyRpartPlot(ptree)

# 예측하기 & 모델 평가 ------------------------------------------------------------
rpartpred <- predict( ptree, test2, type='class');rpartpred
confusionMatrix(rpartpred,test2$income )

table_mat11 <- table(test2$income, rpartpred);tablemat11;
accuracy_rpart <- (801+182)/(801+82+101+182);accuracy_rpart
# 2. ctree -------------------------------------------------------------------
# 31개이상은 안된다?
# Unbiased recursive partitioning based on permutation tests 
# CART의 과적합 등의 문제를 조금 개선한 방법
# 조건부 추론 나무(Conditional Inference Tree) 
# 조건부 분포에 따라 x와 y 사이의 연관 관계를 측정, 노드 분할에 사용할 변수를 선택할 수 있고 노드를 반복 분할하면서 적절한 검정 절차를 적용해 적절한 시점에 노드의 분할을 중단할 수 있다.
# p-test를 거친 Significance를 기준으로 가지치기를 할 변수를 결정하기 때문에 biased 될 위험이 없어 별도로 Pruning할 필요가 없다
# 입력 변수의 레벨이 31개 까지로 제한된다.
library(party)
partymod <- ctree( income~ .,train2  )
partymod
plot(partymod )

# 예측하기
partypred <- predict(partymod, test2, type='response') 
confusionMatrix(partypred, test2$income)
library(caret)
# 3. tree -------------------------------------------------------------------
# binary recursive partitioning
library(tree)
treemod <- tree( income~ relationship+marital.status+age+occupation+
                   education+capital.gain+hours.per.week+agegroup+workclass+
                   capital.loss,train2  )
plot(treemod)
text(treemod)

# 가지치기(PRUNING) -----------------------------------------------------------
library(tree)
cv.trees <- cv.tree(treemod, FUN=  prune.misclass ) # for classification decision tree
plot(cv.trees)

prune.trees <- prune.misclass(treemod, best=3   )  # for regression decision tree, use prune.tree function
plot(prune.trees)
text(prune.trees , pretty=0)

# 예측하기 & 모델 평가 ------------------------------------------------------------
treepred <- predict(prune.trees, test2,  type='class')
confusionMatrix(treepred ,test2$income )



# 세 모델 중 경우에 따라 성능이 다르므로...
confusionMatrix(rpartpred, test2$income)
confusionMatrix(treepred, test2$income)
confusionMatrix(partypred, test2$income)

idx <- sample(nrow(ds1), 0.2*nrow(ds1))
ds1 <- ds1[idx,]

rich <- filter(ds1, ds1$income=='>50K')
poor <- filter(ds1, ds1$income=='<=50K')
rich <- rich[seq(1,1000,1),]
poor <- poor[seq(1,1000,1),]
total <- rbind(rich, poor)
idx <- sample(nrow(total), .8*nrow(total))
train4 <- total[idx,]
test4 <- total[-idx,]

summary(fit4 <- glm(income ~ ., train4, family=binomial))
stepwise.aic <- step(fit4, direction="both")

fit4 <- glm(income~ age + education + occupation + relationship + sex + 
              capital.gain + capital.loss + hours.per.week, train4, family=binomial)
summary(fit4)
pred4 <- predict(fit4, newdata=test4[, -12], type='response')

cutoff.11 <- ifelse(pred4 >= 0.5, '>50K', '<=50K')
cutoff.21 <- ifelse(pred4 >= 0.6, '>50K', '<=50K')
cutoff.31 <- ifelse(pred4 >= 0.7, '>50K', '<=50K')
table_mat1 <- table(test4$income, cutoff.11);table_mat1
table_mat2 <- table(test4$income, cutoff.21);table_mat2
table_mat3 <- table(test4$income, cutoff.31);table_mat3

library(caret)
confusionMatrix(factor(cutoff.11, labels=c('<=50K', '>50K')), test4$income)
confusionMatrix(factor(cutoff.21, labels=c('<=50K', '>50K')), test4$income)
confusionMatrix(factor(cutoff.31, labels=c('<=50K', '>50K')), test4$income)

accuracy_Test11 <- sum(diag(table_mat11)) / sum(table_mat11);accuracy_Test1;
accuracy_Test22 <- sum(diag(table_mat22)) / sum(table_mat22);accuracy_Test2;
accuracy_Test33 <- sum(diag(table_mat33)) / sum(table_mat33);accuracy_Test3;

