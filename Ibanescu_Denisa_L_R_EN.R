diamonds <- read.csv("C:/Users/Denisa/Desktop/an 2/regresie multipa - analiza variantei si covariantei/proiect/diamonds.csv")
library(foreign)
library(psych)
library(pastecs)
library(tidyr)
library(lm.beta)
library(Hmisc)
library(dplyr)
library(caret)
library(fastDummies)
library(eatATA)
library(lubridate)
library(stringr)
library(editrules)
library(car)
library(glmnet)

#verificare variabile nule sau NA
sum(is.na(diamonds))
any(is.na(diamonds))
diamonds

#tipul variabilelor
sapply(diamonds,class)
#tips$tip<-as.numeric(as.character(tips$tip))
diamonds$cut<-as.factor(diamonds$cut)
diamonds$color<-as.factor(diamonds$color)
diamonds$clarity<-as.factor(diamonds$clarity)

sapply(diamonds,class)

#tipul bazei de date
class(diamonds)  

#statistici descriptive
str(diamonds)
glimpse(diamonds)
summary(diamonds)
stat.desc(diamonds)

dim(diamonds)
#eliminarea diamantelor cu dimensiuni imposibile (0 mm)
diamonds<-subset(diamonds, x > 0 & y > 0 & z > 0)
#verificare
dim(diamonds)
summary(diamonds[, c("x", "y", "z")])


#statistici descriptive pe grupe
describeBy(diamonds$price, diamonds$cut)
describeBy(diamonds$price, diamonds$color)
describeBy(diamonds$price, diamonds$clarity)

#grafice variabile numerice
hist(diamonds$carat,
     main = "Carat",
     ylab = "Frequency",
     col = "lightpink")

hist(diamonds$depth,
     main = "Depth",
     ylab = "Frequency",
     col = "lightpink")

hist(diamonds$table,
     main = "Top width percentage - Table",
     ylab = "Frequency",
     col = "lightpink")

hist(diamonds$x,
     main = "Length in millimeters - X",
     ylab = "Frequency",
     col = "lightpink")

hist(diamonds$y,
     main = "Width in millimeters - Y",
     ylab = "Frequency",
     col = "lightpink")

hist(diamonds$z,
     main = "Depth in millimeters - Z",
     ylab = "Frequency",
     col = "lightpink")

hist(diamonds$price,
     main = "Price",
     ylab = "Frequency",
     col = "lightpink")

#grafice variabile calitative
barplot(table(diamonds$cut),
        main = "Cut Quality Grade",
        ylab = "Frequency",
        col = "lightblue")

barplot(table(diamonds$color),
        main = "Diamond Color Rating",
        ylab = "Frequency",
        col = "lightblue")

barplot(table(diamonds$clarity),
        main = "Internal Flaw Grade",
        ylab = "Frequency",
        col = "lightblue")


#####################################################################################
#Regresii
#####################################################################################
#Setarea seed-ului pentru reproductibilitate
set.seed(123)

#Separarea predictorilor si a variabilei tinta
y<-diamonds$price
X<-model.matrix(price ~ carat + depth + table + x + y + z + cut + color + clarity,
                  data = diamonds)[, -1]
#Verificare
cat("Dimensiuni X:", dim(X), "\n")
cat("Lungime y:", length(y), "\n")

#Impartirea datelor train si test (70% train, 30% test)
index<-sample(1:nrow(X), 0.7 * nrow(X))  #Selectarea indicilor pentru train
X_train<-X[index, ]
y_train<-y[index]
X_test<-X[-index, ]
y_test<-y[-index]

#Verificarea dimensiunilor seturilor
cat("Dimensiuni X_train:", dim(X_train), "\n")
cat("Dimensiuni y_train:", length(y_train), "\n")
cat("Dimensiuni X_test:", dim(X_test), "\n")
cat("Dimensiuni y_test:", length(y_test), "\n")

#Normalizarea predictorilor
preproc<-preProcess(X_train, method = c("center", "scale"))
X_train_norm<-predict(preproc, X_train)
X_test_norm<-predict(preproc, X_test)

#Verificarea dimensiunilor seturilor normalizate
cat("Dimensiuni X_train_norm:", dim(X_train_norm), "\n")
cat("Dimensiuni X_test_norm:", dim(X_test_norm), "\n")

#Selectarea variabilelor numerice pentru analiza coliniaritatii
X_train_numeric<-X_train_norm
X_test_numeric<-X_test_norm

#Calcularea VIF
vif_model<-lm(y_train ~ ., data = data.frame(y_train, X_train_numeric))  #Model liniar pentru calcularea VIF
vif_values<-vif(vif_model)
print(vif_values)

#Identificarea predictorilor cu multicolinearitate ridicata
high_vif<-names(vif_values[vif_values > 10])
cat("Predictori cu multicolinearitate ridicată:", high_vif, "\n")

#Calcularea matricei de corelație pentru variabilele numerice
cor_matrix<-cor(X_train_numeric)
cat("Matricea de corelație (doar numerice):\n")
print(cor_matrix)


#####################################################################################
#Regresia LASSO
#pentru y=price
#####################################################################################
#Antrenare model LASSO pe train
lasso_model<-glmnet(x = X_train_norm, y = y_train, alpha = 1)  # family implicit = "gaussian"
print(lasso_model)

#Graficul coeficientilor in functie de lambda
plot(lasso_model, xvar = "lambda", label = TRUE)
title("Coeficientii Regresiei Lasso in functie de Lambda", line = 3)

#Alegerea valorii optime pentru lambda prin validare incrucisata
cv_lasso<-cv.glmnet(as.matrix(X_train_numeric), y_train, alpha = 1)
best_lambda_lasso<-cv_lasso$lambda.min
#Concatenare rezultat optim lambda
cat("Lambda optim pentru Lasso este:", round(best_lambda_lasso, 6), "\n")

#Graficul validarii incrucisate pentru Lasso
plot(cv_lasso)
title("Validare incrucisata pentru Regresia Lasso: Alegerea Lambda", line = 3)

#Construirea modelului final cu lambda optim
best_lasso_model<-glmnet(x = X_train_norm, y = y_train, alpha = 1, lambda = best_lambda_lasso)
#Afisarea coeficientilor modelului final
cat("Coeficientii modelului Lasso optim:\n")
print(coef(best_lasso_model))

#Predictii pe train
y_pred_lasso<-as.numeric(predict(best_lasso_model, s = best_lambda_lasso, newx = X_test_norm))

#RMSE
rmse_lasso<-sqrt(mean((y_test - y_pred_lasso)^2))
cat("RMSE:",rmse_lasso,"\n")

#MAE
mae_lasso<-mean(abs(y_test - y_pred_lasso))
cat("MAE:",mae_lasso,"\n")

#R^2 - pe test
sst<-sum((y_test - mean(y_test))^2)
sse<-sum((y_test - y_pred_lasso)^2)
r2_lasso<- 1 - sse/sst
cat("R^2:",r2_lasso,"\n")

#####################################################################################
#Regresia RIDGE
#####################################################################################
#Modelul Ridge Regression 
ridge_model<-glmnet(x = X_train_norm, y = y_train, alpha = 0)
print(ridge_model)

#Graficul coeficientilor in functie de lambda
plot(ridge_model, xvar = "lambda", label = TRUE)
title("Coeficientii Regresiei Ridge in functie de Lambda", line = 3)

#Alegerea valorii optime pentru lambda prin validare incrucisata
cv_ridge<-cv.glmnet(x = X_train_norm, y = y_train, alpha = 0)
best_lambda_ridge<-cv_ridge$lambda.min
cat("Lambda optim pentru Ridge este:", round(best_lambda_ridge, 6),"\n")

#Graficul validarii incrucisate pentru Ridge
plot(cv_ridge)
title("Validare incrucisata pentru Regresia Ridge: Alegerea Lambda", line = 3)

#Model final cu lambda optim
best_ridge_model<-glmnet(x = X_train_norm, y = y_train, alpha = 0, lambda = best_lambda_ridge)

#Afisare coeficienti model final
cat("Coeficientii modelului Ridge optim:\n")
print(coef(best_ridge_model))

#Predictii pe train
y_pred_ridge<-as.numeric(predict(best_ridge_model, s = best_lambda_ridge, newx = X_test_norm))

#RMSE
rmse_ridge<-sqrt(mean((y_test - y_pred_ridge)^2))
cat("RMSE:",rmse_ridge,"\n")

#MAE
mae_ridge<-mean(abs(y_test - y_pred_ridge))
cat("MAE:",mae_ridge,"\n")

#R^2 - pe test
sst<-sum((y_test - mean(y_test))^2)
sse<-sum((y_test - y_pred_ridge)^2)
r2_ridge <- 1 - sse/sst
cat("R^2:",r2_ridge,"\n")

#####################################################################################
#Regresia ELASTIC NET
#####################################################################################
#Setarea parametrului alpha pentru Elastic Net
alpha_elastic<-0.5  #compromis intre Lasso (1) si Ridge(0)

#Modelul Elastic Net 
elastic_net_model<-glmnet(x = X_train_norm, y = y_train, alpha = alpha_elastic)
print(elastic_net_model)

#Graficul coeficientilor in functie de lambda
plot(elastic_net_model, xvar = "lambda", label = FALSE)
title("Coeficienții Regresiei Elastic Net in functie de Lambda", line = 3)

#Alegerea valorii optime pentru lambda prin validare incrucisata
cv_elastic_net<-cv.glmnet(x=X_train_numeric, y=y_train, alpha = alpha_elastic)
best_lambda_elastic<-cv_elastic_net$lambda.min
cat("Lambda optim pentru Elastic Net este:", round(best_lambda_elastic, 3),"\n")

#Graficul validarii incurcisate pentru Elastic Net
plot(cv_elastic_net)
title("Validare incrucisata pentru Regresia Elastic Net: Alegerea Lambda", line = 3)

#Construirea modelului final cu lambda optim
best_elastic_net_model<-glmnet(x=X_train_numeric, y=y_train, alpha = alpha_elastic, lambda = best_lambda_elastic)

#Coeficienti model final
cat("Coeficientii modelului Elastic Net optim:\n")
print(coef(best_elastic_net_model))

#Predictii pe train
y_pred_elastic<-as.numeric(predict(best_elastic_net_model, s = best_lambda_elastic, newx = X_test_norm))

#RMSE
rmse_elastic <- sqrt(mean((y_test - y_pred_elastic)^2))
cat("RMSE:",rmse_elastic,"\n")

#MAE
mae_elastic<-mean(abs(y_test - y_pred_elastic))
cat("MAE:",mae_elastic,"\n")

#R^2 - pe test
sst<-sum((y_test - mean(y_test))^2)
sse<-sum((y_test - y_pred_elastic)^2)
r2_elastic<- 1 - sse/sst
cat("R^2:",r2_elastic,"\n")

#####################################################################################
#Comparare
#####################################################################################
#Crearea unui tabel cu performanțele fiecarui model
tabel_performante <- data.frame(
  Model = c("Lasso", "Ridge", "Elastic Net"),
  RMSE  = c(rmse_lasso, rmse_ridge, rmse_elastic),
  MAE   = c(mae_lasso,  mae_ridge,  mae_elastic),
  R2    = c(r2_lasso,   r2_ridge,   r2_elastic),
  Coef_nenuli = c(
    sum(coef(best_lasso_model)[-1] != 0),
    sum(coef(best_ridge_model)[-1] != 0),
    sum(coef(best_elastic_net_model)[-1] != 0)
  )
)
print("Tabelul comparativ al performantelor modelelor:")
print(tabel_performante)

#Grafice cu valori reale vs valori prezise
plot(y_test, y_pred_lasso, xlab="Real", ylab="Prezis", main="Lasso")
abline(0,1)

plot(y_test, y_pred_ridge, xlab="Real", ylab="Prezis", main="Ridge")
abline(0,1)

plot(y_test, y_pred_elastic, xlab="Real", ylab="Prezis", main="Elastic Net")
abline(0,1)

#Grafice cu erorile absolute
err_lasso   <- abs(y_test - y_pred_lasso)
err_ridge   <- abs(y_test - y_pred_ridge)
err_elastic <- abs(y_test - y_pred_elastic)

boxplot(err_lasso, err_ridge, err_elastic,
        names = c("Lasso", "Ridge", "Elastic Net"),
        main = "Compararea erorilor absolute pe test",
        ylab = "|y_real - y_prezis|")
