### ### **How to proceed with our plsda algorithm, and function calls ?**

The following use case as a tutorial expects to give main insights and some guidance. The code of functions can be fully deployed. 

Chosen data set : breast_cancer.This data set is adapted to proceed pls 1, meaning a single categorical variable "Y" to be explained and to be predicted, and with Y containing at least 2 modalities. 

**2 Fit-Functions are available :(1) by selected the number of components (2) by cross-validation**
Good-to-know : pls 2 (=2 Y or more) can also be done by adapting the parameters for Y (Target >1).

```{r}
library(xlsx) # excel file in this use case
d <-read.xlsx(file="breast-cancer-pls-da.xlsx",sheetIndex=1,header=TRUE)
```

Qualitative target is the one to be explained and predicted.
Summary : 
length : 699. 
9 quantative variables["X"]
1 qualitative ["Y target"] : "classe".
```{r}
summary(d)
```
![image](https://user-images.githubusercontent.com/114347666/203572786-6c61855e-e079-4929-a2a5-c56cdc9d622c.png)

Extraction of the target variable and transformation into dummies. function to be called : "plsda.dummies" - encoding : S3 with print overload. # Use this function only for pls 1 ! (for PLS 2, )
Console output:print.dummies()
```{r}
plsda.dumnies <- function (X,name){
  
  instance <- list()
  # renvoyer la colonne spécifiée X en tant que facteur plutôt que numérique.
  instance$fX<- as.factor(as.vector(X))
  # les Modalités du facteur
  instance$levels <- levels(instance$fX)
  # Matrice d'indicatrices
  instance$dum <- sapply(instance$levels,function(x){ifelse(instance$fX==x,1,0)})
  class(instance) <- "dumnies"
  return(instance)
}

Y_dummy <- plsda.dumnies(d[,10])
#print(object)

#surcharger la méthode print pour afficher la matrice des variables indicatrices

print.dumnies <- function(objet){
  cat("dummy species ","\n")
  dumny <- as.matrix(objet$dum)
  print(head(dumny))

}
print.dumnies(Y_dummy)

```
![image](https://user-images.githubusercontent.com/114347666/203573679-ac15e91f-981f-4785-b20f-ca92ac13b151.png)

Scaling of X. Function to be called : "plsda.dummies" - encoding : S3 with print overload. 
Console output:print.scale()
```{r}
plsda.scale <- function(X,reduce =TRUE){
  #vérifier si la matrice est numerique
  X<-as.matrix(X)
  if(typeof(X)!="double"){
    stop("Not expected character's matrix") }
  #creation of the instance which returns reduced-centered matrix. Each variable-mean and its standard deviation are collected in a list
  instance <- list()
  #function mean applied row per row to each X column
  instance$mean <-apply(X,1,function(x){return(x-mean(x))})
  #condition on reduce
  if(reduce==TRUE){
  #compute the coefficients of the matrix in dividing the standard deviation

    instance$new_X <- apply(instance$mean,1,function(x){return(x/sd(x))})
    instance$new_mean_col <- apply(instance$new_X,2,mean)
    instance$new_mean_sd <- apply(instance$new_X,2,sd)
    class(instance) <- "scale"
    return(instance)
 }
} 

#activation. Extraction of X
X<-as.matrix(data[1:9])
print(('Values before scaling : cf.print(head(X))'))
print(head(X))
X_scale <-plsda.scale(X,reduce=TRUE)


#Overload of the print method

print.scale <- function(objet){
  cat("New column mean (should be around 0)",":")
  new_mean<-as.matrix(objet$new_mean_col)
  print(new_mean)
  cat("New column standard deviation (must be 1)",":")
  new_st<-as.matrix(objet$new_mean_sd)
  print(new_st)
  cat("New values after scaling processing ",":")
  new_x <- objet$new_X
  print(head(new_x))

}

#print(object)
print.scale(X_scale)
```
![image](https://user-images.githubusercontent.com/114347666/203574173-a26307a5-4bdf-48d5-bc89-5cebd4f0bec0.png)

Sample split into data_train/Test. Function to be called : "pls_split_sample" - encoding : S3 with print overload. 
Output function to call:print.split()
```{r}
#Class S3 split function
plsda.split_sample<-function(data,prop.train){

  # controle de prop.train
  if(prop.train>1 | prop.train<0){
    stop("Proportion non comprise entre 0 et 1")
  }
  #ok - on peut y aller
  n <- nrow(data)
  #make this example reproducible
  set.seed(1)
  # Selection des indices des individus de l'échantillon d'apprentisage
  index <- sample(1:n, size = n*prop.train ,replace = FALSE)
  #création de l'instance
  instance <- list()
  #echantillon d'apprentissage
  instance$train <- data[index,]
  #taille de l'échantillon d'apprentissage
  instance$train_size <- nrow( instance$train)
  #echantillon de test
  instance$test<- data[-index,]
  #taille de l'échantillon test
  instance$test_size <- nrow(instance$test)
  class(instance) <- "split"
  return(instance)

}
#example : split 0.60/0.40
train_test <- plsda.split_sample(d,prop.train=0.60)

#Print overloading in order to display sample breakdown by train and test
print.split <- function(objet){
  #Train sample display
  cat("train :")
  train <-  nrow(objet$train)
  print(train)

  #Test sample display
  cat("test:")
  test <- nrow(objet$test)
  print(test)
  
}
#activation
print.split(train_test)
```
![image](https://user-images.githubusercontent.com/114347666/203574940-2158e686-fb43-4eb5-a216-ad7f0eeb95f9.png)
```{r}
#verification
breast.train <-train_test$train
print(head(breast.train))
```
![image](https://user-images.githubusercontent.com/114347666/203575462-9ad73e73-a18e-483a-ab6c-5cc44aecd393.png)
Output checking : A graph to visualize the spreading of the individuals from breast.train on the two last variables:
This graph is also available on our Shiny Dashboard
```{r}
library(ggplot2)
spread=ggplot() + 
 geom_text(data=breast.train, aes(x = ucellsize, y = normnucl, label = rownames(breast.train)), col = 'darkred') +
 geom_segment(data=breast.train, aes(x = 0, y = 0, xend = ucellsize, yend = normnucl), arrow=arrow(length=unit(0.2,"cm")),alpha = 0.75, color = 'blue')
print(spread)
```
![image](https://user-images.githubusercontent.com/114347666/203575862-31263a41-6155-4b5d-8e08-e3e1b1ef493d.png)

Now, let's proceed to the fit. Function to be called : "plsda.fit" with selection of the number of components or with cross-validation.
To better define the number of relevant components, we should recommend to proceed in a next move with cross-validation. Cross-validation allows to calculate a PREDiction Sum of Squares (PRESS) :  a summary measure of the fit of a model to a sample of observations that were not themselves used to estimate the model. One can test whether the Press decreasment is greater than a threshold chosen by the user.
```{r}

 plsda.fit<-function(formula, data, ncomp = 2){
  
   #getting X et Y
  X <- model.matrix(formula, data = data)
  X <- X[,-1] #removal of the intercept
  Y <- model.response(model.frame(formula, data = data))
  Y <- as.factor(as.vector(Y))
    
  ## Check Y input
# Check if response variable is a factor (categorical variable)
check_Y<-function(Y){is.factor(Y)==FALSE){
    stop("The target variable must be a factor")
}
# Check if there is no missing values in target variable
  if (length(complete.cases(Y)[complete.cases(Y)])!= length(Y)){
    stop("No missing values allowed in target variable")
}
# Check if response variable contains at least 2 levels
  if(nlevels(Y)<2){
    stop("The response variable must contain at least 2 levels")
  }
}
  
  #Extraction of the target variable name
  Xname <- colnames(X)
  Yname <- intersect(all.vars(formula)[1],colnames(data))
  
  #calculation of Xmeans
  Xmeans <- colMeans(X)
    
  #definition of n (nb of observations), p (nb of explanatory variables), q (nb of modalities)
  n <- nrow(X)
  p <- ncol(X)
  q <- nlevels(Y)
  
   #getting the Y modality matrix 
  Yb <- dummy_cols(Y) #can be proceeded with fastDummies package or with our Y_dummy S3+ function
  Yb <- Yb[,-1]
  colnames(Yb) <- levels(Y)
  
  #scaling X and Y
  Xk <- scale(X)
  Yk <- as.numeric(as.vector(Yb))
  
  
  #instanciation des matrics weight, scores et loading de X et Y
  Xweights <- matrix(0, p, ncomp) 
  Yweights <- matrix(0, q, ncomp) 
  Xscores <- matrix(0, n, ncomp)
  Yscores <- matrix(0, n, ncomp)
  Xloadings <- matrix(0, p, ncomp) #positioning of the explanatory variables on the factorial plan
  Yloadings <- matrix(0, q, ncomp) #positioning of the modalities 
  
  u <- Yb[,1]
  
  #boucle for afin de remplir les matrices précédentes
  for (i in 1:ncomp){
    Wold <- rep(1,p)
    n_iter <- 1
    repeat{
      W <- t(Xk)%*%u/sum(u^2)
      W <- W/sqrt(sum(W^2))
      t <- Xk%*%W
      q <- t(Yk)%*%t/sum(t^2)
      u <- Yk%*%q/sum(q^2)
      Wdiff <- W-Wold
      if(sum(Wdiff^2) < 1e-10 | n_iter == 500){break}
      Wold <- W
      n_iter <- n_iter+1
    }
    t <- Xk%*%W
    u <- Yk%*%q/sum(q^2)
    Xl <- t(Xk)%*%t/sum(t^2)
    Xk <- Xk-t%*%t(Xl)
    Yl <- t(Yk)%*%t/sum(t^2)
    Yk <- Yk-t%*%t(Yl)
    
    Xweights[, i] <- W #Weights of X
    Yweights[, i] <- q #Weights of Y
    Xscores[, i] <- t
    Yscores[, i] <- u
    Xloadings[, i] <- Xl
    Yloadings[, i] <- Yl
  }

  Xrotations <- Xweights%*%solve(t(Xloadings)%*%Xweights)
  coef <- Xrotations%*%t(Yloadings)
  coef <- coef*sapply(Yb, sd)
  intercept <- colMeans(Yb)
  intercept <- colMeans(Yb)
  
  #Tables names
  compnames <- paste0("Comp.", 1:ncomp)
  
  rownames(Xweights) <- Xname
  colnames(Xweights) <- compnames
  rownames(Yweights) <- colnames(Yb)
  colnames(Yweights) <- compnames 
  rownames(Xscores) <- rownames(X)
  colnames(Xscores) <- compnames
  rownames(Yscores) <- rownames(Yb)
  colnames(Yscores) <- compnames
  rownames(Xloadings) <- Xname
  colnames(Xloadings) <- compnames
  rownames(Yloadings) <- colnames (Yb)
  colnames(Yloadings) <- compnames
  rownames(coef) <- Xname
  colnames(coef) <- colnames(Yb)
  
  # Object definition
  objet <- list(
    "X" = X,
    "Y" = Yb,
    "Xname" = Xname,
    "Yname" = Yname,
    "modalities" = levels(Y),
    "Xmeans" = Xmeans,
    "Xweights" = Xweights,
    "Yweigths" = Yweights,
    "Xscores" = Xscores,
    "Yscores" = Yscores,
    "Xloadings" = Xloadings,
    "Yloadings" = Yloadings,
    "coef" = coef,
    "intercept" = intercept,
    "ncomp" = ncomp,
    "n_iter" = n_iter
  )
  class(objet)<-"PLSDA"
  return(objet)
}
#Classification function
print.classi <- function(objetPLSDA){
  classification <- rbind(objetPLSDA$coef, objetPLSDA$intercept)
  #rownames(classification[1:p,]) <- objetPLSDA$Xname 
  
  cat("classification","\n")
  print(classification)
}

#Example:activation with ncomp=2

fit1<-plsda.fit(classe~.,breast.train,ncomp=2)
```
Some examples to display only a given attribute:
```{r}
head(fit1$scores)
head(fit1$Yscores)
head(fit1$Xweights)
```
![image](https://user-images.githubusercontent.com/114347666/205343349-28d5615c-d9e4-460a-ad88-4bc290e0ec34.png)
![image](https://user-images.githubusercontent.com/114347666/205343469-2c252be5-9438-4027-8634-f6c3d0e1797a.png)
![image](https://user-images.githubusercontent.com/114347666/205343549-da3f0ffd-fea6-4e5e-b953-eb5bb76fb28b.png)
Now, let’s proceed to the predict. Confusion matrix is displayed thanks to the native Summary function that we overloaded. 
```{r}
plsda.predict <- function(objetPLSDA, newdata, type = "class"){
  if (class(objetPLSDA) != "PLSDA") {
    stop("Objet_PLSDA must be a PLSDA class Object")
  }
  
  X <- apply(newdata, 1, function(x) x - colMeans(objetPLSDA$X))
  X <- X/apply(objetPLSDA$X,2, sd)
  
  Ypred <- t(X) %*% objetPLSDA$coef
  Ypred <- Ypred + colMeans(objetPLSDA$Y)
  
  
  Yexp <- apply(Ypred,1, exp)
  Ysoftmax <- t(Yexp/colSums(Yexp)) #softmax calculs
  
  if (type == "posterior"){
    objet1 <- list(
      "Ysoftmax"=Ysoftmax,
      "Ypred"=Ypred
    )
    return(objet1)
  }
  else if (type == "class"){
    pred <- apply(Ysoftmax,1,which.max) # prob max per line
    classYpred <- objetPLSDA$modalities[pred] # name of the class
    objet2 <- list(
      "predclass"=as.factor(classYpred),
      "Ypred"=Ypred
    )
    
    return(objet2)
  }
}
#Function activation
#pls <- plsda.fit(Species~., data = iris, ncomp = 2)
#plsda.predict(pls, newdata = iris[,1:4], type = "class")
summary.PLSDA(fit)
```
![image](https://user-images.githubusercontent.com/114347666/205345629-568dae2a-7c7a-468d-bf00-aa8137124f68.png)

