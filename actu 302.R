#functions 
#actuar
#ReIns
#lifecontingencies
#financial Math

# FUNCTIONS ##
#function_name<-function(argumments)
#{
 # expressions
  #return(value)
#}            

### Example of user defined function
# A function to plot a dataset and compute the correlation 
#coefficient


?cor

CorPlot<-function(x,y)
{
  ## plot the dataset
  plot(x,y,xlab="X",ylab="Y",main="")
  # compute correlation
  r<-cor(x=x, y=y,
      method = "pearson")
  return(paste("The correlation coefficientis equal to ",
               round(r,2)))
  
}

CorPlot(x=anorexia$Prewt,y=anorexia$Postwt)

## Example 2
# A function to compute the body mass index
## 
Bmi_fun<-function(Height,Weight)
{
  ## compute bmi
  bmi<-Weight/Height^2
  #bmi<-Weight/(Height*Height)
  
  #create a dataframe
  Tab<-data.frame(Height,Weight,bmi)
  return(round(Tab,2))
}

Bmi_fun(Height=1.85,Weight=90)

H<-sample(seq(from=1.45,to=2.2,by=0.1),
          size=10,replace=TRUE)

W<-runif(n=10,min=60,max=125)

Bmi_fun(Height=H,Weight=W)

  ## Quantitative##
#histogram,stem and leaf plot,box plot,bivariate

data("AutoClaims")
?plot
plot(x=AutoClaims$AGE, y = NULL, type = "p",  xlim = NULL, ylim = NULL,
     log = "", main = NULL, sub = NULL, xlab = NULL, ylab = NULL,
     ann = par("ann"), axes = TRUE, frame.plot = axes,
     panel.first = NULL, panel.last = NULL, asp = NA,
     xgap.axis = NA, ygap.axis = NA,
     ...)
  

############################
?anorexia
anorexia_means <- aggregate(count ~ Postwt, data = anorexia, mean,)
names(anorexia_means)[2] <- "Mean"

  <- aggregate(count ~ Postwt, data = anorexia, describe,)
names(anorexia_means)[2] <- "Mean"
?describe
?describe.by()

anorexia_vars <- aggregate(count ~ Postwt, data = anorexia, var)
names(anorexia_vars)[2] <- "Variance"

describeBy(x=anorexia$Postwt, group=anorexia$Postwt)


############################################
## 24th July,2025

## b) maximum likelihood Estimation

## Poisson

## log likelihood function
Lik.Pois<-function(par,x)
{
  lik<-log(par)*sum(x)-length(x)*par
  return(-lik)
}

## optimise the likelihood in an 
?optim
n<10; Lambda<-0.5
Data<-rpois(n=n,lambda=Lambda)
optimise(par=1, fn=Lik.Pois, 
      method = "Brent",
      lower=0, upper=100,
      x=Data )

?fitdistr
fitdistr(x)

################################################
## MLE for gamma distribution

Lik.gamma<-function(x,par)
{
  lik<-sum(log(dgamma(x=x,shape=par[1],
                      rate=par[2])))
  return(-lik)
}

Data<-rgamma(n=n,shape = 5,rate = 2)
optim(par = c(2,5),fn=Lik.gamma,
      method="Nelder-Mead",
      x=Data)

#### exercise
###sample 200 observations from the AutoClaims in InsuranceData package
## Fit the gamma distribution to your sample using the MOM and MLE
### SUPERimpose the density functions on a histogram of your sample
## comment on your results


### Resample observations of size  n =200
## from your sample (so called Bootstrap)
## find th MOM and MLE
## Repeat a thousand times and find the MSE and bias for the MOM and MLE estimators


########## 
## 31/07/25

?dnorm
?pnorm
### net prsent value
?npv
?NPV
