## exercise 1
library(datasets)
?InsectSprays
str(InsectSprays)

## obtaining mean and variance
describe.by
library(psych)
describe.by(InsectSprays$count,
            InsectSprays$spray)
?aggregate
?boxplot
boxplot(formula= count~spray,
        data = InsectSprays,col=c(1:6))

##2 
library(DAAG)
?ais
str(ais)
View(ais)
?subset
## extract data for the rowers
subset(x=ais, sport=="Row")
?ais
 ## extract data for the netballers
# and tennis players


tail(subset(x=ais, sport==c("Netball", 
        "Tennis")))
tail
## c)
head(subset(x=ais, sex=="f" & 
         sport==c("B_Ball","Row")))

 ## d)
?plot
plot(x=ais$bmi, y=ais$hg)
?cor
cor(x=ais$bmi, y=ais$hg)


## 3
library(hmmm)
?accident
# no of rows
str(accident)
nrow(accident)
## b)
da2 <- accident$Freq[accident$Type == "uncertain"]
mean(da2)
describe.by(accident$Freq,accident$Type)

##c)
table(accident$Type)
table(accident$Hour)
## d)
?sample
sample(x=accident$Freq, size = 15,
       replace = TRUE)
sample_mean <- replicate(999,{
  mean(sample(x=accident$Freq, size = 15,
              replace = TRUE))
})
plot(density(sample_mean),xlab = "Means",ylim= c(0,0.2))

### e)
sample_mean_2 <- replicate(999,{
  mean(sample(x=accident$Freq, size = 30,
              replace = TRUE))
})
sample_mean_3 <- replicate(999,{
  mean(sample(x=accident$Freq, size = 60,
              replace = TRUE))
})
lines(density(sample_mean_2),col ="blue")
lines(density(sample_mean_3),col ="red")

## f)
abline(v=mean(accident$Freq),col="green")

# Question 1
## Take the autoclaim data in package insurance 
## sample 200 observation
## fit the gamma distribution to your sample using the method of moment and mle
## Superimpose the density functions on histogram of your sample
## Comment on your results


library(insuranceData)
str(AutoClaims)
?sample
sample(x= AutoClaims$PAID, size = 200)
SampleA<-AutoClaims[sample(1:200),]
## momment estimator for gamma
Moment.estimate<-function(x)
{
  alpha=mean(x)^2/var(x)
  beta = mean(x)/var(x)
  return(c(alpha,beta))
}
Moment.estimate(SampleA$PAID)
Mom.alpha <- Moment.estimate(SampleA$PAID)[1]
Mom.beta <- Moment.estimate(SampleA$PAID)[2]
?dgamma
my_mle<-function(par,x){
  shape <- par[1]
  rate <- par[2]
  lok <- sum(dgamma(x, shape=shape, rate =rate, log = TRUE))
  return(-lok)
}
?optim
my_optim<-optim(par=c(1,4),fn=my_mle,
      method = "Nelder-Mead",x=SampleA$PAID)$par
optim_alpha<-my_optim[1]
optim_beta<-my_optim[2]
## superimpose 

hist(SampleA$PAID,probability = TRUE)
den <- dgamma(sort(SampleA$PAID),
              shape = Mom.alpha,rate = Mom.beta)
lines(sort(SampleA$PAID),den,col="red")

den_2<- dgamma(sort(SampleA$PAID),
               shape = optim_alpha,
               rate = optim_beta)

lines(sort(SampleA$PAID),den_2,col="green")

## Question 2
## Resample observations of
##the size n=200
# from your sample( so called Bootstap)
## Find the MOM and MLE
## Repeat this 1000 times
## Find the MSE and Bias 
# for the MOM and MLE estimators

my_bias<- function(par_1,theta)
{
  mean(par_1)-theta
  
}
my_MSE<-function(par_1,theta)
{
  mean((par_1-theta)^2)
}
DataRep <- sapply(1:1000, function(i)
  sample(AutoClaims$PAID,size=200,replace=TRUE))
Est.Mom <- apply(DataRep,2,Moment.estimate)
bias.mom.alpha <- my_bias(Est.Mom[1,],Mom.alpha)
MSE.mom.alpha <- my_MSE(Est.Mom[1,],Mom.alpha)

str(Est.Mom)

bias.mom.beta<-my_bias(Est.Mom[2,],
                       Mom.beta)
MSE.mom.beta <- my_MSE(Est.Mom[2,],
                        Mom.beta)

MLE.gamma <-function(sam_data)
{
  optim(par=c(1,4),fn=my_mle,
        method = "Nelder-Mead"
        ,x=sam_data)$par
}
Est.MLE <- apply(DataRep,2,MLE.gamma)
str(Est.MLE)
bias.mle.alpha <- my_bias(Est.MLE[1,],optim_alpha)
MSE.mle.beta <- my_MSE(Est.MLE[1,],optim_beta)

