
windspeed <- mice::windspeed
str(windspeed)
hist(windspeed$Dublin)
summary(windspeed$Dublin)
# the data is sligthly skewed to the right with mean of 9.907 and few outliers
boxplot(windspeed$Dublin)

log_likehood <- function(par,x)
{
  n <- length(x)
  lam <- par[1]
  s <- par[2]
  log_lik <- n *log(lam)-(n * log(s))+(lam - 1) * sum(log(x / s)) -(sum((x / s)^lam))
  
  return(-log_lik)
}
data("norwegianfire")
MLE.weibull<-suppressWarnings(optim(par = c(2,1),fn=log_likehood, method = "Nelder-Mead",x=norwegianfire$size,hessian = TRUE))
MLE.weibull$par










