###################### Problem 01 ###########################
#................. (a)
lcg = function(n)
{
   
   m = 2^32
   a = 1103515245
   c = 12345
   # set seed value
   z = 123
   rng = vector(length = n)
   for (i in 1:n){
      z = (a*z + c)%%m
      u = z/m
      rng[i] = u
   }
   return (rng)
}


#............... (b)
# Renerate random number
U100 = lcg(100)
U500 = lcg(500)
U1000 = lcg(1000)


#............... (c)
par(mfrow =  c(3,1))
hist(U100,breaks = 10, main = "Histogram of U100", xlab = "Values")
hist(U500, breaks = 10, main = "Histogram of U500", xlab = "Values")
hist(U1000, breaks = 10, main = "Histogram of U1000", xlab = "Values")


#............... (d)
# Setup hypothesis
#Null Hypothesis (H₀): The random numbers follow a uniform distribution 
#Alternative Hypothesis (H₁): The random numbers do not follow a uniform distribution.

ks.test(U100, 'punif')
ks.test(U500, 'punif')
ks.test(U1000, 'punif')

# Comment:
# p.value >= 0.05, accept H0, Follows Uniform distn
# p.value < 0.05, Reject H0, Does not Follows Uniform distn




###################### Problem 02 ####################
#..................... (a)
#Function to generate Weibull random variables using inverse transformation
invt.weib <- function(n, beta, eta) {
   U <- runif(n)
   X <- eta * (-log(1 - U))^(1 / beta)
   return(X)
}

#Weibull MLE function

weibull_mle <- function(x) {
   
   nll <- function(par) {
      beta <- par[1]
      eta  <- par[2]
      
      if (beta <= 0 || eta <= 0) return(Inf)
      
      -sum(dweibull(x, shape = beta, scale = eta, log = TRUE))
   }
   
   fit <- optim(
      par = c(1.5, mean(x)),           # starting values
      fn = nll,
      method = "L-BFGS-B",
      lower = c(1e-6, 1e-6)      # positivity constraints
   )
   
   return(c(beta = fit$par[1], eta = fit$par[2]))
}

#..................(b) Generate data 
beta.true = 2
eta.true = 10
n = 100

x.weib = invt.weib(n, beta.true, eta.true)

# Run MLE
mle_results <- weibull_mle(x.weib)
mle_results

#Using library function
library(MASS)
fitdistr(x.weib,"weibull")

#...................... (c)
n <- seq(10, 3000, 50)
beta.true <- 2.0
eta.true <- 10.0
beta.hat <- array()
eta.hat <- array()

for(i in 1:length(n))
{
   x.Weib <- invt.weib(n[i], beta.true, eta.true)
   beta.hat[i] <- as.numeric(fitdistr(x.Weib,"weibull")$estimate[1])
   eta.hat[i] <- as.numeric(fitdistr(x.Weib,"weibull")$estimate[2])
}

par(mfrow=c(2,1))
plot(n, beta.hat, main="Plot of the MLE of beta")
plot(n, eta.hat, main="Plot of the MLE of eta")



######################## Problem 03 ##################
#...................... (a)
x = seq(-5,10, by = 0.1)
pdf.x = dnorm(x,3,2)
pdf.x

#...................... (b)
plot(x, pdf.x)


#...................... (c)
normal.x = rnorm(1000, 3, 2)
summary(normal.x)
hist(normal.x)



############################ Problem 04 #################
#................ (a)
# for poission distribution
x = rpois(n=1000, lambda= 10)
par(mfrow = c(1,2))
hist(x)
boxplot(x)
summary(x)
mean(x)
var(x)


#................ (b)
# for exponential distribution
x = rexp(n=1000, rate = 1/5)
par(mfrow = c(1,2))
hist(x)
boxplot(x)
summary(x)
mean(x)
var(x)


####################### Problem 05 ######################
#.................... (a)
# generate n=1000 obs from a N(10, 2) population
x.norm <- rnorm(n=1000, m=10, sd=2)
library(MASS)                 
fitdistr(x.norm,"normal")


#.................... (b)
# sampling from a Weibull distribution with 
# parameters shape=2.1 and scale=1.1
x.wei <- rweibull(n=1000, shape=2.1, scale=1.1)
fitdistr(x.wei,"weibull") 


#.................... (c)
# sampling n=1000 from a gamma distrn. with 
# λ=0.5 (scale) and α=3.5 (shape) parameters
x.gam <- rgamma(1000, rate=0.5, shape=3.5) 
fitdistr(x.gam, "gamma")   


########################### Problem 06 ###########################
#...................... (a)
mu <- 2; sigma <- 2; n <- 10; nsim <- 10  # Define population parameters and simulation settings
xbar <- rep(NA, nsim)                     # Initialize a vector to store sample means
xvar <- rep(NA, nsim)                     # Initialize a vector to store sample variances

# set.seed(123)                           # Optional: Set a seed for reproducibility

for (i in 1:nsim)
{
   x <- rnorm(n, mu, sigma)            # Generate a random sample of size n from N(mu, sigma)
   xbar[i] <- mean(x)                  # Calculate and store the sample mean
   xvar[i] <- var(x)                   # Calculate and store the sample variance
   cat(i, xbar[i], xvar[i], "\n")   # Print the iteration number, sample mean, and sample VAR
}

#................... (b)
s.mean <- mean(xbar)
s.mean


#................... (c)
mu <- 2; sigma <- 2; n <- 10; nsim <- 10000  # just simulation changed to 1000
xbar <- rep(NA, nsim)                     # Initialize a vector to store sample means
xvar <- rep(NA, nsim)                     # Initialize a vector to store sample variances

# set.seed(123)                           # Optional: Set a seed for reproducibility

for (i in 1:nsim)
{
   x <- rnorm(n, mu, sigma)            # Generate a random sample of size n from N(mu, sigma)
   xbar[i] <- mean(x)                  # Calculate and store the sample mean
   xvar[i] <- var(x)                   # Calculate and store the sample variance
   cat(i, xbar[i], xvar[i], "\n")   # Print the iteration number, sample mean, and sample VAR
}


#.................... (d)
mu <- 2; sigma <- 2
n1 <- 10; n2 <- 100; n3 <- 1000
nsim <- 1000

xbar1 <- rep(NA, nsim); xbar2 <- rep(NA, nsim); xbar3 <- rep(NA, nsim)

xvar1 <- rep(NA, nsim); xvar2 <- rep(NA, nsim); xvar3 <- rep(NA, nsim)

for(i in 1: nsim)
{
   x1 <- rnorm(n1, mu, sigma)
   x2 <- rnorm(n2, mu, sigma)
   x3 <- rnorm(n3, mu, sigma)
   xbar1[i] <- mean(x1);    xbar2[i] <- mean(x2)
   xbar3[i] <- mean(x3)
   xvar1[i] <- var(x1);    xvar2[i] <- var(x2)
   xvar3[i] <- var(x3)
}
cat(mean(xbar1), mean(xbar2), mean(xbar3), "\n")
cat(var(xbar1), var(xbar2), var(xbar3), "\n")


#...................... (e)
win.graph()
par(mfrow=c(3,1))
hist(xbar1)
hist(xbar2)
hist(xbar3)
win.graph()
par(mfrow=c(3,1))
qqnorm(xbar1)
qqline(xbar1)
qqnorm(xbar2)
qqline(xbar2)
qqnorm(xbar3)
qqline(xbar3)


#........................ (f)
# Z-confidence interval when sigma is known
mu <- 2
sigma <- 2
n <- 100
nsim <- 1000

low95 <- upp95 <- low99 <- upp99 <- numeric(nsim)

for(i in 1:nsim){
   x <- rnorm(n, mu, sigma)
   m <- mean(x)
   se <- sigma / sqrt(n)
   
   low95[i] <- m - qnorm(0.975) * se
   upp95[i] <- m + qnorm(0.975) * se
   
   low99[i] <- m - qnorm(0.995) * se
   upp99[i] <- m + qnorm(0.995) * se
}

cat(mean(low95 <= mu & mu <= upp95),
    mean(low99 <= mu & mu <= upp99), "\n")


#....................... (g)
# t-confidence interval when sigma is unknown
mu <- 2; sigma <- 2; n <- 100; nsim <- 1000
df <- n - 1

low95 <- upp95 <- low99 <- upp99 <- numeric(nsim)

for(i in 1:nsim){
   x <- rnorm(n, mu, sigma)
   m <- mean(x)
   se <- sqrt(var(x) / n)
   
   low95[i] <- m - qt(0.975, df) * se
   upp95[i] <- m + qt(0.975, df) * se
   
   low99[i] <- m - qt(0.995, df) * se
   upp99[i] <- m + qt(0.995, df) * se
}

cat(mean(low95 <= mu & mu <= upp95),
    mean(low99 <= mu & mu <= upp99), "\n")



########################### Problem 07 #############################
set.seed(1010)
n <- 20
X1 <- rnorm(n, 120, 20)
X2 <- rnorm(n, 100, 10)
Y <- X1-X2
I <- ifelse(X1<X2, 1, 0)      # Create an indicator variable I that is 1 if X1 < X2, otherwise 0
nf <- sum(I); nf              # Calculate the number of times X1 is less than X2
pf <- nf/n; pf                # Calculate the proportion of times X1 is less than X2
Err <- abs(pf-0.1855)/0.1855*100 # Calculate the percentage error relative to the expected proportion 0.1855
Err



