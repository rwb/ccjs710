## CCJS 710-0101 Advanced Statistics Methods - Limited Dependent Variables

* Course Catalog Description: Application of advanced data analysis strategies to criminological and criminal justice problems, with specific focus on limited dependent variables.
* Instructor: Robert Brame
* Office: LeFrak 2139
* Course Meets: Thursdays 4-6:45 in LeFrak 1220
* Office Hours: Tuesdays and Thursdays from 10-11:00
* Readings will be assigned throughout the semester.
* Course-related policies: In all matters, the class will follow University guidance as outlined [here](https://academiccatalog.umd.edu/graduate/policies/course-related-policies/).
* Accessibility accommodations: If you think you might need one or more academic accommodations, please contact the Accessibility and Disability Service Office ([link](https://ads.umd.edu)) for guidance and assistance. Please contact me to set up an appointment to discuss any accommodations that are authorized. 
* Letter grades: At the end of the semester, letter grades will be assigned on a 100-point scale (A+ = 98 and higher; A = 92-97; A- = 90-91; B+ = 88-89; B = 82-87; B- = 80-81; C+ = for 78-79; C = 72-77; C- = 70-71; D+ = 68-69; D = 62-67; D- = 60-61; and F = any grade less than 60). All numeric grades (including the final numeric grade in the class at the end of the semester) will be rounded off to the nearest 1 point (for example, a 78.5 would be rounded to a 79 and a 78.4 would be rounded to a 78).
* Numeric grades in this class will be based on 2 in-class exams; each exam will contribute equally to your final grade and each will be graded on a 100-point scale.
* Exam questions will be short-answer format and will require you to report and interpret various calculations.
* The mid-term exam will be on Thursday 10/15 and the final exam date/time is TBA. I will let you know as soon as possible.
* On exams, you must turn off your internet connection and not consult any artificial intelligence or any other support services for help. 
* We will be using R statistical software ([link](https://www.r-project.org)) during class sessions; I will post relevant R code on this webpage.

### Course Outline

1. syllabus review
2. R primer
3. measuring the central tendency of age-at-release for prison release cohort
4. review of point estimation and confidence intervals
5. state-level changes in homicide rates
6. estimating the effect of arrest in a domestic violence experiment
7. studying the prevalence of crime victimization in a survey
8. survival time studies of criminal recidivism
9. measuring the association between static risk factors and recidivism
10. observational studies of treatment effects with limited dv outcomes
11. seat belts and injuries in car crashes
12. capital punishment and homicide rates 

### Lesson 1 - Thursday 9/3/26

#### Assigned readings

* Larry Wasserman's R primer ([link](https://www.stat.cmu.edu/~larry/all-of-statistics/=R/Rintro.pdf)).
* Brown et al., + discussion (2001; [link](https://projecteuclid.org/journals/statistical-science/volume-16/issue-2/Interval-Estimation-for-a-Binomial-Proportion/10.1214/ss/1009213286.full)).
* chapter 20 of Weisburd and Britt (2007; [link](https://link.springer.com/book/10.1007/978-0-387-34113-2)).

##### Script #1

```R
set.seed(3)

ts <- c(rep(0,110),rep(1,297),rep(2,651),rep(3,562),rep(4,547),
  rep(5,550),rep(6,625),rep(7,460),rep(8,332),rep(9,324),
  rep(10,250),rep(11,258),rep(12,303),rep(13,236),rep(14,206),
  rep(15,192),rep(16,169),rep(17,126),rep(18,131),rep(19,132),
  rep(20,134),rep(21,113),rep(22,108),rep(23,98),rep(24,107),
  rep(25,97),rep(26,95),rep(27,84),rep(28,82),rep(29,88),
  rep(30,83),rep(31,68),rep(32,61),rep(33,70),rep(34,70),
  rep(35,60),rep(36,79),rep(37,45),rep(38,50),rep(39,35),
  rep(40,40),rep(41,47),rep(42,43),rep(43,33),rep(44,48),
  rep(45,43),rep(46,28),rep(47,25),rep(48,37),rep(49,20),
  rep(50,26),rep(51,24),rep(52,25),rep(53,20),rep(54,33),
  rep(55,27),rep(56,19),rep(57,20),rep(58,20),rep(59,14),
  rep(60,29),rep(61,29),rep(62,19),rep(63,17),rep(64,19),
  rep(65,21),rep(66,15),rep(67,21),rep(68,14),rep(69,8),
  rep(70,10),rep(71,11),rep(72,17),rep(73,11),rep(74,11),
  rep(75,12),rep(76,12),rep(77,7),rep(78,12),rep(79,8),
  rep(80,9),rep(81,15),rep(82,8),rep(83,12),rep(84,12),
  rep(85,7),rep(86,7),rep(87,11),rep(88,9),rep(89,5),
  rep(90,4),rep(91,5),rep(92,5),rep(93,4),rep(94,7),
  rep(95,3),rep(96,14),rep(97,5),rep(98,3),rep(100,3),
  rep(101,4),rep(102,3),rep(103,3),rep(104,5),rep(105,2),
  rep(106,8),rep(107,6),rep(108,4),rep(109,5),rep(110,3),
  rep(111,3),rep(112,5),rep(113,2),rep(114,4),rep(115,2),
  rep(116,2),rep(117,6),rep(118,5),119,rep(120,3),rep(121,4),
  rep(123,2),rep(124,2),rep(125,2),127,rep(128,2),rep(129,4),
  130,131,rep(132,4),rep(133,3),rep(134,2),rep(135,2),
  rep(136,4),137,rep(138,2),139,140,rep(142,2),143,rep(144,2),
  rep(146,2),rep(148,4),149,151,rep(152,2),153,rep(154,2),155,
  rep(156,2),rep(158,3),rep(160,2),rep(161,3),rep(162,2),163,
  164,165,166,167,rep(168,3),rep(170,2),171,172,173,174,177,
  178,rep(179,2),182,183,184,187,190,195,200,202,205,209,213,
  rep(218,2),219,221,225,228,231,233,236,241,243,248,254,255,
  273,274,277,300,305,313,344)

mean(ts)
median(ts)
S <- sample(1:9327,size=300,replace=T)
mean(ts[S])
std.err <- sd(ts[S])/sqrt(300)
std.err
t.mult <- qt(0.91,df=300-1)
t.mult
lcl <- mean(ts[S])-t.mult*std.err
lcl
ucl <- mean(ts[S])+t.mult*std.err
ucl
t.test(ts[S],conf.level=0.82)

trap <- vector()
sm <- vector()
std.err <- vector()

for(i in 1:30000){
  s <- sample(1:9327,size=300,replace=T)
  sm[i] <- mean(ts[s])
  std.err[i] <- sd(ts[s])/sqrt(300)
  t.mult <- qt(0.91,df=300-1)
  lcl <- sm[i]-t.mult*std.err[i]
  ucl <- sm[i]+t.mult*std.err[i]
  trap[i] <- ifelse(lcl<=19.75458 & ucl>=19.75458,1,0)
  }

table(trap)
mean(trap)
mean(sm)
sd(sm)
mean(std.err)
```

* a. check to make sure you have 9,327 observations and that the mean is 19.75458 and the median is 10; this will ensure you have read the data set correctly; set a random number seed equal to your UID number.
* b. Draw a simple random sample of 300 observations from this population; calculate the mean of your sample.
* c. Calculate a 82% confidence interval for your sample mean; report on whether your single confidence interval traps the true population parameter value.
* d. Conduct a simulation study with 10,000 datasets and random samples of size N = 300 to document the coverage rate for your confidence interval procedure.

```Rout
> set.seed(3)
> 
> ts <- c(rep(0,110),rep(1,297),rep(2,651),rep(3,562),rep(4,547),
+   rep(5,550),rep(6,625),rep(7,460),rep(8,332),rep(9,324),
+   rep(10,250),rep(11,258),rep(12,303),rep(13,236),rep(14,206),
+   rep(15,192),rep(16,169),rep(17,126),rep(18,131),rep(19,132),
+   rep(20,134),rep(21,113),rep(22,108),rep(23,98),rep(24,107),
+   rep(25,97),rep(26,95),rep(27,84),rep(28,82),rep(29,88),
+   rep(30,83),rep(31,68),rep(32,61),rep(33,70),rep(34,70),
+   rep(35,60),rep(36,79),rep(37,45),rep(38,50),rep(39,35),
+   rep(40,40),rep(41,47),rep(42,43),rep(43,33),rep(44,48),
+   rep(45,43),rep(46,28),rep(47,25),rep(48,37),rep(49,20),
+   rep(50,26),rep(51,24),rep(52,25),rep(53,20),rep(54,33),
+   rep(55,27),rep(56,19),rep(57,20),rep(58,20),rep(59,14),
+   rep(60,29),rep(61,29),rep(62,19),rep(63,17),rep(64,19),
+   rep(65,21),rep(66,15),rep(67,21),rep(68,14),rep(69,8),
+   rep(70,10),rep(71,11),rep(72,17),rep(73,11),rep(74,11),
+   rep(75,12),rep(76,12),rep(77,7),rep(78,12),rep(79,8),
+   rep(80,9),rep(81,15),rep(82,8),rep(83,12),rep(84,12),
+   rep(85,7),rep(86,7),rep(87,11),rep(88,9),rep(89,5),
+   rep(90,4),rep(91,5),rep(92,5),rep(93,4),rep(94,7),
+   rep(95,3),rep(96,14),rep(97,5),rep(98,3),rep(100,3),
+   rep(101,4),rep(102,3),rep(103,3),rep(104,5),rep(105,2),
+   rep(106,8),rep(107,6),rep(108,4),rep(109,5),rep(110,3),
+   rep(111,3),rep(112,5),rep(113,2),rep(114,4),rep(115,2),
+   rep(116,2),rep(117,6),rep(118,5),119,rep(120,3),rep(121,4),
+   rep(123,2),rep(124,2),rep(125,2),127,rep(128,2),rep(129,4),
+   130,131,rep(132,4),rep(133,3),rep(134,2),rep(135,2),
+   rep(136,4),137,rep(138,2),139,140,rep(142,2),143,rep(144,2),
+   rep(146,2),rep(148,4),149,151,rep(152,2),153,rep(154,2),155,
+   rep(156,2),rep(158,3),rep(160,2),rep(161,3),rep(162,2),163,
+   164,165,166,167,rep(168,3),rep(170,2),171,172,173,174,177,
+   178,rep(179,2),182,183,184,187,190,195,200,202,205,209,213,
+   rep(218,2),219,221,225,228,231,233,236,241,243,248,254,255,
+   273,274,277,300,305,313,344)
> 
> mean(ts)
[1] 19.75458
> median(ts)
[1] 10
> S <- sample(1:9327,size=300,replace=T)
> mean(ts[S])
[1] 17.94
> std.err <- sd(ts[S])/sqrt(300)
> std.err
[1] 1.193213
> t.mult <- qt(0.91,df=300-1)
> t.mult
[1] 1.343899
> lcl <- mean(ts[S])-t.mult*std.err
> lcl
[1] 16.33644
> ucl <- mean(ts[S])+t.mult*std.err
> ucl
[1] 19.54356
> t.test(ts[S],conf.level=0.82)

	One Sample t-test

data:  ts[S]
t = 15.035, df = 299, p-value < 2.2e-16
alternative hypothesis: true mean is not equal to 0
82 percent confidence interval:
 16.33644 19.54356
sample estimates:
mean of x 
    17.94 

> 
> trap <- vector()
> sm <- vector()
> std.err <- vector()
> 
> for(i in 1:30000){
+   s <- sample(1:9327,size=300,replace=T)
+   sm[i] <- mean(ts[s])
+   std.err[i] <- sd(ts[s])/sqrt(300)
+   t.mult <- qt(0.91,df=300-1)
+   lcl <- sm[i]-t.mult*std.err[i]
+   ucl <- sm[i]+t.mult*std.err[i]
+   trap[i] <- ifelse(lcl<=19.75458 & ucl>=19.75458,1,0)
+   }
> 
> table(trap)
trap
    0     1 
 5427 24573 
> mean(trap)
[1] 0.8191
> mean(sm)
[1] 19.7508
> sd(sm)
[1] 1.537318
> mean(std.err)
[1] 1.539153
>
```

##### Script #2

```R
# coin 1

h1 <- 12
f1 <- 22
h1/f1

# coin 2

h2 <- 15
f2 <- 31
h2/f2

# build confidence interval

r1 <- rbeta(n=1e5,shape1=1/2+h1,shape2=1/2+f1-h1)
r2 <- rbeta(n=1e5,shape1=1/2+h2,shape2=1/2+f2-h2)
hist(r2-r1)
quantile(r2-r1,c(0.025,0.975))
```

```Rout
> # coin 1
> 
> h1 <- 12
> f1 <- 22
> h1/f1
[1] 0.5454545
> 
> # coin 2
> 
> h2 <- 15
> f2 <- 31
> h2/f2
[1] 0.483871
> 
> # build confidence interval
> 
> r1 <- rbeta(n=1e5,shape1=1/2+h1,shape2=1/2+f1-h1)
> r2 <- rbeta(n=1e5,shape1=1/2+h2,shape2=1/2+f2-h2)
> hist(r2-r1)
> quantile(r2-r1,c(0.025,0.975))
      2.5%      97.5% 
-0.3167316  0.2038734 
>
```

##### Script #3

```R
set.seed(381)

trap <- vector()

for(i in 1:3000){
  x1 <- rbinom(n=1,size=22,p=0.5)
  x2 <- rbinom(n=1,size=31,p=0.5)
  r1 <- rbeta(n=1e5,shape1=1/2+x1,shape2=1/2+22-x1)
  r2 <- rbeta(n=1e5,shape1=1/2+x2,shape2=1/2+31-x2)
  d <- r2-r1
  lcl.d <- quantile(d,0.025)
  ucl.d <- quantile(d,0.975)
  trap[i] <- ifelse(lcl.d<=0 & ucl.d>=0,1,0)
  }

table(trap)
mean(trap)
```

```Rout
> set.seed(381)
> 
> trap <- vector()
> 
> for(i in 1:3000){
+   x1 <- rbinom(n=1,size=22,p=0.5)
+   x2 <- rbinom(n=1,size=31,p=0.5)
+   r1 <- rbeta(n=1e5,shape1=1/2+x1,shape2=1/2+22-x1)
+   r2 <- rbeta(n=1e5,shape1=1/2+x2,shape2=1/2+31-x2)
+   d <- r2-r1
+   lcl.d <- quantile(d,0.025)
+   ucl.d <- quantile(d,0.975)
+   trap[i] <- ifelse(lcl.d<=0 & ucl.d>=0,1,0)
+   }
> 
> table(trap)
trap
   0    1 
 158 2842 
> mean(trap)
[1] 0.9473333
> 
>
```

### Lesson 2 - Thursday 9/10/26

* We begin by considering the NC FY1978 prison releasees.
* The data measure the age of each inmate at the time they were released from prison.
* I will also be providing an example dataset for the NC FY1980 prison releasees (again, age at time of release)
* The data is a limited dv in 2 senses: (1) they are measured in discrete years (integers only); and (2) since the data are based on age at release from prison, there is a lower bound on the age of release (probably around 15 or 16 years old).

#### Script #1

```R
# dataset - NC Department of Corrections FY1978 Releases 
# variable: age (in years) at time of release from prison

age <- c(rep(16,19),rep(17,161),rep(18,492),rep(19,480),rep(20,624),
         rep(21,599),rep(22,580),rep(23,468),rep(24,537),rep(25,443),rep(26,432),
         rep(27,338),rep(28,415),rep(29,292),rep(30,324),rep(31,254),rep(32,234),
         rep(33,179),rep(34,187),rep(35,167),rep(36,177),rep(37,132),rep(38,152),
         rep(39,117),rep(40,119),rep(41,93),rep(42,113),rep(43,102),rep(44,85),
         rep(45,75),rep(46,90),rep(47,72),rep(48,86),rep(49,62),rep(50,78),
         rep(51,61),rep(52,57),rep(53,50),rep(54,44),rep(55,49),rep(56,55),
         rep(57,34),rep(58,34),rep(59,25),rep(60,21),rep(61,18),rep(62,19),
         rep(63,11),rep(64,16),rep(65,7),rep(66,5),rep(67,13),rep(68,5),rep(69,3),
         rep(70,1),rep(71,3),rep(72,5),rep(73,3),rep(74,4),rep(75,2),rep(77,2),rep(78,2))

# population size

n <- length(age)
n

# population central tendency

mean(age)
median(age)

# population distribution

hist(age,xlab="Age (in years) at Time of Release",
         ylab="Number of People",
         main="Age at Release from Prison (1978 NCDOC)")
```

#### Script #2

```R
# let's draw a single sample from the population

set.seed(847)
ss <- sample(1:9327,size=300,replace=T)
yss <- age[ss]
hist(yss)
mean(yss)
median(yss)
mean(yss)-mean(age)
median(yss)-median(age)
```

#### Script #3

```R
# let's draw 3,000 samples from the population

set.seed(704)

meanvec <- vector()
medianvec <- vector()

for(i in 1:3e3){
  rs <- sample(1:9327,size=300,replace=T)
  yrs <- age[rs]
  meanvec[i] <- mean(yrs)
  medianvec[i] <- median(yrs)
  }

par(mfrow=c(1,3))
hist(meanvec)
hist(medianvec)
boxplot(meanvec,medianvec,names=c("Mean","Median"))
sd(meanvec)
sd(medianvec)
```

#### Script #4

```R
# now, we consider a 88% confidence interval for the sample mean
# we will use the t-distribution under the assumption that the
# sampling distribution of the sample means follows a t-distribution
# with N-1 degrees of freedom (in this case, 300-1 = 299 df.

set.seed(872)

ct <- qt(p=0.94,df=300-1)
ct

trap <- vector()

for(i in 1:3e3){
  rs <- sample(1:9327,size=300,replace=T)
  yrs <- age[rs]
  lcl <- mean(yrs)-ct*(sd(yrs)/sqrt(300))
  ucl <- mean(yrs)+ct*(sd(yrs)/sqrt(300))
  trap[i] <- ifelse(lcl<=mean(age) & ucl>=mean(age),1,0)
  }

mean(trap)
```

#### Script #5

```R
# what about an 88% confidence interval for the sample median?

set.seed(873)
library(DescTools)

trap <- vector()

for(i in 1:3e3){
  rs <- sample(1:9327,size=300,replace=T)
  yrs <- age[rs]
  ci <- MedianCI(yrs,conf.level=0.88,method="boot")
  lcl <- ci[2]
  ucl <- ci[3]
  trap[i] <- ifelse(lcl<=median(age) & ucl>=median(age),1,0)
  }

mean(trap)
```

#### Script #6

```R
# using the bootstrap to calculate a confidence interval
# we will calculate a 88% confidence interval for both the
# sample mean and the sample median based on the information
# in a single simple random sample of 300 cases (drawn from
# the sampling frame of 9,327 cases.

set.seed(638)

ss <- sample(1:9327,size=300,replace=T)
yss <- age[ss]
ct <- qt(p=0.94,df=300-1)
ct

# parametric confidence interval based on t-distribution

mean(yss)-ct*(sd(yss)/sqrt(300))
mean(yss)+ct*(sd(yss)/sqrt(300))

# note there is no parametric formula for the 88% confidence
# interval for the sample median.

# bootstrap - percentile method

mnvec <- vector()
mdvec <- vector()

for(i in 1:3e3){
  b <- sample(1:300,size=300,replace=T)
  yb <- yss[b]
  mnvec[i] <- mean(yb)
  mdvec[i] <- median(yb)
  }

quantile(mnvec,c(0.06,0.94))
quantile(mdvec,c(0.06,0.94))
```

#### Script #7

```R
# there is an exact procedure for calculating the
# confidence interval for the sample median (based on
# the binomial distribution)
# in this case, exact means that the procedure is guaranteed
# to cover the true population parameter across repeated
# samples at or above the advertised rate
# we will repeatedly sample from the sampling frame to
# demonstrate this property

set.seed(422)

library(DescTools)

trap <- vector()

for(i in 1:300){
  rs <- sample(1:9327,size=300,replace=T)
  yrs <- age[rs]
  ci <- MedianCI(yrs,conf.level=0.88,method="exact")
  lcl <- ci[2]
  ucl <- ci[3]
  trap[i] <- ifelse(lcl<=median(age) & ucl>=median(age),1,0)
  }

mean(trap)
```

#### NCDOC FY1980 Age at Release Dataset (N = 9,549)

```R
age <- c(rep(15,1),rep(16,20),rep(17,224),rep(18,504),rep(19,472),rep(20,626),
  rep(21,517),rep(22,601),rep(23,516),rep(24,565),rep(25,407),rep(26,495),
  rep(27,302),rep(28,397),rep(29,291),rep(30,298),rep(31,261),rep(32,330),
  rep(33,224),rep(34,231),rep(35,163),rep(36,194),rep(37,157),rep(38,149),
  rep(39,125),rep(40,129),rep(41,116),rep(42,100),rep(43,88),rep(44,105),
  rep(45,88),rep(46,80),rep(47,72),rep(48,60),rep(49,68),rep(50,67),
  rep(51,64),rep(52,50),rep(53,47),rep(54,51),rep(55,47),rep(56,42),
  rep(57,28),rep(58,39),rep(59,12),rep(60,29),rep(61,12),rep(62,13),
  rep(63,8),rep(64,19),rep(65,12),rep(66,9),rep(67,2),rep(68,5),rep(69,3),
  rep(70,6),rep(71,1),rep(73,2),rep(74,2),rep(75,1),rep(77,1),rep(79,1))
```

### Lesson 3 - Thursday 9/17/26

* Topic: review of point estimation and confidence intervals
* Our focus today will be on proportions and the difference between 2 proportions.
* Let's begin by supposing that there is a population of persons released from prison in the United States in any given year.
* Now, let's further suppose that the recidivism rate for people in this population is 67.5% (i.e., the population parameter).
* If we draw simple random samples from this population and estimate the recidivism rate in each sample, we should get estimates that are *close* to the population parameter value.
* Here is an example:

<p align="center">
<img src="/gfiles/fig1.png" width="700px"
alt="figure demonstrating the concept of sampling variation">
</p>

##### Script #1

* estimate a sample proportion when the population proportion, pi, is set to 0.2.
  
```R
set.seed(602)
pi <- 0.2
u <- runif(n=92,min=0,max=1)
y <- ifelse(u>0.2,0,1)
table(y,exclude=NULL)
N <- length(y)
N
1/N*sum(y)
mean(y)
```

* how can we calculate the standard error of this estimate?

```
N <- length(y)
N
p <- mean(y)
p
q <- 1-p
q
std.err <- sqrt(p*q/N)
std.err
```

* How could we obtain a 95% confidence interval for this estimate?
* We *consider* the idea of a sampling distribution of proportions.
* We *assume* that the standardized version of this sampling distribution can be approximated by the standard normal distribution.
* Next, we find the 2.5th and 97.5th percentiles of this normal distribution.

```R
qnorm(p=0.025)
qnorm(p=0.975)
```

* So, the 95% confidence interval for the sample proportion is:

```R
lower.limit <- p-1.96*std.err
lower.limit
upper.limit <- p+1.96*std.err
upper.limit
```

* Does the interval include the true population parameter value of 0.2?
* If so, the confidence interval "trapped" the true population value; if not, it didn't.
* Notice that whether a population parameter value is trapped is a yes or no question.

---
* Interpretation: if this is a valid procedure for calculating a 95% confidence interval, then if we drew many thousands of samples and used this same procedure to calculate the 95% confidence interval for each sample, then 95% of the sample intervals would contain the true population parameter value.

#### Script #2

```R
# standard interval

set.seed(830)

pi <- 0.2

trap <- vector()
pvec <- vector()

for(i in 1:1e4){
  u <- runif(n=92,min=0,max=1)
  y <- ifelse(u>pi,0,1)
  N <- length(y)
  pvec[i] <- mean(y)
  q <- 1-pvec[i]
  std.err <- sqrt(pvec[i]*q/N)
  lower.limit <- pvec[i]-1.96*std.err
  upper.limit <- pvec[i]+1.96*std.err
  trap[i] <- ifelse(lower.limit<=pi & upper.limit>=pi,1,0)
  }

table(trap,exclude=NULL)

# jeffreys prior

set.seed(830)

trap <- vector()
pvec <- vector()

for(i in 1:1e4){
  u <- runif(n=92,min=0,max=1)
  y <- ifelse(u>pi,0,1)
  N <- length(y)
  pvec[i] <- mean(y)
  lower.limit <- qbeta(p=0.025,shape1=1/2+sum(y),shape2=1/2+N-sum(y))
  upper.limit <- qbeta(p=0.975,shape1=1/2+sum(y),shape2=1/2+N-sum(y))
  trap[i] <- ifelse(lower.limit<=pi & upper.limit>=pi,1,0)
  }

table(trap,exclude=NULL)

# clopper-pearson

set.seed(830)

trap <- vector()
pvec <- vector()

for(i in 1:1e4){
  u <- runif(n=92,min=0,max=1)
  y <- ifelse(u>pi,0,1)
  N <- length(y)
  pvec[i] <- mean(y)
  lower.limit <- qbeta(p=0.025,shape1=sum(y),shape2=1+N-sum(y))
  upper.limit <- qbeta(p=0.975,shape1=1+sum(y),shape2=N-sum(y))
  trap[i] <- ifelse(lower.limit<=pi & upper.limit>=pi,1,0)
  }

table(trap,exclude=NULL)

# bootstrap

set.seed(830)

trap <- vector()
pvec <- vector()

for(i in 1:1e4){
  u <- runif(n=92,min=0,max=1)
  y <- ifelse(u>pi,0,1)
  N <- length(y)
  pvec[i] <- mean(y)

  pyb <- vector()

  for(j in 1:3000){
    b <- sample(1:92,size=92,replace=T)
    yb <- y[b]
    pyb[j] <- mean(yb)             
    }

  lower.limit <- quantile(pyb,0.025)
  upper.limit <- quantile(pyb,0.975)
  trap[i] <- ifelse(lower.limit<=pi & upper.limit>=pi,1,0)
  }

table(trap,exclude=NULL)
```

#### Script #3

* test Ho that probability of two coins flipping heads is equal.
* conduct test at the 92% confidence level.
* use Jeffreys prior procedure
  
```R
# coin 1

h1 <- 12
f1 <- 22
h1/f1

# coin 2

h2 <- 15
f2 <- 31
h2/f2

# build confidence interval

r1 <- rbeta(n=1e5,shape1=1/2+h1,shape2=1/2+f1-h1)
r2 <- rbeta(n=1e5,shape1=1/2+h2,shape2=1/2+f2-h2)
hist(r2-r1)
quantile(r2-r1,c(0.04,0.96))
```

#### Script #4

* Let's check on the validity of this procedure under repeated sampling

```R
set.seed(387)

trap <- vector()

for(i in 1:1e4){
  x1 <- rbinom(n=1,size=22,p=0.5)
  x2 <- rbinom(n=1,size=31,p=0.5)
  r1 <- rbeta(n=3e3,shape1=1/2+x1,shape2=1/2+22-x1)
  r2 <- rbeta(n=3e3,shape1=1/2+x2,shape2=1/2+31-x2)
  d <- r2-r1
  lcl.d <- quantile(d,0.04)
  ucl.d <- quantile(d,0.96)
  trap[i] <- ifelse(lcl.d<=0 & ucl.d>=0,1,0)
  }

table(trap)
```

#### Script #5

* We test the hypothesis that the 2024 homicide rate in Washington DC is equal to the 2024 homicide rate in St. Louis MO -- at the 88% confidence level.
* We will use the Jeffreys prior.

```R
set.seed(414)

# st. louis 2024

h1 <- 150
p1 <- 277294
h1/p1*100000

# washington dc 2024

h2 <- 179
p2 <- 702250
h2/p2*100000

# build confidence interval

r1 <- 100000*rbeta(n=1e5,shape1=1/2+h1,shape2=1/2+p1-h1)
r2 <- 100000*rbeta(n=1e5,shape1=1/2+h2,shape2=1/2+p2-h2)
hist(r2-r1)
quantile(r2-r1,c(0.06,0.94))
```

#### Script #6

* Introduction to the [Minneapolis Domestic Violence Experiment](https://www.jstor.org/stable/pdf/2288920.pdf)

```R
# arrest group

na <- 92
ra <- 10

# informal group

ni <- 108+113
ri <- 21+26

# calculate the failure rates

ra/na
ri/ni

# create a contingency table

t <- c(rep("A",92),rep("I",221))
y <- c(rep("no",92-10),rep("yes",10),rep("no",221-47),rep("yes",47))
table(y,t)

pa <- 10/(82+10)
pa
pi <- 47/(174+47)
pi
pi-pa

# we can also do arithmetic on the contingency table

t <- c(rep("A",92),rep("I",221))
y <- c(rep("no",92-10),rep("yes",10),rep("no",221-47),rep("yes",47))
mt <- table(y,t)
mt

c11 <- mt[1,1]
c11
c12 <- mt[1,2]
c12
c21 <- mt[2,1]
c21
c22 <- mt[2,2]
c22

pa <- c21/(c11+c21)
pa
pi <- c22/(c12+c22)
pi
```

### Lesson 4 - Thursday 9/24/26

* We will return to the script we were working on at the end of our last class.
* Let's begin by creating our dataset.

##### Script #1

```R
t <- c(rep("Arrest",92),rep("Informal",221))
y <- c(rep("no",92-10),rep("yes",10),rep("no",221-47),rep("yes",47))
d <- data.frame(t,y)
head(d,n=10)
tail(d,n=10)
mt <- table(y,t,exclude=NULL)
mt
```

##### Script #2

```R
c11 <- mt[1,1]
c11
c12 <- mt[1,2]
c12
c21 <- mt[2,1]
c21
c22 <- mt[2,2]
c22

pa <- c21/(c11+c21)
pa
pi <- c22/(c12+c22)
pi

delta <- pi-pa
delta
```

##### Script #3

```R
rr.ratio <- pi/pa
rr.ratio

odds.ratio <- (pi/(1-pi))/(pa/(1-pa))
odds.ratio

yulesq <- (odds.ratio-1)/(odds.ratio+1)
yulesq
```

##### Script #4

```R
d$yn <- rep(NA,313)
d$yn[d$y=="yes"] <- 1
d$yn[d$y=="no"] <- 0
table(d$yn,d$y,exclude=NULL)
```

##### Script #5

```R
# linear probability model

lpm <- lm(yn~1+as.factor(t),data=d)
summary(lpm)

ahat <- unname(coef(lpm)[1])
bhat <- unname(coef(lpm)[2])
yhat.informal.lpm <- ahat+bhat
yhat.informal.lpm
yhat.arrest.lpm <- ahat
yhat.arrest.lpm
delta.lpm <- yhat.informal.lpm-yhat.arrest.lpm
delta.lpm
```

##### Script #6

```R
# probit regression model

probit <- glm(yn~1+as.factor(t),data=d,family=binomial(link="probit"))
summary(probit)

ahat <- unname(coef(probit)[1])
bhat <- unname(coef(probit)[2])
yhat.informal.probit <- pnorm(ahat+bhat)
yhat.informal.probit
yhat.arrest.probit <- pnorm(ahat)
yhat.arrest.probit
delta.probit <- yhat.informal.probit-yhat.arrest.probit
delta.probit
```

##### Script #7

```R
# logistic regression model

logistic <- glm(yn~1+as.factor(t),data=d,family=binomial(link="logit"))
summary(logistic)

ahat <- unname(coef(logistic)[1])
bhat <- unname(coef(logistic)[2])
yhat.informal.logistic <- exp(ahat+bhat)/(1+exp(ahat+bhat))
yhat.informal.logistic
yhat.arrest.logistic <- exp(ahat)/(1+exp(ahat))
yhat.arrest.logistic
delta.logistic <- yhat.informal.logistic-yhat.arrest.logistic
delta.logistic
```

##### Script #8

```R
# association statistics

# average treatment effect (ATE)

delta.logistic <- yhat.informal.logistic-yhat.arrest.logistic
delta.logistic

# relative risk ratio (rr)

rr.logistic <- yhat.informal.logistic/yhat.arrest.logistic
rr.logistic

# odds ratio

exp(bhat)
or.num <- yhat.informal.logistic/(1-yhat.informal.logistic)
or.den <- yhat.arrest.logistic/(1-yhat.arrest.logistic)
or <- or.num/or.den
or

# Yules Q

yulesq <- (or-1)/(or+1)
yulesq
```

##### Script #9 (start a new R session for this)

```R
# statistical inference for the average treatment effect

# 92% confidence interval based on normal approximation to the binomial
# this is also called the Wald confidence interval

t <- c(rep("Arrest",92),rep("Informal",221))
y <- c(rep("no",92-10),rep("yes",10),rep("no",221-47),rep("yes",47))
d <- data.frame(t,y)
head(d,n=10)
tail(d,n=10)
mt <- table(y,t,exclude=NULL)
mt

c11 <- mt[1,1]
c11
c12 <- mt[1,2]
c12
c21 <- mt[2,1]
c21
c22 <- mt[2,2]
c22

pa <- c21/(c11+c21)
pa
pi <- c22/(c12+c22)
pi

delta <- pi-pa
delta

na <- mt[1,1]+mt[2,1]
na
ni <- mt[1,2]+mt[2,2]
ni

critical.z <- qnorm(p=0.96,mean=0,sd=1)
critical.z

se.delta.pt1 <- pi*(1-pi)/ni
se.delta.pt2 <- pa*(1-pa)/na
se.delta <- sqrt(se.delta.pt1+se.delta.pt2)
se.delta

lcl92 <- delta-critical.z*se.delta
lcl92
ucl92 <- delta+critical.z*se.delta
ucl92
```

##### Script #10

```R
# statistical inference for the average treatment effect
# using the linear probability model

d$yn <- rep(NA,313)
d$yn[d$y=="yes"] <- 1
d$yn[d$y=="no"] <- 0
table(d$yn,d$y,exclude=NULL)

lpm <- lm(yn~1+as.factor(t),data=d)
summary(lpm)

ahat <- unname(coef(lpm)[1])
bhat <- unname(coef(lpm)[2])
yhat.informal.lpm <- ahat+bhat
yhat.informal.lpm
yhat.arrest.lpm <- ahat
yhat.arrest.lpm
delta.lpm <- yhat.informal.lpm-yhat.arrest.lpm
delta.lpm

delta.lpm <- bhat
delta.lpm

vcov(lpm)
se.delta <- sqrt(vcov(lpm)[2,2])
se.delta

critical.z <- qnorm(p=0.96,mean=0,sd=1)
critical.z

lcl92 <- delta.lpm-critical.z*se.delta
lcl92
ucl92 <- delta.lpm+critical.z*se.delta
ucl92
```

##### Script #11

```R
# statistical inference for the average treatment effect
# using the bootstrap

set.seed(831)


delta.vec <- vector()

for(i in 1:1e4){
  b <- sample(1:313,size=313,replace=T)
  yb <- d$yn[b]
  tb <- d$t[b]
  bf <- data.frame(yb,tb)
  yi <- mean(bf$yb[bf$tb=="Informal"])
  ya <- mean(bf$yb[bf$tb=="Arrest"])
  delta.vec[i] <- yi-ya
  }

quantile(delta.vec,0.04)
quantile(delta.vec,0.96)
mean(delta.vec)
sd(delta.vec)
```

### Lesson 5 - Thursday 10/1/26

* Let's consider the practice dataset (using treatment delivered as the independent variable, rather than treatment assigned).
* The *t* variable represents the treatment as it was actually delivered (as opposed to the treatment as it was randomly assigned).

#### Script #1

```R
t <- c(rep("Arrest",63),rep("Informal",1),rep("Arrest",28),
  rep("Arrest",18),rep("Informal",45),rep("Informal",4),
  rep("Informal",39),rep("Informal",2),rep("Arrest",22),
  rep("Informal",2),rep("Informal",40),rep("Arrest",4),
  rep("Informal",3),rep("Informal",42))
 
y <- c(rep("yes",7),rep("no",56),"no",rep("yes",3),rep("no",25),
     rep("yes",3),rep("no",15),rep("yes",7),rep("no",38),
     rep("yes",2),rep("no",2),rep("yes",8),rep("no",31),"yes","no",
      rep("yes",4),rep("no",18),"yes",rep("no",1),rep("yes",9),
      rep("no",31),"yes",rep("no",3),rep("no",3),rep("yes",11),
      rep("no",31))
 
d <- data.frame(t,y)
mt <- table(d$y,d$t)
mt

d$yn <- rep(NA,313)
d$yn[d$y=="yes"] <- 1
d$yn[d$y=="no"] <- 0
table(d$yn,d$y,exclude=NULL)

# logistic regression model

logistic <- glm(yn~1+as.factor(t),data=d,family=binomial(link="logit"))
summary(logistic)
ahat <- unname(coef(logistic)[1])
bhat <- unname(coef(logistic)[2])
yhat.informal.logistic <- exp(ahat+bhat)/(1+exp(ahat+bhat))
yhat.informal.logistic
yhat.arrest.logistic <- exp(ahat)/(1+exp(ahat))
yhat.arrest.logistic

# association statistics
# average treatment effect (ATE) or classical treatment effect (CTE)

delta.logistic <- yhat.informal.logistic-yhat.arrest.logistic
delta.logistic

# relative risk ratio (rr)

rr.logistic <- yhat.informal.logistic/yhat.arrest.logistic
rr.logistic

# odds ratio

exp(bhat)
or.num <- yhat.informal.logistic/(1-yhat.informal.logistic)
or.den <- yhat.arrest.logistic/(1-yhat.arrest.logistic)
or <- or.num/or.den
or

# Yules Q

yulesq <- (or-1)/(or+1)
yulesq
```

#### Script #2

* Note that what we've done above is calculate point estimates of the conditional failure probabilities (conditional on whether the suspect was actually arrested or not).
* So far, we don't have a measure of uncertainty for any of these point estimates.
* We can address this by calculating a confidence interval for each statistic.
* We will use a 89% confidence interval for this exercise.

```R
# statistical inference for the average treatment effect
# using the bootstrap

set.seed(903)


delta.boot <- vector()
rr.boot <- vector()
or.boot <- vector()
yulesq.boot <- vector()

for(i in 1:1e4){
  b <- sample(1:313,size=313,replace=T)
  yb <- d$yn[b]
  tb <- d$t[b]
  logistic.boot <- glm(yb~1+as.factor(tb),family=binomial(link="logit"))
  ahat.boot <- unname(coef(logistic.boot)[1])
  bhat.boot <- unname(coef(logistic.boot)[2])
  yhat.informal.logistic.boot <- exp(ahat.boot+bhat.boot)/(1+exp(ahat.boot+bhat.boot))
  yhat.arrest.logistic.boot <- exp(ahat.boot)/(1+exp(ahat.boot))
  delta.boot[i] <- yhat.informal.logistic.boot-yhat.arrest.logistic.boot
  rr.boot[i] <- yhat.informal.logistic.boot/yhat.arrest.logistic.boot
  or.boot.num <- yhat.informal.logistic.boot/(1-yhat.informal.logistic.boot)
  or.boot.den <- yhat.arrest.logistic.boot/(1-yhat.arrest.logistic.boot)
  or.boot[i] <- or.boot.num/or.boot.den
  yulesq.boot[i] <- (or.boot[i]-1)/(or.boot[i]+1)
  }

quantile(delta.boot,c(0.055,1-0.055))
quantile(rr.boot,c(0.055,1-0.055))
quantile(or.boot,c(0.055,1-0.055))
quantile(yulesq.boot,c(0.055,1-0.055))
```

#### Script #3

* A problem with the bootstrap in these settings is that the distribution of bootstrap estimates can be quite skewed.
* We are now going to program another procedure that will allow us to address this problem.
* The process we will use is called the *bias-corrected, accelerated* bootstrap.

```
# statistical inference for the average treatment effect
# using the bootstrap based on the boot() library

set.seed(903)
library(boot)

id <- seq(from=1,to=313,by=1)
t <- d$t
yn <- d$yn
id.y <- data.frame(id,t,yn)

tboot <- function(data,i){
  b <- data[i,]
  logistic.boot <- glm(yn~1+as.factor(t),data=b,family=binomial(link="logit"))
  ahat.boot <- unname(coef(logistic.boot)[1])
  bhat.boot <- unname(coef(logistic.boot)[2])
  yhat.informal.logistic.boot <- exp(ahat.boot+bhat.boot)/(1+exp(ahat.boot+bhat.boot))
  yhat.arrest.logistic.boot <- exp(ahat.boot)/(1+exp(ahat.boot))
  delta.boot <- yhat.informal.logistic.boot-yhat.arrest.logistic.boot
  rr.boot <- yhat.informal.logistic.boot/yhat.arrest.logistic.boot
  or.boot.num <- yhat.informal.logistic.boot/(1-yhat.informal.logistic.boot)
  or.boot.den <- yhat.arrest.logistic.boot/(1-yhat.arrest.logistic.boot)
  or.boot <- or.boot.num/or.boot.den
  yulesq.boot <- (or.boot-1)/(or.boot+1)
  return(c(delta.boot,rr.boot,or.boot,yulesq.boot))
}

pdist <- boot(data=id.y,statistic=tboot,R=1e4)
par(mfrow=c(2,2))
hist(pdist$t[,1])
hist(pdist$t[,2])
hist(pdist$t[,3])
hist(pdist$t[,4])

boot.ci(pdist,conf=0.89,type="bca",index=1)
boot.ci(pdist,conf=0.89,type="bca",index=2)
boot.ci(pdist,conf=0.89,type="bca",index=3)
boot.ci(pdist,conf=0.89,type="bca",index=4)
```

#### Script #4

* Here is a new version of the dataset.

```R
id <- 1:313

ta <- c(rep(1,63),rep(1,1),rep(1,28),rep(2,18),rep(2,45),
        rep(2,4),rep(2,39),rep(2,2),rep(3,22),rep(3,2),
        rep(3,40),rep(3,4),rep(3,3),rep(3,42))
 
td <- c(rep(1,63),rep(3,1),rep(1,28),rep(1,18),rep(2,45),
        rep(3,4),rep(2,39),rep(3,2),rep(1,22),rep(2,2),
        rep(3,40),rep(1,4),rep(2,3),rep(3,42))
 
aggcirc <- c(rep(1,63),rep(1,1),rep(0,28),rep(1,18),rep(1,45),
             rep(1,4),rep(0,39),rep(0,2),rep(1,22),rep(1,2),
             rep(1,40),rep(0,4),rep(0,3),rep(0,42))
 
y <- c(rep(1,7),rep(0,56),rep(0,1),rep(1,3),rep(0,25),rep(1,3),
       rep(0,15),rep(1,7),rep(0,38),rep(1,2),rep(0,2),rep(1,8),
       rep(0,31),rep(1,1),rep(0,1),rep(1,4),rep(0,18),rep(1,1),
       rep(0,1),rep(1,9),rep(0,31),rep(1,1),rep(0,3),rep(0,3),
       rep(1,11),rep(0,31))
 
df <- data.frame(id,ta,td,aggcirc,y)
head(df)
tail(df)
table(y,ta)
```

#### Script #5

* Now, let's consider what is involved in decomposing the two informal groups.
* So, we have 3 groups: (1) arrest; (2) advice; and (3) separate
* ta = treatment as assigned and td = treatment as delivered
* the y's are now coded as 0's (successes) and 1's (failures)
* We are now being asked to estimate the failure rates for each group and the confidence intervals for the 3 possible comparisons.
* The 3 comparisons are: (1) arrest vs. advice; (2) arrest vs. separate; and (3) advice vs. separate.
* aggcirc = 1 if there are aggravating circumstances and 0 if not (see [Berk and Sherman (1988)](https://www.jstor.org/stable/pdf/2288920.pdf) for details).
* We can use logistic regression to do this.
* First, we need to do a global likelihood ratio test; we will conduct our test at the 90% confidence level.

```R
critical.value <- qchisq(p=0.9,df=2)
Mr <- glm(y~1,data=df,family=binomial(link="logit"))
summary(Mr)
logLik(Mr)
Mf <- glm(y~1+as.factor(ta),data=df,family=binomial(link="logit"))
summary(Mf)
logLik(Mf)
test.statistic <- 2*abs(logLik(Mf)-logLik(Mr))
test.statistic
```

* Once we have completed this test, we now turn to the task of estimating the confidence intervals.
* We will focus on the difference statistics here.
* First, we get the point estimates:

```R
# use logistic regression coefficients to calculate logits

logit.arrest <- unname(coef(Mf)[1])
logit.arrest
logit.advice <- unname(coef(Mf)[1])+unname(coef(Mf)[2])
logit.advice
logit.separate <- unname(coef(Mf)[1])+unname(coef(Mf)[3])
logit.separate

# use logits to calculate conditional failure rates

pfail.arrest <- exp(logit.arrest)/(1+exp(logit.arrest))
pfail.arrest
pfail.advice <- exp(logit.advice)/(1+exp(logit.advice))
pfail.advice
pfail.separate <- exp(logit.separate)/(1+exp(logit.separate))
pfail.separate

# point estimates of the difference statistics

pfail.advice-pfail.arrest
pfail.separate-pfail.arrest
pfail.separate-pfail.advice
```

* Now that we have the point estimates, we are ready to calculate our confidence intervals:

```R
set.seed(387)
library(boot)

tboot <- function(data,i){
  b <- data[i,]
  logistic.boot <- glm(y~1+as.factor(ta),data=b,family=binomial(link="logit"))
  int.b <- unname(coef(logistic.boot)[1])
  adv.b <- unname(coef(logistic.boot)[2])
  sep.b <- unname(coef(logistic.boot)[3])
  logit.arr.b <- int.b
  logit.adv.b <- int.b+adv.b
  logit.sep.b <- int.b+sep.b
  yhat.arr.b <- exp(logit.arr.b)/(1+exp(logit.arr.b))
  yhat.adv.b <- exp(logit.adv.b)/(1+exp(logit.adv.b))
  yhat.sep.b <- exp(logit.sep.b)/(1+exp(logit.sep.b))
  delta.adv.arr.b <- yhat.adv.b-yhat.arr.b
  delta.sep.arr.b <- yhat.sep.b-yhat.arr.b
  delta.sep.adv.b <- yhat.sep.b-yhat.adv.b
  return(c(delta.adv.arr.b,delta.sep.arr.b,delta.sep.adv.b))
}

pdist <- boot(data=df,statistic=tboot,R=1e4)
boxplot(pdist$t[,1],pdist$t[,2],pdist$t[,3])

boot.ci(pdist,conf=0.9,type="bca",index=1)
boot.ci(pdist,conf=0.9,type="bca",index=2)
boot.ci(pdist,conf=0.9,type="bca",index=3)
```

#### Supplementary Material on Dummy Variable Coding

```R
id <- 1:313

ta <- c(rep(1,63),rep(1,1),rep(1,28),rep(2,18),rep(2,45),
        rep(2,4),rep(2,39),rep(2,2),rep(3,22),rep(3,2),
        rep(3,40),rep(3,4),rep(3,3),rep(3,42))
 
td <- c(rep(1,63),rep(3,1),rep(1,28),rep(1,18),rep(2,45),
        rep(3,4),rep(2,39),rep(3,2),rep(1,22),rep(2,2),
        rep(3,40),rep(1,4),rep(2,3),rep(3,42))
 
aggcirc <- c(rep(1,63),rep(1,1),rep(0,28),rep(1,18),rep(1,45),
             rep(1,4),rep(0,39),rep(0,2),rep(1,22),rep(1,2),
             rep(1,40),rep(0,4),rep(0,3),rep(0,42))
 
y <- c(rep(1,7),rep(0,56),rep(0,1),rep(1,3),rep(0,25),rep(1,3),
       rep(0,15),rep(1,7),rep(0,38),rep(1,2),rep(0,2),rep(1,8),
       rep(0,31),rep(1,1),rep(0,1),rep(1,4),rep(0,18),rep(1,1),
       rep(0,1),rep(1,9),rep(0,31),rep(1,1),rep(0,3),rep(0,3),
       rep(1,11),rep(0,31))
 
df <- data.frame(id,ta,td,aggcirc,y)
head(df)
tail(df)
table(y,ta)

df$ta.arr <- rep(NA,313)
df$ta.adv <- rep(NA,313)
df$ta.sep <- rep(NA,313)

df$ta.arr[df$ta==1] <- 1
df$ta.arr[df$ta==2] <- 0
df$ta.arr[df$ta==3] <- 0

df$ta.adv[df$ta==1] <- 0
df$ta.adv[df$ta==2] <- 1
df$ta.adv[df$ta==3] <- 0

df$ta.sep[df$ta==1] <- 0
df$ta.sep[df$ta==2] <- 0
df$ta.sep[df$ta==3] <- 1

head(df)
tail(df)

# using as.factor() coding

Mf.ver1 <- glm(y~1+as.factor(ta),data=df,family=binomial(link="logit"))
summary(Mf.ver1)

# using dummy coding

Mf.ver2 <- glm(y~1+ta.adv+ta.sep,data=df,family=binomial(link="logit"))
summary(Mf.ver2)
```

### Lesson 6 - Thursday 10/8/26

* Let's begin by reading in the Minneapolis dataset again:

#### Script #1

```R
id <- 1:313

ta <- c(rep(1,63),rep(1,1),rep(1,28),rep(2,18),rep(2,45),
        rep(2,4),rep(2,39),rep(2,2),rep(3,22),rep(3,2),
        rep(3,40),rep(3,4),rep(3,3),rep(3,42))
 
td <- c(rep(1,63),rep(3,1),rep(1,28),rep(1,18),rep(2,45),
        rep(3,4),rep(2,39),rep(3,2),rep(1,22),rep(2,2),
        rep(3,40),rep(1,4),rep(2,3),rep(3,42))
 
aggcirc <- c(rep(1,63),rep(1,1),rep(0,28),rep(1,18),rep(1,45),
             rep(1,4),rep(0,39),rep(0,2),rep(1,22),rep(1,2),
             rep(1,40),rep(0,4),rep(0,3),rep(0,42))
 
y <- c(rep(1,7),rep(0,56),rep(0,1),rep(1,3),rep(0,25),rep(1,3),
       rep(0,15),rep(1,7),rep(0,38),rep(1,2),rep(0,2),rep(1,8),
       rep(0,31),rep(1,1),rep(0,1),rep(1,4),rep(0,18),rep(1,1),
       rep(0,1),rep(1,9),rep(0,31),rep(1,1),rep(0,3),rep(0,3),
       rep(1,11),rep(0,31))
 
df <- data.frame(id,ta,td,aggcirc,y)
head(df)
tail(df)
table(y,ta)
```

* Next, let's create 2 dummy variables to represent the 3 treatment-as-assigned groups.
* Then, we estimate our logistic regression model:

#### Script #2

```R
df$ta.arr <- rep(NA,313)
df$ta.adv <- rep(NA,313)
df$ta.sep <- rep(NA,313)

df$ta.arr[df$ta==1] <- 1
df$ta.arr[df$ta==2] <- 0
df$ta.arr[df$ta==3] <- 0

df$ta.adv[df$ta==1] <- 0
df$ta.adv[df$ta==2] <- 1
df$ta.adv[df$ta==3] <- 0

df$ta.sep[df$ta==1] <- 0
df$ta.sep[df$ta==2] <- 0
df$ta.sep[df$ta==3] <- 1

# using dummy coding

Mf <- glm(y~1+ta.adv+ta.sep,data=df,family=binomial(link="logit"))
summary(Mf)
logLik(Mf)

Mr <- glm(y~1,data=df,family=binomial(link="logit"))
summary(Mr)
logLik(Mr)

# calculate likelihood ratio test

ts <- 2*abs(logLik(Mf)-logLik(Mr))
attributes(ts) <- NULL
ts
cv <- qchisq(p=0.88,df=3-1)
cv
ifelse(ts>cv,"reject","fail to reject")
```

* Next, we calculate our point estimates of p(fail|treatment as assigned)

#### Script #3

```R
# use logistic regression coefficients to calculate logits

logit.arrest <- unname(coef(Mf)[1])
logit.arrest
logit.advice <- unname(coef(Mf)[1])+unname(coef(Mf)[2])
logit.advice
logit.separate <- unname(coef(Mf)[1])+unname(coef(Mf)[3])
logit.separate

# use logits to calculate conditional failure rates

pfail.arrest <- exp(logit.arrest)/(1+exp(logit.arrest))
pfail.arrest
pfail.advice <- exp(logit.advice)/(1+exp(logit.advice))
pfail.advice
pfail.separate <- exp(logit.separate)/(1+exp(logit.separate))
pfail.separate

# point estimates of the difference statistics

pfail.advice-pfail.arrest
pfail.separate-pfail.arrest
pfail.separate-pfail.advice
```

* We calculate the likelihood ratio test using the 88% confidence level.
* And, we use the bootstrap to calculate the 88% confidence intervals around each of the 3 difference statistics.

#### Script #4

```R
set.seed(403)
library(boot)

tboot <- function(data,i){
  b <- data[i,]
  Mb <- glm(y~1+ta.adv+ta.sep,data=b,family=binomial(link="logit"))
  int.b <- unname(coef(Mb)[1])
  adv.b <- unname(coef(Mb)[2])
  sep.b <- unname(coef(Mb)[3])
  logit.arr.b <- int.b
  logit.adv.b <- int.b+adv.b
  logit.sep.b <- int.b+sep.b
  yhat.arr.b <- exp(logit.arr.b)/(1+exp(logit.arr.b))
  yhat.adv.b <- exp(logit.adv.b)/(1+exp(logit.adv.b))
  yhat.sep.b <- exp(logit.sep.b)/(1+exp(logit.sep.b))
  delta.adv.arr.b <- yhat.adv.b-yhat.arr.b
  delta.sep.arr.b <- yhat.sep.b-yhat.arr.b
  delta.sep.adv.b <- yhat.sep.b-yhat.adv.b
  return(c(delta.adv.arr.b,delta.sep.arr.b,delta.sep.adv.b))
}

pdist <- boot(data=df,statistic=tboot,R=1e4)
boot.ci(pdist,conf=0.88,type="bca",index=1)
boot.ci(pdist,conf=0.88,type="bca",index=2)
boot.ci(pdist,conf=0.88,type="bca",index=3)
```

* Now, we consider another approach discussed in detail in [Gary King's paper](https://www.jstor.org/stable/2669316).
  
#### Script #5

```R
B <- coef(Mf)
B
V <- vcov(Mf)
V

# simulate coefficients based on the model

library(MASS)
sb <- mvrnorm(n=1e4,mu=B,Sigma=V)

# estimated failure rate distribution for arrest group

logit.arr <- as.numeric(B[1]+B[2]*0+B[3]*0)
logit.arr
exp(logit.arr)/(1+exp(logit.arr))
sim.logit.arr <- sb[,1]+sb[,2]*0+sb[,3]*0
p.sim.arr <- exp(sim.logit.arr)/(1+exp(sim.logit.arr))

# estimated failure rate distribution for advice group

logit.adv <- as.numeric(B[1]+B[2]*1+B[3]*0)
logit.adv
exp(logit.adv)/(1+exp(logit.adv))
sim.logit.adv <- sb[,1]+sb[,2]*1+sb[,3]*0
p.sim.adv <- exp(sim.logit.adv)/(1+exp(sim.logit.adv))

# estimated failure rate distribution for separate group

logit.sep <- as.numeric(B[1]+B[2]*0+B[3]*1)
logit.sep
exp(logit.sep)/(1+exp(logit.sep))
sim.logit.sep <- sb[,1]+sb[,2]*0+sb[,3]*1
p.sim.sep <- exp(sim.logit.sep)/(1+exp(sim.logit.sep))

# now lets look at the confidence intervals for each of
# the estimated difference statistics

quantile(p.sim.adv-p.sim.arr,c(0.06,0.94))
quantile(p.sim.sep-p.sim.arr,c(0.06,0.94))
quantile(p.sim.sep-p.sim.adv,c(0.06,0.94))
```

* Now, we will complicate the model by adding the control variable for aggravating circumstances to the specification.
* Let's begin by starting a new R session and reading in the dataset again.
* We will use a 82% confidence level for our likelihood ratio test.

#### Script #6

```R
id <- 1:313

ta <- c(rep(1,63),rep(1,1),rep(1,28),rep(2,18),rep(2,45),
        rep(2,4),rep(2,39),rep(2,2),rep(3,22),rep(3,2),
        rep(3,40),rep(3,4),rep(3,3),rep(3,42))
 
td <- c(rep(1,63),rep(3,1),rep(1,28),rep(1,18),rep(2,45),
        rep(3,4),rep(2,39),rep(3,2),rep(1,22),rep(2,2),
        rep(3,40),rep(1,4),rep(2,3),rep(3,42))
 
aggcirc <- c(rep(1,63),rep(1,1),rep(0,28),rep(1,18),rep(1,45),
             rep(1,4),rep(0,39),rep(0,2),rep(1,22),rep(1,2),
             rep(1,40),rep(0,4),rep(0,3),rep(0,42))
 
y <- c(rep(1,7),rep(0,56),rep(0,1),rep(1,3),rep(0,25),rep(1,3),
       rep(0,15),rep(1,7),rep(0,38),rep(1,2),rep(0,2),rep(1,8),
       rep(0,31),rep(1,1),rep(0,1),rep(1,4),rep(0,18),rep(1,1),
       rep(0,1),rep(1,9),rep(0,31),rep(1,1),rep(0,3),rep(0,3),
       rep(1,11),rep(0,31))
 
df <- data.frame(id,ta,td,aggcirc,y)
head(df)
tail(df)

df$ta.arr <- rep(NA,313)
df$ta.adv <- rep(NA,313)
df$ta.sep <- rep(NA,313)

df$ta.arr[df$ta==1] <- 1
df$ta.arr[df$ta==2] <- 0
df$ta.arr[df$ta==3] <- 0

df$ta.adv[df$ta==1] <- 0
df$ta.adv[df$ta==2] <- 1
df$ta.adv[df$ta==3] <- 0

df$ta.sep[df$ta==1] <- 0
df$ta.sep[df$ta==2] <- 0
df$ta.sep[df$ta==3] <- 1

table(y,ta,aggcirc)

# full model

Mf <- glm(y~1+ta.adv+ta.sep+aggcirc,data=df,family=binomial(link="logit"))
summary(Mf)
logLik(Mf)

# reduced model

Mr <- glm(y~1,data=df,family=binomial(link="logit"))
summary(Mr)
logLik(Mr)

# calculate likelihood ratio test

ts <- 2*abs(logLik(Mf)-logLik(Mr))
attributes(ts) <- NULL
ts
cv <- qchisq(p=0.82,df=4-1)
cv
ifelse(ts>cv,"reject","fail to reject")
```

* With these results in hand, we can now calculate the estimated confidence intervals for our same difference statistics.
* The difference between these results and our previous results is that these confidence intervals will take into consideration that we've held aggravating circumstances constant (for this example, we will hold aggcirc constant at the zero level).
  
#### Script #7

```R
B <- coef(Mf)
B
V <- vcov(Mf)
V

# simulate coefficients based on the model

library(MASS)
sb <- mvrnorm(n=1e4,mu=B,Sigma=V)

# estimated failure rate distribution for arrest group

logit.arr <- as.numeric(B[1]+B[2]*0+B[3]*0+B[4]*0)
logit.arr
exp(logit.arr)/(1+exp(logit.arr))
sim.logit.arr <- sb[,1]+sb[,2]*0+sb[,3]*0+sb[,4]*0
p.sim.arr <- exp(sim.logit.arr)/(1+exp(sim.logit.arr))

# estimated failure rate distribution for advice group

logit.adv <- as.numeric(B[1]+B[2]*1+B[3]*0+B[4]*0)
logit.adv
exp(logit.adv)/(1+exp(logit.adv))
sim.logit.adv <- sb[,1]+sb[,2]*1+sb[,3]*0+sb[,4]*0
p.sim.adv <- exp(sim.logit.adv)/(1+exp(sim.logit.adv))

# estimated failure rate distribution for separate group

logit.sep <- as.numeric(B[1]+B[2]*0+B[3]*1+B[4]*0)
logit.sep
exp(logit.sep)/(1+exp(logit.sep))
sim.logit.sep <- sb[,1]+sb[,2]*0+sb[,3]*1+sb[,4]*0
p.sim.sep <- exp(sim.logit.sep)/(1+exp(sim.logit.sep))

# now lets look at the confidence intervals for each of
# the estimated difference statistics

quantile(p.sim.adv-p.sim.arr,c(0.09,0.91))
quantile(p.sim.sep-p.sim.arr,c(0.09,0.91))
quantile(p.sim.sep-p.sim.adv,c(0.09,0.91))
```

* Then, we could do the same set of calculations setting aggcirc equal to 1.

```R
B <- coef(Mf)
B
V <- vcov(Mf)
V

# simulate coefficients based on the model

library(MASS)
sb <- mvrnorm(n=1e4,mu=B,Sigma=V)

# estimated failure rate distribution for arrest group

logit.arr <- as.numeric(B[1]+B[2]*0+B[3]*0+B[4]*1)
logit.arr
exp(logit.arr)/(1+exp(logit.arr))
sim.logit.arr <- sb[,1]+sb[,2]*0+sb[,3]*0+sb[,4]*1
p.sim.arr <- exp(sim.logit.arr)/(1+exp(sim.logit.arr))

# estimated failure rate distribution for advice group

logit.adv <- as.numeric(B[1]+B[2]*1+B[3]*0+B[4]*1)
logit.adv
exp(logit.adv)/(1+exp(logit.adv))
sim.logit.adv <- sb[,1]+sb[,2]*1+sb[,3]*0+sb[,4]*1
p.sim.adv <- exp(sim.logit.adv)/(1+exp(sim.logit.adv))

# estimated failure rate distribution for separate group

logit.sep <- as.numeric(B[1]+B[2]*0+B[3]*1+B[4]*1)
logit.sep
exp(logit.sep)/(1+exp(logit.sep))
sim.logit.sep <- sb[,1]+sb[,2]*0+sb[,3]*1+sb[,4]*1
p.sim.sep <- exp(sim.logit.sep)/(1+exp(sim.logit.sep))

# now lets look at the confidence intervals for each of
# the estimated difference statistics

quantile(p.sim.adv-p.sim.arr,c(0.09,0.91))
quantile(p.sim.sep-p.sim.arr,c(0.09,0.91))
quantile(p.sim.sep-p.sim.adv,c(0.09,0.91))
```

---

#### Practice Questions For Mid-Term Exam

1. The dataset below reports the time served in prison (in months) at the time of release among people who left prison in NC in 1980. This dataset is a population.

```R
set.seed(821)

ts80 <- c(rep(0,102),rep(1,298),rep(2,596),rep(3,641),rep(4,784),rep(5,700),
  rep(6,637),rep(7,402),rep(8,357),rep(9,293),rep(10,259),rep(11,218),rep(12,297),
  rep(13,187),rep(14,191),rep(15,175),rep(16,142),rep(17,150),rep(18,130),
  rep(19,116),rep(20,133),rep(21,112),rep(22,99),rep(23,103),rep(24,102),
  rep(25,97),rep(26,78),rep(27,81),rep(28,76),rep(29,93),rep(30,88),rep(31,82),
  rep(32,74),rep(33,71),rep(34,59),rep(35,67),rep(36,79),rep(37,58),rep(38,50),
  rep(39,40),rep(40,50),rep(41,42),rep(42,37),rep(43,37),rep(44,43),rep(45,33),
  rep(46,40),rep(47,40),rep(48,38),rep(49,26),rep(50,25),rep(51,36),rep(52,24),
  rep(53,31),rep(54,31),rep(55,26),rep(56,23),rep(57,30),rep(58,28),rep(59,17),
  rep(60,19),rep(61,33),rep(62,18),rep(63,15),rep(64,16),rep(65,15),rep(66,12),
  rep(67,10),rep(68,22),rep(69,11),rep(70,10),rep(71,24),rep(72,17),rep(73,13),
  rep(74,14),rep(75,12),rep(76,6),rep(77,11),rep(78,10),rep(79,12),rep(80,10),
  rep(81,15),rep(82,10),rep(83,10),rep(84,7),rep(85,4),rep(86,3),rep(87,6),
  rep(88,7),rep(89,5),rep(90,10),rep(91,7),rep(92,5),rep(93,4),rep(94,2),rep(95,3),
  rep(96,9),rep(97,4),rep(98,7),99,100,rep(101,4),102,rep(103,4),
  rep(104,4),105,rep(107,5),rep(108,8),rep(109,3),rep(110,3),
  rep(111,2),rep(112,7),113,rep(114,3),115,rep(116,8),rep(118,3),119,
  rep(120,2),rep(121,4),122,rep(123,2),rep(124,4),125,126,127,127,
  rep(128,2),129,130,130,rep(132,3),133,134,136,140,rep(141,3),143,144,145,
  146,147,148,rep(149,2),150,152,153,153,156,156,157,158,158,159,166,167,168,
  170,170,172,175,176,rep(177,4),180,182,182,183,183,191,194,197,207,216,225,
  226,241,253,256,264,266,267,268,271,273,287,324,354)
```

* calculate the population size and the population mean and median time served
* draw a simple random sample of size N = 300 from this population
* calculate the sample mean and the sample median
* estimate a 85% confidence interval for each sample statistic
* for each confidence interval address whether the true population parameter value was trapped
* for either the mean or the median, design and implement a simulation study to evaluate the rate at which your confidence interval procedure traps the true population parameter value. 
* what do you conclude about the coverage rate of your confidence interval procedure (the mean or the median)
* design and implement a procedure for using your sample data to test the hypothesis that the mean and median are equal to each other in the population (conduct your test at the 85% confidence level); what do you conclude?

2. The data below come from the FBI's Uniform Crime Reports for 2018.

| City    | # of Murders | Population |
| :---------- |---:|---:|
| Philadelphia  | 351  |  1,586,916  |
| Pittsburgh  | 57  |  302,544  |

* use 821 as a random number seed
* calculate a 87% confidence interval for the murder rate in Philadelphia
* calculate a 87% confidence interval for the murder rate in Pittsburgh
* test the hypothesis that the 2 murder rates are equal to each other (use a 87% confidence level for your test)
* develop and implement a simulation study to measure the coverage rate for the confidence interval you used for your test
 
3. Using the Minneapolis dataset with treatment as delivered.

* use 821 as a random number seed
* estimate a probit regression model examining the failure rates for each of the 3 treatment groups.
* estimate an intercept-only probit model on the Minneapolis treatment-as-delivered data
* conduct a likelihood ratio test of the hypothesis that all 3 groups have the same failure rate (75% confidence level)
* with the probit model you estimated, calculate the difference statistics for each of the 3 groups.
* calculate individual tests of whether each difference is equal to zero for each pair of group comparisons (75% confidence level)
* estimate a new probit model controlling for aggravating circumstances
* conduct a likelihood ratio test of the hypothesis that all 3 groups have the same failure rate *and* that there is no effect of aggravating circumstances; conduct your test at the 75% confidence level.
* based on your new model, calculate individual tests of whether each difference is equal to zero at each level of the aggravating circumstances variable; conduct your tests at the 75% confidence level.

#### Addendum

```R
set.seed(404)

ss <- sample(1:9549,size=300,replace=T)
yss <- ts80[ss]

# bootstrap - percentile method

delta <- vector()
mnvec <- vector()
mdvec <- vector()

for(i in 1:1e4){
  b <- sample(1:300,size=300,replace=T)
  yb <- yss[b]
  mnvec[i] <- mean(yb)
  mdvec[i] <- median(yb)
  delta[i] <- mnvec[i]-mdvec[i]
  }

quantile(delta,c(0.075,0.925))

# using the boot library

library(boot)

id <- seq(from=1,to=300,by=1)
df <- data.frame(id,yss)

tboot <- function(data,i){
  b <- data[i,]
  deltab <- mean(b$y)-median(b$y)
  return(deltab)
}

pdist <- boot(data=df,statistic=tboot,R=1e4)
boot.ci(pdist,conf=0.85,type="bca",index=1)
```

#### Practice Problem Solutions

1. The dataset below reports the time served in prison (in months) at the time of release among people who left prison in NC in 1980. This dataset is a population.

```R
set.seed(821)

ts80 <- c(rep(0,102),rep(1,298),rep(2,596),rep(3,641),rep(4,784),rep(5,700),
  rep(6,637),rep(7,402),rep(8,357),rep(9,293),rep(10,259),rep(11,218),rep(12,297),
  rep(13,187),rep(14,191),rep(15,175),rep(16,142),rep(17,150),rep(18,130),
  rep(19,116),rep(20,133),rep(21,112),rep(22,99),rep(23,103),rep(24,102),
  rep(25,97),rep(26,78),rep(27,81),rep(28,76),rep(29,93),rep(30,88),rep(31,82),
  rep(32,74),rep(33,71),rep(34,59),rep(35,67),rep(36,79),rep(37,58),rep(38,50),
  rep(39,40),rep(40,50),rep(41,42),rep(42,37),rep(43,37),rep(44,43),rep(45,33),
  rep(46,40),rep(47,40),rep(48,38),rep(49,26),rep(50,25),rep(51,36),rep(52,24),
  rep(53,31),rep(54,31),rep(55,26),rep(56,23),rep(57,30),rep(58,28),rep(59,17),
  rep(60,19),rep(61,33),rep(62,18),rep(63,15),rep(64,16),rep(65,15),rep(66,12),
  rep(67,10),rep(68,22),rep(69,11),rep(70,10),rep(71,24),rep(72,17),rep(73,13),
  rep(74,14),rep(75,12),rep(76,6),rep(77,11),rep(78,10),rep(79,12),rep(80,10),
  rep(81,15),rep(82,10),rep(83,10),rep(84,7),rep(85,4),rep(86,3),rep(87,6),
  rep(88,7),rep(89,5),rep(90,10),rep(91,7),rep(92,5),rep(93,4),rep(94,2),rep(95,3),
  rep(96,9),rep(97,4),rep(98,7),99,100,rep(101,4),102,rep(103,4),
  rep(104,4),105,rep(107,5),rep(108,8),rep(109,3),rep(110,3),
  rep(111,2),rep(112,7),113,rep(114,3),115,rep(116,8),rep(118,3),119,
  rep(120,2),rep(121,4),122,rep(123,2),rep(124,4),125,126,127,127,
  rep(128,2),129,130,130,rep(132,3),133,134,136,140,rep(141,3),143,144,145,
  146,147,148,rep(149,2),150,152,153,153,156,156,157,158,158,159,166,167,168,
  170,170,172,175,176,rep(177,4),180,182,182,183,183,191,194,197,207,216,225,
  226,241,253,256,264,266,267,268,271,273,287,324,354)
```

* calculate the population size and the population mean and median time served

```Rout
> length(ts80)
[1] 9549
>
> mean(ts80)
[1] 18.71442
> median(ts80)
[1] 9
>
```

answer: there are 9,549 cases in the population; the population mean time served was 18.714 months and the population median was 9 months.

* draw a simple random sample of size N = 300 from this population

```Rout
> s <- sample(1:9549,size=300,replace=T)
> ts80.s <- ts80[s]
> ts80.s
  [1]   4  28   7  46   3   8   6  14  70  27  43   7   5   3   4
 [16]  20  46  11  58  35   2  44   9   8   4   1  29   5  20   4
 [31]   6  49   3   4  10   4  15  13  15   9   4   5   1   5   6
 [46]  16   0  22  38   6   3   4  16   9  50   8   6   6   2  20
 [61]   5   2 101  23  79   1   6   8  63   6   2   5   5  30  37
 [76]  14  31   5  14  31  14   0   4  48  21   1   5  12  40  10
 [91]  17  52  12   5  44  32  26   3   3  20  30  31  29   5   1
[106]  19   8  38  14   7  42  14  15   3   4  15   4   9   7  15
[121]  27  39  76  14   5   2   5  12  49  54   7  17  32   3   2
[136]   4  10  48   4  59   4   2 136   4  59   5   1   3   2   2
[151]  11  40  28   5  97  17   2  13  81   4   5  41  19  24   6
[166]  11   3  10  17   4  23  17  10   9   5  68  15   6  16   1
[181]   9  28   4   4   5  20  37   4  33  25   2   9  32   7  29
[196]   8  14   6   5   6  14   2   1  17  10  24   7   3  10   4
[211]  53   6  19   3   4  12  12   8   6   4   2  32  16  22 225
[226]  57  41   5  46   2   4  40  45   3  16  65   7  29   6   6
[241]   2   8  40   5  13   4   4   5  40   2  10  40  11  12  12
[256]   5   2   2  39   3   2  28  24   4   9  93   7  38  11  36
[271]  11   8  37  17   9   1   8   7  20   4  24  11  22   7  51
[286]  70  19  25   7  21  16  12   4  26   4   3  16  24   9  21
> 

```
* calculate the sample mean and the sample median

```Rout
> mean(ts80.s)
[1] 18.56
> median(ts80.s)
[1] 10
>
```

solution: the sample mean is 18.56 months and the sample median is 10 months.

* estimate a 85% confidence interval for each sample statistic

solution part 1: first we calculate the confidence interval for the sample mean (please note: I corrected this on the evening of 10/12/26; the error was setting p = 0.935 instead of the correct value of 0.925; I'm sorry about this mistake!).

```Rout
> ct <- qt(p=0.925,df=300-1)
> ct
[1] 1.443239
> 
> lcl <- mean(ts80.s)-ct*sd(ts80.s)/sqrt(300)
> lcl
[1] 16.6344
>
> ucl <- mean(ts80.s)+ct*sd(ts80.s)/sqrt(300)
> ucl
[1] 20.4856
> 
```
so, the 85% confidence interval is [16.634,20.486] (in months).

solution part 2: now, the sample median

```Rout
> library(DescTools)
> ci <- MedianCI(ts80.s,conf.level=0.85,method="boot")
> ci
median lwr.ci upr.ci 
    10      9     12 
> 
```

and, the 85% confidence interval for the sample median is [9,12] (in months).


* for each confidence interval address whether the true population parameter value was trapped

solution: the answer is "yes" in both cases; the population mean is 18.714 months which is inside the [16.534,20.586] interval and the population median is 9 months which is inside the [9,12] interval. *note*: remember that if the population parameter value is equal to either the lower or upper bound of the confidence interval, the confidence interval has successfully trapped that parameter value.

* for either the mean or the median, design and implement a simulation study to evaluate the rate at which your confidence interval procedure traps the true population parameter value.

```Rout
> library(DescTools)
> 
> trap <- vector()
> 
> for(i in 1:3e3){
+   rs <- sample(1:9549,size=300,replace=T)
+   ts80.rs <- ts80[rs]
+   ci <- MedianCI(ts80.rs,conf.level=0.85,method="exact")
+   lcl <- ci[2]
+   ucl <- ci[3]
+   trap[i] <- ifelse(lcl<=median(ts80) & ucl>=median(ts80),1,0)
+   }
> 
> mean(trap)
[1] 0.9346667
> 
```

* what do you conclude about the coverage rate of your confidence interval procedure (the mean or the median)?

solution: based on my procedure that calculates the so-called *exact* confidence interval for the median, I conclude that my procedure's repeated sampling coverage rate (93.5%) exceeded the *nominal* or "as-advertised" coverage rate of 85%.
  
* design and implement a procedure for using your sample data to test the hypothesis that the mean and median are equal to each other in the population (conduct your test at the 85% confidence level); what do you conclude?

```Rout
> library(boot)
> 
> id <- seq(from=1,to=300,by=1)
> df <- data.frame(id,ts80.s)
> 
> tboot <- function(data,i){
+   b <- data[i,]
+   deltab <- mean(b$ts80.s)-median(b$ts80.s)
+   return(deltab)
+ }
> 
> pdist <- boot(data=df,statistic=tboot,R=1e4)
> boot.ci(pdist,conf=0.85,type="bca",index=1)
BOOTSTRAP CONFIDENCE INTERVAL CALCULATIONS
Based on 10000 bootstrap replicates

CALL : 
boot.ci(boot.out = pdist, conf = 0.85, type = "bca", index = 1)

Intervals : 
Level       BCa          
85%   ( 7.147, 10.494 )  
Calculations and Intervals on Original Scale
>
```

solution: my 85% confidence interval for the difference between the sample mean and the sample median is [7.147,10.494] (expressed in months). Since my 85% confidence interval does not include the number zero, I reject Ho that the population mean and population median are equal to each other (at the 85% confidence level).

2. The data below come from the FBI's Uniform Crime Reports for 2018.

| City    | # of Murders | Population |
| :---------- |---:|---:|
| Philadelphia  | 351  |  1,586,916  |
| Pittsburgh  | 57  |  302,544  |

* use 821 as a random number seed
* calculate a 87% confidence interval for the murder rate in Philadelphia
* calculate a 87% confidence interval for the murder rate in Pittsburgh

```Rout
> set.seed(821)
> 
> # philadelphia
> 
> h.phl <- 351
> p.phl <- 1586916
> hr.phl <- (h.phl/p.phl)*100000
> hr.phl
[1] 22.11837
> qbeta(p=0.065,shape1=1/2+h.phl,shape2=1/2+p.phl-h.phl)*100000
[1] 20.38906
> qbeta(p=0.935,shape1=1/2+h.phl,shape2=1/2+p.phl-h.phl)*100000
[1] 23.96494
> 
> # pittsburgh
> 
> h.pit <- 57
> p.pit <- 302544
> hr.pit <- (h.pit/p.pit)*100000
> hr.pit
[1] 18.84023
> qbeta(p=0.065,shape1=1/2+h.pit,shape2=1/2+p.pit-h.pit)*100000
[1] 15.36177
> qbeta(p=0.935,shape1=1/2+h.pit,shape2=1/2+p.pit-h.pit)*100000
[1] 22.93358
>
```

solution: the 87% confidence interval for the Philadelphia homicide rate is [20.389,23.965]; the same interval for Pittsburgh is [15.362,22.934]; all numbers are expressed in terms of the homicide rate per 100,000 population. 

* test the hypothesis that the 2 murder rates are equal to each other (use a 87% confidence level for your test)

```Rout
> r.phl <- 100000*rbeta(n=1e5,shape1=1/2+h.phl,shape2=1/2+p.phl-h.phl)
> r.pit <- 100000*rbeta(n=1e5,shape1=1/2+h.pit,shape2=1/2+p.pit-h.pit)
> quantile(r.pit-r.phl,c(0.065,0.935))
     6.5%     93.5% 
-7.217789  1.119571 
>
```

solution: the evidence from my test is not strong enough to reject the hypothesis that the 2 homicide rates are equal to each other; the 87% confidence interval for the difference between the 2 rates includes zero.

* develop and implement a simulation study to measure the coverage rate for the confidence interval you used for your test (note, this is not the only valid answer you could have come up with to address this question).

```Rout
> pop.parameter <- hr.pit-hr.phl
> pop.parameter
[1] -3.278138
> 
> trap <- vector()
> 
> for(i in 1:1e4){
+   x1 <- rbinom(n=1,size=p.phl,p=h.phl/p.phl)
+   x2 <- rbinom(n=1,size=p.pit,p=h.pit/p.pit)
+   r1 <- rbeta(n=3e3,shape1=1/2+x1,shape2=1/2+p.phl-x1)
+   r2 <- rbeta(n=3e3,shape1=1/2+x2,shape2=1/2+p.pit-x2)
+   d <- 100000*r2-100000*r1
+   lcl.d <- quantile(d,0.065)
+   ucl.d <- quantile(d,0.935)
+   trap[i] <- ifelse(lcl.d<=pop.parameter & ucl.d>=pop.parameter,1,0)
+   }
> 
> table(trap)
trap
   0    1 
1307 8693 
>
```

* Assuming the rates observed in the 2 cities are the population rates, then the trap rate for my procedure is estimated to be 86.9%.

---
3. Using the Minneapolis dataset with treatment as delivered.

* use 821 as a random number seed

```Rout
> set.seed(821)
> 
> id <- 1:313
> 
> ta <- c(rep(1,63),rep(1,1),rep(1,28),rep(2,18),rep(2,45),
+         rep(2,4),rep(2,39),rep(2,2),rep(3,22),rep(3,2),
+         rep(3,40),rep(3,4),rep(3,3),rep(3,42))
>  
> td <- c(rep(1,63),rep(3,1),rep(1,28),rep(1,18),rep(2,45),
+         rep(3,4),rep(2,39),rep(3,2),rep(1,22),rep(2,2),
+         rep(3,40),rep(1,4),rep(2,3),rep(3,42))
>  
> aggcirc <- c(rep(1,63),rep(1,1),rep(0,28),rep(1,18),rep(1,45),
+              rep(1,4),rep(0,39),rep(0,2),rep(1,22),rep(1,2),
+              rep(1,40),rep(0,4),rep(0,3),rep(0,42))
>  
> y <- c(rep(1,7),rep(0,56),rep(0,1),rep(1,3),rep(0,25),rep(1,3),
+        rep(0,15),rep(1,7),rep(0,38),rep(1,2),rep(0,2),rep(1,8),
+        rep(0,31),rep(1,1),rep(0,1),rep(1,4),rep(0,18),rep(1,1),
+        rep(0,1),rep(1,9),rep(0,31),rep(1,1),rep(0,3),rep(0,3),
+        rep(1,11),rep(0,31))
>  
> df <- data.frame(id,ta,td,aggcirc,y)
> head(df)
  id ta td aggcirc y
1  1  1  1       1 1
2  2  1  1       1 1
3  3  1  1       1 1
4  4  1  1       1 1
5  5  1  1       1 1
6  6  1  1       1 1
> tail(df)
     id ta td aggcirc y
308 308  3  3       0 0
309 309  3  3       0 0
310 310  3  3       0 0
311 311  3  3       0 0
312 312  3  3       0 0
313 313  3  3       0 0
> 
> df$td.arr <- rep(NA,313)
> df$td.adv <- rep(NA,313)
> df$td.sep <- rep(NA,313)
> 
> df$td.arr[df$td==1] <- 1
> df$td.arr[df$td==2] <- 0
> df$td.arr[df$td==3] <- 0
> 
> df$td.adv[df$td==1] <- 0
> df$td.adv[df$td==2] <- 1
> df$td.adv[df$td==3] <- 0
> 
> df$td.sep[df$td==1] <- 0
> df$td.sep[df$td==2] <- 0
> df$td.sep[df$td==3] <- 1
> 
```

* estimate a probit regression model examining the failure rates for each of the 3 treatment groups.

```Rout
> Mf <- glm(y~1+td.adv+td.sep,data=df,family=binomial(link="probit"))
> summary(Mf)

Call:
glm(formula = y ~ 1 + td.adv + td.sep, family = binomial(link = "probit"), 
    data = df)

Coefficients:
            Estimate Std. Error z value Pr(>|z|)    
(Intercept)  -1.1108     0.1359  -8.173 3.01e-16 ***
td.adv        0.1945     0.2063   0.943   0.3457    
td.sep        0.4626     0.1976   2.340   0.0193 *  
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for binomial family taken to be 1)

    Null deviance: 297.08  on 312  degrees of freedom
Residual deviance: 291.58  on 310  degrees of freedom
AIC: 297.58

Number of Fisher Scoring iterations: 4

> logLik(Mf)
'log Lik.' -145.7898 (df=3)
>
> a <- coef(Mf)[1]
> badv <- coef(Mf)[2]
> bsep <- coef(Mf)[3]
> 
> est.fail.rate.arr <- pnorm(a+badv*0+bsep*0)
> attributes(est.fail.rate.arr) <- NULL
> est.fail.rate.arr
[1] 0.1333333
> 
> est.fail.rate.adv <- pnorm(a+badv*1+bsep*0)
> attributes(est.fail.rate.adv) <- NULL
> est.fail.rate.adv
[1] 0.1797753
> 
> est.fail.rate.sep <- pnorm(a+badv*0+bsep*1)
> attributes(est.fail.rate.sep) <- NULL
> est.fail.rate.sep
[1] 0.258427
> 
```

solution: the sample estimate of the failure rate for the arrest group was 13.3%; for the advice group, the rate was 18.0%; and for the separate group, it was 25.8%.

* estimate an intercept-only probit model on the Minneapolis treatment-as-delivered data

```Rout
> Mr <- glm(y~1,data=df,family=binomial(link="probit"))
> summary(Mr)

Call:
glm(formula = y ~ 1, family = binomial(link = "probit"), data = df)

Coefficients:
            Estimate Std. Error z value Pr(>|z|)    
(Intercept) -0.90736    0.08253  -10.99   <2e-16 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for binomial family taken to be 1)

    Null deviance: 297.08  on 312  degrees of freedom
Residual deviance: 297.08  on 312  degrees of freedom
AIC: 299.08

Number of Fisher Scoring iterations: 4

> logLik(Mr)
'log Lik.' -148.5423 (df=1)
> 
```

* conduct a likelihood ratio test of the hypothesis that all 3 groups have the same failure rate (75% confidence level)

```Rout
> ts <- 2*abs(logLik(Mf)-logLik(Mr))
> attributes(ts) <- NULL
> ts
[1] 5.504925
> cv <- qchisq(p=0.75,df=3-1)
> cv
[1] 2.772589
> ifelse(ts>cv,"reject","fail to reject")
[1] "reject"
```

solution: I reject the hypothesis that all 3 groups have the same failure rate at the 75% confidence level.

* with the probit model you estimated, calculate the difference statistics for each of the 3 groups.

```Rout
> est.fail.rate.adv-est.fail.rate.arr
[1] 0.04644195
> est.fail.rate.sep-est.fail.rate.arr
[1] 0.1250936
> est.fail.rate.sep-est.fail.rate.adv
[1] 0.07865169
>
```

* calculate individual tests of whether each difference is equal to zero for each pair of group comparisons (75% confidence level)

```Rout
> B <- coef(Mf)
> B
(Intercept)      td.adv      td.sep 
 -1.1107716   0.1945498   0.4625690 
> V <- vcov(Mf)
> V
            (Intercept)      td.adv      td.sep
(Intercept)  0.01847035 -0.01847035 -0.01847035
td.adv      -0.01847035  0.04257088  0.01847035
td.sep      -0.01847035  0.01847035  0.03906515
> 
> # simulate coefficients based on the model
> 
> library(MASS)
> sb <- mvrnorm(n=1e4,mu=B,Sigma=V)
> 
> # estimated failure rate distribution for arrest group
> 
> probit.arr <- as.numeric(B[1]+B[2]*0+B[3]*0)
> probit.arr
[1] -1.110772
> pnorm(probit.arr)
[1] 0.1333333
> sim.probit.arr <- sb[,1]+sb[,2]*0+sb[,3]*0
> p.sim.arr <- pnorm(sim.probit.arr)
> 
> # estimated failure rate distribution for advice group
> 
> probit.adv <- as.numeric(B[1]+B[2]*1+B[3]*0)
> probit.adv
[1] -0.9162218
> pnorm(probit.adv)
[1] 0.1797753
> sim.probit.adv <- sb[,1]+sb[,2]*1+sb[,3]*0
> p.sim.adv <- pnorm(sim.probit.adv)
> 
> # estimated failure rate distribution for separate group
> 
> probit.sep <- as.numeric(B[1]+B[2]*0+B[3]*1)
> probit.sep
[1] -0.6482026
> pnorm(probit.sep)
[1] 0.258427
> sim.probit.sep <- sb[,1]+sb[,2]*0+sb[,3]*1
> p.sim.sep <- pnorm(sim.probit.sep)
> 
> # now lets look at the confidence intervals for each of
> # the estimated difference statistics
> 
> quantile(p.sim.adv-p.sim.arr,c(0.125,0.875))
      12.5%       87.5% 
-0.01081096  0.10434692 
> quantile(p.sim.sep-p.sim.arr,c(0.125,0.875))
     12.5%      87.5% 
0.06287278 0.18812269 
> quantile(p.sim.sep-p.sim.adv,c(0.125,0.875))
      12.5%       87.5% 
0.009738684 0.150325842 
> 
```

solution: we fail to reject the Ho of equal rates comparing the advice and arrest groups; for the other 2 comparisons, we reject the Ho of equal failure rates.

* estimate a new probit model controlling for aggravating circumstances:

```Rout
> Mf2 <- glm(y~1+td.adv+td.sep+aggcirc,data=df,family=binomial(link="probit"))
> summary(Mf2)

Call:
glm(formula = y ~ 1 + td.adv + td.sep + aggcirc, family = binomial(link = "probit"), 
    data = df)

Coefficients:
            Estimate Std. Error z value Pr(>|z|)    
(Intercept) -1.07853    0.18999  -5.677 1.37e-08 ***
td.adv       0.18434    0.21045   0.876   0.3811    
td.sep       0.45147    0.20270   2.227   0.0259 *  
aggcirc     -0.04225    0.17551  -0.241   0.8097    
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for binomial family taken to be 1)

    Null deviance: 297.08  on 312  degrees of freedom
Residual deviance: 291.52  on 309  degrees of freedom
AIC: 299.52

Number of Fisher Scoring iterations: 4

> logLik(Mf2)
'log Lik.' -145.761 (df=4)
>
```

* conduct a likelihood ratio test of the hypothesis that all 3 groups have the same failure rate *and* that there is no effect of aggravating circumstances; conduct your test at the 75% confidence level.

```Rout
> ts <- 2*abs(logLik(Mf2)-logLik(Mr))
> attributes(ts) <- NULL
> ts
[1] 5.562601
> cv <- qchisq(p=0.75,df=4-1)
> cv
[1] 4.108345
> ifelse(ts>cv,"reject","fail to reject")
[1] "reject"
>
```

solution: we reject Ho that the failure rates are equal *and* there is no effect of aggravating circumstances at the 75% confidence level.

* based on your new model, calculate individual tests of whether each difference is equal to zero at each level of the aggravating circumstances variable; conduct your tests at the 75% confidence level.

```Rout
> # extract coefficients and variance-covariance matrix from model Mf2
> 
> B <- coef(Mf2)
> B
(Intercept)      td.adv      td.sep     aggcirc 
-1.07853155  0.18433829  0.45146936 -0.04225482 
> V <- vcov(Mf2)
> V
            (Intercept)      td.adv      td.sep     aggcirc
(Intercept)  0.03609660 -0.02396162 -0.02443353 -0.02330124
td.adv      -0.02396162  0.04428837  0.02032827  0.00725895
td.sep      -0.02443353  0.02032827  0.04108744  0.00788281
aggcirc     -0.02330124  0.00725895  0.00788281  0.03080394
> 
> # simulate coefficients based on the model
> 
> library(MASS)
> sb <- mvrnorm(n=1e4,mu=B,Sigma=V)
>
```

next, we set aggcirc to zero:

```
> 
> # estimated failure rate distribution for arrest group
> 
> probit.arr <- as.numeric(B[1]+B[2]*0+B[3]*0+B[4]*0)
> probit.arr
[1] -1.078532
> pnorm(probit.arr)
[1] 0.1403983
> sim.probit.arr <- sb[,1]+sb[,2]*0+sb[,3]*0+sb[,4]*0
> p.sim.arr <- pnorm(sim.probit.arr)
> 
> # estimated failure rate distribution for advice group
> 
> probit.adv <- as.numeric(B[1]+B[2]*1+B[3]*0+B[4]*0)
> probit.adv
[1] -0.8941933
> pnorm(probit.adv)
[1] 0.1856092
> sim.probit.adv <- sb[,1]+sb[,2]*1+sb[,3]*0+sb[,4]*0
> p.sim.adv <- pnorm(sim.probit.adv)
> 
> # estimated failure rate distribution for separate group
> 
> probit.sep <- as.numeric(B[1]+B[2]*0+B[3]*1+B[4]*0)
> probit.sep
[1] -0.6270622
> pnorm(probit.sep)
[1] 0.2653092
> sim.probit.sep <- sb[,1]+sb[,2]*0+sb[,3]*1+sb[,4]*0
> p.sim.sep <- pnorm(sim.probit.sep)
> 
> # now lets look at the confidence intervals for each of
> # the estimated difference statistics
> 
> quantile(p.sim.adv-p.sim.arr,c(0.125,0.875))
      12.5%       87.5% 
-0.01469973  0.10511993 
> quantile(p.sim.sep-p.sim.arr,c(0.125,0.875))
     12.5%      87.5% 
0.05887434 0.18677782 
> quantile(p.sim.sep-p.sim.adv,c(0.125,0.875))
      12.5%       87.5% 
0.006765678 0.151561027 
>
```

and then we set aggcirc = 1

```Rout
> # estimated failure rate distribution for arrest group
> 
> probit.arr <- as.numeric(B[1]+B[2]*0+B[3]*0+B[4]*1)
> probit.arr
[1] -1.120786
> pnorm(probit.arr)
[1] 0.1311894
> sim.probit.arr <- sb[,1]+sb[,2]*0+sb[,3]*0+sb[,4]*1
> p.sim.arr <- pnorm(sim.probit.arr)
> 
> # estimated failure rate distribution for advice group
> 
> probit.adv <- as.numeric(B[1]+B[2]*1+B[3]*0+B[4]*1)
> probit.adv
[1] -0.9364481
> pnorm(probit.adv)
[1] 0.1745213
> sim.probit.adv <- sb[,1]+sb[,2]*1+sb[,3]*0+sb[,4]*1
> p.sim.adv <- pnorm(sim.probit.adv)
> 
> # estimated failure rate distribution for separate group
> 
> probit.sep <- as.numeric(B[1]+B[2]*0+B[3]*1+B[4]*1)
> probit.sep
[1] -0.669317
> pnorm(probit.sep)
[1] 0.2516466
> sim.probit.sep <- sb[,1]+sb[,2]*0+sb[,3]*1+sb[,4]*1
> p.sim.sep <- pnorm(sim.probit.sep)
> 
> # now lets look at the confidence intervals for each of
> # the estimated difference statistics
> 
> quantile(p.sim.adv-p.sim.arr,c(0.125,0.875))
      12.5%       87.5% 
-0.01341187  0.10494374 
> quantile(p.sim.sep-p.sim.arr,c(0.125,0.875))
     12.5%      87.5% 
0.05445075 0.18682891 
> quantile(p.sim.sep-p.sim.adv,c(0.125,0.875))
      12.5%       87.5% 
0.006306098 0.146920529 
>
```

solution: regardless of the presence or absence of aggravating circumstances, our hypothesis tests remain the same: we cannot reject the Ho of equal failure rates between the advice and arrest groups; on the other hand, we do reject the hypothesis of equal failure rates for the other 2 comparisons.
*Note*: please check your email for additional updates: #1 at 12:24pm on 10/13/26; #2 at 2:35pm on 10/13/26.

### Lesson 7 - Thursday 10/22/26

* Final exam material begins with today's lesson.
* Here is the Minneapolis dataset:

```R
id <- 1:313

ta <- c(rep(1,63),rep(1,1),rep(1,28),rep(2,18),rep(2,45),
        rep(2,4),rep(2,39),rep(2,2),rep(3,22),rep(3,2),
        rep(3,40),rep(3,4),rep(3,3),rep(3,42))
 
td <- c(rep(1,63),rep(3,1),rep(1,28),rep(1,18),rep(2,45),
        rep(3,4),rep(2,39),rep(3,2),rep(1,22),rep(2,2),
        rep(3,40),rep(1,4),rep(2,3),rep(3,42))
 
aggcirc <- c(rep(1,63),rep(1,1),rep(0,28),rep(1,18),rep(1,45),
             rep(1,4),rep(0,39),rep(0,2),rep(1,22),rep(1,2),
             rep(1,40),rep(0,4),rep(0,3),rep(0,42))
 
y <- c(rep(1,7),rep(0,56),rep(0,1),rep(1,3),rep(0,25),rep(1,3),
       rep(0,15),rep(1,7),rep(0,38),rep(1,2),rep(0,2),rep(1,8),
       rep(0,31),rep(1,1),rep(0,1),rep(1,4),rep(0,18),rep(1,1),
       rep(0,1),rep(1,9),rep(0,31),rep(1,1),rep(0,3),rep(0,3),
       rep(1,11),rep(0,31))
 
df <- data.frame(id,ta,td,aggcirc,y)
head(df)
tail(df)
table(df$y,df$ta,df$aggcirc,exclude=NULL)
```

* Now, let's use the information in the table to calculate some conditional probabilities.

```R
# p(fail | arrest, no aggravating circumstances)

3/(25+3)

# p(fail | advice, no aggravating circumstances)

9/(32+9)

# p(fail | separate, no aggravating circumstances)

12/(37+12)

# p(fail | arrest, aggravating circumstances)

7/(57+7)

# p(fail | advice, aggravating circumstances)

12/(55+12)

# p(fail | separate, aggravating circumstances)

14/(50+14)
```

* Can we recover these same numbers from a logistic regression analysis?

```R
df$arr <- rep(NA,nrow(df))
df$arr[df$ta==2 | df$ta==3] <- 0
df$arr[df$ta==1] <- 1

df$adv <- rep(NA,nrow(df))
df$adv[df$ta==1 | df$ta==3] <- 0
df$adv[df$ta==2] <- 1

df$sep <- rep(NA,nrow(df))
df$sep[df$ta==1 | df$ta==2] <- 0
df$sep[df$ta==3] <- 1

M <- glm(y~1+adv+sep+aggcirc,data=df,family=binomial(link="logit"))
summary(M)

# p(fail | arrest, no aggravating circumstances)

logit <- -1.9970+0.6712*0+0.8765*0-0.1569*0
exp(logit)/(1+exp(logit))

# p(fail | advice, no aggravating circumstances)

logit <- -1.9970+0.6712*1+0.8765*0-0.1569*0
exp(logit)/(1+exp(logit))

# p(fail | separate, no aggravating circumstances)

logit <- -1.9970+0.6712*0+0.8765*1-0.1569*0
exp(logit)/(1+exp(logit))

# p(fail | arrest, aggravating circumstances)

logit <- -1.9970+0.6712*0+0.8765*0-0.1569*1
exp(logit)/(1+exp(logit))

# p(fail | advice, aggravating circumstances)

logit <- -1.9970+0.6712*1+0.8765*0-0.1569*1
exp(logit)/(1+exp(logit))

# p(fail | separate, aggravating circumstances)

logit <- -1.9970+0.6712*0+0.8765*1-0.1569*1
exp(logit)/(1+exp(logit))
```

| Group    | p(fail) table | p(fail) model |
| -------- | -------: | ------:|
| arrest, no aggravating circumstances  | 0.107 | 0.120 |
| advice, no aggravating circumstances  | 0.220 | 0.210 |
| separate, no aggravating circumstances  | 0.245 | 0.246 |
| arrest, aggravating circumstances  | 0.109 | 0.104 |
| advice, aggravating circumstances  | 0.179 | 0.185 |
| separate, aggravating circumstances  | 0.219 | 0.218 |

* Let's consider a different model specification, a specification we will call the *saturated* model, Ms.

```R
Ms <- glm(y~1+adv+sep+aggcirc+aggcirc*adv+aggcirc*sep,data=df,family=binomial(link="logit"))
summary(Ms)

bint <- -2.12026
badv <-  0.85175
bsep <-  0.99425
bagg <-  0.02312
badvagg <- -0.27704
bsepagg <- -0.17008

# p(fail | arrest, no aggravating circumstances)

xadv <- 0
xsep <- 0
xagg <- 0
xadvagg <- xagg*xadv
xsepagg <- xagg*xsep

logit <- bint+badv*xadv+
              bsep*xsep+
              bagg*xagg+
              badvagg*xadvagg+
              bsepagg*xsepagg

exp(logit)/(1+exp(logit))

# p(fail | advice, no aggravating circumstances)

xadv <- 1
xsep <- 0
xagg <- 0
xadvagg <- xagg*xadv
xsepagg <- xagg*xsep

logit <- bint+badv*xadv+
              bsep*xsep+
              bagg*xagg+
              badvagg*xadvagg+
              bsepagg*xsepagg

exp(logit)/(1+exp(logit))

# p(fail | separate, no aggravating circumstances)

xadv <- 0
xsep <- 1
xagg <- 0
xadvagg <- xagg*xadv
xsepagg <- xagg*xsep

logit <- bint+badv*xadv+
              bsep*xsep+
              bagg*xagg+
              badvagg*xadvagg+
              bsepagg*xsepagg

exp(logit)/(1+exp(logit))

# p(fail | arrest, aggravating circumstances)

xadv <- 0
xsep <- 0
xagg <- 1
xadvagg <- xagg*xadv
xsepagg <- xagg*xsep

logit <- bint+badv*xadv+
              bsep*xsep+
              bagg*xagg+
              badvagg*xadvagg+
              bsepagg*xsepagg

exp(logit)/(1+exp(logit))

# p(fail | advice, aggravating circumstances)

xadv <- 1
xsep <- 0
xagg <- 1
xadvagg <- xagg*xadv
xsepagg <- xagg*xsep

logit <- bint+badv*xadv+
              bsep*xsep+
              bagg*xagg+
              badvagg*xadvagg+
              bsepagg*xsepagg

exp(logit)/(1+exp(logit))

# p(fail | separate, aggravating circumstances)

xadv <- 0
xsep <- 1
xagg <- 1
xadvagg <- xagg*xadv
xsepagg <- xagg*xsep

logit <- bint+badv*xadv+
              bsep*xsep+
              bagg*xagg+
              badvagg*xadvagg+
              bsepagg*xsepagg

exp(logit)/(1+exp(logit))
```

| Group    | p(fail) table | p(fail) model M | p(fail) model Ms |
| -------- | -------: | ------:|---:|
| arrest, no aggravating circumstances  | 0.107 | 0.120 | 0.107 |
| advice, no aggravating circumstances  | 0.220 | 0.210 | 0.220 |
| separate, no aggravating circumstances  | 0.245 | 0.246 | 0.245 |
| arrest, aggravating circumstances  | 0.109 | 0.104 | 0.109 |
| advice, aggravating circumstances  | 0.179 | 0.185 | 0.179 |
| separate, aggravating circumstances  | 0.219 | 0.218 | 0.219 |

* We can conduct a likelihood ratio test of the hypothesis that badvagg = bsepagg = 0
* Let's conduct our test at the 93% confidence level:

```R
LM <- logLik(M)
LS <- logLik(Ms)

# critical value

qchisq(p=0.93,df=2)

# test statistic

ts <- 2*abs(LM-LS)
attributes(ts) <- NULL
ts
```

* This is a case where there is *not* a statistically significant interaction effect.
* How do we interpret the parameter estimates in this logistic regression model?
* The intercept represents the natural log of the odds (log odds) of failure for arrest cases with no aggravating circumstances.
* Each coefficient represents the amount of change in the log odds of failure conditional on a 1-unit change in the independent variable.
* Suppose we specify the interaction model (which is also a saturated model in this case), Ms.
* Based on this model, we can calculate a 93% confidence interval for the relative risk statistic comparing the separate group to the arrest group among those cases that have aggravating circumstances.

```R
set.seed(387)

Ms <- glm(y~1+adv+sep+aggcirc+aggcirc*adv+aggcirc*sep,data=df,family=binomial(link="logit"))
summary(Ms)

B <- coef(Ms)
B
V <- vcov(Ms)
V

# simulate coefficients based on the model

library(MASS)
sb <- mvrnorm(n=1e5,mu=B,Sigma=V)

bint <- sb[,1]
badv <- sb[,2]
bsep <- sb[,3]
bagg <- sb[,4]
badvagg <- sb[,5]
bsepagg <- sb[,6]

# p(fail | arrest, aggravating circumstances)

xadv <- 0
xsep <- 0
xagg <- 1
xadvagg <- xagg*xadv
xsepagg <- xagg*xsep

logit <- bint+badv*xadv+
              bsep*xsep+
              bagg*xagg+
              badvagg*xadvagg+
              bsepagg*xsepagg

pfail.arr.agg <- exp(logit)/(1+exp(logit))

# p(fail | separate, aggravating circumstances)

xadv <- 0
xsep <- 1
xagg <- 1
xadvagg <- xagg*xadv
xsepagg <- xagg*xsep

logit <- bint+badv*xadv+
              bsep*xsep+
              bagg*xagg+
              badvagg*xadvagg+
              bsepagg*xsepagg

pfail.sep.agg <- exp(logit)/(1+exp(logit))

rr.ratio.agg <- pfail.sep.agg/pfail.arr.agg
quantile(rr.ratio.agg,c(0.035,0.965))
```

### Lesson 8 - Thursday 10/29/26

* We continue our consideration of the problem of statistical interaction in logistic regression models:
  
```R
library(MASS)

# create dataset

set.seed(492)

ses <- c(rep(0,191),rep(1,191))
dp  <- runif(n=382,min=0,max=10)
estar <- runif(n=382,min=0,max=1)
e <- log(estar/(1-estar))

y <- rep(NA,382)
y[ses==0] <- ifelse((-3+dp[ses==0]+e[ses==0])>0,1,0)
y[ses==1] <- ifelse((-3.5+1/4*dp[ses==1]+e[ses==1])>0,1,0)
d <- data.frame(ses,dp,y)

# estimate a main-effects "reduced" model

Mr <- glm(y~1+ses+dp,data=d,family=binomial(link="logit"))
summary(Mr)
logLik(Mr)

# estimate an interaction or "full" model

Mf <- glm(y~1+ses+dp+ses*dp,data=d,family=binomial(link="logit"))
summary(Mf)
logLik(Mf)

dses0 <- subset(d,ses==0)
dses1 <- subset(d,ses==1)

# alternative parameterization of the full model

Mses0 <- glm(y~1+dp,data=dses0,family=binomial(link="logit"))
Mses1 <- glm(y~1+dp,data=dses1,family=binomial(link="logit"))
summary(Mses0)
summary(Mses1)

logLik(Mses0)
logLik(Mses1)
logLik(Mses0)+logLik(Mses1)

# likelihood ratio test for interaction

ts <- 2*abs(logLik(Mf)-logLik(Mr))
attributes(ts) <- NULL
ts

# critical value at 92% confidence level

qchisq(p=0.92,df=4-3)

# let's look at the relationship between ses and dp

boxplot(dp~ses)

##########################################
# based on the reduced model, what is estimated p(offend|ses=0,dp=3)?
# extract coefficients from reduced model

a <- coef(Mr)[1]
bses <- coef(Mr)[2]
bdp <- coef(Mr)[3]

# calculate logit and estimated probability

logit <- a+bses*0+bdp*3
logit
est.dp3 <- exp(logit)/(1+exp(logit))
est.dp3

# what is the 92% confidence interval around this estimate?

B <- coef(Mr)
B
V <- vcov(Mr)
V

# simulate logit coefficients

sb <- mvrnorm(n=1e5,mu=B,Sigma=V)

int.sim <- sb[,1]
bses.sim <- sb[,2]
bdp.sim <- sb[,3]

xses <- 0
xdp <- 3

logit.sim <- int.sim+bses.sim*xses+bdp.sim*xdp
est.sim.dp3 <- exp(logit.sim)/(1+exp(logit.sim))
quantile(est.sim.dp3,c(0.035,0.965))

# based on the reduced model, what is estimated p(offend|ses=0,dp=7)?

# calculate logit and estimated probability

logit <- a+bses*0+bdp*7
logit
est.dp7 <- exp(logit)/(1+exp(logit))
est.dp7

# what is the 92% confidence interval around this estimate?

B <- coef(Mr)
B
V <- vcov(Mr)
V

sb <- mvrnorm(n=1e5,mu=B,Sigma=V)

int.sim <- sb[,1]
bses.sim <- sb[,2]
bdp.sim <- sb[,3]

xses <- 0
xdp <- 7

logit.sim <- int.sim+bses.sim*xses+bdp.sim*xdp
est.sim.dp7 <- exp(logit.sim)/(1+exp(logit.sim))
quantile(est.sim.dp7,c(0.035,0.965))

# let's compare the 2 sampling distributions

# point estimate of the difference

diff <- est.dp7-est.dp3
attributes(diff) <- NULL
diff

# sampling distribution/confidence interval of the difference

boxplot(est.sim.dp3,est.sim.dp7,ylim=c(0,1),names=c("dp=3","dp=7"))
quantile(est.sim.dp7-est.sim.dp3,c(0.035,0.965))


##########################################
# based on the interaction model, what is estimated p(offend|ses=0,dp=3)?
# extract coefficients from full model

a <- coef(Mf)[1]
bses <- coef(Mf)[2]
bdp <- coef(Mf)[3]
bsesdp <- coef(Mf)[4]

xses <- 0
xdp <- 3

# calculate logit and estimated probability

logit <- a+bses*xses+bdp*xdp+bsesdp*xses*xdp
logit
est.dp3 <- exp(logit)/(1+exp(logit))
est.dp3

# what is the 92% confidence interval around this estimate?

B <- coef(Mf)
B
V <- vcov(Mf)
V

# simulate logit coefficients

sb <- mvrnorm(n=1e5,mu=B,Sigma=V)

int.sim <- sb[,1]
bses.sim <- sb[,2]
bdp.sim <- sb[,3]
bsesdp.sim <- sb[,4]

xses <- 0
xdp <- 3

logit.sim <- int.sim+bses.sim*xses+bdp.sim*xdp+bsesdp*xses*xdp
est.sim.dp3 <- exp(logit.sim)/(1+exp(logit.sim))
quantile(est.sim.dp3,c(0.035,0.965))

# based on the full model, what is estimated p(offend|ses=0,dp=7)?

# calculate logit and estimated probability

xses <- 0
xdp <- 7

logit <- a+bses*xses+bdp*xdp+bsesdp*xses*xdp
logit
est.dp7 <- exp(logit)/(1+exp(logit))
est.dp7

# what is the 92% confidence interval around this estimate?

B <- coef(Mf)
B
V <- vcov(Mf)
V

sb <- mvrnorm(n=1e5,mu=B,Sigma=V)
library(MASS)

# create dataset

set.seed(492)

ses <- c(rep(0,191),rep(1,191))
dp  <- runif(n=382,min=0,max=10)
estar <- runif(n=382,min=0,max=1)
e <- log(estar/(1-estar))

y <- rep(NA,382)
y[ses==0] <- ifelse((-3+dp[ses==0]+e[ses==0])>0,1,0)
y[ses==1] <- ifelse((-3.5+1/4*dp[ses==1]+e[ses==1])>0,1,0)
d <- data.frame(ses,dp,y)

# estimate a main-effects "reduced" model

Mr <- glm(y~1+ses+dp,data=d,family=binomial(link="logit"))
summary(Mr)
logLik(Mr)

# estimate an interaction or "full" model

Mf <- glm(y~1+ses+dp+ses*dp,data=d,family=binomial(link="logit"))
summary(Mf)
logLik(Mf)

dses0 <- subset(d,ses==0)
dses1 <- subset(d,ses==1)

# alternative parameterization of the full model

Mses0 <- glm(y~1+dp,data=dses0,family=binomial(link="logit"))
Mses1 <- glm(y~1+dp,data=dses1,family=binomial(link="logit"))
summary(Mses0)
summary(Mses1)

logLik(Mses0)
logLik(Mses1)
logLik(Mses0)+logLik(Mses1)

# likelihood ratio test for interaction

ts <- 2*abs(logLik(Mf)-logLik(Mr))
attributes(ts) <- NULL
ts

# critical value at 92% confidence level

qchisq(p=0.92,df=4-3)

# let's look at the relationship between ses and dp

boxplot(dp~ses)

##########################################
# based on the reduced model, what is estimated p(offend|ses=0,dp=3)?
# extract coefficients from reduced model

a <- coef(Mr)[1]
bses <- coef(Mr)[2]
bdp <- coef(Mr)[3]

# calculate logit and estimated probability

logit <- a+bses*0+bdp*3
logit
est.dp3 <- exp(logit)/(1+exp(logit))
est.dp3

# what is the 92% confidence interval around this estimate?

B <- coef(Mr)
B
V <- vcov(Mr)
V

# simulate logit coefficients

sb <- mvrnorm(n=1e5,mu=B,Sigma=V)

int.sim <- sb[,1]
bses.sim <- sb[,2]
bdp.sim <- sb[,3]

xses <- 0
xdp <- 3

logit.sim <- int.sim+bses.sim*xses+bdp.sim*xdp
est.sim.dp3 <- exp(logit.sim)/(1+exp(logit.sim))
quantile(est.sim.dp3,c(0.04,0.96))

# based on the reduced model, what is estimated p(offend|ses=0,dp=7)?

# calculate logit and estimated probability

logit <- a+bses*0+bdp*7
logit
est.dp7 <- exp(logit)/(1+exp(logit))
est.dp7

# what is the 92% confidence interval around this estimate?

B <- coef(Mr)
B
V <- vcov(Mr)
V

sb <- mvrnorm(n=1e5,mu=B,Sigma=V)

int.sim <- sb[,1]
bses.sim <- sb[,2]
bdp.sim <- sb[,3]

xses <- 0
xdp <- 7

logit.sim <- int.sim+bses.sim*xses+bdp.sim*xdp
est.sim.dp7 <- exp(logit.sim)/(1+exp(logit.sim))
quantile(est.sim.dp7,c(0.04,0.96))

# let's compare the 2 sampling distributions

# point estimate of the difference

est.dp7-est.dp3

# sampling distribution/confidence interval of the difference

boxplot(est.sim.dp3,est.sim.dp7,ylim=c(0,1),names=c("dp=3","dp=7"))
quantile(est.sim.dp7-est.sim.dp3,c(0.035,0.965))


##########################################
# based on the interaction model, what is estimated p(offend|ses=0,dp=3)?
# extract coefficients from full model

a <- coef(Mf)[1]
bses <- coef(Mf)[2]
bdp <- coef(Mf)[3]
bsesdp <- coef(Mf)[4]

xses <- 0
xdp <- 3

# calculate logit and estimated probability

logit <- a+bses*xses+bdp*xdp+bsesdp*xses*xdp
logit
est.dp3 <- exp(logit)/(1+exp(logit))
est.dp3

# what is the 92% confidence interval around this estimate?

B <- coef(Mf)
B
V <- vcov(Mf)
V

# simulate logit coefficients

sb <- mvrnorm(n=1e5,mu=B,Sigma=V)

int.sim <- sb[,1]
bses.sim <- sb[,2]
bdp.sim <- sb[,3]
bsesdp.sim <- sb[,4]

xses <- 0
xdp <- 3

logit.sim <- int.sim+bses.sim*xses+bdp.sim*xdp+bsesdp*xses*xdp
est.sim.dp3 <- exp(logit.sim)/(1+exp(logit.sim))
quantile(est.sim.dp3,c(0.04,0.96))

# based on the full model, what is estimated p(offend|ses=0,dp=7)?

# calculate logit and estimated probability

xses <- 0
xdp <- 7

logit <- a+bses*xses+bdp*xdp+bsesdp*xses*xdp
logit
est.dp7 <- exp(logit)/(1+exp(logit))
est.dp7

# what is the 92% confidence interval around this estimate?

B <- coef(Mf)
B
V <- vcov(Mf)
V

sb <- mvrnorm(n=1e5,mu=B,Sigma=V)

int.sim <- sb[,1]
bses.sim <- sb[,2]
bdp.sim <- sb[,3]
bsesdp.sim <- sb[,4]

xses <- 0
xdp <- 7

logit.sim <- int.sim+bses.sim*xses+bdp.sim*xdp
est.sim.dp7 <- exp(logit.sim)/(1+exp(logit.sim))
quantile(est.sim.dp7,c(0.04,0.96))

# let's compare the 2 sampling distributions

# point estimate of the difference

diff <- est.dp7-est.dp3
attributes(diff) <- NULL
diff

# sampling distribution/confidence interval of the difference

boxplot(est.sim.dp3,est.sim.dp7,ylim=c(0,1),names=c("dp=3","dp=7"))
quantile(est.sim.dp7-est.sim.dp3,c(0.04,0.96))
```

### Partial Identification

* Analytical foundation is based on Manski (2005; [link](https://www.sciencedirect.com/science/article/pii/S0888613X04001124))
* Case study: examining victimization in a survey
* Motivating empirical work: Stasny (1991; [link](https://www.jstor.org/stable/pdf/2290561.pdf)).

<p align="center">
<img src="/gfiles/stasny.png" width="750px">
</p>

* Research question: "Data from large-scale sample surveys are often used to estimate the probability that an individual falls into a particular survey classification or has a certain characteristic. For example, data from the National Crime Survey (NCS) are used to estimate the probability of being victimized, and
data from the Current Population Survey are used to estimate the probability of being unemployed" (Stasny, 1991:296).
* The unit of analysis in these data is individual households and the estimator if the fraction of households that report at least one victimization in the NCS.
* Let's begin our work by looking at domain U/C/L where U = urban, C = central city, and L = low poverty.
* Within this domain, we have 156 hh's that reported at least one victimization in the NCS, 555 hh's that reported no victimizations, and 104 hh's contributed no information to the survey (i.e., they are missing).
* Key question here is what we should do about the missing cases.
* This problem arises in almost all surveys and sometimes arises in administrative data (sometimes in quite surprising ways).

##### Approach #1

* Discard the missing observations.
* R code:

```R
y <- c(rep(0,555),rep(1,156),rep(NA,104))
t <- table(y,exclude=NULL)
t
theta <- t[2]/(t[1]+t[2])
theta

# calculate a 90% confidence interval using Clopper-Pearson method

theta.lcl <- qbeta(p=0.05,shape1=156,shape2=1+555)
theta.lcl
theta.ucl <- qbeta(p=0.95,shape1=1+156,shape2=555)
theta.ucl
```

* So, our point estimate of the fraction of households victimized within this domain is 0.219 with a 90% confidence interval of [0.194,0.246].
* This inference is based on the assumption that the missing cases are missing-at-random (MAR).


### Lesson 9 - Thursday 11/5/26

* Today, we continue our discussion of partial identification
* Last week, we considered the problem of making invariance assumptions
* For example, the missing-at-random estimate of the fraction of households victimized is based on an invariance assumption.
* Invariance assumptions lead to point (identified) estimates.
* Bounded variation assumptions lead to interval or partially identified estimates.
* Sometimes people also refer to partial identification as *set identification* or they will say that a parameter is *set identified*.
* Identification is different from the problem of *statistical inference*.
* In classical statistics, inference is based on models pertaining to *sampling error*.
* Identification arises from *non-sampling error*.
* For MAR point estimates, the confidence intervals have the usual 1 - α coverage interpretation.
* For lower and upper bound parameter estimates, some additional explanation is required.
* Assume that inferential interest is focused on a 1 − α confidence interval where α = 0.05 (i.e., a 95% confidence interval).
* If we calculate the 95% confidence limits, *C*, for a single bound, those limits should correspond to the 0.025 and 0.975 percentiles of the sampling distribution for the bound.
* And, if one were to study each bound separately, the coverage or trap rate for each bound would be at least 95%.
* However, as Manski shows, we can use the 97.5% confidence limits for each bound to construct *Bonferroni-corrected* confidence limits that jointly trap the population bounds at least at the 95% rate so that $p(\mbox{LB}(\theta) \in C_{\mbox{LB}(\hat{\theta})} \cap  \mbox{UB}(\theta) \in C_{\mbox{UB}(\hat{\theta})}) \ge 0.95$

##### MAR Analysis Using Law of Total Probability (LTP)

* Let's view the MAR analysis from last week through another lens.
* For this approach, we need to use the LTP

```R
library(boot)
set.seed(382)
y <- c(rep(0,555),rep(1,156),rep(NA,104))
N <- length(y)
N
t <- table(y,exclude=NULL)
t

theta.r1 <- as.numeric(t[2]/(t[1]+t[2]))
theta.r1
pi.r1 <- as.numeric((t[1]+t[2])/(t[1]+t[2]+t[3]))
pi.r1
pi.r0 <- 1-pi.r1
pi.r0

# here is the critical assumption

theta.r0 <- theta.r1

# and here is LTP applied to this problem

theta <- theta.r1*pi.r1+theta.r0*pi.r0
theta

# BCA-bootstrap confidence interval

id <- seq(from=1,to=N,by=1)
id.y <- data.frame(id,y)

tboot <- function(data,i){
  b <- data[i,]
  tb <- table(b$y,exclude=NULL)
  theta.r1b <- as.numeric(tb[2]/(tb[1]+tb[2]))
  pi.r1b <- as.numeric((tb[1]+tb[2])/(tb[1]+tb[2]+tb[3]))
  pi.r0b <- 1-pi.r1b
  theta.r0b <- theta.r1b
  thetab <- theta.r1b*pi.r1b+theta.r0b*pi.r0b
  return(thetab)
}

thetadist <- boot(data=id.y,statistic=tboot,R=1e4)
boot.ci(thetadist,conf=0.95,type="bca")

# clopper-pearson confidence interval

theta.lcl <- qbeta(p=0.025,shape1=156,shape2=1+555)
theta.lcl
theta.ucl <- qbeta(p=0.975,shape1=1+156,shape2=555)
theta.ucl
```

##### Partial Identification

```R
library(boot)
set.seed(409)
y <- c(rep(0,555),rep(1,156),rep(NA,104))
N <- length(y)
N
t <- table(y,exclude=NULL)
t

# partial identification, lower bound

theta.r0 <- 0
theta.lb <- theta.r1*pi.r1+theta.r0*pi.r0
theta.lb

# partial identification, upper bound

theta.r0 <- 1
theta.ub <- theta.r1*pi.r1+theta.r0*pi.r0
theta.ub
```


##### Partial Identification + Statistical Inference

```R
id <- seq(from=1,to=N,by=1)
id.y <- data.frame(id,y)

tboot <- function(data,i){
  b <- data[i,]
  tb <- table(b$y,exclude=NULL)
  theta.r1b <- as.numeric(tb[2]/(tb[1]+tb[2]))
  pi.r1b <- as.numeric((tb[1]+tb[2])/(tb[1]+tb[2]+tb[3]))
  pi.r0b <- 1-pi.r1b
  theta.r0b <- 0
  thetab.lb <- theta.r1b*pi.r1b+theta.r0b*pi.r0b
  theta.r0b <- 1
  thetab.ub <- theta.r1b*pi.r1b+theta.r0b*pi.r0b
  return(c(thetab.lb,thetab.ub))
}

thetadist <- boot(data=id.y,statistic=tboot,R=1e4)
boot.ci(thetadist,conf=0.975,type="bca",index=1)
boot.ci(thetadist,conf=0.975,type="bca",index=2)

# clopper-pearson approach

# lower bound B-corrected confidence interval 

theta.lcl <- qbeta(p=0.0125,shape1=156,shape2=1+555+104)
theta.lcl
theta.ucl <- qbeta(p=0.9875,shape1=1+156,shape2=555+104)
theta.ucl

# upper bound B-corrected confidence interval 

theta.lcl <- qbeta(p=0.0125,shape1=156+104,shape2=1+555)
theta.lcl
theta.ucl <- qbeta(p=0.9875,shape1=1+156+104,shape2=555)
theta.ucl
```

| Parameter  | Estimate | 95%CI  |
| -------- | -------: | ------:|
| θ(r=1)  | 0.219 | [0.190,0.252] |
| LB(θ)  | 0.194 | [0.162,0.223] |
| UB(θ)  | 0.319 | [0.283,0.357] |


##### Confidence Interval Coverage Analysis

* Let's return to our hypothetical victimization survey example.
* Assume we have a large population and if we surveyed every member of the population and asked them whether they had been victimized in the preceding year that we would get the following distribution: p(yes) = 0.3, p(no) = 0.6, and p(missing) = 0.1.
* We will use the Jeffreys prior confidence interval for a proportion (we could also use clopper-pearson).
* From this population, we will repeatedly draw samples of size 100.
* Here is a simulation to demonstrate the calculation of a 95% confidence interval on a set of lower and upper bounds for the proportion.

```R
set.seed(131)

plb <- vector()
pub <- vector()
beta.lb.lcl <- vector()
beta.lb.ucl <- vector()
beta.ub.lcl <- vector()
beta.ub.ucl <- vector()

for(i in 1:1e6){
  S <- rmultinom(n=1,size=100,prob=c(30/100,60/100,10/100))

  r <- S[1]
  plb[i] <- r/100
  pub[i] <- (r+S[3])/100

  beta.lb.lcl[i] <- qbeta(p=0.0125,shape1=1/2+r,shape2=1/2+100-r)
  beta.lb.ucl[i] <- qbeta(p=0.9875,shape1=1/2+r,shape2=1/2+100-r)
  beta.ub.lcl[i] <- qbeta(p=0.0125,shape1=1/2+r+S[3],shape2=1/2+100-(r+S[3]))
  beta.ub.ucl[i] <- qbeta(p=0.9875,shape1=1/2+r+S[3],shape2=1/2+100-(r+S[3]))

  }

pop.lb <- 30/100
pop.lb
pop.ub <- (30+10)/100
pop.ub

trap <- ifelse(beta.lb.lcl<pop.lb & 
               beta.lb.ucl>pop.lb &
               beta.ub.lcl<pop.ub & 
               beta.ub.ucl>pop.ub,1,0)
mean(trap)
```

### Lesson 10 - Thursday 11/12/26

* Today, we turn to the topic of measuring criminal recidivism using survival time approaches.
* We will use the NC FY1978 prison release cohort from Schmidt and Witte (1988).
* In this dataset, we have 9,327 releasees who were followed for 70 months (just short of 6 years).
* A little over $\frac{1}{3}$ of these people (N = 3,512) returned to prison within the 70 month follow-up period.
* We will also read in the following covariates: age in years divided by 10, male (=1 means male, =0 means female), and super (=1 means released on parole supervion, =0 means released free and clear).
* You will also need to refer to the dataset and excel spreadsheet that I'm sending out by email.

##### Code Block #1

```R
# load the dataset

load("df.rdata")
attach(df)

# descriptive results

mean(r,na.rm=T)
table(t,r,exclude=NULL)

# plot the number of failures and cumulative number of 
# failures over the course of the follow-up period.

par(mfrow=c(1,2))
plot(table(t),type="l",lty=1,lwd=3,xaxt="n",
  main="1978 Analysis (3,512 Failures out of N = 9,327)",
  xlab="# of Months Since Release From Prison",
  ylab="# of Offenders Returned to Prison")
axis(side=1,at=seq(from=0,to=75,by=10))

plot(cumsum(table(t)),type="l",lty=1,lwd=3,xaxt="n",
  main="1978 Analysis (3,512 Failures out of N = 9,327)",
  xlab="# of Months Since Release From Prison",
  ylab="Cumulative # of Offenders Returned to Prison")
axis(side=1,at=seq(from=0,to=75,by=10))

# life table (finish in excel)

t[is.na(t)] <- 70
table(t,r,exclude=NULL)
```

##### Code Block #2

* Let's suppose we want to compare the recidivism rates of males and females based on the 70-month recidivism rate.
* This reduces to a standard difference between proportions problem.

```R
set.seed(387)
table(r,male,exclude=NULL)
3410/(5448+3410)
102/(367+102)
m <- rbeta(n=1e6,shape1=1/2+3410,shape2=1/2+5448)
f <- rbeta(n=1e6,shape1=1/2+102,shape2=1/2+367)
quantile(m-f,c(0.025,0.975))

M <- glm(r~1+male,family=binomial(link="logit"))
summary(M)
logLik(M)

library(maxLik)

loglike <- function(parms) {
  a <- parms[1]
  b <- parms[2]
  pmf <- exp(a+b*male)/(1+exp(a+b*male))
  return(r*log(pmf)+(1-r)*log(1-pmf))
  }

logit <- maxLik(loglike,start=c(-1.3,0.5))
summary(logit)

exp(-1.2804+0.8119)/(1+exp(-1.2804+0.8119))
exp(-1.2804)/(1+exp(-1.2804))

library(MASS)

B <- coef(M)
B
V <- vcov(M)
V

# simulate logit coefficients

sb <- mvrnorm(n=1e6,mu=B,Sigma=V)

int.sim <- sb[,1]
bmale.sim <- sb[,2]

logit.male <- int.sim+bmale.sim
logit.female <- int.sim

male.sim <- exp(logit.male)/(1+exp(logit.male))
female.sim <- exp(logit.female)/(1+exp(logit.female))
quantile(male.sim-female.sim,c(0.025,0.975))
```

##### Code Block #3

* In code block #2, we are not using all of the information in the data because we know how quickly each person failed.
* One way to proceed is to estimate a parametric survival time model.
* Let's estimate a model with no covariates first.
* The simplest model we can estimate is a model that assumes a constant hazard rate (an exponential model)

```R
library(maxLik)

loglike <- function(parms) {
  theta <- parms[1]
  cdf <- 1-exp(-theta*t)
  sdf <- 1-cdf
  pdf <- theta*exp(-theta*t)
  return(r*log(pdf)+(1-r)*log(sdf))
  }

expon <- maxLik(loglike,start=1/mean(t[r==1]),method="BHHH")
summary(expon)
theta <- expon[2]$estimate

pdfp <- vector()
cdfp <- vector()
hazp <- vector()
cdfu <- vector()
cdfl <- vector()

for(i in 1:70){
  cdfl[i] <- 1-exp(-theta*(i-0.5))
  cdfu[i] <- 1-exp(-theta*(i+0.5))
  pdfp[i] <- cdfu[i]-cdfl[i]
  cdfp[i] <- 1-exp(-theta*(i))
  hazp[i] <- (cdfu[i]-cdfl[i])/(1-cdfl[i])
  }

data.frame(pdfp,cdfp,hazp)
```

### Lesson 11 - Thursday 12/3/26

* Reminder: final exam will be from 4-7pm on Thursday 12/17.
* Today, we continue the topic of measuring criminal recidivism using survival time approaches; we will also begin discussing event count models.
* We will use the NC FY1978 prison release cohort from Schmidt and Witte (1988); same dataset as last time.
* You can continue to practice using the FY1980 dataset I sent over the break.

##### Code Block #1 - read in the dataset

```R
load("df.rdata")
attach(df)

# descriptive results

mean(r,na.rm=T)
table(t,r,exclude=NULL)

# plot the number of failures and cumulative number of 
# failures over the course of the follow-up period.

par(mfrow=c(1,2))
plot(table(t),type="l",lty=1,lwd=3,xaxt="n",
  main="1978 Analysis (3,512 Failures out of N = 9,327)",
  xlab="# of Months Since Release From Prison",
  ylab="# of Offenders Returned to Prison")
axis(side=1,at=seq(from=0,to=75,by=10))

plot(cumsum(table(t)),type="l",lty=1,lwd=3,xaxt="n",
  main="1978 Analysis (3,512 Failures out of N = 9,327)",
  xlab="# of Months Since Release From Prison",
  ylab="Cumulative # of Offenders Returned to Prison")
axis(side=1,at=seq(from=0,to=75,by=10))

# life table (finish in excel)

t[is.na(t)] <- 70
table(t,r,exclude=NULL)
```

##### Code Block #2 - estimate intercept-only exponential model 

```R
library(survival)

esm <- survreg(Surv(t,r)~1,dist="exponential")
summary(esm)
logLik(esm)

parm <- coef(esm)

theta <- exp(-parm)
theta

pdfp <- vector()
cdfp <- vector()
hazp <- vector()
cdfu <- vector()
cdfl <- vector()

for(i in 1:70){
  cdfl[i] <- 1-exp(-theta*(i-0.5))
  cdfu[i] <- 1-exp(-theta*(i+0.5))
  pdfp[i] <- cdfu[i]-cdfl[i]
  cdfp[i] <- 1-exp(-theta*(i))
  hazp[i] <- (cdfu[i]-cdfl[i])/(1-cdfl[i])
  }

data.frame(pdfp,cdfp,hazp)

t <- 1:70
nf <- c(11,51,72,84,101,104,106,123,127,116,118,
  100,96,105,90,98,96,63,95,89,53,63,58,70,64,65,
  64,47,51,52,41,32,37,44,37,50,40,35,30,36,27,
  37,28,32,27,28,33,18,23,28,27,15,24,27,21,25,
  21,28,17,21,25,19,16,20,21,21,19,23,13,14)
cnf <- cumsum(nf)
nrisk <- vector()
nrisk[1] <- 9327
nrisk[2:70] <- 9327-cnf[1:69]
pdf <- nf/9327
cdf <- cnf/9327
haz <- nf/nrisk

data.frame(t,nf,cnf,nrisk,pdf,cdf,haz,pdfp,cdfp,hazp)

plot(x=t,y=pdf,type="l",lty=1,lwd=2,col="darkred")
lines(x=t,y=pdfp,type="l",lty=1,lwd=2,col="purple")

plot(x=t,y=cdf,type="l",lty=1,lwd=2,col="darkred")
lines(x=t,y=cdfp,type="l",lty=1,lwd=2,col="purple")
```

##### Code Block #3 - estimate exponential survival model with a covariate for biological-sex-at-birth (male/female)

```R
esmc <- survreg(Surv(t,r)~1+male,dist="exponential")
summary(esmc)
logLik(esmc)

parm.female <- coef(esmc)[1]
parm.male <- coef(esmc)[1]+coef(esmc)[2]

theta.female <- exp(-parm.female)
theta.female

theta.male <- exp(-parm.male)
theta.male

# estimated survival time curve for females

pdfp <- vector()
cdfp <- vector()
hazp <- vector()
cdfu <- vector()
cdfl <- vector()

for(i in 1:70){
  cdfl[i] <- 1-exp(-theta.female*(i-0.5))
  cdfu[i] <- 1-exp(-theta.female*(i+0.5))
  pdfp[i] <- cdfu[i]-cdfl[i]
  cdfp[i] <- 1-exp(-theta.female*(i))
  hazp[i] <- (cdfu[i]-cdfl[i])/(1-cdfl[i])
  }

data.frame(pdfp,cdfp,hazp)

# estimated survival time curve for males

pdfp <- vector()
cdfp <- vector()
hazp <- vector()
cdfu <- vector()
cdfl <- vector()

for(i in 1:70){
  cdfl[i] <- 1-exp(-theta.male*(i-0.5))
  cdfu[i] <- 1-exp(-theta.male*(i+0.5))
  pdfp[i] <- cdfu[i]-cdfl[i]
  cdfp[i] <- 1-exp(-theta.male*(i))
  hazp[i] <- (cdfu[i]-cdfl[i])/(1-cdfl[i])
  }

data.frame(pdfp,cdfp,hazp)
```

##### Code Block #4 - urban/rural comparison using the NCS data from Stasny (1991)

```R
# data from Stasny 1991:297; Table 1

urban <- c(rep(0,555+364+557+262+297+40),
           rep(1,156+95+162+72+92+15),
           rep(9,104+73+101+36+79+9))
rural <- c(rep(0,36+105+274+413),
           rep(1,11+10+35+79),
           rep(9,7+20+32+64))

length(urban)+length(rural)

t.urban <- table(urban)
t.urban

u0 <- t.urban[1]
u1 <- t.urban[2]
u9 <- t.urban[3]

t.rural <- table(rural)
t.rural

r0 <- t.rural[1]
r1 <- t.rural[2]
r9 <- t.rural[3]

# missing-at-random analysis

pu.mar <- u1/(u0+u1)
pu.mar

pr.mar <- r1/(r0+r1)
pr.mar

delta.mar <- pu.mar-pr.mar
delta.mar

# missing-at-random analysis w/sampling error

set.seed(383)

pu.dist <- rbeta(n=1e6,shape1=1/2+u1,shape2=1/2+u0)
quantile(pu.dist,c(0.025,0.975))

pr.dist <- rbeta(n=1e6,shape1=1/2+r1,shape2=1/2+r0)
quantile(pr.dist,c(0.025,0.975))

delta.dist <- pu.dist-pr.dist
quantile(delta.dist,c(0.025,0.975))

# bounds on p(victimization|urban)

pu.lb <- u1/(u0+u1+u9)
pu.lb
pu.ub <- (u1+u9)/(u0+u1+u9)
pu.ub

# bounds on p(victimization|rural)

pr.lb <- r1/(r0+r1+r9)
pr.lb
pr.ub <- (r1+r9)/(r0+r1+r9)
pr.ub

# bounds on delta

delta.lb <- pu.lb-pr.ub
delta.lb
delta.ub <- pu.ub-pr.lb
delta.ub

# sampling error

pu.lb.dist <- rbeta(n=1e6,shape1=1/2+u1,shape2=1/2+u0+u9)
pu.ub.dist <- rbeta(n=1e6,shape1=1/2+u1+u9,shape2=1/2+u0)
pr.lb.dist <- rbeta(n=1e6,shape1=1/2+r1,shape2=1/2+r0+r9)
pr.ub.dist <- rbeta(n=1e6,shape1=1/2+r1+r9,shape2=1/2+r0)

delta.lb.dist <- pu.lb.dist-pr.ub.dist
delta.ub.dist <- pu.ub.dist-pr.lb.dist

quantile(delta.lb.dist,c(0.0125,0.9875))
quantile(delta.ub.dist,c(0.0125,0.9875))
```

##### Code Block #5: introduction to event count outcomes

```R
set.seed(433)

x <- c(rep(0,700),rep(1,300))
y <- rpois(n=1000,lambda=0.9+1/7*x)
table(y,x)

# mean and variance when x=0

mean(y[x==0])
var(y[x==0])

# mean and variance when x=1

mean(y[x==1])
var(y[x==1])

# Poisson regression model

M <- glm(y~1+x,family="poisson")
summary(M)

# post-processing

B <- coef(M)
V <- vcov(M)
B
V

library(MASS)

sb <- mvrnorm(n=1e5,mu=B,Sigma=V)

# estimated outcome rate for x=0

loglambda.x0 <- as.numeric(B[1]+B[2]*0)
lambda.x0 <- exp(loglambda.x0)
lambda.x0
sim.lambda.x0 <- exp(sb[,1]+sb[,2]*0)

# estimated outcome rate for x=1

loglambda.x1 <- as.numeric(B[1]+B[2]*1)
lambda.x1 <- exp(loglambda.x1)
lambda.x1
sim.lambda.x1 <- exp(sb[,1]+sb[,2]*1)

# point estimate of lambda|x=1 - lambda|x=0

lambda.x1-lambda.x0
quantile(sim.lambda.x1-sim.lambda.x0,c(0.025,0.975))
par(mfrow=c(1,2))
boxplot(sim.lambda.x0,sim.lambda.x1)
hist(sim.lambda.x1-sim.lambda.x0,prob=T)
lines(density(sim.lambda.x1-sim.lambda.x0),lty=1,lwd=3,col="darkred")
abline(v=lambda.x1-lambda.x0,lty=2,lwd=3,col="darkblue")
abline(v=quantile(sim.lambda.x1-sim.lambda.x0,0.025),lty=3,lwd=3,col="orange")
abline(v=quantile(sim.lambda.x1-sim.lambda.x0,0.975),lty=3,lwd=3,col="orange")

# p(y|x=0) based on the statistical model, M

pyx0 <- vector()
pyx0[1] <- (exp(-lambda.x0)*lambda.x0^0)/factorial(0)
pyx0[2] <- (exp(-lambda.x0)*lambda.x0^1)/factorial(1)
pyx0[3] <- (exp(-lambda.x0)*lambda.x0^2)/factorial(2)
pyx0[4] <- (exp(-lambda.x0)*lambda.x0^3)/factorial(3)
pyx0[5] <- (exp(-lambda.x0)*lambda.x0^4)/factorial(4)
pyx0[6] <- (exp(-lambda.x0)*lambda.x0^5)/factorial(5)
pyx0[7] <- 1-sum(pyx0[1:6])
sum(pyx0)
pyx0
table(y[x==0])/700

# p(y|x=1) based on the statistical model, M

pyx1 <- vector()
pyx1[1] <- (exp(-lambda.x1)*lambda.x1^0)/factorial(0)
pyx1[2] <- (exp(-lambda.x1)*lambda.x1^1)/factorial(1)
pyx1[3] <- (exp(-lambda.x1)*lambda.x1^2)/factorial(2)
pyx1[4] <- (exp(-lambda.x1)*lambda.x1^3)/factorial(3)
pyx1[5] <- (exp(-lambda.x1)*lambda.x1^4)/factorial(4)
pyx1[6] <- (exp(-lambda.x1)*lambda.x1^5)/factorial(5)
pyx1[7] <- 1-sum(pyx1[1:6])
sum(pyx1)
pyx1
table(y[x==1])/300

# simulation study to check coverage

trap <- vector()
diff.hat <- vector()

for(i in 1:1e4){
  ys <- rpois(n=1000,lambda=0.9+1/7*x)
  Ms <- glm(ys~1+x,family="poisson")
  Bs <- coef(Ms)
  Vs <- vcov(Ms)
  sbs <- mvrnorm(n=1e4,mu=Bs,Sigma=Vs)
  lam.x0s <- exp(sbs[,1])
  lam.x1s <- exp(sbs[,1]+sbs[,2])
  diff.hat[i] <- exp(Bs[1]+Bs[2])-exp(Bs[1])
  diffs <- lam.x1s-lam.x0s
  lcls <- quantile(diffs,0.025)
  ucls <- quantile(diffs,0.975)
  trap[i] <- ifelse(lcls<=1/7 & ucls>=1/7,1,0)
  }

mean(diff.hat)
1/7
table(trap)
```


### Lesson 12 - Thursday 12/10/26

* Reminder: final exam will be from 4-7pm on Thursday 12/17.
* Last week, we began our discussion of unbounded event count models -- specifically, the Poisson regression model.
* We also noted that Poisson probability distributions are not particularly realistic for crime data.
* The problem is that the variance of the outcome (conditional on covariates) is typically greater than the mean -- this phenomenon is called *overdispersion*.
* Here is a [paper by Wayne Osgood](https://www.jstor.org/stable/pdf/41954202.pdf) that discusses the key issues with event count models.
* This [paper by Michael Maltz](https://link.springer.com/content/pdf/10.1007/BF02354470.pdf) does a good job of unifying survival and event count modeling approaches.

##### Code Block #1

```R
d <- read.csv(file="ih.csv",header=T,sep=",")
head(d)

state <- d$state
y <- d$h19
p <- d$p19
lp <- log(p)
i <- (d$i18/d$p18)*100

y
p
i
```

##### Code Block #2

```R
Mp0 <- glm(y~1+offset(lp),family=poisson(link="log"))
summary(Mp0)
logLik(Mp0)
ts <- sum(residuals(Mp0,type="pearson")^2)
attributes(ts) <- NULL
ts
dfr <- df.residual(Mp0)
dfr
cv <- qchisq(p=0.95,df=dfr)
cv

library(MASS)
Mnb0 <- glm.nb(y~1+offset(lp))
summary(Mnb0)
logLik(Mnb0)

ts <- 2*abs(logLik(Mnb0)-logLik(Mp0))
df <- 2-1
cv <- qchisq(p=0.95,df=df3)
attributes(ts) <- NULL
ts
df
cv

bicMp0 <- logLik(Mp0)-1/2*log(50)
bicMp0
bicMnb0 <- logLik(Mnb0)-2/2*log(50)
bicMnb0
```

##### Code Block #3

```R
Mp0 <- glm(y~1+offset(lp),family=poisson(link="log"))
summary(Mp0)
logLik(Mp0)

# uncorrected model

Mpi <- glm(y~1+i+offset(lp),family=poisson(link="log"))
summary(Mpi)
logLik(Mpi)

ts <- 2*abs(logLik(Mpi)-logLik(Mp0))
cv <- qchisq(p=0.95,df=1)
attributes(ts) <- NULL
ts
cv

# corrected model

Mpic <- glm(y~1+i+offset(lp),family=quasipoisson(link="log"))
summary(Mpic)
logLik(Mpic)

Mnb0 <- glm.nb(y~1+offset(lp))
summary(Mnb0)
logLik(Mnb0)

Mnbi <- glm.nb(y~1+i+offset(lp))
summary(Mnbi)
logLik(Mnbi)

ts <- 2*abs(logLik(Mnbi)-logLik(Mnb0))
cv <- qchisq(p=0.95,df=1)
attributes(ts) <- NULL
ts
cv
```

##### Code Block #4

```R
par(mfrow=c(1,2))
hist(i)
hist(p)

min(i)
max(i)
mean(i)
median(i)

min(p)
max(p)
mean(p)
median(p)
pop.med <- 4558234
pop.med
```

##### Code Block #5

```R
pa <- coef(Mpi)[1]
pb <- coef(Mpi)[2]
vp1 <- vcov(Mpi)
vp2 <- vcov(Mpic)

nba <- coef(Mnbi)[1]
nbb <- coef(Mnbi)[2]
vnb <- vcov(Mnbi)

# uncorrected Poisson model

eyp1 <- exp(pa+pb*1+log(pop.med))
attributes(eyp1) <- NULL
eyp1

eyp5 <- exp(pa+pb*5+log(pop.med))
attributes(eyp5) <- NULL
eyp5

point.estimate <- eyp5-eyp1
attributes(point.estimate) <- NULL
point.estimate

sbp <- mvrnorm(n=1e6,mu=coef(Mpi),Sigma=vp1)
eyp1.dist <- exp(sbp[,1]+sbp[,2]*1+log(pop.med))
eyp5.dist <- exp(sbp[,1]+sbp[,2]*5+log(pop.med))
delta.dist <- eyp5.dist-eyp1.dist
quantile(delta.dist,c(0.025,0.975))

# corrected Poisson model

sbp <- mvrnorm(n=1e6,mu=coef(Mpic),Sigma=vp2)
eyp1.dist <- exp(sbp[,1]+sbp[,2]*1+log(pop.med))
eyp5.dist <- exp(sbp[,1]+sbp[,2]*5+log(pop.med))
delta.dist <- eyp5.dist-eyp1.dist
quantile(delta.dist,c(0.025,0.975))

# negative binomial model

eynb1 <- exp(nba+nbb*1+log(pop.med))
attributes(eynb1) <- NULL
eynb1

eynb5 <- exp(nba+nbb*5+log(pop.med))
attributes(eynb5) <- NULL
eynb5

point.estimate <- eynb5-eynb1
attributes(point.estimate) <- NULL
point.estimate

sbnb <- mvrnorm(n=1e6,mu=coef(Mnbi),Sigma=vnb)
eynb1.dist <- exp(sbnb[,1]+sbnb[,2]*1+log(pop.med))
eynb5.dist <- exp(sbnb[,1]+sbnb[,2]*5+log(pop.med))
delta.dist <- eynb5.dist-eynb1.dist
quantile(delta.dist,c(0.025,0.975))
```

### Practice Problems for Final Exam

1. Here is the Minneapolis data set. Based on this dataset you should carry out the tasks listed below.

```R
id <- 1:313

ta <- c(rep(1,63),rep(1,1),rep(1,28),rep(2,18),rep(2,45),
        rep(2,4),rep(2,39),rep(2,2),rep(3,22),rep(3,2),
        rep(3,40),rep(3,4),rep(3,3),rep(3,42))
 
td <- c(rep(1,63),rep(3,1),rep(1,28),rep(1,18),rep(2,45),
        rep(3,4),rep(2,39),rep(3,2),rep(1,22),rep(2,2),
        rep(3,40),rep(1,4),rep(2,3),rep(3,42))
 
aggcirc <- c(rep(1,63),rep(1,1),rep(0,28),rep(1,18),rep(1,45),
             rep(1,4),rep(0,39),rep(0,2),rep(1,22),rep(1,2),
             rep(1,40),rep(0,4),rep(0,3),rep(0,42))
 
y <- c(rep(1,7),rep(0,56),rep(0,1),rep(1,3),rep(0,25),rep(1,3),
       rep(0,15),rep(1,7),rep(0,38),rep(1,2),rep(0,2),rep(1,8),
       rep(0,31),rep(1,1),rep(0,1),rep(1,4),rep(0,18),rep(1,1),
       rep(0,1),rep(1,9),rep(0,31),rep(1,1),rep(0,3),rep(0,3),
       rep(1,11),rep(0,31))
 
df <- data.frame(id,ta,td,aggcirc,y)
head(df)
tail(df)
table(df$y,df$td,df$aggcirc,exclude=NULL)
```

```R
a. estimate a logistic regression model with main effects for treatment-as-delivered and aggravating circumstances
b. based on the statistical model, calculate and interpret the point estimate for p(y=1|td=1,aggcirc=0)
c. using the contingency table, calculate and interpret the point estimate for p(y=1|td=1,aggcirc=0)
d. using the statistical model, calculate and interpret the point estimate for the ratio of p(y=1|td=2,aggcirc=0)/p(y=1|td=1,aggcirc=0)
e. extending your part d analysis, estimate the 95% confidence interval for the ratio; do you reject Ho that the ratio is 1.0?
f. estimate a logistic regression model where you allow the two independent variables to interact with each other
g. conduct a likelihood ratio test (use a 95% confidence level) of the Ho that the interaction model does not improve on the main-effects model
h. based on the interaction model, calculate the point estimate for the same ratio as above
i. based on the interaction model, calculate the 95% confidence interval for the ratio you estimated in part h
```


2. Suppose we study the administrative records of a group of a random sample of 187 people released from the state prison in state A 5 years ago. Our goal in reviewing the administrative records is to determine what fraction of the released people were rearrested for a new crime within a 5-year time frame. Based on our review of the administrative records, we find that 122 people were definitely rearrested; we also find that 35 people were definitely not rearrested. A complication is that the records were incomplete for the remaining 30 people so we are not able to determine whether they were rearrested.

```R
a. You are asked to use partial identification tools to develop an interval estimate of the fraction of people who were rearrested
b. After you obtain your estimate, you should estimate a 95% Bonferroni-corrected confidence interval around the bounds of your partial identification interval
c. Write up a summary of your analysis and describe your results
d. Calculate a conventional missing-at-random point estimate of the recidivism rate
e. Calculate a 95% confidence interval around the missing-at-random estimate

Now: We look at similar data in a neighboring state (state b) where we studied 230 people (130 "yes's", 80 "no's", and 20 "don't know's").

f. calculate the point estimate and 95% confidence interval for the missing-at-random estimate of the recidivism rate in the neighboring state.
g. calculate the bounds on the recidivism rate in the neighboring state.
h. let delta be the difference between the 2 recidivism rates in the respective states; estimate the missing-at-random delta and its 95% confidence interval.
i. estimate the bounds on delta taking the uncertainty of the missing information into account.
j. estimate the Bonferroni-corrected 95% joint confidence interval on the bounds.
```

3. For this problem, we will use the df80.rdata which I sent out over the November break.

```R
a. use the survreg() function to estimate an exponential survival time-to-recidivism model conditioning on sex (male/female) at birth.
b. Use the exponential statistical model to estimate the cumulative fraction of people who failed for each sex group through 47 months.
c. Construct a 47-month life table based on the raw data.
d. Compare the results in ~~3a~~ 3b with the actual failure rates (through 47 months) based on the raw data.
e. Identify the month that the hazard and the probability density peaks for each sex group in the raw data.
```

4. Using the undocumented immigration/homicide data I sent out yesterday, conduct the following exercises:

```R
a. estimate an intercept-only Poisson regression model for h22/p22.
b. calculate a chi-square test for overdispersion based on the model you estimated in 4a.
c. estimate an intercept-only negative binomial model for h22/p22.
d. calculate a likelihood-ratio test to determine which of the 2 models is more consistent with the data.
e. use the BIC to decide whether you should use the Poisson or negative binomial model.
f. estimate a new Poisson regression model including i21/p21 as a covariate.
g. estimate a new negative binomial regression model including i21/p21 as a covariate.
h. calculate a likelihood ratio test comparing the models in 4f and 4g. What do you conclude?
i. calculate a Poisson regression model with i21/p21 as a covariate and correct the covariance matrix for overdispersion.
j. why can we not do a likelihood ratio test to compare the model in 4i to either of the models in 4f and 4g?
k. calculate the expected number of homicides under the Poisson regression model estimated in either 4f or 4i (they should be the same) assuming the 2022 median state population and (i21/p21)*100 = 3.0.
l. calculate a 95% confidence interval around the estimate in 4k using both the uncorrected and corrected Poisson models (the confidence intervals will not be the same).
m. calculate the expected number of homicides using the negative binomial model estimated in 4g assuming the median state population and that (i21/p21)*100 = 3.0.
n. calculate the 95% confidence interval around the estimate in 4m.
o. comment on how your confidence intervals in 4l and 4n compare to each other.
p. assuming the median state population, calculate a point estimate of the difference between the expected number of homicides when: (1)  (i21/p21)*100 = 2.0; and (2) (i21/p21)*100 = 5.0 based on 4g.
q. calculate a 95% confidence interval for the point estimate in 4p.
r. is the evidence strong enough to reject Ho that the population differenced estimated in 4p is equal to zero?
```

### Solutions to Practice Problems for Final Exam

#### Problem 1

* part a: estimate a logistic regression model with main effects for treatment-as-delivered and aggravating circumstances:

```Rout
> id <- 1:313
> 
> ta <- c(rep(1,63),rep(1,1),rep(1,28),rep(2,18),rep(2,45),
+         rep(2,4),rep(2,39),rep(2,2),rep(3,22),rep(3,2),
+         rep(3,40),rep(3,4),rep(3,3),rep(3,42))
>  
> td <- c(rep(1,63),rep(3,1),rep(1,28),rep(1,18),rep(2,45),
+         rep(3,4),rep(2,39),rep(3,2),rep(1,22),rep(2,2),
+         rep(3,40),rep(1,4),rep(2,3),rep(3,42))
>  
> aggcirc <- c(rep(1,63),rep(1,1),rep(0,28),rep(1,18),rep(1,45),
+              rep(1,4),rep(0,39),rep(0,2),rep(1,22),rep(1,2),
+              rep(1,40),rep(0,4),rep(0,3),rep(0,42))
>  
> y <- c(rep(1,7),rep(0,56),rep(0,1),rep(1,3),rep(0,25),rep(1,3),
+        rep(0,15),rep(1,7),rep(0,38),rep(1,2),rep(0,2),rep(1,8),
+        rep(0,31),rep(1,1),rep(0,1),rep(1,4),rep(0,18),rep(1,1),
+        rep(0,1),rep(1,9),rep(0,31),rep(1,1),rep(0,3),rep(0,3),
+        rep(1,11),rep(0,31))
>  
> df <- data.frame(id,ta,td,aggcirc,y)
> head(df)
  id ta td aggcirc y
1  1  1  1       1 1
2  2  1  1       1 1
3  3  1  1       1 1
4  4  1  1       1 1
5  5  1  1       1 1
6  6  1  1       1 1
> tail(df)
     id ta td aggcirc y
308 308  3  3       0 0
309 309  3  3       0 0
310 310  3  3       0 0
311 311  3  3       0 0
312 312  3  3       0 0
313 313  3  3       0 0
> table(df$y,df$td,df$aggcirc,exclude=NULL)
, ,  = 0

   
     1  2  3
  0 28 34 32
  1  4  8 12

, ,  = 1

   
     1  2  3
  0 89 39 34
  1 14  8 11
```

* part a: estimate a logistic regression model with main effects for treatment-as-delivered and aggravating circumstances

```Rout
> M <- glm(y~1+as.factor(td)+aggcirc,data=df,family=binomial(link="logit"))
> summary(M)

Call:
glm(formula = y ~ 1 + as.factor(td) + aggcirc, family = binomial(link = "logit"), 
    data = df)

Coefficients:
               Estimate Std. Error z value Pr(>|z|)    
(Intercept)    -1.81265    0.34399  -5.269 1.37e-07 ***
as.factor(td)2  0.33552    0.38171   0.879   0.3794    
as.factor(td)3  0.79759    0.35923   2.220   0.0264 *  
aggcirc        -0.07807    0.30943  -0.252   0.8008    
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for binomial family taken to be 1)

    Null deviance: 297.08  on 312  degrees of freedom
Residual deviance: 291.52  on 309  degrees of freedom
AIC: 299.52

Number of Fisher Scoring iterations: 4

>
```

* part b: based on the statistical model, calculate and interpret the point estimate for p(y=1|td=1,aggcirc=0)

```Rout
> a <- coef(M)[1]
> btd2 <- coef(M)[2]
> btd3 <- coef(M)[3]
> bagg <- coef(M)[4]
> logit <- a+btd2*0+btd3*0+bagg*0
> py1 <- exp(logit)/(1+exp(logit))
> attributes(py1) <- NULL
> py1
[1] 0.1403187
```

Interpretation: based on the statistical model, we estimate that the fraction of people within the td=1 and aggcirc=0 group who failed is 0.140.

* part c: using the contingency table, calculate and interpret the point estimate for p(y=1|td=1,aggcirc=0)

```Rout
> 4/(28+4)
[1] 0.125
>
```

Interpretation: based on the contingency table, we estimate that the fraction of people within the td=1 and aggcirc=0 group who failed is 0.125.

* part d: using the statistical model, calculate and interpret the point estimate for the ratio of p(y=1|td=2,aggcirc=0)/p(y=1|td=1,aggcirc=0)

```Rout
> a <- coef(M)[1]
> btd2 <- coef(M)[2]
> btd3 <- coef(M)[3]
> bagg <- coef(M)[4]
> logit.num <- a+btd2*1+btd3*0+bagg*0
> logit.denom <- a+btd2*0+btd3*0+bagg*0
> p.num <- exp(logit.num)/(1+exp(logit.num))
> p.denom <- exp(logit.denom)/(1+exp(logit.denom))
> attributes(p.num) <- NULL
> attributes(p.denom) <- NULL
> p.num/p.denom
[1] 1.324565
>
```

Interpretation: Based on the statistical model and only considering the people who did not have aggravating circumstances, the people who received the advice/mediate treatment were 1.325 times more likely to fail than the people who received the arrest treatment.

* part e: extending your part d analysis, estimate the 95% confidence interval for the ratio; do you reject Ho that the ratio is 1.0?

```Rout
> library(MASS)
> sb <- mvrnorm(n=1e6,mu=coef(M),Sigma=vcov(M))
> logit.num.dist <- sb[,1]+sb[,2]*1+sb[,3]*0+sb[,4]*0
> logit.denom.dist <- sb[,1]+sb[,2]*0+sb[,3]*0+sb[,4]*0
> p.num.dist <- exp(logit.num.dist)/(1+exp(logit.num.dist))
> p.denom.dist <- exp(logit.denom.dist)/(1+exp(logit.denom.dist))
> rr.dist <- p.num.dist/p.denom.dist
> quantile(rr.dist,c(0.025,0.975))
     2.5%     97.5% 
0.7109943 2.4882627 
>
```

Decision: since the confidence interval for the risk ratio includes 1.0, I *fail to reject* Ho that the population risk ratio is 1.0.

* part f: estimate a logistic regression model where you allow the two independent variables to interact with each other

```Rout
> Mi <- glm(y~1+as.factor(td)+aggcirc+as.factor(td)*aggcirc,data=df,family=binomial(link="logit"))
> summary(Mi)

Call:
glm(formula = y ~ 1 + as.factor(td) + aggcirc + as.factor(td) * 
    aggcirc, family = binomial(link = "logit"), data = df)

Coefficients:
                       Estimate Std. Error z value Pr(>|z|)    
(Intercept)            -1.94591    0.53452  -3.640 0.000272 ***
as.factor(td)2          0.49899    0.66342   0.752 0.451960    
as.factor(td)3          0.96508    0.63269   1.525 0.127168    
aggcirc                 0.09633    0.60694   0.159 0.873893    
as.factor(td)2:aggcirc -0.23353    0.82063  -0.285 0.775968    
as.factor(td)3:aggcirc -0.24397    0.77671  -0.314 0.753443    
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for binomial family taken to be 1)

    Null deviance: 297.08  on 312  degrees of freedom
Residual deviance: 291.40  on 307  degrees of freedom
AIC: 303.4

Number of Fisher Scoring iterations: 4
```

* part g: conduct a likelihood ratio test (use a 95% confidence level) of the Ho that the interaction model does not improve on the main-effects model.

```Rout
> logLik(M)
'log Lik.' -145.758 (df=4)
> logLik(Mi)
'log Lik.' -145.6997 (df=6)
> lrtest <- 2*abs(logLik(Mi)-logLik(M))
> attributes(lrtest) <- NULL
> lrtest
[1] 0.1166011
> qchisq(p=0.95,df=2)
[1] 5.991465
>
```

Decision: the critical value of the chi-square distribution with 2 degrees of freedom is 5.99. Since my test statistic is 0.117, I fail to reject Ho that the interaction and main effects models have the same population log-likelihood value. Since the main effects model is a simpler model, we would say that the main effects model is the preferred specification.

* part h: based on the interaction model, calculate the point estimate for the same ratio as above.

```Rout
> a <- coef(Mi)[1]
> btd2 <- coef(Mi)[2]
> btd3 <- coef(Mi)[3]
> bagg <- coef(Mi)[4]
> btd2agg <- coef(Mi)[5]
> btd3agg <- coef(Mi)[6]
> 
> logit.num <- a+btd2*1+btd3*0+bagg*0+btd2agg*1*0+btd3agg*0*0
> logit.denom <- a+btd2*0+btd3*0+bagg*0+btd2agg*0*0+btd3agg*0*0
> p.num <- exp(logit.num)/(1+exp(logit.num))
> p.denom <- exp(logit.denom)/(1+exp(logit.denom))
> attributes(p.num) <- NULL
> attributes(p.denom) <- NULL
> p.num/p.denom
[1] 1.52381
>
```

* part i: based on the interaction model, calculate the 95% confidence interval for the ratio you estimated in part h

```Rout
> library(MASS)
> sb <- mvrnorm(n=1e6,mu=coef(Mi),Sigma=vcov(Mi))
> logit.num.dist <- sb[,1]+sb[,2]*1+sb[,3]*0+sb[,4]*0+sb[,5]*1*0+sb[,6]*0*0
> logit.denom.dist <- sb[,1]+sb[,2]*0+sb[,3]*0+sb[,4]*0+sb[,5]*0*0+sb[,6]*0*0
> p.num.dist <- exp(logit.num.dist)/(1+exp(logit.num.dist))
> p.denom.dist <- exp(logit.denom.dist)/(1+exp(logit.denom.dist))
> rr.dist <- p.num.dist/p.denom.dist
> quantile(rr.dist,c(0.025,0.975))
     2.5%     97.5% 
0.5224382 4.6703161 
>
```

#### Problem 2

Suppose we study the administrative records of a group of a random sample of 187 people released from the state prison in state A 5 years ago. Our goal in reviewing the administrative records is to determine what fraction of the released people were rearrested for a new crime within a 5-year time frame. Based on our review of the administrative records, we find that 122 people were definitely rearrested; we also find that 35 people were definitely not rearrested. A complication is that the records were incomplete for the remaining 30 people so we are not able to determine whether they were rearrested.

* part a: You are asked to use partial identification tools to develop an interval estimate of the fraction of people who were rearrested

```Rout
> a0 <- 35
> a1 <- 122
> a9 <- 30

> # let theta = p(fail|observed)
> 
> theta.statea <- a1/(a0+a1)
> theta.statea
[1] 0.7770701
> 
> # let pi = p(missing)
> 
> pi.statea <- a9/(a0+a1+a9)
> pi.statea
[1] 0.1604278
> 
> # use the law of total probability to calculate bounds
> 
> lb <- (1-pi.statea)*theta.statea+pi.statea*0
> lb
[1] 0.6524064
> ub <- (1-pi.statea)*theta.statea+pi.statea*1
> ub
[1] 0.8128342
> 
> # use frequencies to calculate bounds
> 
> lb <- a1/(a0+a1+a9)
> lb
[1] 0.6524064
> ub <- (a1+a9)/(a0+a1+a9)
> ub
[1] 0.8128342
>
```

*Note*: you don't have to use both approaches to calculate the bounds. Either one is valid.

* Part b: After you obtain your estimate, you should estimate a 95% Bonferroni-corrected confidence interval around the bounds of your partial identification interval.

```Rout
> library(boot)
> 
> id <- seq(from=1,to=(a0+a1+a9),by=1)
> y <- c(rep(0,a0),rep(1,a1),rep(NA,a9))
> id.y <- data.frame(id,y)
> 
> tboot <- function(data,i){
+   b <- data[i,]
+   tb <- table(b$y,exclude=NULL)
+   theta.r1b <- as.numeric(tb[2]/(tb[1]+tb[2]))
+   pi.r1b <- as.numeric((tb[1]+tb[2])/(tb[1]+tb[2]+tb[3]))
+   pi.r0b <- 1-pi.r1b
+   theta.r0b <- 0
+   thetab.lb <- theta.r1b*pi.r1b+theta.r0b*pi.r0b
+   theta.r0b <- 1
+   thetab.ub <- theta.r1b*pi.r1b+theta.r0b*pi.r0b
+   return(c(thetab.lb,thetab.ub))
+ }
>  
> thetadist <- boot(data=id.y,statistic=tboot,R=1e4)
> boot.ci(thetadist,conf=0.975,type="bca",index=1)
BOOTSTRAP CONFIDENCE INTERVAL CALCULATIONS
Based on 10000 bootstrap replicates

CALL : 
boot.ci(boot.out = thetadist, conf = 0.975, type = "bca", index = 1)

Intervals : 
Level       BCa          
97.5%   ( 0.5668,  0.7219 )  
Calculations and Intervals on Original Scale
> boot.ci(thetadist,conf=0.975,type="bca",index=2)
BOOTSTRAP CONFIDENCE INTERVAL CALCULATIONS
Based on 10000 bootstrap replicates

CALL : 
boot.ci(boot.out = thetadist, conf = 0.975, type = "bca", index = 2)

Intervals : 
Level       BCa          
97.5%   ( 0.7380,  0.8663 )  
Calculations and Intervals on Original Scale
> 
> # clopper-pearson approach
> 
> # lower bound B-corrected confidence interval 
> 
> theta.lcl <- qbeta(p=0.0125,shape1=a1,shape2=1+a0+a9)
> theta.lcl
[1] 0.5692157
> theta.ucl <- qbeta(p=0.9875,shape1=1+a1,shape2=a0+a9)
> theta.ucl
[1] 0.7293829
>  
> # upper bound B-corrected confidence interval 
>  
> theta.lcl <- qbeta(p=0.0125,shape1=a1+a9,shape2=1+a0)
> theta.lcl
[1] 0.7401886
> theta.ucl <- qbeta(p=0.9875,shape1=1+a1+a9,shape2=a0)
> theta.ucl
[1] 0.8726097
> 
```

*Note*: you can use *either* the bootstrap or the clopper-pearson (or the Jeffries prior, if you prefer) to calculate the confidence interval; just remember that the Clopper-Pearson interval tends to be more conservative.

* Part c: Write up a summary of your analysis and describe your results

Summary: the recidivism rate within the State A sample must lie somewhere in the [0.652,0.813] interval. The Bonferroni-corrected 95% confidence interval for these bounds are [0.569,0.729] for the lower bound and [0.740,0.873] for the upper bound. The probability that the population lower bound lies within the lower bound confidence interval *and* the population upper bound lies within the upper bound confidence interval is at least 0.95.

* Part d: Calculate a conventional missing-at-random point estimate of the recidivism rate.

```Rout
> a1/(a0+a1)
[1] 0.7770701
>
```

* Part e: Calculate a 95% confidence interval around the missing-at-random estimate

```Rout
> # calculate a 95% confidence interval using Clopper-Pearson method
> 
> mar.lcl <- qbeta(p=0.025,shape1=a1,shape2=1+a0)
> mar.lcl
[1] 0.7038422
> mar.ucl <- qbeta(p=0.975,shape1=1+a1,shape2=a0)
> mar.ucl
[1] 0.8395406
>
```

*Note*: you could use the bootstrap or Jeffries prior procedures to calculate this confidence interval instead of the Clopper-Pearson method that I used; again, the Clopper-Pearson method tends to be quite conservative.

We look at similar data in a neighboring state (state b) where we studied 230 people (130 "yes's", 80 "no's", and 20 "don't know's").

* Part f: calculate the point estimate and 95% confidence interval for the missing-at-random estimate of the recidivism rate in the neighboring state.

```Rout
> b1 <- 130
> b0 <- 80
> b9 <- 20

> mar.stateb <- b1/(b0+b1)
> mar.stateb
[1] 0.6190476
> 
> # use Clopper-Pearson method
> 
> mar.lcl <- qbeta(p=0.025,shape1=b1,shape2=1+b0)
> mar.lcl
[1] 0.5496778
> mar.ucl <- qbeta(p=0.975,shape1=1+b1,shape2=b0)
> mar.ucl
[1] 0.6850052
>
```

* Part g: calculate the bounds on the recidivism rate in the neighboring state.

```Rout
> # let theta = p(fail|observed)
> 
> theta.stateb <- b1/(b0+b1)
> theta.stateb
[1] 0.6190476
> 
> # let pi = p(missing)
>  
> pi.stateb <- b9/(b0+b1+b9)
> pi.stateb
[1] 0.08695652
>  
> # use the law of total probability to calculate bounds
>  
> lb <- (1-pi.stateb)*theta.stateb+pi.stateb*0
> lb
[1] 0.5652174
> ub <- (1-pi.stateb)*theta.stateb+pi.stateb*1
> ub
[1] 0.6521739
> 
> # use frequencies to calculate bounds
> 
> lb <- b1/(b0+b1+b9)
> lb
[1] 0.5652174
> ub <- (b1+b9)/(b0+b1+b9)
> ub
[1] 0.6521739
> 
```

* Part h: let delta be the difference between the 2 recidivism rates in the respective states; estimate the missing-at-random delta and its 95% confidence interval.

```Rout
> a0 <- 35
> a1 <- 122
> a9 <- 30
> 
> b0 <- 80
> b1 <- 130
> b9 <- 20
> 
> a0+a1+a9
[1] 187
> b0+b1+b9
[1] 230
> 
> # missing-at-random analysis
> 
> pa.mar <- a1/(a0+a1)
> pa.mar
[1] 0.7770701
> 
> pb.mar <- b1/(b0+b1)
> pb.mar
[1] 0.6190476
> 
> delta.mar <- pa.mar-pb.mar
> delta.mar
[1] 0.1580224
> 
> # missing-at-random analysis w/sampling error, using Jeffreys prior procedure
> 
> pa.dist <- rbeta(n=1e6,shape1=1/2+a1,shape2=1/2+a0)
> quantile(pa.dist,c(0.025,0.975))
     2.5%     97.5% 
0.7072015 0.8366643 
> 
> pb.dist <- rbeta(n=1e6,shape1=1/2+b1,shape2=1/2+b0)
> quantile(pb.dist,c(0.025,0.975))
     2.5%     97.5% 
0.5522303 0.6827622 
> 
> delta.dist <- pa.dist-pb.dist
> quantile(delta.dist,c(0.025,0.975))
      2.5%      97.5% 
0.06344823 0.24767801 
>
```

* part i: estimate the bounds on delta taking the uncertainty of the missing information into account.

```Rout
> pa.lb <- a1/(a0+a1+a9)
> pa.lb
[1] 0.6524064
> pa.ub <- (a1+a9)/(a0+a1+a9)
> pa.ub
[1] 0.8128342
> 
> pb.lb <- b1/(b0+b1+b9)
> pb.lb
[1] 0.5652174
> pb.ub <- (b1+b9)/(b0+b1+b9)
> pb.ub
[1] 0.6521739
> 
> # bounds on delta
> 
> delta.lb <- pa.lb-pb.ub
> delta.lb
[1] 0.0002325041
> delta.ub <- pa.ub-pb.lb
> delta.ub
[1] 0.2476168
> 
```

*Conclusion*: the in-sample difference between the recidivism rates (subtracting the state b recidivism rate from the state a recidivism rate) could be as small as 0.0002 or as large as 0.248. Note that this question is not asking you to state a conclusion but if it did, this would be a reasonable one to draw.

* part j: estimate the Bonferroni-corrected 95% joint confidence interval on the bounds (this refers to the bounds of delta).

```Rout
> pa.lb.dist <- rbeta(n=1e6,shape1=1/2+a1,shape2=1/2+a0+a9)
> pa.ub.dist <- rbeta(n=1e6,shape1=1/2+a1+a9,shape2=1/2+a0)
> pb.lb.dist <- rbeta(n=1e6,shape1=1/2+b1,shape2=1/2+b0+b9)
> pb.ub.dist <- rbeta(n=1e6,shape1=1/2+b1+b9,shape2=1/2+b0)
> 
> delta.lb.dist <- pa.lb.dist-pb.ub.dist
> delta.ub.dist <- pa.ub.dist-pb.lb.dist
> 
> quantile(delta.lb.dist,c(0.0125,0.9875))
     1.25%     98.75% 
-0.1048895  0.1041876 
> quantile(delta.ub.dist,c(0.0125,0.9875))
    1.25%    98.75% 
0.1478682 0.3418558 
> 
```

* *Conclusion*: I used the Jeffreys prior procedure to calculate the joint Bonferonni-corrected confidence interval for the bounds on delta. Although the in-sample interval estimate is entirely positive, we see that the confidence interval for the lower bound includes zero. The evidence is not strong enough to reject Ho that delta is equal to zero in the population. Note that this question is not asking you to state a conclusion but if it did, this would be a reasonable one to draw.

#### Problem 3

For this problem, we will use the df80.rdata which I sent out over the November break.

```Rout
> load("df80.rdata")
> attach(df80)
> t[is.na(t)] <- 47
> table(t,r,exclude=NULL)
    r
t       0    1
  1     0   12
  2     0   49
  3     0   96
  4     0  124
  5     0  134
  6     0  173
  7     0  166
  8     0  149
  9     0  155
  10    0  135
  11    0  134
  12    0  135
  13    0  124
  14    0  104
  15    0   94
  16    0   97
  17    0   96
  18    0   87
  19    0   83
  20    0   71
  21    0   74
  22    0   65
  23    0   46
  24    0   59
  25    0   56
  26    0   55
  27    0   62
  28    0   55
  29    0   40
  30    0   48
  31    0   53
  32    0   47
  33    0   57
  34    0   44
  35    0   54
  36    0   42
  37    0   51
  38    0   37
  39    0   30
  40    0   33
  41    0   33
  42    0   42
  43    0   25
  44    0   35
  45    0   24
  46    0   23
  47 6121   20
>
```

* Part a: use the survreg() function to estimate an exponential survival time-to-recidivism model conditioning on sex (male/female) at birth.

```Rout
 library(survival)
> esm <- survreg(Surv(t,r)~1+male,dist="exponential")
> summary(esm)

Call:
survreg(formula = Surv(t, r) ~ 1 + male, dist = "exponential")
              Value Std. Error     z       p
(Intercept)  5.1817     0.0830 62.40 < 2e-16
male        -0.5912     0.0849 -6.97 3.2e-12

Scale fixed at 1 

Exponential distribution
Loglik(model)= -19250   Loglik(intercept only)= -19279.2
	Chisq= 58.45 on 1 degrees of freedom, p= 2.1e-14 
Number of Newton-Raphson Iterations: 5 
n= 9549 

> logLik(esm)
'log Lik.' -19249.97 (df=2)
>
```

* Part b: Use the exponential statistical model to estimate the cumulative fraction of people who failed for each sex group through 47 months.

```Rout
> parm.female <- coef(esm)[1]
> parm.male <- coef(esm)[1]+coef(esm)[2]
> 
> theta.female <- exp(-parm.female)
> theta.female
(Intercept) 
0.005618195 
> 
> theta.male <- exp(-parm.male)
> theta.male
(Intercept) 
 0.01014778 
> 
> # estimated survival time curve for females
> 
> pdfp <- vector()
> cdfp <- vector()
> hazp <- vector()
> cdfu <- vector()
> cdfl <- vector()
> 
> for(i in 1:47){
+   cdfl[i] <- 1-exp(-theta.female*(i-0.5))
+   cdfu[i] <- 1-exp(-theta.female*(i+0.5))
+   pdfp[i] <- cdfu[i]-cdfl[i]
+   cdfp[i] <- 1-exp(-theta.female*(i))
+   hazp[i] <- (cdfu[i]-cdfl[i])/(1-cdfl[i])
+   }
> 
> data.frame(pdfp,cdfp,hazp)
          pdfp        cdfp        hazp
1  0.005586727 0.005602443 0.005602443
2  0.005555428 0.011173498 0.005602443
3  0.005524304 0.016713342 0.005602443
4  0.005493354 0.022222149 0.005602443
5  0.005462578 0.027700093 0.005602443
6  0.005431974 0.033147348 0.005602443
7  0.005401542 0.038564084 0.005602443
8  0.005371280 0.043950474 0.005602443
9  0.005341188 0.049306686 0.005602443
10 0.005311264 0.054632891 0.005602443
11 0.005281508 0.059929256 0.005602443
12 0.005251919 0.065195949 0.005602443
13 0.005222495 0.070433135 0.005602443
14 0.005193236 0.075640980 0.005602443
15 0.005164141 0.080819648 0.005602443
16 0.005135210 0.085969303 0.005602443
17 0.005106440 0.091090108 0.005602443
18 0.005077831 0.096182224 0.005602443
19 0.005049383 0.101245811 0.005602443
20 0.005021094 0.106281030 0.005602443
21 0.004992964 0.111288039 0.005602443
22 0.004964991 0.116266997 0.005602443
23 0.004937175 0.121218060 0.005602443
24 0.004909515 0.126141386 0.005602443
25 0.004882009 0.131037128 0.005602443
26 0.004854658 0.135905443 0.005602443
27 0.004827460 0.140746483 0.005602443
28 0.004800415 0.145560402 0.005602443
29 0.004773521 0.150347351 0.005602443
30 0.004746777 0.155107481 0.005602443
31 0.004720184 0.159840943 0.005602443
32 0.004693739 0.164547886 0.005602443
33 0.004667443 0.169228458 0.005602443
34 0.004641294 0.173882808 0.005602443
35 0.004615291 0.178511082 0.005602443
36 0.004589434 0.183113427 0.005602443
37 0.004563722 0.187689987 0.005602443
38 0.004538154 0.192240907 0.005602443
39 0.004512729 0.196766331 0.005602443
40 0.004487447 0.201266402 0.005602443
41 0.004462307 0.205741261 0.005602443
42 0.004437307 0.210191050 0.005602443
43 0.004412447 0.214615910 0.005602443
44 0.004387726 0.219015979 0.005602443
45 0.004363144 0.223391397 0.005602443
46 0.004338700 0.227742302 0.005602443
47 0.004314393 0.232068832 0.005602443
> 
> # estimated survival time curve for males
> 
> pdfp <- vector()
> cdfp <- vector()
> hazp <- vector()
> cdfu <- vector()
> cdfl <- vector()
> 
> for(i in 1:47){
+   cdfl[i] <- 1-exp(-theta.male*(i-0.5))
+   cdfu[i] <- 1-exp(-theta.male*(i+0.5))
+   pdfp[i] <- cdfu[i]-cdfl[i]
+   cdfp[i] <- 1-exp(-theta.male*(i))
+   hazp[i] <- (cdfu[i]-cdfl[i])/(1-cdfl[i])
+   }
> 
> data.frame(pdfp,cdfp,hazp)
          pdfp       cdfp       hazp
1  0.010045367 0.01009647 0.01009647
2  0.009943945 0.02009099 0.01009647
3  0.009843546 0.02998461 0.01009647
4  0.009744161 0.03977834 0.01009647
5  0.009645779 0.04947318 0.01009647
6  0.009548391 0.05907015 0.01009647
7  0.009451986 0.06857021 0.01009647
8  0.009356555 0.07797436 0.01009647
9  0.009262086 0.08728356 0.01009647
10 0.009168572 0.09649877 0.01009647
11 0.009076002 0.10562094 0.01009647
12 0.008984366 0.11465101 0.01009647
13 0.008893656 0.12358991 0.01009647
14 0.008803861 0.13243855 0.01009647
15 0.008714974 0.14119786 0.01009647
16 0.008626983 0.14986872 0.01009647
17 0.008539881 0.15845204 0.01009647
18 0.008453658 0.16694871 0.01009647
19 0.008368306 0.17535958 0.01009647
20 0.008283816 0.18368553 0.01009647
21 0.008200179 0.19192742 0.01009647
22 0.008117386 0.20008610 0.01009647
23 0.008035429 0.20816241 0.01009647
24 0.007954300 0.21615717 0.01009647
25 0.007873989 0.22407121 0.01009647
26 0.007794490 0.23190535 0.01009647
27 0.007715793 0.23966039 0.01009647
28 0.007637891 0.24733713 0.01009647
29 0.007560775 0.25493637 0.01009647
30 0.007484438 0.26245888 0.01009647
31 0.007408872 0.26990544 0.01009647
32 0.007334068 0.27727681 0.01009647
33 0.007260020 0.28457376 0.01009647
34 0.007186719 0.29179704 0.01009647
35 0.007114159 0.29894739 0.01009647
36 0.007042331 0.30602554 0.01009647
37 0.006971228 0.31303223 0.01009647
38 0.006900844 0.31996818 0.01009647
39 0.006831170 0.32683409 0.01009647
40 0.006762199 0.33363069 0.01009647
41 0.006693925 0.34035867 0.01009647
42 0.006626340 0.34701871 0.01009647
43 0.006559437 0.35361152 0.01009647
44 0.006493210 0.36013776 0.01009647
45 0.006427651 0.36659810 0.01009647
46 0.006362755 0.37299322 0.01009647
47 0.006298513 0.37932378 0.01009647
>
```

Solution: For the females, the 47-month cdf is estimated to be 0.232; for the males it is estimated to be 0.379.

* Part c: Construct a 47-month life table based on the raw data.

```Rout
> table(t,r)
    r
t       0    1
  1     0   12
  2     0   49
  3     0   96
  4     0  124
  5     0  134
  6     0  173
  7     0  166
  8     0  149
  9     0  155
  10    0  135
  11    0  134
  12    0  135
  13    0  124
  14    0  104
  15    0   94
  16    0   97
  17    0   96
  18    0   87
  19    0   83
  20    0   71
  21    0   74
  22    0   65
  23    0   46
  24    0   59
  25    0   56
  26    0   55
  27    0   62
  28    0   55
  29    0   40
  30    0   48
  31    0   53
  32    0   47
  33    0   57
  34    0   44
  35    0   54
  36    0   42
  37    0   51
  38    0   37
  39    0   30
  40    0   33
  41    0   33
  42    0   42
  43    0   25
  44    0   35
  45    0   24
  46    0   23
  47 6121   20
> length(t)
[1] 9549
> sum(r)
[1] 3428

```

solution: please see this [link](/gfiles/lifetable.pdf) (verify that the number of failures in the lifetable corresponds to sum(r) in the R code.

* Part d: Compare the results in 3b with the actual failure rates (through 47 months) based on the raw data (the original problem referred to 3a as the comparison point; it should be 3b, not 3a).

solution: please see this [link](/gfiles/lifetable2.pdf); using the exponential model, the 47-month cdf is estimated to be 0.232 for the females; for the males it is estimated to be 0.379. Based on the raw data, the comparable estimates are 0.230 for the females and 0.368 for the males.

```Rout
> table(t,r,male)
, , male = 0

    r
t       0    1
  1     0    0
  2     0    0
  3     0    3
  4     0    6
  5     0    4
  6     0    8
  7     0   10
  8     0    3
  9     0    9
  10    0    2
  11    0    3
  12    0    4
  13    0    5
  14    0    1
  15    0    5
  16    0    5
  17    0    6
  18    0    3
  19    0    2
  20    0    3
  21    0    1
  22    0    1
  23    0    2
  24    0    0
  25    0    4
  26    0    2
  27    0    5
  28    0    2
  29    0    2
  30    0    3
  31    0    2
  32    0    2
  33    0    2
  34    0    3
  35    0    3
  36    0    3
  37    0    3
  38    0    2
  39    0    4
  40    0    3
  41    0    3
  42    0    5
  43    0    4
  44    0    0
  45    0    0
  46    0    0
  47  485    2

, , male = 1

    r
t       0    1
  1     0   12
  2     0   49
  3     0   93
  4     0  118
  5     0  130
  6     0  165
  7     0  156
  8     0  146
  9     0  146
  10    0  133
  11    0  131
  12    0  131
  13    0  119
  14    0  103
  15    0   89
  16    0   92
  17    0   90
  18    0   84
  19    0   81
  20    0   68
  21    0   73
  22    0   64
  23    0   44
  24    0   59
  25    0   52
  26    0   53
  27    0   57
  28    0   53
  29    0   38
  30    0   45
  31    0   51
  32    0   45
  33    0   55
  34    0   41
  35    0   51
  36    0   39
  37    0   48
  38    0   35
  39    0   26
  40    0   30
  41    0   30
  42    0   37
  43    0   21
  44    0   35
  45    0   24
  46    0   23
  47 5636   18

> 
> 
> 
> table(male)
male
   0    1 
 630 8919 
> 
> 
> table(r,male)
   male
r      0    1
  0  485 5636
  1  145 3283
>
```

* Part e: Identify the month that the hazard and the probability density peaks for each sex group in the raw data.

Solution: based on the raw data lifetables, for males the hazard and the probability density peak at month 6; for females, they both peak at month 7.

#### Problem 4

Using the undocumented immigration/homicide data I sent out yesterday, conduct the following exercises:

* Part a: estimate an intercept-only Poisson regression model for h22/p22.

```Rout
> d <- read.csv(file="ih.csv",header=T,sep=",")
> attach(d)
> 
> y <- h22
> lp <- log(p22)
> 
> Mp0 <- glm(y~1+offset(lp),family=poisson(link="log"))
> summary(Mp0)

Call:
glm(formula = y ~ 1 + offset(lp), family = poisson(link = "log"))

Coefficients:
             Estimate Std. Error z value Pr(>|z|)    
(Intercept) -9.527028   0.006424   -1483   <2e-16 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for poisson family taken to be 1)

    Null deviance: 4145.4  on 49  degrees of freedom
Residual deviance: 4145.4  on 49  degrees of freedom
AIC: 4514.1

Number of Fisher Scoring iterations: 4

>
```

* Part b: calculate a chi-square test for overdispersion based on the model you estimated in 4a.

```Rout
> ts <- sum(residuals(Mp0,type="pearson")^2)
> attributes(ts) <- NULL
> ts
[1] 4325.621
> dfr <- df.residual(Mp0)
> dfr
[1] 49
> cv <- qchisq(p=0.95,df=dfr)
> cv
[1] 66.33865
> 
```

Interpretation: the test statistic is 4326 with a critical value of 66; the evidence leads us to strongly reject the hypothesis of equidispersion (mean = variance).

* Part c: estimate an intercept-only negative binomial model for h22/p22.

```Rout
> library(MASS)
> Mnb0 <- glm.nb(y~1+offset(lp))
> summary(Mnb0)

Call:
glm.nb(formula = y ~ 1 + offset(lp), init.theta = 3.355039907, 
    link = log)

Coefficients:
            Estimate Std. Error z value Pr(>|z|)    
(Intercept) -9.56737    0.07793  -122.8   <2e-16 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for Negative Binomial(3.355) family taken to be 1)

    Null deviance: 52.518  on 49  degrees of freedom
Residual deviance: 52.518  on 49  degrees of freedom
AIC: 641.25

Number of Fisher Scoring iterations: 1


              Theta:  3.355 
          Std. Err.:  0.659 

 2 x log-likelihood:  -637.246 
>
```

* Part d: calculate a likelihood-ratio test to determine which of the 2 models is more consistent with the data.

```Rout
> logLik(Mp0)
'log Lik.' -2256.029 (df=1)
> logLik(Mnb0)
'log Lik.' -318.6229 (df=2)
> ts <- 2*abs(logLik(Mnb0)-logLik(Mp0))
> dfp <- 2-1
> cv <- qchisq(p=0.95,df=dfp)
> attributes(ts) <- NULL
> ts
[1] 3874.812
> df
[1] 1
> cv
[1] 3.841459
>
```

Interpretation: the test statistic is 3875 with a critical value of 3.841; the evidence is strong enough to reject the hypothesis of equidispersion (mean = variance).

* Part e: use the BIC to decide whether you should use the Poisson or negative binomial model.

```Rout
> bicMp0 <- logLik(Mp0)-1/2*log(50)
> bicMp0
'log Lik.' -2257.985 (df=1)
> bicMnb0 <- logLik(Mnb0)-2/2*log(50)
> bicMnb0
'log Lik.' -322.5349 (df=2)
>
```

Interpretation: we choose the model that maximizes BIC; since the BIC for the negative binomial model is a larger number than the BIC for the Poisson model, we choose the negativ binomial model.

* Part f: estimate a new Poisson regression model including i21/p21 as a covariate.

```Rout
> d <- read.csv(file="ih.csv",header=T,sep=",")
> attach(d)
> y <- h22
> lp <- log(p22)
> i <- (d$i21/d$p21)*100
> Mpi <- glm(y~1+i+offset(lp),family=poisson(link="log"))
> summary(Mpi)

Call:
glm(formula = y ~ 1 + i + offset(lp), family = poisson(link = "log"))

Coefficients:
             Estimate Std. Error z value Pr(>|z|)    
(Intercept) -9.282167   0.014542 -638.32   <2e-16 ***
i           -0.080068   0.004389  -18.24   <2e-16 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for poisson family taken to be 1)

    Null deviance: 4145.4  on 49  degrees of freedom
Residual deviance: 3811.6  on 48  degrees of freedom
AIC: 4182.2

Number of Fisher Scoring iterations: 4

>
```

* Part g: estimate a new negative binomial regression model including i21/p21 as a covariate.

```Rout
> library(MASS)
> Mnbi <- glm.nb(y~1+i+offset(lp))
> summary(Mnbi)

Call:
glm.nb(formula = y ~ 1 + i + offset(lp), init.theta = 3.399367693, 
    link = log)

Coefficients:
            Estimate Std. Error z value Pr(>|z|)    
(Intercept) -9.46322    0.15184 -62.324   <2e-16 ***
i           -0.04477    0.05511  -0.812    0.417    
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for Negative Binomial(3.3994) family taken to be 1)

    Null deviance: 53.191  on 49  degrees of freedom
Residual deviance: 52.546  on 48  degrees of freedom
AIC: 642.6

Number of Fisher Scoring iterations: 1


              Theta:  3.399 
          Std. Err.:  0.669 

 2 x log-likelihood:  -636.605 
>
```

* Part h: calculate a likelihood ratio test comparing the models in 4f and 4g. What do you conclude?

```Rout
> logLik(Mpi)
'log Lik.' -2089.124 (df=2)
> logLik(Mnbi)
'log Lik.' -318.3024 (df=3)
> 
> ts <- 2*abs(logLik(Mnbi)-logLik(Mpi))
> cv <- qchisq(p=0.95,df=1)
> attributes(ts) <- NULL
> ts
[1] 3541.644
> cv
[1] 3.841459
>
```

Conclusion: the test statistic is 3542 with a critical value of 3.841; the evidence is strong enough to reject the hypothesis of equi-dispersion (comparing the Poisson and negative binomial models) at the 95% confidence level.

* Part i: calculate a Poisson regression model with i21/p21 as a covariate and correct the covariance matrix for overdispersion.

```Rout
> Mpic <- glm(y~1+i+offset(lp),family=quasipoisson(link="log"))
> summary(Mpic)

Call:
glm(formula = y ~ 1 + i + offset(lp), family = quasipoisson(link = "log"))

Coefficients:
            Estimate Std. Error t value Pr(>|t|)    
(Intercept) -9.28217    0.12847 -72.253   <2e-16 ***
i           -0.08007    0.03878  -2.065   0.0444 *  
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for quasipoisson family taken to be 78.04767)

    Null deviance: 4145.4  on 49  degrees of freedom
Residual deviance: 3811.6  on 48  degrees of freedom
AIC: NA

Number of Fisher Scoring iterations: 4

> logLik(Mpic)
'log Lik.' NA (df=3)
>
```

* Part j: why can we not do a likelihood ratio test to compare the model in 4i to either of the models in 4f and 4g?

Solution: the model estimated in 4i is not based on maximum likelihood estimation; so there is no likelihood-based comparison (i.e., a likelihood ratio test or a BIC) to be done.

* Part k: calculate the expected number of homicides under the Poisson regression model estimated in either 4f or 4i (they should be the same) assuming the 2022 median state population and (i21/p21)*100 = 3.0.

```Rout
> median(p22)
[1] 4551276
> 
> pa <- coef(Mpi)[1]
> pb <- coef(Mpi)[2]
> eyp <- exp(pa+pb*3+log(4551276))
> attributes(eyp) <- NULL
> eyp
[1] 333.1347
>
```

* Part l: calculate a 95% confidence interval around the estimate in 4k using both the uncorrected and corrected Poisson models (the confidence intervals will not be the same).

```Rout
> library(MASS)
> 
> vp1 <- vcov(Mpi)
> vp2 <- vcov(Mpic)
> 
> # uncorrected Poisson model
> 
> sbp1 <- mvrnorm(n=1e6,mu=coef(Mpi),Sigma=vp1)
> eyp.dist.u <- exp(sbp1[,1]+sbp1[,2]*3+log(4551276))
> quantile(eyp.dist.u,c(0.025,0.975))
    2.5%    97.5% 
328.9646 337.3585 
> 
> # corrected Poisson model
> 
> sbp2 <- mvrnorm(n=1e6,mu=coef(Mpic),Sigma=vp2)
> eyp.dist.c <- exp(sbp2[,1]+sbp2[,2]*3+log(4551276))
> quantile(eyp.dist.c,c(0.025,0.975))
    2.5%    97.5% 
298.1191 372.2762 
>
```

* Part m: calculate the expected number of homicides using the negative binomial model estimated in 4g assuming the median state population and that (i21/p21)*100 = 3.0.

```Rout
> nba <- coef(Mnbi)[1]
> nbb <- coef(Mnbi)[2]
> vnb <- vcov(Mnbi)
> 
> eynb <- exp(nba+nbb*3+log(4551276))
> attributes(eynb) <- NULL
> eynb
[1] 309.0161
> 
```

* Part n: calculate the 95% confidence interval around the estimate in 4m.

```Rout
> library(MASS)
> sbnb <- mvrnorm(n=1e6,mu=coef(Mnbi),Sigma=vnb)
> eynb.dist <- exp(sbnb[,1]+sbnb[,2]*3+log(4551276))
> quantile(eynb.dist,c(0.025,0.975))
    2.5%    97.5% 
261.7415 364.8755 
>
```

* Part o: comment on how your confidence intervals in 4l and 4n compare to each other.

Solution: the confidence interval for the negative binomial model is wider than it is for either the corrected or uncorrected Poisson models.

* Part p: assuming the median state population, calculate a point estimate of the difference between the expected number of homicides when: (1)  (i21/p21)*100 = 2.0; and (2) (i21/p21)*100 = 5.0 based on 4g.

```Rout
> eynb2 <- exp(nba+nbb*2+log(4551276))
> eynb5 <- exp(nba+nbb*5+log(4551276))
> delta <- eynb5-eynb2
> attributes(delta) <- NULL
> delta
[1] -40.61508
>
```

* Part q: calculate a 95% confidence interval for the point estimate in 4p.

```Rout
> eynb2.dist <- exp(sbnb[,1]+sbnb[,2]*2+log(4551276))
> eynb5.dist <- exp(sbnb[,1]+sbnb[,2]*5+log(4551276))
> delta.dist <- eynb5.dist-eynb2.dist
> quantile(delta.dist,c(0.025,0.975))
      2.5%      97.5% 
-125.49492   65.01423 
>
```

* Part r: is the evidence strong enough to reject Ho that the population difference estimated in 4p is equal to zero?

Solution: the evidence is not strong enough to reject Ho; the confidence interval includes zero.

---
Questions from students:

* Will we have to write out the likelihood function and use maxLik() to estimate survival or logistic regression models? My answer: no, you will only be using the standard procedures such as glm() or survreg() on the exam.
* To construct the life table, should we enter the failure numbers into the spreadsheet manually or should we use R to generate the life table? My response: You can use either approach. For the practice problems, I just entered them manually. I did use the existing spreadsheet which has formulas for the pdf, cdf, and hazard. The part you have to enter is simply the number of people who failed at each month (and the number who were at risk at the beginning).
* For confidence intervals on bounds, should we use the bootstrap or Clopper-Pearson? My response: unless I specify which one you should use, you can use whichever one you want to use.
* What is the difference between the Bonferroni correction and the BCA? My response: This question applies to partial identification and the bounds due to missing data. The Bonferroni correction is used to adjust the confidence intervals for the fact that we are examining not one but two confidence intervals at the same time. So, a Bonferroni-corrected joint 95% confidence interval looks like a pair of 97.5% confidence intervals in the computer code. The key insight is that the pair of 97.5% confidence intervals traps the pair of population parameters (the lower and upper bounds) 95% of the time. This applies no matter what procedure you're using to calculate confidence intervals (i.e., bootstrap, Clopper-Pearson, or Jeffreys prior). The BCA, on the other hand, is a specific issue related to the bootstrap. With discrete data, the bootstrap sometimes leads to a simulation distribution that is chunky (not smooth) and skewed (not symmetric). The BCA is a correction for these issues. It does not hurt to use the BCA if your data are smooth and symmetric but it can hurt *not* to use it if your boostrap distribution is chunky or skewed. So, there is no downside to using it.
* Why would we do a likelihood ratio test between a negative binomial model with a covariate and a Poisson model with a covariate? My response: a covariate can affect the amount of overdispersion in the data. So, the test you would use between these models without a covariate can also be conducted when you have a covariate.
