####Setup START####
setwd("C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne")

#Import data, Activate packages
library(haven)
library(psych)
library(lavaan)
library(semPlot)
library(semTools)
library(corrplot)
library(summarytools) #(Soetewey, 2020)

PT2D <- read_sav("2026_Assessment_2_Backup.sav")

View(PT2D)
####Setup END####
####Descriptives START####
#Overall Descriptives
sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/Descriptives22x11x26.txt"
)
summarytools::descr(PT2D, headings = FALSE, transpose = TRUE)
sink()

#Descriptives By bsex
bsex <- factor(PT2D$bsex,
               c(1, 2),
               labels = c("Male", "Female"),
               ordered = FALSE)

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/SexSplitDescriptives22x11x26.txt"
)
by(
  data = PT2D,
  INDICES   = PT2D$bsex,
  FUN       = summarytools::descr,
  stats     = "common",
  transpose = TRUE
)

sink()
####Descriptives END####
####Individual Times Models START####
PT2D[, c(
  "b51",
  "b52",
  "b53",
  "b54",
  "b55",
  "b56",
  "b57",
  "b161",
  "b162",
  "b163",
  "b164",
  "b165",
  "b166",
  "b167"
)] <-
  lapply(PT2D[, c(
    "b51",
    "b52",
    "b53",
    "b54",
    "b55",
    "b56",
    "b57",
    "b161",
    "b162",
    "b163",
    "b164",
    "b165",
    "b166",
    "b167"
  )], ordered)
IndvT1 <- '
TimeOne =~ 1*b51+b52+b53+b54+b55+b56+b57

b51|0*t1
b52|t1
b53|t1
b54|t1
b55|t1
b56|t1
b57|t1

#b52~~b57

TimeOne~~TimeOne
TimeOne~1
'

IndvT2 <- '
TimeTwo =~ 1*b161+b162+b163+b164+b165+b166+b167

b161|0*t1
b162|t1
b163|t1
b164|t1
b165|t1
b166|t1
b167|t1

#b162~~b167

TimeTwo~~TimeTwo
TimeTwo~1
'

T1CFA <- lavaan::cfa(
  IndvT1,
  data = PT2D,
  estimator = "WLSMV",
  missing = "Pairwise",
  ordered = c("b51", "b52", "b53", "b54", "b55", "b56", "b57")
)

T2CFA <- lavaan::cfa(
  IndvT2,
  data = PT2D,
  estimator = "WLSMV",
  missing = "Pairwise",
  ordered = c("b161", "b162", "b163", "b164", "b165", "b166", "b167")
)

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/IndvModelIimeOne22x11x26.txt"
)

summary(
  T1CFA,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE,
  nd = 6,
)

modindices(T1CFA, sort = TRUE, maximum.number = 10)

sink()

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/IndivModelTimeTwo22x11x26.txt"
)

summary(
  T2CFA,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE,
  nd = 6
)

modindices(T2CFA, sort = TRUE, maximum.number = 10)

sink()
####Individual Times END####
####Configural START####
ConfigMod <- '
TimeOne =~ 1*b51+b52+b53+b54+b55+b56+b57
TimeTwo =~ 1*b161+b162+b163+b164+b165+b166+b167

b51|0*t1
b52|t1
b53|t1
b54|t1
b55|t1
b56|t1
b57|t1
b161|0*t1
b162|t1
b163|t1
b164|t1
b165|t1
b166|t1
b167|t1

TimeOne~~TimeOne
TimeOne~1

TimeTwo~~TimeTwo
TimeTwo~1

TimeOne~~TimeTwo
b51~~b161
b52~~b162
b53~~b163
b54~~b164
b55~~b165
b56~~b166
b57~~b167

'
ConfigInvarCFA <- lavaan::cfa(
  ConfigMod,
  data = PT2D,
  estimator = "WLSMV",
  missing = "Pairwise",
  ordered = c(
    "b51",
    "b52",
    "b53",
    "b54",
    "b55",
    "b56",
    "b57",
    "b161",
    "b162",
    "b163",
    "b164",
    "b165",
    "b166",
    "b167"
  )
)

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/ConfiguralInvarianceModel22x11x26.txt"
)

summary(
  ConfigInvarCFA,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE,
  nd = 6,
)

modindices(ConfigInvarCFA, sort = TRUE, maximum.number = 10)

sink()

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/ModelComparisons22x11x26.txt",
  append = TRUE
)

lavTestLRT(object = ConfigInvarCFA)
sink()
####Configural END####
####Metric START####
dMetricMod <- '
TimeOne =~ 1*b51+p1*b52+p2*b53+p3*b54+p4*b55+p5*b56+p6*b57
TimeTwo =~ 1*b161+p1*b162+p2*b163+p3*b164+p4*b165+p5*b166+p6*b167

b51|0*t1
b52|t1
b53|t1
b54|t1
b55|t1
b56|t1
b57|t1
b161|0*t1
b162|t1
b163|t1
b164|t1
b165|t1
b166|t1
b167|t1

TimeOne~~TimeOne
TimeOne~1

TimeTwo~~TimeTwo
TimeTwo~1

TimeOne~~TimeTwo
b51~~b161
b52~~b162
b53~~b163
b54~~b164
b55~~b165
b56~~b166
b57~~b167
'
MetricInvarCFA <- lavaan::cfa(
  MetricMod,
  data = PT2D,
  estimator = "WLSMV",
  missing = "Pairwise",
  ordered = c(
    "b51",
    "b52",
    "b53",
    "b54",
    "b55",
    "b56",
    "b57",
    "b161",
    "b162",
    "b163",
    "b164",
    "b165",
    "b166",
    "b167"
  )
)

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/MetricInvarianceModel22x11x26.txt"
)

summary(
  MetricInvarCFA,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE,
  nd = 6,
)

modindices(MetricInvarCFA, sort = TRUE, maximum.number = 10)

sink()

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/ModelComparisons22x11x26.txt",
  append = TRUE
)

lavTestLRT(object = ConfigInvarCFA, MetricInvarCFA,  
           type = "Chisq")
sink()
####Metric END####
####Scalar START####
ScalarMod <- '
TimeOne =~ 1*b51+p1*b52+p2*b53+p3*b54+p4*b55+p5*b56+p6*b57
TimeTwo =~ 1*b161+p1*b162+p2*b163+p3*b164+p4*b165+p5*b166+p6*b167

b51|0*t1
b52|p7*t1
b53|p8*t1
b54|p9*t1
b55|p10*t1
b56|p11*t1
b57|p12*t1
b161|0*t1
b162|p7*t1
b163|p8*t1
b164|p9*t1
b165|p10*t1
b166|p11*t1
b167|p12*t1

TimeOne~~TimeOne
TimeOne~1

TimeTwo~~TimeTwo
TimeTwo~1

TimeOne~~TimeTwo
b51~~b161
b52~~b162
b53~~b163
b54~~b164
b55~~b165
b56~~b166
b57~~b167
'
ScalarInvarCFA <- lavaan::cfa(
  ScalarMod,
  data = PT2D,
  estimator = "WLSMV",
  missing = "Pairwise",
  ordered = c(
    "b51",
    "b52",
    "b53",
    "b54",
    "b55",
    "b56",
    "b57",
    "b161",
    "b162",
    "b163",
    "b164",
    "b165",
    "b166",
    "b167"
  )
)

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/ScalarInvarianceModel22x11x26.txt"
)

summary(
  ScalarInvarCFA,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE,
  nd = 6,
)

modindices(ScalarInvarCFA, sort = TRUE, maximum.number = 10)

sink()

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/ModelComparisons22x11x26.txt",
  append = TRUE
)

lavTestLRT(object = MetricInvarCFA, ScalarInvarCFA)
sink()
####Scalar END####
####Partial-3 START####
Partial3Mod <- '
TimeOne =~ 1*b51+p1*b52+p2*b53+p3*b54+p4*b55+p5*b56+p6*b57
TimeTwo =~ 1*b161+p1*b162+p2*b163+p3*b164+p4*b165+p5*b166+p6*b167

b51|0*t1
b52|p7*t1
b53|t1
b54|p9*t1
b55|p10*t1
b56|p11*t1
b57|p12*t1
b161|0*t1
b162|p7*t1
b163|t1
b164|p9*t1
b165|p10*t1
b166|p11*t1
b167|p12*t1

TimeOne~~TimeOne
TimeOne~1

TimeTwo~~TimeTwo
TimeTwo~1

TimeOne~~TimeTwo
b51~~b161
b52~~b162
b53~~b163
b54~~b164
b55~~b165
b56~~b166
b57~~b167
'
Part3InvarCFA <- lavaan::cfa(
  Partial3Mod,
  data = PT2D,
  estimator = "WLSMV",
  missing = "Pairwise",
  ordered = c(
    "b51",
    "b52",
    "b53",
    "b54",
    "b55",
    "b56",
    "b57",
    "b161",
    "b162",
    "b163",
    "b164",
    "b165",
    "b166",
    "b167"
  )
)

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/Partial3InvarianceModel22x11x26.txt"
)

summary(
  Part3InvarCFA,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE,
  nd = 6,
)

modindices(Part3InvarCFA, sort = TRUE, maximum.number = 10)

sink()

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/ModelComparisons22x11x26.txt",
  append = TRUE
)

lavTestLRT(object = MetricInvarCFA, Part3InvarCFA)
sink()
####Partial-3 END####
####Partial-3/5 START####
Partial3x5Mod <- '
TimeOne =~ 1*b51+p1*b52+p2*b53+p3*b54+p4*b55+p5*b56+p6*b57
TimeTwo =~ 1*b161+p1*b162+p2*b163+p3*b164+p4*b165+p5*b166+p6*b167

b51|0*t1
b52|p7*t1
b53|t1
b54|p9*t1
b55|t1
b56|p11*t1
b57|p12*t1
b161|0*t1
b162|p7*t1
b163|t1
b164|p9*t1
b165|t1
b166|p11*t1
b167|p12*t1

TimeOne~~TimeOne
TimeOne~1

TimeTwo~~TimeTwo
TimeTwo~1

TimeOne~~TimeTwo
b51~~b161
b52~~b162
b53~~b163
b54~~b164
b55~~b165
b56~~b166
b57~~b167
'
Part3x5InvarCFA <- lavaan::cfa(
  Partial3x5Mod,
  data = PT2D,
  estimator = "WLSMV",
  missing = "Pairwise",
  ordered = c(
    "b51",
    "b52",
    "b53",
    "b54",
    "b55",
    "b56",
    "b57",
    "b161",
    "b162",
    "b163",
    "b164",
    "b165",
    "b166",
    "b167"
  )
)

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/Partial3x5InvarianceModel22x11x26.txt"
)

summary(
  Part3x5InvarCFA,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE,
  nd = 6,
)

modindices(Part3x5InvarCFA, sort = TRUE, maximum.number = 10)

sink()

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/ModelComparisons22x11x26.txt",
  append = TRUE
)

lavTestLRT(object = MetricInvarCFA, Part3x5InvarCFA)
sink()
####Partial-3/5 END####
####Equal Factor Variance-3/5 START####
EV3x5Mod <- '
TimeOne =~ 1*b51+p1*b52+p2*b53+p3*b54+p4*b55+p5*b56+p6*b57
TimeTwo =~ 1*b161+p1*b162+p2*b163+p3*b164+p4*b165+p5*b166+p6*b167

b51|0*t1
b52|p7*t1
b53|t1
b54|p9*t1
b55|t1
b56|p11*t1
b57|p12*t1
b161|0*t1
b162|p7*t1
b163|t1
b164|p9*t1
b165|t1
b166|p11*t1
b167|p12*t1

TimeOne~~p13*TimeOne
TimeOne~1

TimeTwo~~p13*TimeTwo
TimeTwo~1

TimeOne~~TimeTwo
b51~~b161
b52~~b162
b53~~b163
b54~~b164
b55~~b165
b56~~b166
b57~~b167
'
EV3x5InvarCFA <- lavaan::cfa(
  EV3x5Mod,
  data = PT2D,
  estimator = "WLSMV",
  missing = "Pairwise",
  ordered = c(
    "b51",
    "b52",
    "b53",
    "b54",
    "b55",
    "b56",
    "b57",
    "b161",
    "b162",
    "b163",
    "b164",
    "b165",
    "b166",
    "b167"
  )
)

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/EV3x5InvarianceModel22x11x26.txt"
)

summary(
  EV3x5InvarCFA,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE,
  nd = 6,
)

modindices(EV3x5InvarCFA, sort = TRUE, maximum.number = 10)

sink()

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/ModelComparisons22x11x26.txt",
  append = TRUE
)

lavTestLRT(object = Part3x5InvarCFA, EV3x5InvarCFA)
sink()
####Equal Factor Variance-3/5 END####
####Equal Factor Variance and Means-3/5 START####
EqVMean3x5Mod <- '
TimeOne =~ 1*b51+p1*b52+p2*b53+p3*b54+p4*b55+p5*b56+p6*b57
TimeTwo =~ 1*b161+p1*b162+p2*b163+p3*b164+p4*b165+p5*b166+p6*b167

b51|0*t1
b52|p7*t1
b53|t1
b54|p9*t1
b55|t1
b56|p11*t1
b57|p12*t1
b161|0*t1
b162|p7*t1
b163|t1
b164|p9*t1
b165|t1
b166|p11*t1
b167|p12*t1

TimeOne~~p13*TimeOne
TimeOne~p14*1

TimeTwo~~p13*TimeTwo
TimeTwo~p14*1

TimeOne~~TimeTwo
b51~~b161
b52~~b162
b53~~b163
b54~~b164
b55~~b165
b56~~b166
b57~~b167
'
EqVMean3x5InvarCFA <- lavaan::cfa(
  EqVMean3x5Mod,
  data = PT2D,
  estimator = "WLSMV",
  missing = "Pairwise",
  ordered = c(
    "b51",
    "b52",
    "b53",
    "b54",
    "b55",
    "b56",
    "b57",
    "b161",
    "b162",
    "b163",
    "b164",
    "b165",
    "b166",
    "b167"
  )
)

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/EqVMean3x5InvarianceModel22x11x26.txt"
)

summary(
  EqVMean3x5InvarCFA,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE,
  nd = 6,
)

modindices(EqVMean3x5InvarCFA, sort = TRUE, maximum.number = 10)

sink()

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/ModelComparisons22x11x26.txt",
  append = TRUE
)

lavTestLRT(object = EV3x5InvarCFA, EqVMean3x5InvarCFA)
sink()
####Equal Factor Variance and Means-3/5 END####
####Rank Order Stability START####
ROSMod <- '
TimeOne =~ 1*b51+b52+b53+b54+b55+b56+b57
TimeTwo =~ 1*b161+b162+b163+b164+b165+b166+b167

b51|0*t1
b52|t1
b53|t1
b54|t1
b55|t1
b56|t1
b57|t1
b161|0*t1
b162|t1
b163|t1
b164|t1
b165|t1
b166|t1
b167|t1

TimeOne~~TimeOne
TimeOne~1

TimeTwo~~TimeTwo
TimeTwo~1

b51~~b161
b52~~b162
b53~~b163
b54~~b164
b55~~b165
b56~~b166
b57~~b167

TimeTwo ~ 1 + TimeOne
'
ROSCFA <- lavaan::cfa(
  ROSMod,
  data = PT2D,
  estimator = "WLSMV",
  missing = "Pairwise",
  ordered = c(
    "b51",
    "b52",
    "b53",
    "b54",
    "b55",
    "b56",
    "b57",
    "b161",
    "b162",
    "b163",
    "b164",
    "b165",
    "b166",
    "b167"
  )
)

sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/Rank-OrderStabilityModel22x11x26.txt"
)

summary(
  ROSCFA,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE,
  nd = 6,
)

sink()

####Rank Order Stability END####
####Model Comparisons START####
sink(
  "C:/Users/krish/Desktop/University Studies/UoB Masters/MCD/PT2/TrialOne/22x11x26/ModelComparisons22x11x26.txt",
  append = TRUE
)

lavTestLRT(
  object = ConfigInvarCFA,
  MetricInvarCFA,
  ScalarInvarCFA,
  Part3InvarCFA,
  Part3x5InvarCFA,
  V3x5InvarCFA,
  EqVMean3x5InvarCFA
)

####Model Comparisons END####