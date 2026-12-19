install.packages("mlogit")
library(mlogit)
mydata<-read.csv("C:/Users/guita/Desktop/Georgia Tech Material and Lessons/Commute_Mode.csv")
commute_mode<-mlogit.data(mydata, shape ="long", choice = "choice", alt.var= "mode", chid.var = "id")
head(commute_mode)

ml.res<-mlogit(choice~cost+time, commute_mode)
summary(ml.res)

head(fitted(ml.res, outcome=FALSE))

ic.avg<- tapply(heating$ic, heating$alt, mean)
ic.avg
oc.avg<- tapply(heating$oc, heating$alt, mean)
oc.avg
xval<- data.frame(ic=ic.avg, oc=oc.avg)
xval
tapply
effects(ml.res, covariate="oc", data=xval)