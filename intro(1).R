
install.packages("dplyr")

install.packages("timeDate")

install.packages("lubridate")

library(dplyr)
library(timeDate)
library(lubridate)

dji = read.csv("DJI_list.csv")

head(dji,4)

tail(dji,4)

str(dji)


dji[10,]

dji[10,c("Company","Exchange")]

dji[c(7,10),1]

dji[1:10,1]


tail(dji,10)
dji[21:30,]

# 4th variable observations 5 to 15
dji[5:15,4]


dji.p= read.csv("dji_daily_prices.csv",stringsAsFactors = FALSE)

dji.p1 = mutate(dji.p,datenew=as.Date(Date,format="%Y-%m-%d"))

dji.ret = mutate(dji.p1,return = Close/lag(Close)-1,
                 continuous.return = log(Close)-(lag(log(Close))))

dji.chain = read.csv("dji_daily_prices.csv",stringsAsFactors = FALSE) %>%
              mutate(datenew=as.Date(Date,format="%Y-%m-%d")) %>%
              mutate(return = Close/lag(Close)-1,
              continuous.return = log(Close)-(lag(log(Close))))

summary = dji.chain %>% summarise(average.ret = mean(return,na.rm=TRUE))

summary1 = dji.chain %>% summarise(average.c.ret = mean(continuous.return,na.rm=TRUE))

# 3-day cummulative returns#
cummulative.return = dji.chain %>% 
  mutate(cumret = (1+return)*(1+lag(return,1))*(1+lag(return,2))-1)


msf = read.csv("msf_student.csv",stringsAsFactors = FALSE)

msf.cum = msf %>% group_by(permno) %>%
  mutate(cumret = (1+ret)*(1+lag(ret)))


ff=read.csv("factorret.csv",stringsAsFactors = FALSE)

ff1=ff%>%
  mutate(date=as.Date(Date,format="%d/%m/%Y"))%>% mutate(market=log(1+MktRf/100), smb=log(1+SMB/100),hml=log(1+HML/100),mom=log(1+MOM/100))
#
cum.ret=ff1%>%mutate(smb.cum=cumsum(smb),hml.cum=cumsum(hml),mom.cum=cumsum(mom),market.cum=cumsum(market)) 

#Plot the returns
plot(cum.ret$date,cum.ret$smb.cum,type="l",col="blue",xlab="Time",ylab="($)",ylim=c(-1,8),main="Wealth Accumulation for different investment strategies")
lines(cum.ret$date,cum.ret$hml.cum,type="l",col="orange")
lines(cum.ret$date,cum.ret$mom.cum,type="l",col="green")
lines(cum.ret$date,cum.ret$cma.cum,type="l",col="yellow")
lines(cum.ret$date,cum.ret$market.cum,type="l",col="black")


#for Loop

for (i in 1:5){
  print(i)
}

#User-defined function 

#So far we only use built-in functions like mean, mutate etc. We can write our own function. Let’s try to write our own sum function.
# Create a vector [1,2,3,4,5]
a = seq(1,5,1)
a
## [1] 1 2 3 4 5
# Use the built-in sum function
sum(a)
## [1] 15
# Let's write our own sum function. A function takes in inputs and arguments, performs operations, and spits out the results.

mysum=function(data){
  obs=length(data)
  total=0
  for (i in 1:obs){
    total=total+data[i]
  }
  #return output
  return(total)
}

mysum(a)
## [1] 15
sum(a)
## [1] 15



