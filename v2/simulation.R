
CalRate <- function(){
  if(later [i] >= rateLimit [i])
    temp <- 0.9
  else if(now [i] <= equil [i])
    temp <- 1
  else{
    #함수값, now [i]가 변수
    temp <- gradient [i] * (later [i] - equil [i]) + 1		
  }
  
  return (temp * temp)
}

Pray <- function(i){
  return (i - 1)
}

Predator <- function(i){
  return (i + 1)
}


equil <- c(1, 5000, 2000, 1000, 1)
equilNum <- c()
for(i in 2:4){
  equilNum [i] = equil [Predator (i)] / equil [Pray (i)]
}

start <- c(1, 5000, 2200, 1000, 1)
now <- c()
later <- c()

now <- start
later <- start

year <- 0

rateLimit <- c()
for(i in 2:4){
  #두 배만큼 차이나게
  rateLimit [i] = (equil [i] / 0.9 - equil [i]) * 2 + equil [i]
}

#(equil [i], 1)을 지나는 직선의 기울기
#y = {(0.9 - 1) / (rateLimit [i] - equil [i])} (x - equil [i]) + 1
gradient <- c()
for(i in 2:4){
  gradient [i] = (0.9 - 1) / (rateLimit [i] - equil [i])
}


while(1){
  
  scan()
  
  barplot(now, horiz = TRUE, xlim = c(0, 7000), main = c(year, "year"))
  
  print(c(year, ": ", now))
  
  for(i in 2:4){
    #피식 포식에 의한 살기 좋은정도
    #{now [Pray] / now [Me] * equil [Me] / equil [Pray]} * {now [Me] / now [Pred] * equil [Pred] / equil [Me]}
    environ = sqrt(equilNum [i] * now [Pray (i)] / now [Predator (i)])
    #개체 수 증가에 의한 환경저항
    
    later [i] = now [i] * environ
    
    if(i == 2)
      overRate <- CalRate()
    else
      overRate <- 1
    
    later [i] = later [i] * overRate;
  }
    
  now <- later
  
  year <- year + 1
}
