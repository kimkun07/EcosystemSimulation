
maxProducer <- 60000; #생산자의 최대치, 면적이 있으니까
population <- c(30000, 12000, 2500, 400)#생산자, 123차 소비자의 개체수? 지금은 에너지양
birthRate <- c(3, 2.7, 3, 2) #1년에 낳는 자식 + 1
eat <- c(0, 2.5, 2, 1.2)#한 개체가 1년에 먹는 양

temp <- c();

year <- 0

help(c)

while(1){
  
  k <- scan()
  
  barplot(population, horiz = TRUE, main = c(year, "year"), xlim = c(0, maxProducer))
  
  print(population)
  
  for(i in 4:1){
    
    if(population [i] * (birthRate [i] - 1) < 100)
      temp [i] = population [i] + 100
    else
      temp [i] = population [i] * birthRate [i]
    print(temp)
    
    if(i != 1 && population [i] * eat [i] > population [i - 1]){#먹이 부족, 생산자는 먹지 않음
      temp [i] = population [i - 1] / eat [i] #산 사람만 먹기
      print(i)
    }
    
    if(i != 4){#3차 소비자는 먹히지 않음
      temp [i] = temp [i] - population [i + 1] * eat [i + 1]
    }
    print(temp)
    
  }
  
  temp [4] = temp [4] * 4/5 #자연사
  
  print(temp)
  
  if(temp [1] > maxProducer){
    temp [1] = maxProducer
  }
  
  if(temp [1] <=  100)
    temp [1] = 100
  
  if(temp [2] <= 100)
    temp [2] = 100
  if(temp [3] <=1)
    temp [3] = 1
  if(temp [4] <= 1)
    temp [4] = 1
  
  population = temp
  
  year = year + 1
}
