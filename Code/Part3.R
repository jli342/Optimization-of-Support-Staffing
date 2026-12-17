library(alabama)

f = function(x) 120*(x[1]+x[2]+x[3]+x[4]+x[5]) + 150*(x[6]+x[7]+x[8]+x[9]+x[11]) + 180*(x[10]+x[12])
inequality_constraint = function(x){
  g=0
  #Constraints - Bilingual
  g[1] = x[1] - 7 
  g[2] = (x[2] + x[3]) - 15
  g[3] = (x[1] + x[4] + x[5]) - 12
  g[4] = (x[2] + x[3] + x[6] + x[7]) - 16
  g[5] = (x[4] + x[5] + x[8] + x[9] + x[11]) - 14
  g[6] = (x[6] + x[7] + x[10] + x[11] + x[12]) - 6
  g[7] = (x[8] + x[9] + x[12]) - 2
  g[8] = (x[10]) - 0
  
  
  #Variables
  g[9] = x[1]
  g[10] = x[2]
  g[11] = x[3]
  g[12] = x[4]
  g[13] = x[5]
  g[14] = x[6]
  g[15] = x[7]
  g[16] = x[8]
  g[17] = x[9]
  g[18] = x[10]
  g[19] = x[11]
  g[20] = x[12]
  
  return(g)
  
}

p0 = rep(17,12)

answer = constrOptim.nl(p0,f,hin = inequality_constraint)
cat(sprintf("$%.2f\n", answer$value))
round(answer$par)

#Percent increase in hourly wage without increasing cost with bilingual agents
(5100.00/(4680.00)) - 1
