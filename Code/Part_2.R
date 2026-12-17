library(alabama)

f = function(x) 120*(x[1]+x[2]+x[3]+x[4]+x[5]+x[11]+x[12]+x[13]+x[14]+x[15]) + 150*(x[6]+x[7]+x[8]+x[9]+x[16]+x[17]+x[18]+x[19]+x[21]) + 180*(x[10]+x[20]+x[22])
inequality_constraint = function(x){
  g=0
  # English speaking constraints
  g[1] = x[1] - 6
  g[2] = (x[2] + x[3]) - 12
  g[3] = (x[1] + x[4] + x[5]) - 10
  g[4] = (x[2] + x[3] + x[6] + x[7]) - 13
  g[5] = (x[4] + x[5] + x[8] + x[9] + x[21]) - 11
  g[6] = (x[6] + x[7] + x[10] + x[21] + x[22]) - 5
  g[7] = (x[8] + x[9] + x[22]) - 2
  g[8] = (x[10]) - 0
  
  #Maximum 1 English speaking full-time agent starting at 1pm and 3pm.
  g[9] = 1 - (x[7] + x[8] + x[9] + x[10])
  
  #Spanish speaking constraints 
  g[10] = x[11] - 2
  g[11] = (x[12] + x[13]) - 3
  g[12] = (x[11] + x[14] + x[15]) - 3
  g[13] = (x[12] + x[13] + x[16] + x[17]) - 4
  g[14] = (x[14] + x[15] + x[18] + x[19]) - 3
  g[15] = (x[16] + x[17] + x[20]) - 2
  g[16] = (x[18] + x[19]) - 1
  g[17] = (x[20]) - 0
  
  #Variables
  g[18] = x[1]
  g[19] = x[2]
  g[20] = x[3]
  g[21] = x[4]
  g[22] = x[5]
  g[23] = x[6]
  g[24] = x[7]
  g[25] = x[8]
  g[26] = x[9]
  g[27] = x[10]
  g[28] = x[11]
  g[29] = x[12]
  g[30] = x[13]
  g[31] = x[14]
  g[32] = x[15]
  g[33] = x[16]
  g[34] = x[17]
  g[35] = x[18]
  g[36] = x[19]
  g[37] = x[20]
  g[38] = x[21]
  g[39] = x[22]
  
  return(g)
  
}

p0 = rep(14,22)
p0[7:10] = 0.2



answer = constrOptim.nl(p0,f,hin = inequality_constraint)
cat(sprintf("$%.2f\n", answer$value))
round(answer$par)

   