
Features2$Features[,1:125]

PreFit = function(Fea){
  R = Fea$Features;  L = Fea$Laps
  R = rbind(R,0,0)
  for(i in 1:ncol(R)){
    R[9,i] = mean(log(L[R[1,i]:R[2,i]]))
    R[10,i] = R[2,i] - R[1,i] + 1
  }
  R = rbind(R,match(R[8,],unique(R[8,])))
  R = rbind(R,match(100*R[7,]+R[6,],unique(100*R[7,]+R[6,])))
  n = cumsum(c(length(unique(R[8,])),length(unique(R[12,]))))
  print(n)
  B = numeric(n[2])
  for(i in 1:n[1]){ B[i] = sum(R[10,R[11,]==i]*R[9,R[11,]==i])/sum(R[10,R[11,]==i]) }
  for(i in 1:(n[2]-n[1])){ B[n[1]+i] = sum(R[10,R[12,]==i]*(R[9,R[12,]==i]-B[R[11,R[12,]==i]]))/sum(R[10,R[12,]==i]) }
  Y = B[1:n[1]];  D = B[(n[1]+1):n[2]]
  Names = numeric(length(Y))
  for(i in 1:length(Y)){ y = Fea$Years[R[7,R[11,]==i][1]];  c = Fea$Circuits[R[3,R[11,]==i][1]];  Names[i] = paste0(c," ",y) }
  names(Y) = Names
  Names = numeric(length(D))
  for(i in 1:length(D)){ d = Fea$Drivers[R[6,R[12,]==i][1]];  y = Fea$Years[R[7,R[12,]==i][1]];  Names[i] = paste0(d," ",y) }
  names(D) = Names
  #return(list(Races=Y,Drivers=D))
  ll = Likelihood(B,R,n)
  RR = R
  print(ll)
  while(T){
    for(i in 1:length(B)){
      if(i<=n[1]){ RR = R[,R[11,]==i, drop=F] } else if(i==n[1]+1){ next } else if(i<=n[2]){ RR = R[,R[12,]==i-n[1], drop=F] }
      d = 0.000001;  l = Likelihood(B,RR,n);  B[i] = B[i] + d
      lu = Likelihood(B,RR,n);  B[i] = B[i] - 2*d;  ld = Likelihood(B,RR,n);  B[i] = B[i] + d
      if((ld==l)&(l==lu)){ next }
      a = 0
      while(lu + ld - 2 * l == 0){
        d = 2 * d;  B[i] = B[i] + d;  lu = Likelihood(B,RR,n);  B[i] = B[i] - 2*d;  ld = Likelihood(B,RR,n);  B[i] = B[i] + d
        a = a + 1;  if(a>10){ break }
      }
      if(a>10){ next }
      dl = (lu - ld) / 2;  ddl = (lu + ld - 2 * l) / d;  d = -dl/ddl
      B[i] = B[i] + d;  nl = Likelihood(B,RR,n);  a = 0
      while(nl>l){ B[i] = B[i] - d;  d = d/2;  B[i] = B[i] + d;  nl = Likelihood(B,RR,n);  a = a + 1;  if(a>10){  B[i] = B[i] - d;  break } }
      #if(a<=10){ print(c(i,d,l-nl)) }
    }
    lll = Likelihood(B,R,n)
    print(round(c(ll,lll,lll/ll),5))
    if(1.0001*lll>ll){ ll = lll;  break };  ll = lll
  }
  Y = B[1:n[1]];  D = B[(n[1]+1):n[2]]
  Names = numeric(length(Y))
  for(i in 1:length(Y)){ y = Fea$Years[R[7,R[11,]==i][1]];  c = Fea$Circuits[R[3,R[11,]==i][1]];  Names[i] = paste0(c," ",y) }
  names(Y) = Names
  Names = numeric(length(D))
  for(i in 1:length(D)){ d = Fea$Drivers[R[6,R[12,]==i][1]];  y = Fea$Years[R[7,R[12,]==i][1]];  Names[i] = paste0(d," ",y) }
  names(D) = Names
  return(list(Races=Y,Drivers=D))
}

Likelihood = function(Par,R,n){
  Y = Par[1:n[1]];  D = Par[(n[1]+1):n[2]]
  l = 0
  #for(i in 1:ncol(R)){
  #  l = l + R[10,i] * (R[9,i] - Y[R[7,i]]*(R[7,i]!=1) - C[R[3,i]] - D[R[6,i]]*(R[6,i]!=1))^2
  #}
  l = sum(R[10,] * (R[9,] - Y[R[11,]]  - D[R[12,]])^2)
  return(l)
}
PreFit(Features2)

round(M2$Drivers,4)
Features2$Years
Features2$Drivers
M2 = PreFit(Features2)
M2$Drivers[which.min(M2$Drivers)]
M2$Races[400:500]
sort(M2$Drivers)[1:100]

Features2$Features[,9649+(-3:18)]
M2$Drivers[grep("Max V",names(M2$Drivers))]
M2$Drivers


M2Stats = function(M){
  Years = 1996:2024
  diff = numeric(length(Years))
  D = round(M$Drivers,4)
  for(i in 1:length(Years)){
    d = D[grep(Years[i],names(D))]
    d = sort(d)
    diff[i] = d[2]-d[1]
    print(c(d[1],d[2]-d[1]))
  }
  plot(Years,diff,ylab="Distance to Second Dastest",xlab="Year",cex=0)
  text(Years,diff,labels=Years,cex = 1)
}

M2Stats(M2)


