
ConsolidateTeams = function(TeamYears,Teams,Links){
  FullTeams = Teams;  TeamRefs = 1:length(Links)
  i = 1;
  while(i < length(Links)){
    TeamRefs[match(Teams[i],FullTeams)] = i
    if(is.na(Links[i])){ i = i + 1; next }
    url = paste0("https://pitwall.app",Links[i])
    download.file(url=url,"D.txt")
    suppressWarnings({ fil = paste(readLines("D.txt"), collapse="\n") })
    P = unlist(gregexpr("<div class='title'>Previous teams</div>",fil))[1] + 39
    if(P==38){ i = i + 1;  next }
    End = unlist(gregexpr("<div class='clear'></div>",fil));  End = End[End>P][1]
    Ps = unlist(gregexpr("a href=",fil))+8;  Ps = Ps[(Ps>P)&(Ps<End)];  j = 1
    for(j in 1:length(Ps)){
      for(i2 in (i+1):length(Links)){
        if(is.na(Links[i2])){ i2 = i2 + 1; next }
        if(substr(fil,Ps[j],Ps[j]+nchar(Links[i2])-1)==Links[i2]){
          TeamRefs[match(Teams[i2],FullTeams)] = i
          TeamYears[i,] = TeamYears[i,] + TeamYears[i2,]
          TeamYears = TeamYears[-i2,];  Links = Links[-i2];  Teams = Teams[-i2]
          break
        }
      }
    }
    i = i + 1
  }
  TeamRefs[match(Teams[length(Teams)],FullTeams)] = length(Teams)
  rownames(TeamYears) = Teams
  return(list(Teams,TeamRefs,FullTeams,TeamYears))
}

GetFeatures = function(Ss){
  Circuits = Years = Teams = Links = c()
  TeamYears = matrix(0,0,0)
  for(i1 in 1:length(Ss)){
    y = Ss[[i1]][[1]][1];  Years = c(Years,y)
    TeamYears = cbind(TeamYears,numeric(nrow(TeamYears)))
    for(i2 in 2:length(Ss[[i1]])){
      for(i3 in 2:length(Ss[[i1]][[i2]])){
        if(length(Ss[[i1]][[i2]][[i3]][[1]])<6){ next }
        t = Ss[[i1]][[i2]][[i3]][[1]][5]
        if(!(t%in%Teams)){ Teams = c(Teams,t);  Links = c(Links,Ss[[i1]][[i2]][[i3]][[1]][6]);  TeamYears = rbind(TeamYears,numeric(ncol(TeamYears))) }
      }
    }
  }
  for(i1 in 1:length(Ss)){
    y = Ss[[i1]][[1]][1]
    for(i2 in 2:length(Ss[[i1]])){
      if(!(Ss[[i1]][[i2]][[1]][4]%in%Circuits)){ Circuits = c(Circuits,Ss[[i1]][[i2]][[1]][4]) }
      for(i3 in 2:length(Ss[[i1]][[i2]])){
        t = Ss[[i1]][[i2]][[i3]][[1]][5]
        if(!(t%in%Teams)){ Teams = c(Teams,t);  Links = c(Links,Ss[[i1]][[i2]][[i3]][[1]][6]);  TeamYears = rbind(TeamYears,numeric(ncol(TeamYears))) }
        j1 = match(t,Teams);  j2 = match(y,Years)
        TeamYears[j1,j2] = 1
      }
    }
  }
  A = ConsolidateTeams(TeamYears,Teams,Links)
  Teams = A[[1]];  TeamRefs = A[[2]];  FullTeams = A[[3]];  TeamYears = A[[4]]
  colnames(TeamYears) = Years
  return(list(Years=Years,Teams=Teams,TeamRefs=TeamRefs,FullTeams=FullTeams,TeamYears=TeamYears,Circuits=Circuits))
}

CorrectPitStop = function(L,P){
  y = L - P;  X = matrix(0,length(L),sum(P!=0));  I = 1
  if(ncol(X)==0){ return(y) }
  for(i in 1:length(P)){
    if(P[i]==0){ next }
    if(i==length(P)){ if(i==1){ return(L) };  y[i] = mean(y[1:(length(P)-1)]);  if(I==1){ return(y) };  X = X[,-I];  next }
    X[c(i,i+1),I] = c(1,-1);  I = I + 1
  }
  #print(P)
  return(y-X%*%solve(t(X)%*%X,t(X)%*%y))
}

FindParameters = function(Ss,Fea){
  nRacers = nLaps = 0;
  for(i1 in 1:length(Ss)){
    for(i2 in 2:length(Ss[[i1]])){
      for(i3 in 2:length(Ss[[i1]][[i2]])){
        d = Ss[[i1]][[i2]][[i3]];  if(!is.null(d$Laps[1])){ nRacers = nRacers + 1;  nLaps = nLaps + nrow(d$Laps) }
      }
    }
  }
  K = c()
  R = matrix(0,8,nRacers);  L = numeric(nLaps)
  nR = nL = 0
  for(i1 in 1:length(Ss)){
    for(i2 in 2:length(Ss[[i1]])){
      cir = match(Ss[[i1]][[i2]][[1]][4],Fea$Circuits);  cird = Ss[[i1]][[i2]][[1]][5]
      cird = 1000*as.numeric(substr(cird,1,nchar(cird)-2))
      for(i3 in 2:length(Ss[[i1]][[i2]])){
        d = Ss[[i1]][[i2]][[i3]];  if(is.null(d$Laps[1])){ next }
        if(!(d$Driver[2] %in% K)){ K = c(K,d$Driver[2]);  dd = length(K) }
        else{ dd = match(d$Driver[2],K) }
        L[nL+(1:nrow(d$Laps))] = CorrectPitStop(d$Laps[,2],d$Laps[,3])
        nR = nR + 1
        R[,nR] = c(nL+1,nL+nrow(d$Laps),cir,cird,Fea$TeamRefs[match(d$Driver[5],Fea$FullTeams)],dd,i1,as.integer(as.Date(Ss[[i1]][[i2]][[1]][3],"%b %d, %Y")))
        nL = nL + nrow(d$Laps)
      }
    }
  }
  Fea$Drivers = K;  Fea$Laps = L;  Fea$Features = R
  return(Fea)
}


unique(Features2$Features[4,])
Features = GetFeatures(F12)
Features2 = FindParameters(F12,Features)
F12[[1]][[2]][[2]]$Laps
Features2$Features[,1:125]
Features2$Features











