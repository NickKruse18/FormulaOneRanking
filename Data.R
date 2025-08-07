
ProcessTime = function(x){
  n = 0;  e = 0;  i = 1;  w = T
  suppressWarnings({
  while(T){
    s = substr(x,i,i)
    if(!is.na(as.integer(s))){ e = 10*e + as.integer(s);  w = F }
    else if(s==":"){ n = n + 60*e;  e = 0 }
    else if(s=="."){ n = (n + e)*1000;  e = 0 }
    else if(!w){ n = n + e;  break }
    else if(s==""){ break }
    i = i + 1
  }
  })
  return(n)
}


GetSeasons = function(){
  url = "https://pitwall.app/analysis/race-report"
  download.file(url=url,"D.txt")
  suppressWarnings({ fil = paste(readLines("D.txt"), collapse="\n") })
  Ss = unlist(gregexpr("input-id='season' data-id=",fil)) + 27
  n = length(Ss)
  S = list()
  for(i in 1:n){
    d = Ss[i] + 1
    while(substr(fil,d,d)!='"'){ d = d + 1 }
    s = GetCS(as.integer(substr(fil,Ss[i],d-1)));  if(length(s)==1){ next }
    S = append(S,list(s))
  }
  return(S)
}

GetCS = function(S){
  url = paste0("https://pitwall.app/analysis/race-report?utf8=%E2%9C%93&season=",S,"&button=")
  download.file(url=url,"D.txt")
  suppressWarnings({ fil = paste(readLines("D.txt"), collapse="\n") })
  GPs = unlist(gregexpr("input-id='race'",fil))
  Ps = unlist(gregexpr('"',fil))
  n = length(GPs)
  Pos = unlist(gregexpr("<span class='item active ' input-id='season' data-id=",fil))[1] + 54
  while(substr(fil,Pos,Pos)!=">"){ Pos = Pos + 1 }
  d = Pos + 1
  while(substr(fil,d,d)!="<"){ d = d + 1}
  GP = list(Season=c(Year=as.integer(substr(fil,Pos+1,d-1)),ID=S))
  for(i in 1:n){
    I = as.integer(substr(fil,Ps[Ps>GPs[i]][1]+1,Ps[Ps>GPs[i]][2]-1))
    gp = GetGP(S,I);  if(length(gp)==1){ next }
    GP = append(GP,list(gp))
  }
  return(GP)
}

GetGP = function(S,GP){
  url = paste0("https://pitwall.app/analysis/race-report?utf8=%E2%9C%93&season=",S,"&race=",GP,"&button=")
  download.file(url=url,"D.txt")
  suppressWarnings({ fil = paste(readLines("D.txt"), collapse="\n") })
  GPs = unlist(gregexpr("input-id='driver'",fil))
  Ps = unlist(gregexpr('"',fil))
  n = length(GPs)
  if(n==0){ return(-1) }
  Pos = unlist(gregexpr("<span class='item active ' input-id='race' data-id=",fil))[1] + 52
  while(substr(fil,Pos,Pos)!=">"){ Pos = Pos + 1}
  d = Pos + 1
  while(substr(fil,d,d)!="<"){ d = d + 1}
  Racers = list(Race=c(ID=GP,Name=substr(fil,Pos+1,d-1)))
  for(i in 1:n){
    R = as.integer(substr(fil,Ps[Ps>GPs[i]][1]+1,Ps[Ps>GPs[i]][2]-1))
    Racers = append(Racers,list(GetRacer(S,GP,R)))
  }
  return(Racers)
}


GetRacer = function(S,GP,R){
  url = paste0("https://pitwall.app/analysis/race-report?utf8=%E2%9C%93&season=",S,"&race=",GP,"&driver=",R,"&button=")
  download.file(url=url,"D.txt")
  suppressWarnings({ fil = paste(readLines("D.txt"), collapse="\n") })
  Pos = unlist(gregexpr("<span class='item active ' input-id='driver' data-id=",fil))[1] + 54
  while(substr(fil,Pos,Pos)!=">"){ Pos = Pos + 1}
  d = Pos + 1
  while(substr(fil,d,d)!="<"){ d = d + 1}
  R = c(ID=R,Name=substr(fil,Pos+1,d-1))
  VALs = unlist(gregexpr("<div class='value'>",fil)) + nchar("<div class='value'>")
  Spaces = unlist(gregexpr(" ",fil))
  Pos = unlist(gregexpr("<div class='title'>Position</div>",fil))[1]
  Pos = VALs[VALs<Pos];  Pos = Pos[length(Pos)];  d = Pos+1
  while(substr(fil,d,d)!="<"){ d = d + 1}
  R = c(R,Res=substr(fil,Pos,d-1))
  Pos = VALs[VALs>Pos][1];  d = Pos+1
  while(substr(fil,d,d)!="<"){ d = d + 1 }
  R = c(R,Grid=substr(fil,Pos,d-1))
  Practice = unlist(gregexpr("<h3>Practice</h3>",fil))[1]
  if(Practice!=-1){
    VALs = VALs[VALs>Practice];  Spaces = Spaces[Spaces>Practice]
    n = sum(unlist(gregexpr("<div class='title'>Practice",fil))!=-1)
    Practice = c()
    if(n>0){
      for(i in 1:n){ Practice = c(Practice,ProcessTime(substr(fil,VALs[i],Spaces[Spaces>VALs[i]][1]-1))) }
      names(Practice) = paste0("P",1:length(Practice))
    }
  }
  else{ Practice = c() }
  Qualify = unlist(gregexpr("<h3>Qualifying</h3>",fil))[1]
  if(Qualify==-1){ return(list(Driver=R,Practice=Practice,c(),c(),c())) }
  VALs = VALs[VALs>Qualify];  Spaces = Spaces[Spaces>Qualify]
  Q = unlist(gregexpr("<div class='title'>Q",fil))
  n = sum(Q!=-1)
  Qualify = c()
  if(n>0){ 
    VQ = VALs[VALs<Q[length(Q)]];  VQ = VQ[length(VQ)-(n-1):0]
    for(i in 1:n){ Qualify = c(Qualify,ProcessTime(substr(fil,VQ[i],Spaces[Spaces>VQ[i]][1]-1))) }
    names(Qualify) = paste0("Q",1:length(Qualify))
  }
  LapTimes = unlist(gregexpr("<h3>Laps</h3>",fil))[1]
  if(LapTimes==-1){ return(list(Driver=R,Practice=Practice,Qualify=Qualify,Laps=c())) }
  TDs = unlist(gregexpr("<td",fil)) + 4
  TDns = unlist(gregexpr("</td>",fil)) - 1
  TB = unlist(gregexpr("<tbody>",fil)) + 7
  TBn = unlist(gregexpr("</tbody>",fil))
  TB = TB[TB>LapTimes][1];  TBn = TBn[TBn>LapTimes][1]
  TDs = TDs[TDs>TB];  TDns = TDns[TDns>TB]
  LapTimes = matrix(0,0,3);  i = 2
  while(T){
    if(i>length(TDs)){ break }
    if(TDs[i]>TBn){ break }
    L = c(as.integer(substr(fil,TDs[i],TDns[i]-2)),ProcessTime(substr(fil,TDs[i+1],TDns[i+1])),0)
    if(TDs[i+2]<TDns[i+2]){ L[3] = ProcessTime(substr(fil,TDs[i+2],TDns[i+2])) }
    LapTimes = rbind(LapTimes,L)
    i = i + 5
  }
  rownames(LapTimes) = paste0(1:nrow(LapTimes))
  colnames(LapTimes) = c("Pos.","Time","Pit.")
  return(list(Driver=R,Practice=Practice,Qualify=Qualify,Laps=LapTimes))
}

GetInfoSeasons = function(Ss){
  for(i in 1:length(Ss)){ Ss[[i]] = GetInfoCS(Ss[[i]]) }
  return(Ss)
}

GetInfoCS = function(CS){
  Y = CS[[1]][1]
  url = paste0("https://pitwall.app/races/archive/",Y)
  download.file(url=url,"D.txt")
  suppressWarnings({ fil = paste(readLines("D.txt"), collapse="\n") })
  Links = unlist(gregexpr("<span class='flag-icon flag-icon-[[:lower:]][[:lower:]]'></span><a href=",fil)) + 53
  if(Links[1]==52){ return() }
  for(i in 1:length(Links)){
    l = Links[i];  d = l + 1
    while(substr(fil,d,d)!='"'){ d = d + 1 }
    link = substr(fil,l,d-1)
    l = d + 2;  d = l + 1
    while(substr(fil,d,d)!='<'){ d = d + 1 }
    circuit = substr(fil,l,d-1)
    for(j in 2:length(CS)){ if(circuit==CS[[j]]$Race[2]){ CS[[1+i]] = GetInfoGP(link,CS[[j]]);  break };  j = 0 }
  }
  return(CS)
}

GetInfoGP = function(L,GP){
  url = paste0("https://pitwall.app",L)
  download.file(url=url,"D.txt")
  suppressWarnings({ fil = paste(readLines("D.txt"), collapse="\n") })
  p = unlist(gregexpr("<div class='title'>Date</div>",fil))[1] + 53
  d = p + 1
  while(substr(fil,d,d)!='<'){ d = d + 1 }
  Data = c(Date=substr(fil,p,d-1))
  p = unlist(gregexpr("<div class='title'>Circuit</div>",fil))[1] + 56
  while(substr(fil,p,p)!='>'){ p = p + 1 }
  p = p + 1;  d = p + 1
  while(substr(fil,d,d)!='<'){ d = d + 1 }
  Data = c(Data,Circuit=substr(fil,p,d-1))
  p = unlist(gregexpr("Circuit length</div>",fil))[1] + 40
  while(substr(fil,p,p)!='>'){ p = p + 1 }
  p = p + 1;  d = p + 1
  while(substr(fil,d,d)!='<'){ d = d + 1 }
  Data = c(Data,Length=substr(fil,p,d-1))
  GP$Race = c(GP$Race,Data)
  Drivers = unlist(gregexpr("</span><span class='driver-number'>",fil)) + 35
  TDs = unlist(gregexpr("<td>",fil)) + 4
  stop = unlist(gregexpr("</table>",fil));  stop = stop[stop>Drivers[1]][1]
  Drivers = Drivers[Drivers<stop];  Drive = c();  Construct = c()
  DD = utf8ToInt(fil)
  for(i in Drivers){
    while(DD[i]!=34){ i = i + 1 }
    i = i + 1;  d = i + 1
    while(DD[d]!=34){ d = d + 1 }
    drive = substr(fil,i,d-1);  Drive = c(Drive,drive)
    i = d + 2;  d = i + 1
    while(DD[d]!=60){ d = d + 1 }
    drive = substr(fil,i,d-1)
    i = TDs[TDs>i][1];  d = i + 1
    while(DD[d]!=60){ d = d + 1 }
    construct = substr(fil,i,d-1);  Construct = c(Construct,construct)
    for(j in 2:length(GP)){ if(GP[[j]]$Driver[2]==drive){ GP[[j]]$Driver = c(GP[[j]]$Driver,Constructor=construct) }; j = 0 }
  }
  Constructors = unlist(gregexpr("<div id='constructor' class='row'>",fil))[1]
  I = unlist(gregexpr("<td class='title'><a href=",fil)) + 27
  I = I[I>Constructors]
  TBn = unlist(gregexpr("</table>",fil))
  TBn = TBn[TBn>I[1]][1];  I = I[I<TBn]
  for(i in I){
    d = i + 1
    while(DD[d]!=34){ d = d + 1 }
    l = substr(fil,i,d-1)
    i = d + 2;  d = i + 1
    while(DD[d]!=60){ d = d + 1 }
    construct = substr(fil,i,d-1)
    for(j in 2:length(GP)){ if(GP[[j]]$Driver[5]==construct){ GP[[j]]$Driver = c(GP[[j]]$Driver,ConLink=l) }; j = 0 }
  }
  return(GP)
}

GetInfoCS(F1[[1]])[[10]][[5]][[1]]

F1 = GetSeasons()
F12 = GetInfoSeasons(F1)

